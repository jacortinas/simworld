(ns sim.mods
  "Mods: folders that somebody has put beside the saves, each a part of the game that is not ours.

   A MOD IS CODE, AND RUNS WITH ALL RIGHTS OF THIS PROGRAM. It can read, change and send whatever the player can. Nothing
   here protects from one that means harm, so nobody should put a folder there that they do not trust. For the same
   reason nothing is ever fetched, and nothing is loaded but what lies in that one folder: `mods` where the program is
   started, or what -Dsim.mods=... names. If there is none, all is as without this file.

   THE SHORT WAY is one file in plain words and a picture beside it, see sim.plain: a building, a memory, something to do in
   one's free time. All else is written as the game itself is, and a mod can have both.

   One folder for each mod, with a mod.edn in it:

     {:name    \"Kitchen\"               ; what the player reads, and the saves remember. Else the name of the folder
      :content [\"defs/kitchen.edn\"]    ; {category {id entry}}, new defs (defs/add-content!)
      :patches [\"defs/tweaks.edn\"]     ; {category {id {key value}}}, changes to defs there are (defs/add-patch!)
      :code    [\"kitchen.clj\"]         ; systems, which plug themselves in as ours do (sim.plug)
      :screen  [\"pots.clj\"]            ; code that draws or is clicked on, after all of :code
      :needs   [\"Fields\"]}             ; mods that have to be there, and are loaded before it. One of ours counts as well

   The files are named relative to the folder, and so is a picture that content of the mod names, if it lies there. They
   are loaded in this order, but for files of code: those that others of them :require come first. The mods come after
   everything of ours, in the order of the names of their folders, but one that :needs another waits for it.

   A mod can have a sort of content that nobody had before: entries of a category that its code speaks for, with
   defs/add-category!.

   ONE WITH A FAULT IS LEFT OUT WHOLE, and `left-out` says why. What it had plugged in, its content, its methods of the
   multimethods of ours and its namespaces are taken away again. Not so what it did beyond that: a var of ours that it
   changed (alter-var-root), a spec it wrote over, a file, a thread. No mod needs any of that.
   It is a fault to take what somebody has already: an id, a method, the name of a namespace. A slip in the content, such
   as a cost of :stoen, is none: the terminal tells of it (sim.content-check), and the mod is there.

   A game remembers which mods it is played with. If one of them is not there when a save is opened, a letter says so."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.content-check :as content-check]
   [sim.defs        :as defs]
   [sim.letters     :as letters]
   [sim.mod-folder  :as mod-folder]
   [sim.pastime     :as pastime]
   [sim.plug        :as plug]
   [sim.text        :as text])
  (:import
   (clojure.lang MultiFn)
   (java.io File)))

(set! *warn-on-reflection* true)

(def folder (or (System/getProperty "sim.mods") "mods"))

(defonce ^:private state
  ;; :loaded   [{:name :folder :namespaces #{symbol}} ...], in order
  ;; :left-out [{:name :why} ...]
  (atom {:loaded [] :left-out []}))

(defn names "The names of the mods that are in the game, in order." [] (mapv :name (:loaded @state)))
(defn left-out "[{:name :why} ...], the mods that are not, for a fault of theirs." [] (:left-out @state))
(defn forget-left-out! "The player has read it." [] (swap! state assoc :left-out []) nil)

(defn whose
  "The name of the mod that the namespace `owner` is from, or nil if it is ours."
  [owner]
  (some (fn [{:keys [name namespaces]}] (when (contains? namespaces owner) name)) (:loaded @state)))

;; ---------------------------------------------------------------------------
;; Going back
;; ---------------------------------------------------------------------------

(defn- our-multimethods []
  (into {} (for [n (all-ns)
                 :when (mod-folder/of-the-game? (ns-name n))
                 [_ v] (ns-interns n)
                 :when (and (bound? v) (instance? MultiFn @v))]
             [v @v])))

(defn- as-it-is []
  {:defs       (defs/brought)
   :plugged    (plug/plugged-in)
   :methods    (update-vals (our-multimethods) methods)
   :namespaces (set (map ns-name (all-ns)))})

(defn- taken-methods
  "Of the methods there were `before`, those that are another one now, in words."
  [before]
  (for [[v was] (:methods before), [id f] was
        :when (not (identical? f (get (methods @v) id)))]
    (str (pr-str id) " of " (symbol v))))

(defn- back-to! [before]
  (doseq [[v was] (:methods before)
          :let [^MultiFn multi @v]]
    (doseq [[id f] (methods multi) :when (not (identical? f (get was id)))] (.removeMethod multi id))
    (doseq [[id f] was :when (not (identical? f (get (methods multi) id)))] (.addMethod multi id f)))
  (plug/back-to! (:plugged before))
  (defs/back-to! (:defs before))
  (doseq [n (map ns-name (all-ns)) :when (not ((:namespaces before) n))]
    (remove-ns n)
    (dosync (commute @#'clojure.core/*loaded-libs* disj n))))

;; ---------------------------------------------------------------------------
;; One mod
;; ---------------------------------------------------------------------------

(defn- load-code!
  "Load the file at `path`, whose code belongs to the namespace that it begins with, or else to `own`."
  [^String path own]
  (let [named (mod-folder/namespace-of path)]
    (when (and named (find-ns named)) (mod-folder/fault! "there is a namespace " named " already"))
    (binding [*ns* (create-ns own)]
      (refer-clojure)
      (load-file path))))

(defn- why
  "The reason in `t`, for whoever wrote the mod in `dir`: what was wrong, and where in the code."
  [^File dir t]
  (let [causes (take-while some? (iterate ex-cause t))
        {:clojure.error/keys [source line]} (first (filter :clojure.error/line (map ex-data causes)))
        ;; What only says where it was is said below. What has a :resource names the file, and its cause does not.
        root   (or (first (filter (comp :resource ex-data) causes)) (last causes))]
    (-> (str (or (ex-message root) root)
             (when line (str " (" (some-> source io/file .getName) ", line " line ")")))
        (str/replace (str (.getCanonicalPath dir) File/separator) "")
        str/trim)))

(defn- leave-out! [^File dir reason]
  (swap! state update :left-out conj {:name (.getName dir) :why reason}))

(defn- load-one!
  "Load `mod`, as sim.mod-folder/read-one gives it, with its :dir. Or leave it out."
  [{:keys [^File dir name patches code screen] :as mod}]
  (let [before (as-it-is)
        own    (symbol (str "mod." (str/replace (.getName dir) #"[^A-Za-z0-9-]" "-")))]
    (try
      (binding [defs/*code-to-come?* true]
        (mod-folder/add-content! mod)
        (doseq [path (mod-folder/needed-first (concat code screen))] (load-code! path own)))
      (defs/load!)
      (binding [*ns* (create-ns own)] (pastime/plug-in!))
      (when-let [{:keys [category id]} (first (filter (comp (set patches) :path) (defs/unmet)))]
        (mod-folder/fault! "it changes " category " " id ", and there is none"))
      (when-let [taken (seq (taken-methods before))]
        (mod-folder/fault! "there is a method " (text/in-words taken) " already"))
      (swap! state update :loaded conj
             {:name name :folder (.getName dir)
              :namespaces (into #{} (comp (map ns-name) (remove (:namespaces before))) (all-ns))})
      (catch Throwable t
        (back-to! before)
        (leave-out! dir (why dir t))))))

(defn- slips
  "What there is to say of the content (sim.content-check). That it cannot be looked through is no reason not to play."
  []
  (try (content-check/problems)
       (catch Exception e [(str "the content could not be looked through: " (or (ex-message e) e))])))

(defn load-all!
  "Load every mod in `dir`, once, when everything of ours is there and before anything is drawn. Says in the terminal what
   came of it."
  ([] (load-all! folder))
  ([dir]
   (let [taken (volatile! (set (mod-folder/own-names)))
         mods  (reduce (fn [mods dir]
                         (let [{:keys [name] :as mod} (try (assoc (mod-folder/read-one dir) :dir dir)
                                                           (catch Throwable t (leave-out! dir (why dir t))))]
                           (cond (not (:dir mod))  mods
                                 (@taken name)     (do (leave-out! dir (str "there is a mod called " name " already")) mods)
                                 :else             (do (vswap! taken conj name) (conj mods mod)))))
                       [] (mod-folder/folders dir))]
     (loop [waiting mods, said (when (seq mods) (set (slips)))]
       (when (seq waiting)
         (let [there (into (set (mod-folder/own-names)) (names))]
           (if-let [mod (mod-folder/ready waiting there)]
             (do (load-one! mod)
                 (let [now (slips)]
                   (doseq [slip (remove said now)] (println "[sim.mods] in" (str (.getName ^File (:dir mod)) ",") slip))
                   (recur (remove #{mod} waiting) (set now))))
             (let [gone      (into #{} (comp (map :name) (remove there)) (remove (set waiting) mods))
                   [mod why] (mod-folder/stuck waiting there gone)]
               (leave-out! (:dir mod) why)
               (recur (remove #{mod} waiting) said)))))))
   (when-let [there (seq (names))] (println "[sim.mods] loaded:" (str/join ", " there)))
   (doseq [{:keys [name why]} (left-out)] (println "[sim.mods] left out:" (str name ",") why))))

;; ---------------------------------------------------------------------------
;; What a game remembers
;; ---------------------------------------------------------------------------

(defn missing
  "The names, of `those` that a game was played with, of the mods that are not here."
  [those]
  (remove (set (names)) those))

(defn compared
  "`world`, as it comes out of a save, with a letter if it was played with mods that are not here. From now on it is
   played with those that are."
  [world]
  (let [gone (missing (:mods world))]
    (cond-> (assoc world :mods (names))
      (seq gone) (letters/post {:def :mods-missing :params {:what (text/in-words gone)}}))))

(plug/add! :state {:id :mods :of :game :fresh (fn [_] (names))})
