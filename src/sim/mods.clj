(ns sim.mods
  "Mods: folders that somebody has put beside the saves, each a part of the game that is not ours.

   A MOD IS CODE, AND RUNS WITH ALL RIGHTS OF THIS PROGRAM. It can read, change and send whatever the player can. Nothing
   here protects from one that means harm, so nobody should put a folder there that they do not trust. For the same
   reason nothing is ever fetched, and nothing is loaded but what lies in that one folder: `mods` where the program is
   started, or what -Dsim.mods=... names. If there is none, all is as without this file.

   One folder for each mod, with a mod.edn in it:

     {:name    \"Kitchen\"               ; what the player reads, and the saves remember. Else the name of the folder
      :content [\"defs/kitchen.edn\"]    ; {category {id entry}}, new defs (defs/add-content!)
      :patches [\"defs/tweaks.edn\"]     ; {category {id {key value}}}, changes to defs there are (defs/add-patch!)
      :code    [\"kitchen.clj\"]}        ; systems, which plug themselves in as ours do (sim.plug)

   all of them relative to the folder, and so is a picture that content of the mod names, if it lies there. Whatever it
   needs is loaded in this order. The mods come after everything of ours, in the order of the names of their folders,
   so one can build on another: 10-kitchen, 20-more-recipes.

   ONE WITH A FAULT IS LEFT OUT WHOLE, and `left-out` says why. What it had plugged in, its content, its methods of the
   multimethods of ours and its namespaces are taken away again. Not so what it did beyond that: a var of ours that it
   changed (alter-var-root), a spec it wrote over, a file, a thread. No mod needs any of that.
   It is a fault to take what somebody has already: an id, a method, the name of a namespace. A slip in the content, such
   as a cost of :stoen, is none: the terminal tells of it (sim.content-check), and the mod is there.

   A game remembers which mods it is played with. If one of them is not there when a save is opened, a letter says so."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.content-check :as content-check]
   [sim.defs        :as defs]
   [sim.letters     :as letters]
   [sim.plug        :as plug]
   [sim.text        :as text])
  (:import
   (clojure.lang MultiFn)
   (java.io File PushbackReader)))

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
                 :when (str/starts-with? (str (ns-name n)) "sim.")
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

(defn- fault! [& words] (throw (ex-info (apply str words) {})))

(defn- inside
  "The full path of the file `path` of the mod in `dir`. Nothing outside of that is a mod's to load."
  ^String [^File dir path]
  (when-not (string? path) (fault! (pr-str path) " in mod.edn is not the name of a file"))
  (let [f (.getCanonicalFile (io/file dir path))]
    (when-not (.startsWith (.toPath f) (.toPath (.getCanonicalFile dir))) (fault! path " is not in the folder of the mod"))
    (when-not (.isFile f) (fault! "there is no file " path))
    (.getPath f)))

(defn- what-it-says
  "What is in the mod.edn of `dir`."
  [^File dir]
  (let [{:keys [name] :as says} (try (edn/read-string (slurp (io/file dir "mod.edn")))
                                         (catch Exception e (fault! "mod.edn cannot be read: " (ex-message e))))
        lists (when (map? says) (select-keys says [:content :patches :code]))]
    (when-not (map? says) (fault! "mod.edn has to be a map"))
    (when-let [strange (seq (remove #{:name :content :patches :code} (keys says)))]
      (fault! "mod.edn says " (text/in-words (map pr-str strange)) ", and nobody knows what that is"))
    (when-not (or (nil? name) (string? name)) (fault! "the :name in mod.edn has to be in quotes"))
    (when-let [[k] (first (remove (comp sequential? val) lists))] (fault! k " in mod.edn has to be a list of files"))
    (merge {:name (.getName dir)} (select-keys says [:name]) (update-vals lists (partial mapv #(inside dir %))))))

(defn- load-code!
  "Load the file at `path`, whose code belongs to the namespace that it begins with, or else to `own`."
  [^String path own]
  (let [first-form (binding [*read-eval* false]
                     (with-open [r (PushbackReader. (io/reader path))] (read {:eof nil :read-cond :allow} r)))
        named      (when (and (seq? first-form) (= 'ns (first first-form))) (second first-form))]
    (when (and named (find-ns named)) (fault! "there is a namespace " named " already"))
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

(defn- load-one!
  "Load the mod in `dir`, or leave it out."
  [^File dir]
  (let [before (as-it-is)]
    (try
      (let [{:keys [name content patches code]} (what-it-says dir)]
        (when (some #{name} (names)) (fault! "there is a mod called " name " already"))
        (run! defs/add-content! content)
        (run! defs/add-patch! patches)
        (doseq [path code] (load-code! path (symbol (str "mod." (str/replace (.getName dir) #"[^A-Za-z0-9-]" "-")))))
        (when-let [{:keys [category id]} (first (filter (comp (set patches) :path) (defs/unmet)))]
          (fault! "it changes " category " " id ", and there is none"))
        (when-let [taken (seq (taken-methods before))]
          (fault! "there is a method " (text/in-words taken) " already"))
        (swap! state update :loaded conj
               {:name name :folder (.getName dir)
                :namespaces (into #{} (comp (map ns-name) (remove (:namespaces before))) (all-ns))}))
      (catch Throwable t
        (back-to! before)
        (swap! state update :left-out conj {:name (.getName dir) :why (why dir t)})))))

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
   (when-let [found (seq (filter #(.isFile (io/file % "mod.edn")) (sort-by #(.getName ^File %) (.listFiles (io/file dir)))))]
     (reduce (fn [before ^File mod]
               (load-one! mod)
               (let [now (slips)]
                 (doseq [slip (remove before now)] (println "[sim.mods] in" (str (.getName mod) ",") slip))
                 (set now)))
             (set (slips)) found))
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
