(ns sim.mods
  "Mods: folders that somebody has put beside the saves, each a part of the game that is not ours.

   A MOD IS CODE, AND RUNS WITH ALL RIGHTS OF THIS PROGRAM. It can read, change and send whatever the player can. Nothing
   here protects from one that means harm, so nobody should put a folder there that they do not trust. For the same
   reason nothing is ever fetched, and nothing is loaded but what lies in that one folder: `mods` where the program is
   started, or what -Dsim.mods=... names. If there is none, all is as without this file.

   THE SHORT WAY is one file in plain words and a picture beside it, see sim.plain: a building, a memory, something to do in
   one's free time. All else is written as the game itself is, and a mod can have both.

   One folder for each mod, with a mod.edn in it:

     {:name    \"Kitchen\"               ; what the player reads, and the saves remember
      :content [\"defs/kitchen.edn\"]    ; {category {id entry}}, new defs (defs/add-content!)
      :patches [\"defs/tweaks.edn\"]     ; {category {id {key value}}}, changes to defs there are (sim.changes)
      :changes {:thing {:wall {:holds-out #times 1.5}}} ; the same, for a few of them, without a file
      :code    [\"kitchen.clj\"]         ; systems, which plug themselves in as ours do (sim.plug)
      :screen  [\"pots.clj\"]            ; code that draws or is clicked on, after all of :code
      :needs   [\"Fields\"]}             ; mods that have to be there, and that it knows of. One of ours counts as well

   The files are named relative to the folder, and so is a picture that content of the mod names, if it lies there. Files of
   code that others of them :require come first.

   NOBODY EVER SORTS MODS. The same mods give the same game, whatever their folders are called:
     - what they bring comes in first, and only then all that they change, settled at once (sim.changes). Two that add to
       one list or turn one number both have their say. Where two really disagree it stays as it was, and the
       player is asked once (`clashes`, `decide!`), unless one of them :needs the other. They can change their mind at any
       time, or trust a mod to have its way in all such things (`disagreements`, `trust!`);
     - what is plugged in comes by the number it gives, then by name (sim.plug);
     - any number of them can change what one thing of ours or of another mod does (plug/wrap!), a job, a reflex or any public
       function, each round the others. Functions are changed once all mods are there, so nobody gets half of it. Only
       those who do not go by what was there at all can disagree, and then it is settled as above;
     - ALL THAT A MOD BRINGS IS CALLED AFTER IT, so no two can bring the same: \"My Kitchen\" has :my-kitchen/oven for its
       defs, for what it plugs in, for its jobs, and its code is in namespaces that begin with my-kitchen. The only names
       it takes from others are those of jobs and conditions that it has something to say of (`about-others`);
     - code is loaded in the order of the names of the mods, but one that :needs another after that one. Nothing hangs on it
       unless code looks round while it is loaded, which it should not.

   A mod can have a sort of content that nobody had before: entries of a category that its code speaks for, with
   defs/add-category!.

   ONE WITH A FAULT IS LEFT OUT WHOLE, and `left-out` says why. What it had plugged in, its content, its methods of the
   multimethods of ours and its namespaces are taken away again. Not so what it did beyond that: a spec it wrote over, a
   file, a thread. No mod needs any of that. To change a var of ours by force (alter-var-root) is a fault: two that did it
   would hang on who came first, and plug/wrap! does the same in order.
   It is a fault to take what somebody has already: an id, a method, the name of a namespace. A slip in the content, such
   as a cost of :stoen, is none: the terminal tells of it (sim.content-check), and the mod is there. Of two mods with one
   name neither is loaded, as nobody can say which is meant.

   A game remembers which mods it is played with. If one of them is not there when a save is opened, a letter says so.

   WHO CHANGES THEIR MOD LATER breaks nothing, neither the colonies of others nor the mods that build on it:

      :renamed {:kitchen/stove :kitchen/oven}  ; what has another name now. Old saves have it under the new one, and mods that
                                               ; speak of the old name go on (sim.renames). Never give an old name to anything new
      :was     [\"Cooking\"]                   ; what the mod itself was called before
      :version \"1.2\"                         ; for whoever builds on it, who can say :needs [[\"Kitchen\" \"1.2\"]]
      :with    {\"Fields\" {:patches [\"for-fields.edn\"] :code [\"fields.clj\"]}} ; only if that mod is there, and after it:
                                               ; :content, :patches, :changes, :code and :screen, as above

   What a mod remembers in the world in another shape than before, it puts right at the point :once.

   WHILE THE GAME RUNS all mods can be loaded again, F8 or `(reload-mods!)`, see sim.reload. So a mod is written with the game open
   beside it. `again!` is this file's part of that."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.changes     :as changes]
   [sim.content-check :as content-check]
   [sim.defs        :as defs]
   [sim.letters     :as letters]
   [sim.mod-folder  :as mod-folder]
   [sim.pastime     :as pastime]
   [sim.plain       :as plain]
   [sim.renames     :as renames]
   [sim.plug        :as plug]
   [sim.settings    :as settings]
   [sim.text        :as text])
  (:import
   (clojure.lang MultiFn Namespace Var)
   (java.io File)))

(set! *warn-on-reflection* true)

(def folder (or (System/getProperty "sim.mods") "mods"))

(defonce ^:private state
  ;; :loaded   [{:name :version :folder :needs :namespaces #{symbol} :renamed :was} ...], in order
  ;; :old-names what of theirs has another name now, a table of sim.renames
  ;; :left-out [{:name :why} ...], and :read? once the player has been told
  ;; :instead  what several want to do in the place of one thing, as `disagreements` has it
  ;; :later    #{path}, what the player does not want to be asked about in this run
  ;; :base     what there was before any mod, and :dir, the folder that they were loaded from
  (atom {:loaded [] :left-out []}))

(defn names "The names of the mods that are in the game, in order." [] (mapv :name (:loaded @state)))
(defn versions "{name version} of those that say which they are." [] (into {} (keep (fn [{:keys [name version]}] (when version [name version]))) (:loaded @state)))
(defn left-out "[{:name :why} ...], the mods that are not, for a fault of theirs." [] (:left-out @state))
(defn unread "Of `left-out`, those that the player has not been told of." [] (if (:read? @state) [] (left-out)))
(defn read! "The player has been told who was left out." [] (swap! state assoc :read? true) nil)

(defn dir "The folder that they are loaded from." [] (:dir @state folder))

(defn code-files "[{:dir :files [path ...]} ...] of the mods in the game." []
  (for [{:keys [folder files]} (:loaded @state)] {:dir (io/file (dir) folder) :files files}))

(defn now-called "`x`, any data, with the names of now in place of old ones (sim.renames)." [x] (renames/now (:old-names @state renames/none) x))
(defn- mod-now [mod-name] (renames/mod-now (:old-names @state renames/none) mod-name))

(defn disagreements
  "All that mods disagree about, by where it is, whether the player has settled it (:holds) or not, see sim.changes. What
   something does is at [:plug point id]."
  []
  (vec (sort-by (comp str :at) (concat (defs/clashes) (defs/decided) (:instead @state)))))

(defn clashes
  "What mods disagree about and the player has not been asked yet."
  []
  (into [] (remove #(or (:holds %) (contains? (:later @state #{}) (:at %)))) (disagreements)))

(defn trusted "The names of the mods that have their way wherever the player has picked nothing." [] (settings/chosen-of :trusted))

(defn whose
  "The name of the mod that the namespace `owner` is from, or nil if it is ours."
  [owner]
  (some (fn [{:keys [name namespaces]}] (when (contains? namespaces owner) name)) (:loaded @state)))

(defn- called
  "What the player reads for `target` at `point`: \"eat\"; of a function with where it is from, \"mood target\"."
  [point target]
  (let [label (:label (plug/entry point target))
        plain (str/replace (name target) "-" " ")]
    (cond (string? label)  label
          (symbol? target) (str (last (str/split (namespace target) #"[.]")) " " plain)
          :else            plain)))

(defn- settle-instead!
  "Where several would be in the place of one thing (:instead? of plug/wrap!), let that one hold who has the last word, by the
   same rules as in content (sim.changes) and by what the player `said`. A mod comes before a part of the game itself."
  [said]
  (let [needs  (changes/all-needed (into {} (map (juxt :name :needs)) (:loaded @state)))
        {ours nil :as by-mod} (group-by (comp whose :owner) (filter #(and (:instead? %) (not (:lacks %))) (plug/wraps)))
        theirs (for [[mod wraps] (dissoc by-mod nil), {:keys [point target id label]} wraps]
                 {:by mod :at [:plug point target] :does :set :with id :label label})
        {:keys [stand clashes]} (changes/settled theirs (fn [a b] (contains? (set (needs a)) b)) said)]
    (plug/hold! (into (into {} (map (juxt (juxt :point :target) :id)) ours)
                      (map (fn [{[_ point target] :at id :with}] [[point target] id])) stand))
    (swap! state assoc :instead
           (mapv (fn [{[_ point target] :at :as clash}]
                   (-> (assoc clash :label (called point target))
                       (update :wants (partial mapv (fn [{:keys [by label]}] {:by by :does :instead :with label})))))
                 clashes))
    nil))

(defn- settle!
  "Have it as the player says in `picks` and by whom they trust, `those`, from now on."
  [picks those]
  (defs/choose! {:picks picks :trusted those})
  (settings/choose! :mods picks)
  (settings/choose! :trusted those)
  (settle-instead! {:picks picks :trusted those}))

(defn decide!
  "Let it be as the mod `who` wants it where `clash` is, from now on; :nobody if it is to stay as it was, nil to ask again
   when the game is started the next time."
  [{:keys [at]} who]
  (if who
    (settle! (assoc (settings/chosen-of :mods) at who) (trusted))
    (swap! state update :later (fnil conj #{}) at))
  nil)

(defn trust!
  "Let the mod `name` have its way from now on wherever the player has picked nothing, or no more, as `on?` says."
  [name on?]
  (settle! (settings/chosen-of :mods) ((if on? conj disj) (trusted) name)))

;; ---------------------------------------------------------------------------
;; Going back
;; ---------------------------------------------------------------------------

(defn- our-multimethods []
  (into {} (for [n (all-ns)
                 :when (mod-folder/of-the-game? (ns-name n))
                 [_ v] (ns-interns n)
                 :when (and (bound? v) (instance? MultiFn @v))]
             [v @v])))

(defn- root-of "What is in the var `v`, but for what is wrapped round it." [^Var v] (plug/original (.getRawRoot v)))

(defn- our-vars
  "{var what is in it} of all the game."
  []
  (into {} (for [n (all-ns), :when (mod-folder/of-the-game? (ns-name n))
                 [_ ^Var v] (ns-interns n), :when (.isBound v)]
             [v (root-of v)])))

(defn- as-it-is []
  {:vars       (our-vars)
   :defs       (defs/brought)
   :categories (set (defs/added-categories))
   :plugged    (plug/plugged-in)
   :methods    (update-vals (our-multimethods) methods)
   :namespaces (set (map ns-name (all-ns)))})

(defn- taken-methods
  "Of the methods there were `before`, those that are another one now, in words."
  [before]
  (for [[v was] (:methods before), [id f] was
        :when (not (identical? f (get (methods @v) id)))]
    (str (pr-str id) " of " (symbol v))))

(defn- by-force
  "The names of those of our vars that have been changed since `before`, though nobody loaded their file again."
  [before]
  (sort (for [[^Var v was] (:vars before) :when (and (.isBound v) (not (identical? was (root-of v))))] (symbol v))))

(defn- on-the-classpath?
  "Is the namespace `n` from a library or the game, and so not from a file of a mod? Whoever asked for it first, it can stay."
  [n]
  (let [path (str/replace (munge (str n)) "." "/")]
    (boolean (some #(io/resource (str path %)) ["__init.class" ".clj" ".cljc"]))))

(defn- drop-namespace! [n]
  (remove-ns n)
  (dosync (commute @#'clojure.core/*loaded-libs* disj n)))

(defn- put-back!
  "What is in our vars, our multimethods and plugged in, as it was `before`."
  [before]
  (doseq [[^Var v was] (:vars before) :when (not (identical? was (root-of v)))] (alter-var-root v (constantly was)))
  (doseq [[v was] (:methods before)
          :let [^MultiFn multi @v]]
    (doseq [[id f] (methods multi) :when (not (identical? f (get was id)))] (.removeMethod multi id))
    (doseq [[id f] was :when (not (identical? f (get (methods multi) id)))] (.addMethod multi id f)))
  (plug/back-to! (:plugged before)))

(defn- back-to! [before]
  (put-back! before)
  (defs/back-to! (:defs before))
  (doseq [n (map ns-name (all-ns)) :when (not (or ((:namespaces before) n) (on-the-classpath? n)))] (drop-namespace! n)))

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

;; ---------------------------------------------------------------------------
;; Whose name is on it
;; ---------------------------------------------------------------------------

(def ^:private about-others
  "Points where an :id is the name of something that may be somebody else's, such as a job of ours that a mod calls skilled."
  #{:doing :treat :work/skilled})

(defn- named-after?
  "Does the name `x` begin with the `prefix` of its mod? What is no keyword is no name."
  [prefix x]
  (or (not (keyword? x)) (= prefix (namespace x))))

(defn- check-names!
  "All that `mod` has brought since `before` is called after it."
  [{:keys [prefix content code screen renamed]} before]
  (let [need   (fn [what x]
                 (when-let [now (get renamed x)]
                   (mod-folder/fault! what " " x " is there, and :renamed says that this is called " now " now. An old name cannot be given to anything new"))
                 (mod-folder/fault! what " " x " has to begin with the name of the mod, as "
                                    (cond (not (keyword? x)) (str prefix "." (last (str/split (str x) #"\.")))
                                          (= "icon" (namespace x)) (keyword prefix (str "icon-" (name x)))
                                          :else                    (keyword prefix (name x)))))
        strange (fn [ids] (first (filter #(or (not (named-after? prefix %)) (contains? renamed %)) ids)))]
    (doseq [n (keep mod-folder/namespace-of (concat code screen)) :when (not (or (= prefix (str n)) (str/starts-with? (str n) (str prefix "."))))]
      (need "the namespace" n))
    (doseq [path content, [category entries] (defs/read-content path), :let [id (strange (keys entries))] :when id]
      (need (str "the " category) id))
    (when-let [category (strange (remove (:categories before) (defs/added-categories)))] (need "the category of defs" category))
    (doseq [[point {:keys [by-id]}] (plug/plugged-in) :when (not (about-others point))
            :let [id (strange (remove (set (keys (get-in before [:plugged point :by-id]))) (keys by-id)))] :when id]
      (need (str "what is plugged in at " point " as") id))
    (doseq [{:keys [point target id]} (plug/wraps) :when (not (or (get-in before [:plugged point :wraps target id]) (named-after? prefix id)))]
      (need (str "what is wrapped round " target " at " point " as") id))
    (doseq [[v was] (:methods before), :let [id (strange (remove was (keys (methods @v))))] :when id]
      (need (str "the method of " (symbol v) " for") id))))

;; ---------------------------------------------------------------------------
;; All of them
;; ---------------------------------------------------------------------------

(defn- own-namespace "For code that names none." [{:keys [prefix]}] (create-ns (symbol (str "mod." prefix))))

(defn- to-blame
  "Which of `mods` is at fault for `t`, thrown when content was loaded; `mod` if nothing says which."
  [t mods mod]
  (let [{:keys [by category key resource]} (apply merge (map ex-data (take-while some? (iterate ex-cause t))))
        name (or by (when category (defs/brought-by category key)))]
    (or (some (fn [{:keys [content patches plain] :as m}] (when (or (= name (:name m)) (some #{resource} (list* plain (concat content patches)))) m)) mods)
        mod)))

(defn- faulty [{:keys [dir]} t] {:name (.getName ^File dir) :why (why dir t)})

(defn- load-one!
  "Bring in the content and the code of `mod`, one of `mods`, or `part` of it, one of its :bridges: nil. Or nothing of it, and
   [the mod at fault, what is left out and why]. That can be another one, as when this one says what a sort of content has to be like."
  [whole mods & [part]]
  (let [before (as-it-is), own (own-namespace whole)
        mod    (if part (merge (dissoc whole :plain :content :code :screen) part) whole)]
    (try
      (mod-folder/add-content! mod)
      (doseq [path (mod-folder/needed-first (concat (:code mod) (:screen mod)))] (load-code! path (ns-name own)))
      (check-names! mod before)
      (when-let [taken (seq (taken-methods before))]
        (mod-folder/fault! "there is a method " (text/in-words taken) " already"))
      (when-let [[sym] (seq (by-force before))]
        (mod-folder/fault! "it changes " sym " by force, and that would hang on which mod comes first. Wrap it: (plug/wrap! :function '" sym " {...})"))
      (defs/load!)
      (let [new (into #{} (comp (map ns-name) (remove (:namespaces before)) (remove on-the-classpath?)) (all-ns))]
        (swap! state update :loaded
               (if part
                 (partial mapv #(cond-> % (= (:name mod) (:name %)) (-> (update :namespaces into new) (update :files into cat [(:code mod) (:screen mod)]))))
                 #(conj % (assoc (select-keys mod [:name :version :needs :renamed :was :with]) :files (into [] cat [(:code mod) (:screen mod)]) :folder (.getName ^File (:dir mod)) :namespaces new)))))
      nil
      (catch Throwable t
        (let [guilty (to-blame t mods whole)]
          (back-to! before)
          [guilty (faulty guilty t)])))))

(defn- breaks?
  "Does what `mod` changes throw by itself?"
  [mod]
  (let [before (defs/brought)]
    (try (mod-folder/add-changes! [mod]) false
         (catch Throwable _ true)
         (finally (defs/back-to! before)))))

(defn- lost-wrap
  "What is wrong with what `mod` wraps round others (plug/wrap!), in words, or nil."
  [mod]
  (let [its (filter #(= (:name mod) (whose (:owner %))) (plug/wraps))]
    (or (when-let [{:keys [lacks why point target]} (first (filter :lacks its))]
          (str "it changes " lacks ", " why (when-not (or (plug/entry point target) (not= "and there is none" why))
                                              (str "." (text/did-you-mean target (plug/names-at point target))))))
        (when-let [[_ [{:keys [point target]}]] (first (filter (comp next val) (group-by (juxt :point :target) (filter :instead? its))))]
          (str "it puts two things in the place of " target " at " point)))))

(defn- bring-together!
  "Once the content and the code of all `mods` are there: what they change, and what is plugged in for their content. nil, or
   [[the mod at fault, what is left out and why] ...]."
  [mods]
  (try
    (mod-folder/add-changes! mods)
    (or (seq (for [mod mods
                   {:keys [category id]} (take 1 (filter #(= (:name mod) (:by %)) (defs/unmet)))]
               [mod {:name (.getName ^File (:dir mod)) :why (str "it changes " category " " id ", and there is none")}]))
        (seq (keep (fn [mod]
                     (try (binding [*ns* (own-namespace mod)] (pastime/plug-in! #(= (:prefix mod) (namespace %)))) nil
                          (catch Throwable t [mod (faulty mod t)])))
                   mods))
        (plug/in-place!)
        (seq (for [mod mods, :let [why (lost-wrap mod)] :when why] [mod {:name (.getName ^File (:dir mod)) :why why}]))
        (settle-instead! {:picks (settings/chosen-of :mods) :trusted (trusted)}))
    (catch Throwable t
      ;; somebody has to go, or the game would not start
      (let [guilty (if-let [mod (to-blame t mods nil)] [mod] (or (seq (filter breaks? mods)) (filter #(or (seq (:patches %)) (:changes %)) mods)))]
        (when (empty? guilty) (throw t))
        (map (fn [mod] [mod (faulty mod t)]) guilty)))))

(defn- load-bridges!
  "Bring in the :bridges of `mods`, once all of these are there: nil, or [the mod at fault, what is left out and why]."
  [mods]
  (let [needs (into {} (map (juxt :name :needs)) mods)]
    (swap! state update :loaded (partial mapv #(assoc % :needs (needs (:name %))))))
  (some (fn [[mod part]] (load-one! mod mods part)) (for [mod (sort-by :name mods), part (:bridges mod)] [mod part])))

(defn- load-round!
  "Load all of `mods` but those that are `out`, {name what is left out and why}. Those that prove to be at fault too late to go on
   without them, {name what is left out and why}, or nil when all is well."
  [mods out]
  (loop [waiting (remove (comp out :name) mods), there [], out out]
    (let [names (into (set (mod-folder/own-names)) (map :name) there)
          out!  (fn [mod said] (swap! state update :left-out conj said) (assoc out (:name mod) said))
          code  (fn [load! & args] (binding [defs/*code-to-come?* true, plug/*wait?* true, plug/*called* now-called] (apply load! args)))]
      (if-let [mod (mod-folder/ready waiting names)]
        (let [others (remove #{mod} waiting)
              old    (mod-folder/too-old mod (versions))
              [guilty said] (if old [mod {:name (.getName ^File (:dir mod)) :why old}] (code load-one! mod mods))]
          (cond (nil? guilty)  (recur others (conj there mod) out)
                (= mod guilty) (recur others there (out! mod said))
                :else          {(:name guilty) said}))
        (if (seq waiting)
          (let [[mod why] (mod-folder/stuck waiting names (set (keys out)))]
            (recur (remove #{mod} waiting) there (out! mod {:name (.getName ^File (:dir mod)) :why why})))
          (let [there (mod-folder/with-bridges there)]
            (some->> (or (some-> (code load-bridges! there) vector) (bring-together! there))
                     (into {} (map (fn [[mod said]] [(:name mod) said]))))))))))

(defn- in-the-folder
  "[mods, what is left out and why] of the mods in `dir`, by their names."
  [dir]
  (let [all    (for [^File dir (mod-folder/folders dir)]
                 (try (let [mod (mod-folder/read-one dir)] (assoc mod :dir dir :mod? true :prefix (plain/prefix (:name mod))))
                      (catch Throwable t {:out {:name (.getName dir) :why (why dir t)}})))
        ours   (into #{"sim" "mod" "icon"} (map plain/prefix) (mod-folder/own-names))
        alike  (group-by :prefix (remove :out all))
        folder #(.getName ^File (:dir %))
        claims (reduce (fn [m [old mod]] (update m old (fnil conj []) mod)) {}
                       (for [{:keys [was prefix] :as mod} (remove :out all), old (distinct (map second was)) :when (not= old prefix)] [old mod]))
        ;; why it cannot have been called what it says it was
        other  (fn [mod old]
                 (cond (ours old)  "the game has something of that name"
                       (alike old) (str "that mod is here as well, in " (folder (first (alike old))))
                       :else       (when-let [more (seq (remove #{mod} (claims old)))]
                                     (str "so does what is in " (text/in-words (sort (map folder more)))))))
        clash  (fn [{:keys [name prefix was] :as mod}]
                 (let [others (sort (map folder (remove #{mod} (alike prefix))))]
                   (or (cond (ours prefix) (str "a mod cannot be called " name ", as the game has something of that name")
                             (seq others)  (str "there is another mod called " name ", in " (text/in-words others) ". Take one of them away"))
                       (some (fn [[old-name old]]
                               (when-let [why (when (not= old prefix) (other mod old))]
                                 (str "it says that it was called " old-name ", and " why)))
                             was))))]
    (reduce (fn [[mods out] mod]
              (if-let [said (or (:out mod) (some->> (clash mod) (hash-map :name (folder mod) :why)))]
                [mods (conj out said)]
                [(conj mods mod) out]))
            [[] []] (concat (sort-by :name (remove :out all)) (sort-by (comp :name :out) (filter :out all))))))

(defn- as-called-now
  "`mods`, each with the names of now in what it needs, in what it has for others, and, by its `now`, in what is read of it."
  [mods table]
  (let [mod-now (partial renames/mod-now table)]
    (map #(-> (assoc % :now (partial renames/now table))
              (update :needs (partial mapv mod-now))
              (update :at-least update-keys mod-now)
              (update :with (partial mapv (fn [part] (update part :to mod-now)))))
         mods)))

(defn- settings-now!
  "What the player has chosen holds for what has another name now as well."
  []
  (doseq [[k f] {:mods #(update-vals (now-called %) (fn [who] (cond-> who (string? who) mod-now))), :trusted #(into #{} (map mod-now) %), :terms now-called}
          :let [was (settings/chosen-of k), now (f was)] :when (not= was now)]
    (settings/choose! k now)))

(defn- slips-of-the-pen
  "Names in what mods say of old names and of each other that are nearly written as one that is there. If nothing is like
   it all may be well: the other mod is not here, or what was renamed is something that only code knows."
  []
  (let [there (names)
        ids   (into #{} (filter keyword?) (concat (mapcat (comp keys val) (defs/content)) (mapcat (comp keys :by-id val) (plug/plugged-in))))]
    (concat (for [{:keys [name with]} (:loaded @state), {:keys [written to]} with :when (not (some #{to} (concat there (mod-folder/own-names))))
                  :let [meant (text/did-you-mean (keyword written) (map keyword (remove #{name} there)))] :when meant]
              (str name " has something for the mod " written ", which is not here." (str/replace meant " :" " ")))
            (for [{:keys [name renamed]} (:loaded @state), [old _] (sort renamed)
                  :let [now (now-called old), meant (when-not (ids now) (text/did-you-mean now (filter #(= (namespace now) (namespace %)) ids)))] :when meant]
              (str name " says that " old " is called " now " now, and there is none." meant)))))

(defn- slips
  "What there is to say of the content (sim.content-check). That it cannot be looked through is no reason not to play."
  []
  (try (-> (vec (content-check/problems))
           (into (map changes/told) (remove :holds (:instead @state)))
           (into (slips-of-the-pen)))
       (catch Exception e [(str "the content could not be looked through: " (or (ex-message e) e))])))

(defn load-all!
  "Load every mod in `dir`, once, when everything of ours is there and before anything is drawn. Says in the terminal what
   came of it."
  ([] (load-all! folder))
  ([dir]
   (let [before     (as-it-is)
         was        @state
         [mods bad] (in-the-folder dir)
         table      (renames/table (concat (mod-folder/own-mods) mods))
         mods       (as-called-now mods table)
         was        (assoc was :old-names table, :dir dir, :base (or (:base was) (select-keys before [:defs :methods])))
         said       (when (seq mods) (set (slips)))]
     (swap! state assoc :old-names table)
     (settings-now!)
     (defs/choose! {:picks (settings/chosen-of :mods) :trusted (trusted)})
     (loop [out {}]
       (reset! state (-> (dissoc was :read?) (update :left-out into bad) (update :left-out into (vals out))))
       (when-let [more (load-round! mods out)]
         ;; it goes as if that one had never been there, for whoever built on it as well
         (back-to! before)
         (recur (into out more))))
     (when (seq mods) (doseq [slip (remove said (slips))] (println "[sim.mods] look at" slip))))
   (when-let [there (seq (names))] (println "[sim.mods] loaded:" (str/join ", " there)))
   (doseq [{:keys [name why]} (sort-by :name (left-out))] (println "[sim.mods] left out:" (str name ",") why))))

;; ---------------------------------------------------------------------------
;; While the game runs
;; ---------------------------------------------------------------------------

(def ^:private ^java.util.Map spaces
  "All namespaces there are, {name Namespace}, as Clojure keeps them: it has no way to put back one that was taken away."
  (let [^java.lang.reflect.Field f (.getDeclaredField Namespace "namespaces")] (.setAccessible f true) (.get f nil)))

(defn- taken-in "The namespaces of all mods in the game." [] (into #{} (mapcat :namespaces) (:loaded @state)))

(defn- all-as-it-is []
  {:state @state, :vars (our-vars), :defs (defs/as-it-is), :plugged (plug/plugged-in), :methods (update-vals (our-multimethods) methods)
   :spaces (into {} (map (juxt identity find-ns)) (taken-in)), :chosen (into {} (map (juxt identity settings/chosen-of)) [:mods :trusted :terms])})

(defn- take-out!
  "Take all mods out of the game."
  []
  (let [theirs (taken-in), {:keys [base]} @state]
    (plug/take-out! theirs)
    (doseq [[v was] (:methods base), id (keys (methods @v)) :when (not (contains? was id))] (.removeMethod ^MultiFn @v id))
    (run! drop-namespace! theirs)
    (when base (defs/take-out-mods! (:defs base)))
    (swap! state assoc :loaded [] :left-out [] :instead [] :old-names renames/none)))

(defn- as-it-was!
  "Let all be as it was at `before`, from all-as-it-is, without a look at any file: they may be in the middle of a change."
  [before]
  (run! drop-namespace! (taken-in))
  (doseq [[n space] (:spaces before)]
    (.put spaces n space)
    (dosync (commute @#'clojure.core/*loaded-libs* conj n)))
  (doseq [[k was] (:chosen before) :when (not= was (settings/chosen-of k))] (settings/choose! k was))
  (put-back! before)
  (defs/as-it-was! (:defs before))
  (reset! state (:state before)))

(defn again!
  "Load all mods anew from their files, for whoever has the world in hand meanwhile (sim.reload): nobody may ask for anything of
   theirs until this is done. {:names of all there are now, :out [{:name :why} ...] those that are not, :undo! a function that lets
   all be as before}. If one that was in the game would be left out now, all is as before, and there are no :names."
  []
  (let [before (all-as-it-is), {:keys [loaded]} @state, from (dir)
        undo!  #(as-it-was! before)]
    (try
      (take-out!)
      (load-all! from)
      (let [out (left-out), worse (filterv (comp (set (mapcat (juxt :folder :name) loaded)) :name) out)]
        (if (seq worse)
          (do (undo!) {:out worse})
          {:names (names) :out out :undo! undo!}))
      (catch Throwable t (undo!) (throw t)))))

;; ---------------------------------------------------------------------------
;; What a game remembers
;; ---------------------------------------------------------------------------

(defn missing
  "The names, of `those` that a game was played with, of the mods that are not here."
  [those]
  (remove (set (names)) (map mod-now those)))

(defn without
  "The names, of `those` that a game was played with once, of the mods that a game with the mods `these` has not."
  [those these]
  (remove (set (map mod-now these)) (map mod-now those)))

(defn compared
  "`world`, as it comes out of a save, with a letter if it was played with mods that are not here. From now on it is
   played with those that are."
  [world]
  (let [gone (missing (:mods world))]
    (cond-> (assoc world :mods (names))
      (seq gone) (letters/post {:def :mods-missing :params {:what (text/in-words gone)}}))))

(plug/add! :state {:id :mods :of :game :fresh (fn [_] (names))})
