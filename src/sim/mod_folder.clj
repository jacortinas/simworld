(ns sim.mod-folder
  "What the folder of a mod says about itself, and in which order mods are loaded. Those of others are loaded by sim.mods,
   which leaves a faulty one out. Those in the folder `builtin` are parts of the game that are written as mods are, and are
   loaded here (`load-own!`), by sim.systems. How to write a mod is told in sim.mods."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.changes     :as changes]
   [sim.defs        :as defs]
   [sim.pastime     :as pastime]
   [sim.plain       :as plain]
   [sim.renames     :as renames]
   [sim.text        :as text])
  (:import
   (java.io File PushbackReader)))

(set! *warn-on-reflection* true)

(defn fault! [& words] (throw (ex-info (apply str words) {})))

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(def ^:private files "The keys of mod.edn that are lists of files." [:content :patches :code :screen :art])
(def ^:private known "All that a mod.edn can say." (into #{:name :version :needs :was :renamed :with :changes} (concat files (keys plain/words))))
(def ^:private for-another "What it can say under :with for another mod." #{:content :patches :code :screen :changes})

(defn- only!
  "All keys of `says`, which stands `where`, are among `known`."
  [says known where]
  (when-let [strange (seq (remove known (keys says)))]
    (fault! where " says " (text/in-words (map pr-str strange)) ", and nobody knows what that is"
            (when-let [meant (some #(when (keyword? %) (text/did-you-mean % known)) strange)] (str "." meant)))))

(defn- inside
  "The full path of the file `path` of the mod in `dir`. Nothing outside of that is a mod's to load."
  ^String [^File dir path]
  (when-not (string? path) (fault! (pr-str path) " in mod.edn is not the name of a file"))
  (let [f (.getCanonicalFile (io/file dir path))]
    (when-not (.startsWith (.toPath f) (.toPath (.getCanonicalFile dir))) (fault! path " is not in the folder of the mod"))
    (when-not (.isFile f) (fault! "there is no file " path))
    (.getPath f)))

(defn- listed
  "The files that `says` names, by their full paths, {:content [...] ...}, and that what it :changes is in order."
  [dir says]
  (let [lists (select-keys says files)]
    (when-not (map? (:changes says {})) (fault! ":changes in mod.edn has to be a map, as {:thing {:wall {:holds-out 400}}}"))
    (when-let [[k] (first (remove (comp sequential? val) lists))] (fault! k " in mod.edn has to be a list of files"))
    (update-vals lists (partial mapv #(inside dir %)))))

(def ^:private a-version #"[0-9]+([.][0-9]+)*")
(defn- version? [x] (and (string? x) (some? (re-matches a-version x))))

(defn- at-least?
  "Is the version `has` not older than `wants`? 1.10 is newer than 1.9, and 1 is 1.0."
  [has wants]
  (let [[a b] (map (fn [v] (mapv parse-long (str/split v #"[.]"))) [has wants])
        full  (fn [v] (into v (repeat (- (max (count a) (count b)) (count v)) 0)))]
    (not (neg? (compare (full a) (full b))))))

(defn- once-called!
  "What the mod `says` of old names is in order: they were its own, and lead somewhere."
  [{:keys [name was renamed]}]
  (when-not (and (sequential? (or was [])) (every? string? was)) (fault! ":was in mod.edn has to be a list of names that the mod had, as [\"Drum\"]"))
  (when-not (and (map? (or renamed {})) (every? qualified-keyword? (keys renamed)) (every? keyword? (vals renamed)))
    (fault! ":renamed in mod.edn has to be a map of full names, old and new, as {:drum/skin :drum/hide}"))
  (let [prefix (plain/prefix name), own (into #{prefix} (map plain/prefix) was)
        table  (renames/table [{:name name :prefix prefix :renamed renamed :was (map (juxt identity plain/prefix) was)}])]
    (when-let [k (first (remove (comp own namespace) (sort (keys renamed))))]
      (fault! ":renamed in mod.edn has " k ", and only what the mod itself has brought can have another name"))
    (when-let [k (first (filter #(or (= % (renamed %)) (nil? (renames/name-now table %))) (sort (keys renamed))))]
      (fault! ":renamed in mod.edn goes round in a ring at " k))))

(defn read-one
  "What is in the mod.edn of `dir`: {:name :needs :content :patches :code :screen :art}, the files by their full paths,
   :plain, that of mod.edn itself if the mod is written in plain words (sim.plain), and :changes, the same if it has some.
   Also :version, and of those it needs the oldest that will do, :at-least {name version}; :was [[name prefix] ...] and
   :renamed, for sim.renames; and :with [{:to :written :content ...} ...], what it has for others if they are there, by name."
  [^File dir]
  (let [says  (try (edn/read-string {:readers changes/readers} (slurp (io/file dir "mod.edn")))
                   (catch Exception e (fault! "mod.edn cannot be read: " (ex-message e))))
        _     (when-not (map? says) (fault! "mod.edn has to be a map"))
        needs (:needs says [])
        with  (:with says {})]
    (only! says known "mod.edn")
    (when-not (string? (:name says)) (fault! "mod.edn has to say what the mod is called, as :name \"Kitchen\""))
    (when-not (re-find #"[A-Za-z]" (:name says)) (fault! "the :name in mod.edn needs some of the letters a to z, as all that the mod brings is called after it"))
    (when-not (and (sequential? needs) (every? #(or (string? %) (and (vector? %) (= 2 (count %)) (string? (first %)) (version? (second %)))) needs))
      (fault! ":needs in mod.edn has to be a list of names of mods, as [\"Kitchen\"], or of a name and the oldest version that will do, as [[\"Kitchen\" \"1.2\"]]"))
    (when-not (version? (:version says "1")) (fault! ":version in mod.edn has to be numbers with dots, as \"1.2\""))
    (when-not (and (map? with) (every? string? (keys with)) (every? map? (vals with)))
      (fault! ":with in mod.edn has to be a map, as {\"Kitchen\" {:patches [\"for-kitchen.edn\"]}}"))
    (run! (fn [[other part]] (only! part for-another (str ":with " (pr-str other) " in mod.edn"))) with)
    (once-called! says)
    (merge (select-keys says [:name :version :renamed])
           {:needs    (mapv #(if (vector? %) (first %) %) needs)
            :at-least (into {} (filter vector?) needs)
            :was      (mapv (juxt identity plain/prefix) (:was says))
            :with     (vec (for [[other part] (sort-by key with)]
                             (merge {:to other :written other} (listed dir part) (when (:changes part) {:changes true}))))}
           (listed dir says)
           (let [itself (.getCanonicalPath (io/file dir "mod.edn"))]
             (cond-> {} (some says (keys plain/words)) (assoc :plain itself) (:changes says) (assoc :changes itself))))))

(defn add-content!
  "Bring in all content of `mod`, as `read-one` gives it. Its `now`, if it has one, puts the names of now into what is read."
  [{:keys [name mod? plain content now] :or {now identity}}]
  (when plain (defs/add-content! plain {:name name :mod? mod? :how (comp plain/content now) :readers changes/readers}))
  (run! #(defs/add-content! % {:name name :mod? mod? :how now}) content))

(defn- all-changes
  "All that the mod.edn of the mod `mod-name`, which `says` so much, changes: under :changes, and there for each of the mods `others`."
  [mod-name others says]
  (letfn [(both [at a b]
            (cond (nil? a) b
                  (and (map? a) (map? b) (not (changes/op? a)) (not (changes/op? b)))
                  (reduce-kv (fn [m k v] (assoc m k (if (contains? m k) (both (conj at k) (m k) v) v))) a b)
                  (= a b) a
                  :else (throw (ex-info (str "it says two things of " (changes/in-words at) " in mod.edn") {:by mod-name}))))]
    (reduce #(both [] %1 (get-in says [:with %2 :changes])) (:changes says) others)))

(defn add-changes!
  "Bring in all that `mods` change of what others have, whichever comes first. The :bridges of one are those of its :with whose
   mod is there."
  [mods]
  (let [needed (changes/all-needed (into {} (map (juxt :name :needs)) mods))]
    (defs/add-patches!
      (into {} (for [{:keys [name mod? patches changes bridges dir now] :or {now identity}} mods
                     :let [from   {:name name :mod? mod? :needs (needed name) :how now}
                           others (map :written (filter :changes bridges))
                           itself (or changes (when (seq others) (.getCanonicalPath (io/file dir "mod.edn"))))]
                     patch (cond-> (map #(vector % from) (concat patches (mapcat :patches bridges)))
                             itself (conj [itself (assoc from :how (comp now (partial all-changes name others)))]))]
                 patch)))))

(defn folders
  "The folders of mods in `dir`."
  [dir]
  (filter #(.isFile (io/file % "mod.edn")) (sort-by #(.getName ^File %) (.listFiles (io/file dir)))))

(defn- ns-form
  "The (ns ...) that the code in the file at `path` begins with, or nil."
  [^String path]
  (let [form (binding [*read-eval* false]
               (with-open [r (PushbackReader. (io/reader path))] (read {:eof nil :read-cond :allow} r)))]
    (when (and (seq? form) (= 'ns (first form))) form)))

(defn namespace-of "The namespace of the code in the file at `path`, or nil." [path] (second (ns-form path)))

(defn needed-first
  "The files of code `paths` of one mod, each after those of them that it requires; else in the order they are in."
  [paths]
  (let [forms (into {} (map (juxt identity ns-form)) paths)
        file  (into {} (keep (fn [[path form]] (when form [(second form) path]))) forms)
        needs (fn [path] (into #{} (comp (filter #(and (seq? %) (#{:require :use} (first %)))) (mapcat rest)
                                         (map #(if (sequential? %) (first %) %)) (keep file) (remove #{path}))
                               (forms path)))]
    (loop [waiting (vec paths), done []]
      (if (empty? waiting)
        done
        (if-let [path (first (remove #(some (set waiting) (needs %)) waiting))]
          (recur (filterv (complement #{path}) waiting) (conj done path))
          (fault! (text/in-words (map #(.getName (io/file %)) waiting)) " require each other in a ring"))))))

;; ---------------------------------------------------------------------------
;; Order
;; ---------------------------------------------------------------------------

(defn ready
  "The first of the mods `waiting` that has all it :needs in the set `there` of names, or nil."
  [waiting there]
  (first (filter #(every? there (:needs %)) waiting)))

(defn too-old
  "Why one of those that `mod` needs will not do, in words, or nil. `versions` are {name version or nil} of those that are there."
  [{:keys [at-least]} versions]
  (first (for [[need wants] (sort-by key at-least), :let [has (versions need)] :when (not (and has (at-least? has wants)))]
           (str "it needs the mod " need " " wants " or later, and " (if has (str has " is here") "the one here does not say which it is")))))

(defn stuck
  "When none of the mods `waiting` is ready: [mod why], the first one that never will be, and the reason in words.
   `left-out` are the names of those that were there and have a fault."
  [waiting there left-out]
  (let [here (into there (map :name) waiting)]
    (or (first (for [{:keys [needs] :as mod} waiting, need needs :when (not (here need))]
                 [mod (str "it needs the mod " need (if (contains? left-out need) ", which was left out itself" ", which is not here"))]))
        (let [mod (first waiting)]
          [mod (str "it needs the mod " (first (remove there (:needs mod))) ", and that one waits for it in turn")]))))

;; ---------------------------------------------------------------------------
;; Those of the game itself
;; ---------------------------------------------------------------------------

(def own-folder
  "Parts of the game that are written as mods are. It is on the classpath, so a file in it is the namespace
   <folder>.<file>. See the text that lies in it."
  (delay (.getParentFile (io/file (or (io/resource "own-mods.md") (fault! "The parts of the game in `builtin` are not on the classpath"))))))

(defonce ^:private own (atom []))
(defn own-names "Their names, in the order in which they were loaded." [] (mapv :name @own))
(defn own-mods "They themselves, as `read-one` has them." [] @own)

(defn- in-order [mods]
  (loop [waiting mods, done []]
    (if (empty? waiting)
      done
      (let [there (into #{} (map :name) done), mod (ready waiting there)]
        (when-not mod (let [[{:keys [name]} why] (stuck waiting there #{})] (fault! "The part " name " of the game: " why)))
        (recur (remove #{mod} waiting) (conj done mod))))))

(defn- require-files! [paths] (run! (comp require namespace-of) paths))

(defn with-bridges
  "`mods`, all that are there beside the parts of the game, each with its :bridges, what it has for others of them (:with).
   It knows of those and needs them in that sense, but if the other one builds on it as well: then neither has the last word."
  [mods]
  (let [there (into (set (own-names)) (map :name) mods)
        mods  (map #(assoc % :bridges (filterv (comp there :to) (:with %))) mods)
        all   (changes/all-needed (into {} (for [{:keys [name needs bridges]} mods] [name (concat needs (map :to bridges))])))]
    (for [{:keys [name needs bridges] :as mod} mods]
      (assoc mod :needs (into (vec needs) (comp (map :to) (remove (set needs)) (remove #(contains? (set (all %)) name))) bridges)))))

(defn load-own!
  "Load the rules and the content of every mod of the game itself. One with a fault is a fault of the game: it throws."
  []
  (let [mods  (with-bridges (in-order (mapv #(assoc (read-one %) :dir %) (folders @own-folder))))
        parts (for [{:keys [name bridges]} mods, part bridges] (assoc part :name name))]
    (doseq [{:keys [code] :as mod} (concat mods parts)]
      (binding [defs/*code-to-come?* true]
        (add-content! mod)
        (require-files! code)))
    (add-changes! mods)
    (pastime/plug-in!)
    (reset! own (mapv (fn [{:keys [code screen art bridges] :as mod}]
                        (let [screen (into (vec screen) (mapcat :screen) bridges)]
                          (assoc mod :screen screen
                                 :files (into #{} (map namespace-of) (concat code (mapcat :code bridges) screen art)))))
                      mods))
    nil))

(defn load-own-screens!
  "And what of them draws, or is clicked on: for sim.ui.systems, as there need not be a window."
  []
  (run! (comp require-files! :screen) @own))

(defn load-own-pictures!
  "And what draws the pictures that lie in their folders: for sim.art.systems, as the game itself needs only the pictures."
  []
  (run! (comp require-files! :art) @own))

(defn own-dir
  "The folder of the mod of the game that has the namespace `ns`, or nil."
  ^File [ns]
  (some (fn [{:keys [dir files]}] (when (files ns) dir)) @own))

(defn of-the-game?
  "Is the namespace `ns` ours, and not that of a mod somebody has put there?"
  [ns]
  (or (str/starts-with? (str ns) "sim.") (some? (own-dir ns))))
