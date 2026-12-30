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
   [sim.text        :as text])
  (:import
   (java.io File PushbackReader)))

(set! *warn-on-reflection* true)

(defn fault! [& words] (throw (ex-info (apply str words) {})))

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(def ^:private files "The keys of mod.edn that are lists of files." [:content :patches :code :screen :art])
(def ^:private known "All that a mod.edn can say." (into #{:name :needs :changes} (concat files (keys plain/words))))

(defn- inside
  "The full path of the file `path` of the mod in `dir`. Nothing outside of that is a mod's to load."
  ^String [^File dir path]
  (when-not (string? path) (fault! (pr-str path) " in mod.edn is not the name of a file"))
  (let [f (.getCanonicalFile (io/file dir path))]
    (when-not (.startsWith (.toPath f) (.toPath (.getCanonicalFile dir))) (fault! path " is not in the folder of the mod"))
    (when-not (.isFile f) (fault! "there is no file " path))
    (.getPath f)))

(defn read-one
  "What is in the mod.edn of `dir`: {:name :needs :content :patches :code :screen :art}, the files by their full paths,
   :plain, that of mod.edn itself if the mod is written in plain words (sim.plain), and :changes, the same if it has some."
  [^File dir]
  (let [says  (try (edn/read-string {:readers changes/readers} (slurp (io/file dir "mod.edn")))
                   (catch Exception e (fault! "mod.edn cannot be read: " (ex-message e))))
        _     (when-not (map? says) (fault! "mod.edn has to be a map"))
        lists (select-keys says files)]
    (when-let [strange (seq (remove known (keys says)))]
      (fault! "mod.edn says " (text/in-words (map pr-str strange)) ", and nobody knows what that is"
              (when-let [meant (some #(when (keyword? %) (text/did-you-mean % known)) strange)] (str "." meant))))
    (when-not (string? (:name says)) (fault! "mod.edn has to say what the mod is called, as :name \"Kitchen\""))
    (when-not (re-find #"[A-Za-z]" (:name says)) (fault! "the :name in mod.edn needs some of the letters a to z, as all that the mod brings is called after it"))
    (when-not (map? (:changes says {})) (fault! ":changes in mod.edn has to be a map, as {:thing {:wall {:holds-out 400}}}"))
    (when-not (and (sequential? (:needs says [])) (every? string? (:needs says)))
      (fault! ":needs in mod.edn has to be a list of names of mods, as [\"Kitchen\"]"))
    (when-let [[k] (first (remove (comp sequential? val) lists))] (fault! k " in mod.edn has to be a list of files"))
    (merge (select-keys says [:name :needs])
           (update-vals lists (partial mapv #(inside dir %)))
           (let [itself (.getCanonicalPath (io/file dir "mod.edn"))]
             (cond-> {} (some says (keys plain/words)) (assoc :plain itself) (:changes says) (assoc :changes itself))))))

(defn add-content!
  "Bring in all content of `mod`, as `read-one` gives it."
  [{:keys [name mod? plain content]}]
  (when plain (defs/add-content! plain {:name name :mod? mod? :how plain/content :readers changes/readers}))
  (run! #(defs/add-content! % {:name name :mod? mod?}) content))

(defn add-changes!
  "Bring in all that `mods` change of what others have, whichever comes first."
  [mods]
  (let [needed (changes/all-needed (into {} (map (juxt :name :needs)) mods))]
    (defs/add-patches!
      (into {} (for [{:keys [name mod? patches changes]} mods
                     :let [from {:name name :mod? mod? :needs (needed name)}]
                     patch (cond-> (map #(vector % from) patches)
                             changes (conj [changes (assoc from :how :changes)]))]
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

(defn- in-order [mods]
  (loop [waiting mods, done []]
    (if (empty? waiting)
      done
      (let [there (into #{} (map :name) done), mod (ready waiting there)]
        (when-not mod (let [[{:keys [name]} why] (stuck waiting there #{})] (fault! "The part " name " of the game: " why)))
        (recur (remove #{mod} waiting) (conj done mod))))))

(defn- require-files! [paths] (run! (comp require namespace-of) paths))

(defn load-own!
  "Load the rules and the content of every mod of the game itself. One with a fault is a fault of the game: it throws."
  []
  (let [mods (in-order (mapv #(assoc (read-one %) :dir %) (folders @own-folder)))]
    (doseq [{:keys [code] :as mod} mods]
      (binding [defs/*code-to-come?* true]
        (add-content! mod)
        (require-files! code)))
    (add-changes! mods)
    (pastime/plug-in!)
    (reset! own (mapv (fn [{:keys [code screen art] :as mod}] (assoc mod :files (into #{} (map namespace-of) (concat code screen art)))) mods))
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
