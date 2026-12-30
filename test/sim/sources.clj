(ns sim.sources
  "The source of the game, for tests that hold it to a rule: that of the core in src, and of the parts in builtin."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.changes     :as changes]))

(defn- code [dir]
  (filter #(str/ends-with? (str %) ".clj") (sort (file-seq (io/file dir)))))

(defn- test? [file] (str/ends-with? (str file) "_test.clj"))

(def parts
  "{folder what its mod.edn says} of every part of the game in builtin."
  (into (sorted-map)
        (for [file (file-seq (io/file "builtin")) :when (= "mod.edn" (.getName ^java.io.File file))]
          [(.getName (.getParentFile ^java.io.File file)) (edn/read-string {:readers changes/readers} (slurp file))])))

(def ^:private draws "The files of the parts that draw."
  (set (for [[folder {:keys [screen art]}] parts, file (concat screen art)] (str "builtin/" folder "/" file))))

(defn draws?
  "Does `file` belong to what the player sees, and not to the rules?"
  [file]
  (or (contains? draws (str file)) (some? (re-find #"^src/sim/(render|ui|screens|art)[/.]" (str file)))))

(def all   "Every file of the game, without tests." (vec (remove test? (mapcat code ["src/sim" "builtin"]))))
(def tests "Every file of tests." (vec (concat (code "test/sim") (filter test? (code "builtin")))))
