(ns sim.mod-start
  "A new mod to begin with, `make!`: a folder with a mod.edn and a file of code, both small, both doing something that one sees at
   once, and both written to be changed. For the REPL, `(new-mod! \"Drum\")`."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.mods        :as mods]
   [sim.plain       :as plain])
  (:import
   (java.io File)))

(set! *warn-on-reflection* true)

(def ^:private mod-edn
  "{:name    \"{{name}}\"
 :version \"1.0\"

 ;; Something to do for whoever is free, in plain words. How often: a stroll is 1.
 :free-time {:song {:says   \"Humming by the fire\"
                    :at     :campfire
                    :lasts  \"10 seconds\"
                    :odds   3
                    :leaves :hummed}}
 :memory    {:hummed {:label \"Hummed a tune\"
                      :mood  3
                      :lasts \"0.5 days\"}}

 ;; And whatever plain words cannot say.
 :code [\"{{file}}.clj\"]}
")

(def ^:private code
  "(ns {{prefix}}.{{file}}
  \"What {{name}} does.\"
  (:require
   [sim.entity :as entity]
   [sim.plug   :as plug]))

;; The game asks at its points, and you answer. All points are in the table of sim.plug.
;; All that you bring is called after your mod, as :{{prefix}}/greeting.

;; Rest the mouse on a cell: what is there to say about it?
(defn greeting [world cell]
  (str \"Hello from {{name}}, \" (count (entity/colonists world)) \" of us\"))

(plug/add! :tile-note {:id :{{prefix}}/greeting :order 900 :note greeting})

;; Change a word above, save the file, go to the game, and press F8.
")

(defn make!
  "The folder of a new mod called `mod-name`, in the folder of all mods. Throws if there is something of that name."
  ^File [mod-name]
  (let [prefix (plain/prefix mod-name), dir (io/file (mods/dir) prefix)
        fill   (fn [text] (reduce (fn [s [k v]] (str/replace s (str "{{" k "}}") v)) text {"name" mod-name "prefix" prefix "file" "main"}))]
    (when (.exists dir) (throw (ex-info (str "There is something called " dir " already") {:dir dir})))
    (.mkdirs dir)
    (spit (io/file dir "mod.edn") (fill mod-edn))
    (spit (io/file dir "main.clj") (fill code))
    dir))
