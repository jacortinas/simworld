(ns sim.ui.says
  "Turns what content says into an explanation that one can step into. PURE but for the clicks.

   Content is a sentence with links, [words](link): the words are underlined, and there opens
   the topic of that name (topics.edn), or a click leads to what the link stands for
   (sim.ui.go). {words in braces} are counted when it is opened, and {temperatures°}
   written in the scale of the player (sim.temperature)."
  (:require
   [clojure.string :as str]
   [sim.alerts   :as alerts]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.food     :as food]
   [sim.rest     :as rest]
   [sim.temperature :as temperature]
   [sim.text     :as text]
   [sim.think    :as think]
   [sim.ui.go    :as go]))

(set! *warn-on-reflection* true)

(defs/add-category! :topic map?)
(defs/add-content! "defs/topics.edn")

(def facts
  "What {words in braces} stand for: word -> (world) -> text."
  {"beds"    #(text/many (count (filter rest/bed? (entity/buildings %))) "bed" "beds")
   "people"  #(text/many (count (entity/colonists %)) "person" "people")
   "meals"   (fn [world]
               (text/many (long (/ (+ (alerts/stored-food world) 1e-6) (food/nutrition {:def :food}))) "meal" "meals"))
   "doctors" (fn [world]
               (text/many (count (filter #(and (not (health/downed? %)) (pos? (long (:doctor (think/pawn-priorities %) 0))))
                                    (entity/colonists world)))
                     "person" "people"))})

(defn- filled [s world]
  (str/replace (temperature/filled s) #"\{(\w+)\}" (fn [[all word]] (if-let [f (facts word)] (f world) all))))

(declare topic)

(defn items
  "`s` as what sim.ui.kit/flow takes."
  [world s]
  (loop [s (filled s world) out []]
    (if-let [[all words link] (re-find #"\[([^\]]+)\]\(([^)]+)\)" s)]
      (let [at (str/index-of s all)
            id (keyword link)]
        (recur (subs s (+ (long at) (count all)))
               (cond-> out
                 (pos? (long at)) (conj (subs s 0 at))
                 true             (conj (cond (defs/entry :topic id) {:s words :say #(topic world id)}
                                              (go/known? id)         {:s words :do #(go/to! id)}
                                              :else                  words)))))
      (cond-> out (seq s) (conj s)))))

(defn explained
  "The explanation `s` under a `title`."
  [world title s]
  {:title title :lines [(items world s)]})

(defn topic
  "The explanation of topic `id`."
  [world id]
  (let [{:keys [title says]} (defs/entry :topic id)]
    (explained world title says)))

(defn told
  "What a row of sim.detail or a line of the stock has to say, {:title :lines}, lines with links."
  [world {:keys [title lines]}]
  {:title title :lines (mapv #(items world %) lines)})
