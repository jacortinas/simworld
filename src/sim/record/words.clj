(ns sim.record.words
  "What is said of the facts in the record (sim.record). PURE, and worked out whenever it is read:
   the record holds no sentences, so what facts.edn says today is said of what happened long ago.

   A sentence of facts.edn has words in braces. {who} and {to} are the people, {other} is the one
   of them it is not told of, {n} how often it was, {day} when, {from} what it came from, and any
   other is a detail of the fact."
  (:require
   [clojure.string :as str]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.derived    :as derived]
   [sim.record     :as record]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Names and days
;; ---------------------------------------------------------------------------

(defn- first-name ^String [name] (first (str/split name #" ")))

(defn- called
  "{id what they are called}: by their first name, unless somebody else in the record has the same."
  [people]
  (let [like (frequencies (map first-name (vals people)))]
    (update-vals people #(if (= 1 (like (first-name %))) (first-name %) %))))

(defonce ^:private callings (atom nil))

(defn name-of
  "What the person `id` is called, dead or alive."
  [world id]
  (let [{:keys [people]} (record/all world)]
    (get (derived/kept callings [people] (fn [_] (called people))) id "somebody")))

(defn- day [tick] (calendar/day-label {:clock tick}))
(defn- on-day [tick] (str/lower-case (day tick)))

;; ---------------------------------------------------------------------------
;; Sentences
;; ---------------------------------------------------------------------------

(def ^:private in-words
  "How a detail is written, by its key; any other stands as it is."
  {:of    #(:too (defs/hediff %) "weak")
   :roof  {#{:thin} "A roof" #{:thick} "The mountain" #{:thin :thick} "Roof and rock"}
   :part  #(str/lower-case (:label (get-in (defs/body :humanlike) [:parts %]) (name %)))
   :node  #(:label (defs/research %) (name %))
   :thing #(let [label (str/lower-case (defs/thing-label %))]
             (str (if (re-find #"^[aeiou]" label) "an " "a ") label))})

(declare filled)

(defn- from
  "What `fact` came from, as the end of a sentence: \" in the brawl with Bo\", \" by Bo\", or nothing."
  [world about {:keys [because by]}]
  (let [in (some (fn [cause] (when-let [s (:in (defs/entry :fact (:kind cause)))] (filled world about cause s)))
                 (map #(record/by-id world %) because))]
    (cond in (str " " in)
          by (str " by " (name-of world by))
          :else "")))

(defn- word
  "What the word `k` in braces stands for in a sentence about `fact`, told of the person `about`."
  [world about {:keys [who to at times] :as fact} k]
  (case k
    :who   (name-of world who)
    :to    (name-of world to)
    :other (name-of world (if (= about who) to who))
    :n     (if times (str ", " times " times") "")
    :day   (on-day at)
    :from  (from world about fact)
    (let [v (get fact k)]
      (str ((in-words k identity) v)))))

(defn- filled
  "`s` with what its words stand for."
  [world about fact s]
  (str/replace s #"\{([\w-]+)\}" (fn [[_ k]] (word world about fact (keyword k)))))

(defn- by-part
  "The one of `sayings`, {:who s :to s} or a string for everybody, that is for the person `about` in
   `fact`."
  [sayings {:keys [who]} about]
  (if (map? sayings) (get sayings (if (= about who) :who :to)) sayings))

(defn line
  "What the life of the person `about` says of `fact`, or nil when it is nothing to them."
  [world about {:keys [kind] :as fact}]
  (some->> (by-part (:line (defs/entry :fact kind)) fact about)
           (filled world about fact)))

;; ---------------------------------------------------------------------------
;; A life
;; ---------------------------------------------------------------------------

(defn- told
  "What is said of `fact` where something came of it that is told of the person `about`, or nil."
  [world about {:keys [kind] :as fact}]
  (some->> (by-part (:told (defs/entry :fact kind)) fact about)
           (filled world about fact)))

(def ^:const ^:private steps-back "How far an explanation goes down the chain of causes." 4)

(defn came-of
  "What the fact `id` came from, a sentence for each that has one, the nearest first."
  [world about id]
  (->> (record/causes world id) (take steps-back) (mapcat identity) (keep #(told world about %)) distinct))

(defn- explanation
  "What there is to say to the person `about` of `fact` besides its line, as sentences."
  [world about {:keys [id kind at times until] :as fact}]
  (concat
   (when-let [more (:more (defs/entry :fact kind))]
     [(filled world about fact more)])
   (when times
     [(str times " times, " (if (= (day at) (day (record/since fact))) "all on that day." (str "the first on " (on-day at) ".")))])
   (when until
     [(str "It lasted " (calendar/span (- (long until) (long at))) ".")])
   (came-of world about id)))

(defn- goes-without-saying?
  "Does something that `fact` came from already say that they were hurt?"
  [world {:keys [kind because]}]
  (and (= :hurt kind)
       (some #(:hurts? (defs/entry :fact (:kind (record/by-id world %)))) because)))

(defn life
  "What the person `id` has lived through, the newest first, as rows of sim.detail."
  [world id]
  (for [fact (sort-by (juxt (comp - record/since) (comp - :id)) (record/of world id))
        :when (not (goes-without-saying? world fact))
        :let [said (line world id fact)]
        :when said
        :let [more (explanation world id fact)]]
    (cond-> {:type :line :label said :value (day (record/since fact))}
      (seq more) (assoc :explain {:title said :lines (vec more)}))))
