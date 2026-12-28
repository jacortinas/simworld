(ns sim.record.words
  "What is said of the facts in the record (sim.record). PURE, and worked out whenever it is read:
   the record holds no sentences, so what facts.edn says today is said of what happened long ago.

   A sentence of facts.edn has words in braces. {who} and {to} are the people, {other} is the one
   of them it is not told of, {n} how often it was, and any other is a detail of the fact."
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

;; ---------------------------------------------------------------------------
;; Sentences
;; ---------------------------------------------------------------------------

(def ^:private in-words
  "How a detail is written, by its key; any other stands as it is."
  {:node  #(:label (defs/research %) (name %))
   :thing #(let [label (str/lower-case (defs/thing-label %))]
             (str (if (re-find #"^[aeiou]" label) "an " "a ") label))})

(defn- word
  "What the word `k` in braces stands for in a sentence about `fact`, told of the person `about`."
  [world about {:keys [who to times] :as fact} k]
  (case k
    :who   (name-of world who)
    :to    (name-of world to)
    :other (name-of world (if (= about who) to who))
    :n     (if times (str ", " times " times") "")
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

(defn- explanation
  "What there is to say of `fact` besides its line, as sentences."
  [{:keys [at times] :as fact}]
  (cond-> []
    times (conj (str times " times, "
                     (if (= (day at) (day (record/since fact))) "all on that day." (str "the first on " (str/lower-case (day at)) "."))))))

(defn life
  "What the person `id` has lived through, the newest first, as rows of sim.detail."
  [world id]
  (for [fact (sort-by (juxt (comp - record/since) (comp - :id)) (record/of world id))
        :let [said (line world id fact)]
        :when said
        :let [more (explanation fact)]]
    (cond-> {:type :line :label said :value (day (record/since fact))}
      (seq more) (assoc :explain {:title said :lines more}))))
