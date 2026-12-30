(ns sim.record.words
  "What is said of the facts in the record (sim.record). PURE, and worked out whenever it is read:
   the record holds no sentences, so what facts.edn says today is said of what happened long ago.

   A sentence of facts.edn has words in braces. {who} and {to} are the people, {other} is the one
   of them it is not told of, {n} how often it was, {day} when, {from} what it came from, and any
   other is a detail of the fact."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string  :as str]
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.derived     :as derived]
   [sim.letters     :as letters]
   [sim.plug        :as plug]
   [sim.record      :as record]
   [sim.remembered  :as remembered]
   [sim.temperature :as temperature]
   [sim.text        :as text]))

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
    (or (get (derived/kept callings [people] (fn [_] (called people))) id)
        (some-> (get-in world [:entities id :name]) first-name)      ; nothing was ever written of them
        "somebody")))

(defn- day [tick] (calendar/day-label {:clock tick}))
(defn- on-day [tick] (str/lower-case (day tick)))

;; ---------------------------------------------------------------------------
;; Sentences
;; ---------------------------------------------------------------------------

(defn- died
  "How they died, by the :of of a death: what its hediff says, or else facts.edn."
  [of]
  (let [other (:died (defs/entry :fact :death))]
    (or (:deadly (defs/hediff of)) (other of) (:wounds other))))

(defn- uncapitalized [s] (str (str/lower-case (subs s 0 1)) (subs s 1)))

(def ^:private in-words
  "How a detail is written, by its key; the point :word has more, and any other stands as it is."
  {:lit     #(when % (str " " %))
   :reasons #(text/in-words (map uncapitalized %))
   :of    #(:too (defs/hediff %) "weak")
   :roof  {#{:thin} "A roof" #{:thick} "The mountain" #{:thin :thick} "Roof and rock"}
   :part  #(str/lower-case (:label (get-in (defs/body :humanlike) [:parts %]) (name %)))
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
    :died  (died (:of fact))
    (let [v (get fact k)]
      (str ((or (in-words k) (:in-words (plug/entry :word k)) identity) v)))))

(defn- filled
  "`s` with what its words stand for."
  [world about fact s]
  (str/replace s #"\{([\w./-]+)\}" (fn [[_ k]] (word world about fact (keyword k)))))

(defn- by-part
  "The one of `sayings`, {:who s :to s} or a string for everybody, that is for the person `about` in
   `fact`."
  [sayings {:keys [who]} about]
  (if (map? sayings) (get sayings (if (= about who) :who :to)) sayings))

(defn line
  "What the life of the person `about` says of `fact`, or nil when it is nothing to them."
  [world about {:keys [kind] :as fact}]
  (some->> (by-part (:line (defs/entry :fact kind)) fact about)
           (filled world about fact)
           (#(str (str/upper-case (subs % 0 1)) (subs % 1)))))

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
  "What the fact `id` came from, a sentence for each that has one, the cause written last first and each
   followed by what that came from. Where the next one begins it says so, for two roofs that came down
   on one day are two roofs."
  [world about id & [{:keys [but]}]]
  (let [facts  (record/causes world id steps-back)
        direct (set (:because (record/by-id world id)))
        ;; which of the direct causes each is told under, also where that one has nothing to say itself
        under  (rest (reductions #(if (direct (:id %2)) (:id %2) %1) nil facts))
        said   (for [[cause fact] (map vector under facts)
                     :when (not (and but (but fact)))
                     :let [s (told world about fact)]
                     :when s]
                 [cause s])]
    (map (fn [[before] [cause s]] (if (or (nil? before) (= before cause)) s (str "Also: " s)))
         (cons nil said) said)))

(defn- explanation
  "What there is to say to the person `about` of `fact` besides its line, as sentences."
  [world about {:keys [id kind at times until] :as fact}]
  (concat
   (when-let [more (:more (defs/entry :fact kind))]
     (when-not (= [] (:reasons fact)) [(filled world about fact more)]))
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
    (cond-> {:type :line :label said :value (day (record/since fact)) :fact (:id fact)}
      (seq more) (assoc :explain {:title said :lines (vec more)}))))

;; ---------------------------------------------------------------------------
;; Letters
;; ---------------------------------------------------------------------------

(defn- sentence
  "What facts.edn :says under `k` of a fact of this `kind`, `params` filled in. Of a pair the first is for
   an `n` of one, and the second for any other."
  [kind k & [params n]]
  (let [s (get-in (defs/entry :fact kind) [:says k])]
    (letters/fill (if (string? s) s (s (if (= 1 n) 0 1))) params)))

(defn- names
  "What the people `ids` are called, in a row; of many only the first three."
  [world ids]
  (let [[some more] (if (< 4 (count ids)) (split-at 3 ids) [ids nil])]
    (text/in-words (cond-> (mapv #(name-of world %) some) more (conj (str (count more) " more"))))))

(defn- of-people
  "The sentence `k` about the people `ids`, or nil if there are none."
  [world kind k ids & [params]]
  (when (seq ids)
    (sentence kind k (assoc params :names (names world ids)) (count ids))))

(defn- on-foot [steps]
  (if (< 1 (long steps)) (str steps " steps away") "right beside them"))

(defn- of-the-place
  "What the letter of a death says of `k`, one of those that its hediff :asks for."
  [fact k]
  (let [{:keys [count steps roofed?] :as there} (get fact k)]
    (case k
      :degrees     (when there [(sentence :death :degrees {:degrees (str "{" there "°}")})])
      (:fire :food) (when there
                      (if (zero? (long count))
                        [(sentence :death ({:fire :no-fire :food :no-food} k))]
                        [(when (= :food k) (sentence :death :meals {:n count} count))
                         (when steps
                           (sentence :death k {:far (on-foot steps)
                                               :open (if (or roofed? (= :food k)) "" (sentence :death :in-the-open))}))])))))

(defn- unknown-causes
  "What the fact `id` came from, as sentences, but for what everybody knows of."
  [world about id]
  (came-of world about id {:but #(:known? (defs/entry :fact (:kind %)))}))

(defn- first-of-its-kind?
  "Has nobody died of the same before the death `fact`?"
  [world {:keys [id kind of]}]
  (not-any? #(and (= kind (:kind %)) (= of (:of %)))
            (vals (subseq (:facts (record/all world)) < id))))

(defmulti ^:private paragraphs
  "What `letter` says of the `fact` it is about, each paragraph a list of sentences."
  (fn [_world _letter fact] (:kind fact)))

(defmethod paragraphs :default [_world letter _fact] [[(letters/body letter)]])

(defmethod paragraphs :death [world letter {:keys [id who of near liked hated left] :as fact}]
  (let [asks  (:asks (defs/hediff of))
        there (update-vals (group-by val near) #(map key %))
        place (fn [ks] (mapcat #(of-the-place fact %) (filter (set asks) ks)))]
    [(cons (str (get-in (record/all world) [:people who]) " " (died of) ".") (place [:degrees]))
     (unknown-causes world who id)
     (concat (place [:fire :food])
             (for [k [:down :asleep :awake]] (of-people world :death k (there k)))
             (when (and left (pos? (long left)) (empty? near)) [(sentence :death :alone)]))
     [(of-people world :death :liked liked {:who (name-of world who)})
      (of-people world :death :hated hated {:who (name-of world who)})
      (when left (if (zero? (long left)) (sentence :death :nobody-left) (sentence :death :left {:n left} left)))]
     (take remembered/in-a-letter (remembered/lines world who))
     (when (first-of-its-kind? world fact) [(:advice (defs/letter (:def letter)))])]))

(defmethod paragraphs :breakdown [world _letter {:keys [id who reasons] :as fact}]
  (let [say #(filled world who fact (sentence :breakdown %))]
    [[(say :no-orders)]
     (cons (when (seq reasons) (say :reasons)) (came-of world who id))
     [(say :passes)]]))

(defn said
  "What `letter` says: what is known of the fact that it is about, or else what its def says."
  ^String [world letter]
  (if-let [fact (some->> (:fact letter) (record/by-id world))]
    (->> (paragraphs world letter fact)
         (map #(str/join " " (remove str/blank? %)))
         (remove str/blank?)
         (str/join "\n\n")
         temperature/filled)
    (letters/body letter)))

(defn life-in
  "The life of whoever died, as rows for the letter that says so; nil for any other."
  [world {:keys [fact]}]
  (let [{:keys [kind who]} (some->> fact (record/by-id world))]
    (when (= :death kind)
      (some->> (seq (remove #(= fact (:fact %)) (life world who)))
               (cons {:type :header :s "Their life"})))))

(defs/add-keys! [:hediff] {:deadly string? :too string? :asks (s/coll-of keyword? :kind vector?)})
