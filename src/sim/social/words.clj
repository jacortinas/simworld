(ns sim.social.words
  "What is told of two colonists: the sentence somebody could write down about a talk or a
   brawl, and the last few of those that each of them keeps (:social :log on the pawn, newest
   last): {:at tick :kind :small-talk :by id :to id :says \"Ana and Bo talked about soup.\"}.
   One that is no :talk of social.edn says itself what is seen of it: :picture, the graphic in
   the speech bubble, and :shown, for how many ticks it hangs there.
   The sentence is kept as it was told, so it still reads the same when one of them is dead."
  (:require
   [clojure.string :as str]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.health     :as health]
   [sim.letters    :as letters]
   [sim.rng        :as rng]
   [sim.weather    :as weather]))

(set! *warn-on-reflection* true)

(def ^:const ^:private remembered
  "How many of these each colonist keeps."
  12)

(defn called
  "What `a` and `b` are called when both are spoken of: [name name], the first ones, unless
   those are the same."
  [a b]
  (let [first-name #(first (str/split (:name % "Somebody") #" "))
        short      (mapv first-name [a b])]
    (if (apply = short) (mapv #(:name % "Somebody") [a b]) short)))

(defn keep-in-mind
  "The world after everybody with these `ids` keeps `entry`, of now."
  [world entry ids]
  (let [entry (assoc entry :at (:clock world 0))]
    (reduce (fn [w id]
              (entity/update-entity w id update-in [:social :log]
                                    ;; copied, for a part of a vector holds on to all of it
                                    #(vec (take-last remembered (conj (or % []) entry)))))
            world ids)))

(defn note
  "The world after both people with these ids keep `says`, of `kind`, which `by` said or began."
  [world kind by to says]
  (keep-in-mind world {:kind kind :by by :to to :says says} [by to]))

;; ---------------------------------------------------------------------------
;; Subjects.
;; ---------------------------------------------------------------------------

(def ^:const ^:private on-their-minds
  "Days for which a death is on everybody's mind."
  6)

(defn lately-lost
  "The first name of the colonist who died last, for as long as it is on everybody's mind."
  [world]
  (when-let [{:keys [name at]} (get-in world [:social :lost])]
    (when (< (- (long (:clock world 0)) (long at)) (* (long on-their-minds) (long calendar/ticks-per-day)))
      (first (str/split name #" ")))))

(def ^:private moments
  "What gives people something to talk about, by the key it has under :when in social.edn: does
   it hold when `a` speaks to `b`?"
  {:cold   (fn [w _ _] (weather/cold-snap w))
   :night  (fn [w _ _] (calendar/night? w))
   :hungry (fn [_ a _] (< (double (get-in a [:needs :food] 1.0)) 0.3))
   :hurt   (fn [_ _ b] (health/wounded? b))
   :floor  (fn [_ a _] (some #(= :slept-on-ground (:def %)) (:thoughts a)))
   :death  (fn [w _ _] (lately-lost w))})

(defn moment?
  "Is `k` something people can talk about under :when? The spec of social.edn asks, so that a
   mistyped key fails when the content loads, not in the middle of a tick."
  [k]
  (contains? moments k))

(def ^:const ^:private of-the-moment
  "How often they talk about what is going on, when something is."
  0.4)

(defn- subject
  "[what they talk about, seed]: one of `talk`'s :about, or of its :when that fit the moment,
   and nothing that `a` has just been talking about, unless there is nothing else."
  [world {:keys [about when]} a b seed]
  (let [now      (into [] (mapcat (fn [[k subjects]]
                                    (if ((moments k) world a b) subjects [])))
                       (sort-by key when))
        [r s]    (rng/next-double seed)
        pool     (if (and (seq now) (< (double r) (double of-the-moment))) now about)
        said     (map :says (get-in a [:social :log]))
        fresh    (remove (fn [subject] (some #(str/includes? % subject) said)) pool)]
    (rng/pick s (or (seq fresh) pool))))

(defn sentence
  "What is told of `a` talking to `b`, in a `talk` of that def."
  ^String [world talk a b seed]
  (let [[line s] (rng/pick seed (:lines talk))
        [about]  (subject world talk a b s)
        [a b]    (called a b)]
    (-> (letters/fill line {:about about})
        (letters/fill {:a a :b b :dead (lately-lost world)}))))
