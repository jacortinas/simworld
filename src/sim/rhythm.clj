(ns sim.rhythm
  "The clocks a storyteller can have: WHEN something is due. PURE, and about numbers alone: nothing here
   knows a world, an incident or a storyteller.

   A clock is a map of content (:clocks in storytellers.edn). Its :kind says how it goes, and a new
   kind is a method of `beat`. All times are in ticks, and a clock counts from when its storyteller
   began.

     :once       {:at t}: once, at that time
     :mean-time  {:from t :mtb t :drought t}: dice. From :from on, one every :mtb on average, and no
                 memory of the last. When there has been no danger for :drought, the next one is certain
     :cycle      {:from t :on t :off t :count [least most] :apart t}: a time of trouble, then one of
                 rest, by turns. In each :on there are so many, :apart from each other at least; those
                 before the last are the lesser ones, so it builds up to a peak

   Any clock can say what it is there for, :of :danger or :of :calm (if it does not, it is for
   anything), and that what it brings is of a :size drawn between two factors.

   A BEAT is what is due: {:of :danger, :calm or nil, :rather :lesser, :great or nil, :times factor}."
  (:require [sim.rng :as rng]))

(set! *warn-on-reflection* true)

(def ^:private ^:const roll-salt 1)
(def ^:private ^:const plan-salt 2)
(def ^:private ^:const size-salt 3)

(defn- roll "A number from 0 to 1 that `seed` and `coords` settle." [seed & coords]
  (double (first (rng/next-double (apply rng/derive-seed seed coords)))))

(defn- now?
  "Is time `t` between this look at the clock and the next?"
  [t {:keys [tick step]}]
  (<= 0 (- (long tick) (long t)) (dec (long step))))

(defmulti beat
  "What `clock` says at this look at it: a beat, of which it need name only what differs from the clock
   itself, or nil. `now` is
     :tick   how long the storyteller has been at it
     :step   how long until the next look
     :quiet  how long there has been no danger
     :seed   what all dice of this clock are thrown from"
  (fn [clock _now] (:kind clock)))

(defmethod beat :default [_ _] nil)

(defmethod beat :once [{:keys [at]} now]
  (when (now? at now) {}))

(defmethod beat :mean-time [{:keys [from mtb drought]} {:keys [tick step quiet seed]}]
  (cond
    (< (long tick) (long (or from 0)))                          nil
    (and drought (<= (long drought) (long quiet)))              {:of :danger}
    (< (double (roll seed roll-salt tick)) (/ (double step) (double mtb))) {}))

(defn- planned
  "The times of the beats in round `n` of a `cycle`, rising, from the round's beginning."
  [{:keys [on count apart]} seed n]
  (let [[least most] count
        n-beats (+ (long least) (long (* (double (roll seed plan-salt n)) (inc (- (long most) (long least))))))
        free    (- (long on) (* (dec n-beats) (long apart)))]
    (->> (range n-beats)
         (map #(long (* free (double (roll seed plan-salt n (inc (long %)))))))
         sort
         (map-indexed (fn [i t] (+ (long t) (* (long i) (long apart))))))))

(defmethod beat :cycle [{:keys [from on off] :as clock} {:keys [tick step seed] :as now}]
  (let [round  (+ (long on) (long off))
        at     (- (long tick) (long from))
        n      (quot at round)
        times  (when (<= 0 at) (planned clock seed n))
        begins (+ (long from) (* n round))]
    (some (fn [[i t]]
            (when (now? (+ begins (long t)) now)
              {:rather (if (= (inc (long i)) (count times)) :great :lesser)}))
          (map-indexed vector times))))

(defn due
  "The beat that `clock` has `now`, complete, or nil."
  [{:keys [of size] :as clock} {:keys [seed tick] :as now}]
  (when-let [beat (beat clock now)]
    (let [[least most] (or size [1.0 1.0])]
      (merge {:of    of
              :times (+ (double least) (* (double (roll seed size-salt tick)) (- (double most) (double least))))}
             beat))))
