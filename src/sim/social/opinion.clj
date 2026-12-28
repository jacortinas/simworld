(ns sim.social.opinion
  "What a colonist remembers of the others, and what they think of them for it.

   On the pawn, under :social :about, by the other's id:
     {:name \"Bo Reyes\" :felt {:insulted [[tick worth] ...]}}     newest first
   A feeling is a def (:feeling in social.edn). `worth` is how much of it stuck: the words of
   somebody good with people weigh more. For one that adds up, small talk, it is the points.
   Only the tick is stored and never an age, so nothing has to be kept up to date; the name is
   there because the other may be dead.

   An OPINION, -100 to 100, is worked out from that whenever somebody asks, with what always
   holds: how well two people fit, and what they are like. It goes one way only: what Ana
   thinks of Bo says nothing about what Bo thinks of Ana."
  (:require
   [sim.calendar :as calendar]
   [sim.curve    :as curve]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.record   :as record]
   [sim.rng      :as rng]))

(set! *warn-on-reflection* true)

(def ^:const friend-above "A better opinion than this makes a friend." 20)
(def ^:const rival-below  "A worse one than this makes a rival." -20)

;; ---------------------------------------------------------------------------
;; How well two people fit.
;; ---------------------------------------------------------------------------

(def ^:const ^:private fit-salt 7919)

(def ^:private fit-by-years
  "What the years between two people do to how well they fit."
  [[0 0.45] [20 -0.45]])

(defn fit
  "How well `a` and `b` get on by nature, the same from both sides: mostly from -1 to 2, and
   0.3 on average. People of an age do better; the rest is chance, settled once for each two
   people of each world."
  ^double [world a b]
  (let [[lo hi] (sort [(:id a) (:id b)])
        [u s]   (rng/next-double (rng/derive-seed (:rng-seed world 0) lo hi fit-salt))
        [v _]   (rng/next-double s)
        n       (* (Math/sqrt (* -2.0 (Math/log (max 1e-12 (double u)))))
                   (Math/sin (* 2.0 Math/PI (double v))))
        years   (Math/abs (- (double (:age a 0)) (double (:age b 0))))]
    (+ (curve/at fit-by-years years)
       0.3
       (* n (if (neg? n) 1.0 1.4)))))

(def ^:const ^:private points-per-fit
  "OURS, not RimWorld's: there the fit only decides what two people say to each other, and
   nobody ever learns why they cannot stand one another. Here it is a small part of the opinion
   as well, at most `most-from-fit` points, and so it can be read."
  5.0)

(def ^:const ^:private most-from-fit 10.0)

;; ---------------------------------------------------------------------------
;; What is remembered.
;; ---------------------------------------------------------------------------

(defn- days-since ^double [clock tick]
  (/ (- (double clock) (double tick)) (double calendar/ticks-per-day)))

(defn- left
  "What is left of the points of `mark` [tick points], of a feeling that adds up."
  ^double [{:keys [loses]} clock [tick points]]
  (max 0.0 (- (double points) (* (double loses) (days-since clock tick)))))

(def ^:const ^:private whole-until
  "The share of its time for which a memory counts in full."
  0.7)

(defn- strength
  "How much `days` later a memory that lasts `lasts` days still counts, from 1 to 0."
  ^double [days lasts]
  (let [gone (/ (double days) (double lasts))]
    (max 0.0 (min 1.0 (/ (- 1.0 gone) (- 1.0 (double whole-until)))))))

(defn- lost?
  "Has nothing of `mark` been left, of the feeling with this def?"
  [{:keys [adds-up days mood-days]} clock [tick _ :as mark]]
  (if adds-up
    (zero? (left adds-up clock mark))
    (<= (max (double (or days 0)) (double (or mood-days 0))) (days-since clock tick))))

(defn- still-felt
  "`felt` without what is over."
  [felt clock]
  (reduce-kv (fn [m kind marks]
               (let [def   (defs/entry :feeling kind)
                     marks (when def (into [] (remove #(lost? def clock %)) marks))]
                 (cond-> m (seq marks) (assoc kind marks))))
             {} felt))

(defn remember
  "`pawn` with one more feeling `kind` about `other`, of the `worth` that it has when they are
   the one to cause it. What is over about them goes at the same time."
  [pawn clock other kind worth]
  (let [{:keys [adds-up most] :as def} (defs/entry :feeling kind)]
    (if-not def
      pawn
      (update-in pawn [:social :about (:id other)]
                 (fn [{:keys [felt]}]
                   (let [felt  (still-felt felt clock)
                         marks (get felt kind)]
                     {:name (:name other)
                      :felt (assoc felt kind
                                   (if adds-up
                                     [[clock (min (double (:up-to adds-up))
                                                  (+ (if marks (left adds-up clock (first marks)) 0.0)
                                                     (* (double (:each adds-up)) (double worth))))]]
                                     (into [] (take (long most)) (cons [clock (double worth)] marks))))}))))))

(defn forget
  "`pawn` without what is over, and without whoever nothing is left about."
  [pawn clock]
  (if-let [about (:about (:social pawn))]
    (assoc-in pawn [:social :about]
              (reduce-kv (fn [m id {:keys [felt] :as entry}]
                           (let [felt (still-felt felt clock)]
                             (cond-> m (seq felt) (assoc id (assoc entry :felt felt)))))
                         {} about))
    pawn))

(def ^:const ^:private each-older-one
  "What each memory of a kind counts for against the next newer one."
  0.9)

(defn- added-up
  "The sum of `amounts`, newest first, each older one for less."
  ^double [amounts]
  (loop [amounts amounts, share 1.0, sum 0.0]
    (if-let [[a & more] (seq amounts)]
      (recur more (* share (double each-older-one)) (+ sum (* share (double a))))
      sum)))

;; ---------------------------------------------------------------------------
;; The opinion.
;; ---------------------------------------------------------------------------

(defn- points-of
  "What the `marks` of a feeling are worth by now, in points."
  ^double [{:keys [adds-up opinion days] :as def} clock marks]
  (cond
    (nil? def) 0.0
    adds-up    (left adds-up clock (first marks))
    opinion    (added-up (map (fn [[tick worth]]
                                (* (double opinion) (double worth) (strength (days-since clock tick) days)))
                              marks))
    :else      0.0))

(defn- regarded
  "Those :regard defs by which `pawn` thinks something of `other` for what they are like."
  [pawn other]
  (when-let [theirs (seq (:traits other))]
    (filter (fn [{:keys [of by]}]
              (and (some of theirs)
                   (or (nil? by) (some by (:traits pawn)))))
            (map #(defs/entry :regard %) (sort (defs/ids :regard))))))

(defn- whole
  "`points` as a whole number, and never nothing for something."
  ^long [points]
  (let [n (Math/round (double points))]
    (cond (not (zero? n))        n
          (< 0.05 (double points))  1
          (> -0.05 (double points)) -1
          :else                  0)))

(defn- together
  "The marks of having been among those who began the colony, for two who both were."
  [world a b]
  (let [founders (:founders (:social world) #{})]
    (when (and (founders (:id a)) (founders (:id b))) [[0 1.0]])))

(defn- parts
  "Everything `pawn` holds for or against `other`: [{:label :points} ...] in whole points."
  [world pawn other]
  (let [clock  (:clock world 0)
        felt   (get-in pawn [:social :about (:id other) :felt])
        nature (* (double points-per-fit) (fit world pawn other))]
    (into [{:label  (if (neg? nature) "just do not click" "get on well")
            :points (Math/round (max (- (double most-from-fit)) (min (double most-from-fit) nature)))}]
          cat
          [(for [[kind marks] (if-let [marks (together world pawn other)] (assoc felt :came-together marks) felt)
                 :let [def (defs/entry :feeling kind)]]
             {:label (:label def) :points (whole (points-of def clock marks))})
           (for [{:keys [label opinion]} (regarded pawn other)]
             {:label label :points (long opinion)})])))

(defn reasons
  "Why `pawn` thinks of `other` what they do: [{:label :points} ...], what speaks for it before
   what speaks against it, and the weightiest first."
  [world pawn other]
  (let [parts (remove (comp zero? :points) (parts world pawn other))
        sum   (long (reduce + 0 (map :points parts)))]
    (sort-by (fn [{:keys [label points]}]
               [(if (neg? (* sum (long points))) 1 0) (- (Math/abs (long points))) label])
             parts)))

(defn opinion
  "What `pawn` thinks of `other`, from -100 to 100."
  ^long [world pawn other]
  (max -100 (min 100 (long (reduce #(+ (long %1) (long (:points %2))) 0 (parts world pawn other))))))

(defn standing
  "The word for somebody one has this opinion of."
  [points]
  (cond (< (long friend-above) (long points)) :friend
        (> (long rival-below) (long points))  :rival
        :else                                 :acquaintance))

(defn circle
  "What there is between `pawn` and everybody else in the colony: [{:other :mine :theirs} ...],
   :mine being what they think and :theirs what is thought of them, the strongest first."
  [world pawn]
  (->> (entity/colonists world)
       (remove #(= (:id pawn) (:id %)))
       (map (fn [other] {:other other :mine (opinion world pawn other) :theirs (opinion world other pawn)}))
       (sort-by (fn [{:keys [other mine theirs]}]
                  [(- (Math/abs (long mine))) (- (Math/abs (long theirs))) (:id other)]))))

;; ---------------------------------------------------------------------------
;; What it does to their mood.
;; ---------------------------------------------------------------------------

(defn- moving
  "Everything `pawn` remembers that still touches their mood: [{:def :kind :tick :worth :of :name}], :of being
   the id of whoever it is about."
  [clock pawn]
  (for [[id {:keys [name felt]}] (:about (:social pawn))
        [kind marks] felt
        :let [{:keys [mood mood-days] :as def} (defs/entry :feeling kind)]
        :when mood
        [tick worth] marks
        :when (< (days-since clock tick) (double mood-days))]
    {:def def :kind kind :tick tick :worth worth :of id :name name}))

(defn thoughts
  "What others have done to `pawn`'s mood, for the point :mood. Several insults are one
   thought, and it names whoever it was if it was only one. One about what became of them, a :fact
   of theirs, comes from that."
  [world pawn]
  (let [moving (moving (:clock world 0) pawn)]
    (when (seq moving)
      (for [[[kind _] all] (sort-by (comp str key)
                                    (group-by (fn [{:keys [def kind name]}] [kind (when (:by-itself def) name)])
                                              moving))
            :let [all  (sort-by (juxt (comp - :tick) :name) all)
                  def  (:def (first all))
                  who  (set (map :name all))]]
        {:id     (keyword "social" (name kind))
         :label  (.replace ^String (:mood-label def) "{name}"
                           (if (next who) "a few people" (str (first who))))
         :offset (added-up (map #(* (double (:mood def)) (double (:worth %))) all))
         :from   (when-let [kind (:fact def)]
                   (fn [w _] (record/latest w kind (:of (first all)))))}))))
