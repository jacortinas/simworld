(ns sim.exposure
  "What cold and heat do to people, by how warm it is on the cell they are on (sim.heat). First
   it only weighs on their mood. Ten degrees further out it goes to the body: hypothermia or
   heatstroke, conditions that grow by the degree, weaken them, and kill in a day or two. Back
   where it is comfortable they are over it within hours. RimWorld's rules and numbers
   (exposure.edn), for strangers as well as for us.

   OURS: everybody has the same comfortable range, that of somebody dressed for a mild day, until
   there are clothes to choose. No frostbite yet.

   What people do about it is sim.refuge."
  (:require
   [sim.calendar :as calendar]
   [sim.curve    :as curve]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.heat     :as heat]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(defn rules [] (defs/entry :exposure :body))

(defn discomfort
  "How many degrees `degrees` lies outside of what is comfortable: below 0 it is too cold by
   so much, above 0 too hot, and 0 is fine."
  ^double [degrees]
  (let [[least most] (:comfortable (rules))
        t            (double degrees)]
    (cond (< t (double least)) (- t (double least))
          (> t (double most))  (- t (double most))
          :else                0.0)))

(defn harmful?
  "Does it do people harm to stay where it is `degrees` warm?"
  [degrees]
  (> (Math/abs (discomfort degrees)) (double (:safe (rules)))))

(defn- growth
  "What a day where it is off by `d` degrees adds to the condition of `side`, :cold or :heat."
  ^double [side ^double d]
  (let [{:keys [safe] :as all}               (rules)
        {:keys [per-degree at-least counts]} (side all)
        over (- (Math/abs d) (double safe))]
    (if (pos? over)
      (max (double at-least)
           (* (double per-degree) (double (if counts (curve/at counts over) over))))
      0.0)))

(defn- passing
  "What a day in comfort takes off a condition at `x`."
  ^double [x]
  (let [{:keys [passes pace]} (rules)
        [least most]          pace]
    (-> (* (double x) (double passes)) (max (double least)) (min (double most)))))

(def ^:private ^:const a-turn
  "The share of a day from one rare turn of somebody to the next."
  (/ (double (:rare schedule/bands)) (double calendar/ticks-per-day)))

(defn suffer
  "`pawn` one rare turn later, where it is `degrees` warm."
  [pawn degrees]
  (let [d (discomfort degrees)]
    (if (and (zero? d) (nil? (:conditions pawn)))
      pawn
      (reduce (fn [p [side too-much?]]
                (let [id    (:condition (side (rules)))
                      x     (health/condition p id)
                      grows (if too-much? (growth side d) 0.0)]
                  (cond
                    (pos? grows)                      (health/with-condition p id (+ x (* grows a-turn)))
                    (and (pos? x) (not too-much?))    (health/with-condition p id (- x (* (passing x) a-turn)))
                    :else                             p)))
              pawn
              [[:cold (neg? d)] [:heat (pos? d)]]))))

(defn exposure-system
  "Normal band, each pawn on their rare tick. Whoever does not live through it is found by
   sim.health in the same tick."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w id]
              (if (schedule/due? clock interval id)
                (let [{:keys [pos] :as pawn} (entity/entity w id)
                      after (if pos (suffer pawn (heat/degrees w pos)) pawn)]
                  (if (identical? after pawn) w (assoc-in w [:entities id] after)))
                w))
            world
            (get-in world [:kinds :pawn]))))

(defn thoughts
  "How they feel about how warm it is."
  [world {:keys [pos]}]
  (when pos
    (let [d (discomfort (heat/degrees world pos))]
      (when-not (zero? d)
        (let [{:keys [step says] stages :thoughts} (rules)
              side (if (neg? d) :cold :heat)
              n    (min (dec (count (side stages))) (long (/ (Math/abs d) (double step))))]
          [(assoc (nth (side stages) n) :says (side says))])))))

(defs/add-category! :exposure map?)
(defs/add-content! "defs/exposure.edn")

(plug/add! :tick/normal {:id :exposure :order 85 :run exposure-system})
(plug/add! :mood {:id :exposure :order 15 :thoughts thoughts})
