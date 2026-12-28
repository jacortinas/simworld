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
   [sim.record   :as record]
   [sim.schedule :as schedule]
   [sim.weather  :as weather]))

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

(defn- outside-too?
  "Is it the weather that is to blame where it is `degrees` warm? It is, if it is about as bad outside:
   not in a burning room, whatever the weather."
  [world degrees]
  (<= (- (Math/abs (discomfort degrees)) (Math/abs (discomfort (weather/degrees world))))
      (double (:safe (rules)))))

(defn- to-blame
  "The fact that `pawn` suffers from on this `side`, :cold or :heat, where it is `degrees` warm: the snap or
   the wave, or else the air that burnt them within the hour; or nil."
  [world {:keys [id]} side degrees]
  (if (outside-too? world degrees)
    (record/now world [(:comes-with (side (rules)))])
    (when-let [air (and (= :heat side) (record/latest world :hot-air id))]
      (when (<= (- (long (:clock world)) (long (record/since (record/by-id world air)))) (quot (long calendar/ticks-per-day) 24))
        air))))

(defn- written
  "`world` with it in the record that `pawn` can no longer stand for the cold or the heat, where it is
   `degrees` warm, or that they are over it."
  [world {:keys [id] :as pawn} degrees]
  (let [{[on-their-feet lies] :lays-low :as rules} (rules)]
    (reduce (fn [w side]
              (let [condition (:condition (side rules))
                    x    (health/condition pawn condition)
                    key  [:laid-low id condition]
                    low? (record/now w key)]
                (cond
                  (and low? (< x (double on-their-feet))) (record/over w key)
                  (or low? (< x (double lies)))           w
                  :else (record/begin w {:kind :laid-low :who id :of condition :cell (:pos pawn)
                                         :because [(to-blame w pawn side degrees)]}))))
            world
            [:cold :heat])))

(defn exposure-system
  "Normal band, each pawn on their rare tick. Whoever does not live through it is found by
   sim.health in the same tick."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w id]
              (if (schedule/due? clock interval id)
                (let [{:keys [pos] :as pawn} (entity/entity w id)
                      degrees (when pos (heat/degrees w pos))
                      after   (if pos (suffer pawn degrees) pawn)]
                  (if (identical? after pawn)
                    w
                    (written (assoc-in w [:entities id] after) after degrees)))
                w))
            world
            (get-in world [:kinds :pawn]))))

(defn thoughts
  "How they feel about how warm it is."
  [world {:keys [pos] :as pawn}]
  (when pos
    (let [degrees (heat/degrees world pos)
          d       (discomfort degrees)]
      (when-not (zero? d)
        (let [{:keys [step says] stages :thoughts} (rules)
              side (if (neg? d) :cold :heat)
              n    (min (dec (count (side stages))) (long (/ (Math/abs d) (double step))))]
          [(assoc (nth (side stages) n) :says (side says) :from (fn [w _] (to-blame w pawn side degrees)))])))))

(defs/add-category! :exposure map?)
(defs/add-content! "defs/exposure.edn")

(plug/add! :tick/normal {:id :exposure :order 85 :run exposure-system})
(plug/add! :mood {:id :exposure :order 15 :thoughts thoughts})
