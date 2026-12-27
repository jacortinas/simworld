(ns sim.weather
  "The weather: how warm it is outside, what comes down, and the wind. Pure.

   KINDS are content (weather.edn). There is one at a time, and over a minute or so it turns into
   the next; so whatever a kind does is asked of the two of them, by how far that has got (`blend`).
   Which comes next is drawn by weight. The weights are multiplied by what everybody has to
   say about it (point :weather-odds): the temperature, an incident, a great fire. When the odds
   have turned far against the weather there is, its time runs out four times as fast.
   Nothing here knows any kind by name. Anybody can put one on, for a while, by the event
   :weather, be it an incident, a machine or a spell.

   HOW WARM it is outside: 14 degrees in the middle of an ordinary day, and 7 more or less by the
   hour, as in RimWorld. An incident whose def says :warmer adds that, with its sign, as long as
   it lasts: cold snaps, whose nights kill crops, and heat waves. How warm it is anywhere else
   is worked out from this cell by cell (sim.heat).

   THE WIND has a strength, RimWorld's, and OURS a direction too, for what drifts with it. It is
   worked out from the seed and the clock, so there is nothing to keep.

   RimWorld's rules and numbers otherwise. OURS: a kind of weather that something else makes
   likely comes sooner for that; RimWorld has this for great fires alone. And a flashstorm is a
   kind of weather like any other, where RimWorld lays it over the weather there is.

   World state, plain and saved: (:weather world),
     {:kind :last    the weather, and the one it came after
      :since :lasts  the tick it began at, and for how many
      :over          {:at cell :radius cells}, if it is over one part of the map}

   What it does to people is sim.outdoors; lightning is sim.lightning, snow on the ground
   sim.snow."
  (:require
   [clojure.spec.alpha :as s]
   [gridnoise.noise    :as noise]
   [sim.calendar       :as calendar]
   [sim.defs           :as defs]
   [sim.plug           :as plug]
   [sim.rng            :as rng]
   [sim.schedule       :as schedule]))

(set! *warn-on-reflection* true)

(s/def ::label   string?)
(s/def ::weight  (s/and number? pos?))
(s/def ::range   (s/and (s/tuple number? number?) (fn [[least most]] (<= least most))))
(s/def ::lasts   ::range)
(s/def ::degrees ::range)
(s/def ::within  ::range)
(s/def ::falls   (s/map-of keyword? pos?))
(s/def ::then    (s/coll-of keyword? :kind set?))
(s/def ::kind    (s/keys :req-un [::label ::lasts] :opt-un [::weight ::degrees ::within ::falls ::then]))

(defs/add-category! :weather ::kind)
(defs/add-category! :falling map?)
(defs/add-content! "defs/weather.edn")

(defn- clock ^long [world] (long (:clock world 0)))

(defn- seed-for ^long [world salt] (rng/derive-seed (:rng-seed world 0) (clock world) salt))

;; ---------------------------------------------------------------------------
;; How warm it is
;; ---------------------------------------------------------------------------

(def ^:const ^:private mild
  "Degrees outside in the middle of an ordinary day's range."
  14.0)

(def ^:const ^:private swing
  "By how many degrees the coldest hour, a little after 4, is below the middle of the day's
   range, and the warmest, twelve hours later, above it."
  7.0)

(def ^:const ^:private eases
  "Ticks a cold snap or a heat wave takes to reach its worst, and to ease off again at its end."
  6000)

(defn- going-on
  "The entries of :active-incidents that are not over."
  [world]
  (filter #(< (clock world) (long (:until %))) (:active-incidents world)))

(defn cold-snap
  "The cold snap going on, an entry of :active-incidents, or nil."
  [world]
  (some #(when (= :cold-snap (:def %)) %) (going-on world)))

(defn- depth
  "How far an incident has set in, 0 to 1."
  ^double [world {:keys [since until]}]
  (let [in (min (- (clock world) (long (or since 0))) (- (long until) (clock world)))]
    (min 1.0 (/ (double in) (double eases)))))

(defn degrees
  "The temperature under the open sky, in degrees Celsius."
  ^double [world]
  (transduce (map #(* (double (:warmer (defs/incident (:def %)) 0.0)) (depth world %)))
             +
             (+ (double mild)
                (* (double swing) (Math/cos (* 2.0 Math/PI (+ 0.32 (calendar/day-fraction world))))))
             (going-on world)))

(def ^:const ^:private warm-enough
  "From this many degrees on, plants grow as fast as they can; from 0 down, not at all."
  6.0)

(defn growth-factor
  "What the cold leaves of the speed at which plants grow, 0..1."
  ^double [world]
  (-> (/ (degrees world) (double warm-enough)) (max 0.0) (min 1.0)))

;; ---------------------------------------------------------------------------
;; What the weather is
;; ---------------------------------------------------------------------------

(defn- kind-def [id] (defs/entry :weather id))

(defn- usual
  "The weather there is when nothing else is."
  []
  (some (fn [[id kind]] (when (:usual? kind) id)) (defs/all :weather)))

(defn- age ^long [world] (- (clock world) (long (:since (:weather world) 0))))

(defn- here
  "How far the weather has taken over from the last one, 0 to 1."
  ^double [world]
  (let [sets-in (:sets-in (kind-def (:kind (:weather world))) (defs/rule :weather-sets-in))]
    (max 0.0 (min 1.0 (/ (double (age world)) (double sets-in))))))

(defn blend
  "What `(of kind)`, a number, comes to while one kind of weather turns into the next. `of` is
   handed the def, nil in a world without weather."
  ^double [world of]
  (let [{:keys [kind last]} (:weather world)
        now (double (of (kind-def kind)))]
    (if (= kind last)
      now
      (let [before (double (of (kind-def last)))]
        (+ before (* (here world) (- now before)))))))

(defn falls
  "How hard `what`, a key of :falling in weather.edn, comes down now, 0.0 to about 1.2."
  ^double [world what]
  (blend world #(get (:falls %) what 0.0)))

(defn falling "How hard water comes down now, 0.0 to about 1.2." ^double [world] (falls world :water))
(defn snowing "How hard it snows now, 0.0 to about 1.2."         ^double [world] (falls world :snow))

(defn coming-down
  "All that comes down now, {what how-hard}, by the keys of :falling; nil if nothing does."
  [world]
  (let [{:keys [kind last]} (:weather world)]
    (not-empty (into {} (for [what  (mapcat #(keys (:falls (kind-def %))) (distinct [last kind]))
                              :let  [hard (falls world what)]
                              :when (pos? hard)]
                          [what hard])))))

(defn unpleasant
  "The memories, ids of thoughts, that what comes down now leaves people with; nil if none. The first
   and last few drops do not count."
  [world]
  (seq (for [[what hard] (coming-down world)
             :let  [{:keys [thought]} (defs/entry :falling what)]
             :when (and thought (< 0.1 (double hard)))]
         thought)))

(defn shown
  "The id of the kind to call the weather by: the new one once it is halfway there."
  [world]
  (let [{:keys [kind last]} (:weather world)]
    (or (if (< (here world) 0.5) last kind) (usual))))

(defn label "The weather in a word or two." [world] (:label (kind-def (shown world))))

;; ---------------------------------------------------------------------------
;; The wind
;; ---------------------------------------------------------------------------

(defn- wavering
  "A number from 0 to 1 that wavers slowly, about `n` times a day, another for each `salt`."
  ^double [world salt n]
  ((noise/field {:seed (rng/derive-seed (:rng-seed world 0) salt) :freq (/ (double n) (double calendar/ticks-per-day))})
   (clock world) 0.5))

(defn wind
  "The wind, [dx dy], in cells a second, y as on the map."
  [world]
  (let [strength (-> (+ 0.5 (* 1.5 (- (* 2.0 (wavering world 0x3171D 2.4)) 1.0)))
                     (max 0.04) (min 2.0)
                     (* (blend world #(:wind % 1.0)))
                     (max (blend world #(:gale % 0.0)))
                     (* (defs/rule :breeze)))
        angle    (* 4.0 Math/PI (wavering world 0xD12EC 0.5))]
    [(* strength (Math/cos angle)) (* strength (Math/sin angle))]))

;; ---------------------------------------------------------------------------
;; What comes next
;; ---------------------------------------------------------------------------

(defn- favor
  "What all who have a say in it (point :weather-odds) multiply the weight of `kind` by."
  ^double [world kind]
  (transduce (map #(double ((:factor %) world kind))) * 1.0 (plug/entries :weather-odds)))

(defn odds
  "How likely each kind of weather is to be next, {id weight}, without those that cannot."
  [world]
  (let [{:keys [kind]} (:weather world)
        {:keys [then]} (kind-def kind)]
    (into (sorted-map)
          (for [[id {:keys [weight usual?]}] (defs/all :weather)
                :when (and weight
                           (or usual? (not= id kind))
                           (or (nil? then) (contains? then id)))
                :let [w (* (double weight) (favor world id))]
                :when (pos? w)]
            [id w]))))

(def ^:const ^:private hurry
  "How many times faster the weather runs out when something else has become so many times as
   likely as it is."
  4)

(defn- over?
  "Has the weather had its time?"
  [world]
  (let [{:keys [kind lasts]} (:weather world)
        left (- (long (or lasts 0)) (age world))]
    (or (<= left 0)
        (and (<= lasts (* (long hurry) (age world)))
             (let [most (reduce max 0.0 (map #(favor world %) (keys (odds world))))]
               (< (* (long hurry) (favor world kind)) (double most)))))))

(defn put-on
  "`world` with the weather turning to `kind`, for :lasts ticks and :over one part of the map if that is
   said."
  [world kind {:keys [lasts over]}]
  (if-let [{[least most] :lasts} (kind-def kind)]
    (let [[r _] (rng/next-double (seed-for world 0x1A575))]
      (assoc world :weather
             (cond-> {:kind  kind
                      :last  (:kind (:weather world) kind)
                      :since (clock world)
                      :lasts (long (or lasts (+ (long least) (* (double r) (- (long most) (long least))))))}
               over (assoc :over over))))
    world))

(def ^:const ^:private every "Ticks from one look at whether it changes to the next." 100)

(defn weather-system
  "Normal band: when the weather has had its time, the next one is drawn."
  [world _due]
  (if (and (schedule/due? (:clock world 0) every 0) (over? world))
    (let [odds (odds world)
          kind (first (rng/pick-weighted (seed-for world 0x3EA7E) (keys odds) odds))]
      (put-on world (or kind (usual)) nil))
    world))

;; ---------------------------------------------------------------------------

(defn- fits-the-hour
  "Can `kind` be, as warm and as early as it is?"
  [world kind]
  (let [{:keys [from] [least most :as range] :degrees} (kind-def kind)]
    (if (and (<= (long (or from 0)) (clock world))
             (or (nil? range) (<= (double least) (degrees world) (double most))))
      1.0 0.0)))

(defn- brought
  "What the incidents going on make of `kind`, by what falls in it: :brings in their defs."
  [world kind]
  (let [falls (:falls (kind-def kind))]
    (transduce (comp (mapcat #(:brings (defs/incident (:def %))))
                     (map (fn [[what times]] (if (contains? falls what) (double times) 1.0))))
               * 1.0 (going-on world))))

(plug/add! :state {:id :weather :fresh #(do {:kind (usual) :last (usual) :since (clock %) :lasts 5000})})
(plug/add-all! :weather-odds [{:id :fits :factor fits-the-hour}
                              {:id :brought :factor brought}])
(plug/add! :event {:id :weather :on :weather :hear (fn [world {:keys [kind] :as event}] (put-on world kind event))})
;; Before anybody asks what it is like outside.
(plug/add! :tick/normal {:id :weather :order 5 :run weather-system})
