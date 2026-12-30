(ns sim.fuel
  "Fires that burn wood. Whatever says :fuel in its def goes through so much :per-day, and :holds
   so much at most. With none left it goes out: no light and no warmth, until somebody brings
   more. That is done unasked, as hauling, once less than a third is left, as in RimWorld.

   OURS: only the campfire needs it. RimWorld's torches do too, but one of ours is a small thing,
   there to be put up wherever it is dark.

   On the building: :burns-until, the tick at which the wood is used up. So nothing has to be
   written while it burns. One without has all it holds, and is given its tick on its next rare
   one. :out? is what others ask (sim.light, sim.heat).

   What burns :in-use? only, as a stove, burns while somebody works at it (job/works-at). It is :out? the
   rest of the time, and what is in it then waits as :burns-for, so many ticks. Whoever wants to work there
   asks `ticks-left` whether it would burn."
  (:require
   [clojure.string  :as str]
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.job         :as job]
   [sim.health      :as health]
   [sim.movement    :as movement]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.roof        :as roof]
   [sim.think       :as think]
   [sim.tick-delta  :as td]
   [sim.weather     :as weather]))

(set! *warn-on-reflection* true)

(defn- fuel-of
  "The :fuel of `b`'s def, if it is a finished building that burns some."
  [b]
  (when (and b (:pos b) (entity/built? b))
    (:fuel (defs/thing (:def b)))))

(defn- ticks-a-unit ^double [fuel]
  (/ (double calendar/ticks-per-day) (double (:per-day fuel))))

(defn ticks-left
  "How long `b` goes on burning with what is in it."
  ^long [world b]
  (let [{:keys [holds] :as fuel} (fuel-of b)
        clock (long (:clock world 0))]
    (cond (:burns-for b)     (long (:burns-for b))
          (:out? b)          0
          (:burns-until b)   (max 0 (- (long (:burns-until b)) clock))
          :else              (long (* (double holds) (ticks-a-unit fuel))))))

(defn units-left
  "What is in it, in units of what it burns."
  ^double [world b]
  (/ (ticks-left world b) (ticks-a-unit (fuel-of b))))

(defn room
  "How many units more would go in."
  ^long [world b]
  (long (Math/floor (+ 1e-6 (- (double (:holds (fuel-of b))) (units-left world b))))))

(defn- in-use-only? [b] (:in-use? (fuel-of b)))

(defn- all-of-them
  "All that burns something, or did, ascending by id."
  [world]
  (filterv fuel-of (entity/buildings world)))

(defn fires
  "Those of them that burn day and night, and give warmth all the time."
  [world]
  (filterv (complement in-use-only?) (all-of-them world)))

(defn- burning
  "What to change on `b` so that it burns for `ticks` from now."
  [world b ticks]
  (cond-> {:burns-until (+ (long (:clock world 0)) (long ticks))
           :out?        false
           :graphic     (:graphic (defs/thing (:def b)))}
    (:burns-for b) (assoc :burns-for nil)))

(defn- resting
  "What to change on `b` so that what is in it, for `ticks`, waits until it is used."
  [b ticks]
  {:burns-until nil
   :burns-for   (long ticks)
   :out?        true
   :graphic     (:graphic (fuel-of b) (:graphic b))})

(defn- fed
  "What to change on `b` when `n` units are put in."
  [world b n]
  (let [ticks (long (+ (ticks-left world b) (* (double n) (ticks-a-unit (fuel-of b)))))]
    (if (and (in-use-only? b) (not= false (:out? b)))
      (resting b ticks)
      (burning world b ticks))))

(defn burn-system
  "Rare band: a new fire is told how long its wood lasts, and one with none left goes out. For what burns in use
   only `use-system` does both."
  [world due]
  (reduce (fn [w {:keys [id burns-until out?] :as b}]
            (if-let [fuel (when-not (or out? (in-use-only? b)) (fuel-of b))]
              (cond
                (nil? burns-until)            (entity/update-entity w id merge (fed w b 0))
                (zero? (ticks-left w b))      (entity/update-entity w id assoc :out? true
                                                                    :graphic (:graphic fuel (:graphic b)))
                :else                         w)
              w))
          world
          due))

(def ^:const ^:private look-every "Ticks from one look at who works where to the next." 10)

(def ^:private any-in-use?
  "() -> does any def burn in use only?"
  (let [kept (atom nil)]
    (fn []
      (let [content (defs/content) [of found?] @kept]
        (if (identical? of content)
          found?
          (second (reset! kept [content (boolean (some #(:in-use? (:fuel %)) (vals (:thing content))))])))))))

(defn use-system
  "Normal band, every ten ticks: what burns in use only is lit when somebody begins to work there, for as
   long as there is something in it, and goes out when they stop."
  [world _due]
  (if-not (and (zero? (rem (long (:clock world 0)) (long look-every))) (any-in-use?))
    world
    (let [used (into #{} (keep job/works-at) (entity/pawns world))]
      (reduce (fn [w {:keys [id out?] :as b}]
                (let [left   (ticks-left w b)
                      burns? (and (pos? left) (contains? used id))]
                  (if (= burns? (false? out?))
                    (cond-> w (nil? out?) (entity/update-entity id merge (resting b left)))
                    (entity/update-entity w id merge (if burns? (burning w b left) (resting b left))))))
              world
              (filter in-use-only? (all-of-them world))))))

(defn- stood-still
  "`world` in which what burns in use only has not burned during the `missed` ticks that nobody was there."
  [world missed]
  (let [then (- (long (:clock world 0)) (long missed))]
    (reduce (fn [w {:keys [id burns-until] :as b}]
              (entity/update-entity w id merge (resting b (max 0 (- (long burns-until) then)))))
            world
            (filter #(and (in-use-only? %) (:burns-until %)) (entity/buildings world)))))

;; ---------------------------------------------------------------------------
;; Keeping them fed
;; ---------------------------------------------------------------------------

(defn refuel
  "A job that brings fuel from the stack `item` to `b`, from the cell `stand` beside it.
   Reserves both."
  [item b stand]
  {:type        :refuel
   :state       :pending
   :priority    :normal
   :source      :auto-assigned
   :item-id     (:id item)
   :building-id (:id b)
   :stand       stand
   :phase       :go-to-item    ; :go-to-item | :pickup | :go-to-dest | :put-in
   :path        nil
   :path-index  0})

(defmethod reservation/reserved-targets :refuel [{:keys [item-id building-id]}]
  (cond-> [building-id] item-id (conj item-id)))

(defmethod job/advance-delta :refuel
  [world pawn]
  (let [{:keys [building-id stand phase] :as job} (:job pawn)
        pid (:id pawn)
        b   (entity/entity world building-id)]
    (cond
      (job/done? job)                                       td/empty-delta
      (or (nil? (fuel-of b)) (not (pos? (room world b))))   (job/fail-carrying-delta world pawn)

      :else
      (case phase
        (:go-to-item :pickup)
        (job/fetch-delta world pawn (fn [_] (room world b)))

        :go-to-dest
        (let [[result d] (movement/walk-toward world pawn stand)]
          (case result
            :arrived (td/cat-delta d (job/next-phase-delta pid :put-in))
            :failed  (td/cat-delta d (job/fail-carrying-delta world pawn))
            :walking d))

        :put-in
        (let [item (entity/entity world (:carrying pawn))
              n    (min (long (:count item 0)) (room world b))]
          (if-not (pos? n)
            (job/fail-carrying-delta world pawn)
            ;; What is left over is less than the fire burned while it was brought.
            (td/cat-delta
             (td/delta [(td/update-op building-id (fed world b n))])
             (job/used-up-delta pawn)
             {:ops [(td/event-op (events/event :refuelled {:id building-id :pawn pid}))]
              :log [{:type :job/refuelled :pawn pid :building (:def b) :count n :at (:pos b)}]}
             (job/mark-state-delta pawn :complete))))))))

(defn- hungry
  "What to feed: what has little left, but nothing that is to be taken down."
  [world]
  (filterv #(and (not (:deconstruct? %))
                 (<= (units-left world %) (* (double (defs/rule :refuel-below)) (double (:holds (fuel-of %))))))
           (all-of-them world)))

(defn- to-save-lives?
  "In a frost the fire comes before food, sleep and staying in, for everybody who hauls at all."
  [world pawn]
  (and (neg? (weather/degrees world))
       (pos? (long (:haul (think/pawn-priorities pawn) 0)))
       (pos? (health/capacity pawn :manipulation))))

(defn- give-refuel
  "The nearest fire that is running low, of those that `which?` is true of, and the nearest stack of what it
   burns."
  [which? world {:keys [pos id] :as pawn} ctx]
  (let [free? #(reservation/reservable? (:claims ctx) (:id %) id)]
    (->> @(:hungry-fires ctx)
         (filter #(and (which? %) (free? %)))
         (sort-by (juxt #(think/manhattan pos (:pos %)) :id))
         (some (fn [b]
                 (when-let [item (think/cheapest (get @(:stacks ctx) (:material (fuel-of b)))
                                                 #(think/manhattan pos (:pos %))
                                                 #(and (free? %) (regions/goes-to? world pos (:pos %))))]
                   (when-let [stand (think/nearest-stand world (assoc pawn :pos (:pos item)) ctx
                                                         (think/adjacent-stand-cells world b))]
                     (refuel item b stand))))))))

;; ---------------------------------------------------------------------------
;; What the player is told
;; ---------------------------------------------------------------------------

(defn- fire-alert
  "The last fire is about to go out, or has, and nobody saw to it: no wood, or no time."
  [world _colonists]
  (when-let [all (seq (remove :deconstruct? (fires world)))]
    (let [left (long (apply max (map #(ticks-left world %) all)))]
      (when (< left (* (double (defs/rule :fire-low-hours)) (double calendar/ticks-per-hour)))
        {:count     (count all)
         :thing-ids (mapv :id all)
         :label     (cond (pos? left) (str "The fire lasts " (calendar/span left))
                          (next all)  "The fires are out"
                          :else       "The fire is out")}))))

(defn- note
  "How long the fire on this cell still burns."
  [world cell]
  (when-let [b (first (filter #(some #{cell} (entity/footprint %)) (all-of-them world)))]
    (let [left (ticks-left world b)]
      (cond (not (pos? left)) (str "Out: it needs " (str/lower-case (defs/thing-label (:material (fuel-of b)))))
            (:burns-for b)    (str "Fuel for " (calendar/span left) " of use")
            :else             (str "Burns for " (calendar/span left))))))

;; ---------------------------------------------------------------------------

(defs/add-content! "defs/fuel.edn")

(defn- of-a-death
  "How many fires were burning, how far the nearest of them was, and whether that had a roof over it."
  [world _ found]
  (let [fires (filterv #(pos? (ticks-left world %)) (fires world))
        [steps {[x y] :pos}] (found fires)]
    {:fire (cond-> {:count (count fires)} steps (assoc :steps steps :roofed? (roof/roofed? world x y)))}))

(plug/add! :death-scene {:id :fires :scene of-a-death})
(plug/add! :tick/rare {:id :fires :run burn-system})
(plug/add! :catch-up {:id :fires :run (fn [world missed] (stood-still (burn-system world (fires world)) missed))})
(plug/add! :tick/normal {:id :stoves :order 125 :run use-system})
(plug/add! :think/view {:id :hungry-fires :view hungry})
;; Before anything else is hauled: one trip keeps a fire for more than a day.
(plug/add! :work/giver {:id :refuel :work {:haul 5} :give (partial give-refuel any?)})
(plug/add! :think/reflex {:id :refuel :order 22 :when to-save-lives? :give (partial give-refuel (complement in-use-only?))})
(plug/add! :doing {:id :refuel :says "Feeding the fire"})
(plug/add! :tile-note {:id :fuel :order 10 :note note})
(plug/add! :alert {:id :fire-low :severity :warn :sign :warmth :detect fire-alert
                   :says "A campfire burns 10 wood a day and holds 20. Whoever hauls brings more by themselves, if there is wood to bring. With none it gives no [warmth](warmth) and no light."})
