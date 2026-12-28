(ns sim.firefighting
  "People put out fires near what is theirs, unasked, and before they eat or sleep: with a coat, a
   branch, whatever is at hand, one swing after another. A swing is a flame of less than nothing.
   The work type Fire comes first of all and is on for everybody.

   RimWorld's rules: a swing takes 0.32 off a fire, so a young one is out at once and a grown one
   after six; one person to a fire, others take the next; whoever is alight and cannot
   help themselves is a fire too, wherever they lie. Nobody goes into burning air for it, so a
   room that is well alight is fought from the door, or left to burn.

   Whoever finds the fire under their own feet steps out of it first (sim.burning).

   OURS: there the player paints a home area, here it is what lies within 10 cells of a building
   or a zone of ours. And a fire there calls people from their work and out of bed, where
   RimWorld's finish the job first and sleep on."
  (:require
   [sim.defs        :as defs]
   [sim.derived     :as derived]
   [sim.entity      :as entity]
   [sim.fire        :as fire]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.pathgrid    :as pathgrid]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.schedule    :as schedule]
   [sim.think       :as think]
   [sim.tick-delta  :as td]
   [sim.tile        :as tile]
   [sim.zone        :as zone]))

(set! *warn-on-reflection* true)

(def ^:const ^:private near-ours "Cells from what is ours to a fire that matters to us." 10)
(def ^:const ^:private swing-ticks 33)
(def ^:const ^:private swing "What a swing takes off the size of a fire." 0.32)

;; ---------------------------------------------------------------------------
;; Which fires matter
;; ---------------------------------------------------------------------------

(defn- ours
  "The cells with something of ours: what we built, and zones."
  [world]
  (concat (mapcat entity/footprint
                  (filter #(and (entity/built? %) (not (:found-only? (defs/thing (:def %))))) (entity/buildings world)))
          (mapcat :cells (zone/zones world))))

(defonce ^:private home (atom nil))

(defn- home-cells
  "For every cell of the map: is it near enough to what is ours?"
  ^booleans [world]
  (let [{:keys [width height]} (:grid world)
        width (long width) height (long height)]
    (derived/kept home [(derived/standing world :building) (:zones world) width height]
                  (fn [_]
                    (let [near (boolean-array (* width height))
                          far  (long near-ours)]
                      (doseq [[x y] (ours world)
                              :let [x (long x) y (long y) from (max 0 (- x far)) to (min width (+ x far 1))]
                              y (range (max 0 (- y far)) (min height (+ y far 1)))
                              :let [i (tile/idx width from y)]]
                        (java.util.Arrays/fill near (int i) (int (+ i (- to from))) true))
                      near)))))

(defn near-ours?
  "Is `cell` so near to what is ours that a fire there is one that matters?"
  [world [x y]]
  (aget (home-cells world) (tile/idx (:width (:grid world)) x y)))

(defn to-fight
  "The cells on fire that somebody should do something about, in a steady order: near what is ours,
   and wherever one of us lies burning who cannot help themselves."
  [world]
  (let [people (keep #(when (and (:burning %) (health/downed? %)) (:pos %)) (entity/colonists world))
        fires  (:fires world)]
    (when (or (seq fires) (seq people))
      (let [near  (home-cells world)
            width (:width (:grid world))]
        (vec (sort (into (set people) (filter (fn [[x y]] (aget near (tile/idx width x y)))) (keys fires))))))))

;; ---------------------------------------------------------------------------
;; Beating it out
;; ---------------------------------------------------------------------------

(defn fight-fire
  "A job that beats out the fire on `cell` from `stand`, a cell beside it."
  [cell stand]
  {:type       :fight-fire
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :cell       cell
   :stand      stand
   :phase      :go            ; :go | :beat
   :ticks      0
   :path       nil
   :path-index 0})

(defmethod reservation/reserved-targets :fight-fire [{:keys [cell]}] [[:fire cell]])

(defn- alight?
  "Is there a fire on `cell`, or somebody alight?"
  [world cell]
  (or (pos? (fire/size world cell))
      (some #(and (:burning %) (= cell (:pos %))) (entity/pawns world))))

(defmethod job/advance-delta :fight-fire
  [world {:keys [id job] :as pawn}]
  (let [{:keys [cell stand phase ticks]} job
        ticks (inc (long ticks))]
    (cond
      (job/done? job)           td/empty-delta
      (not (alight? world cell)) (job/mark-state-delta pawn :complete)

      (= :go phase)
      (job/walk-delta world pawn stand (job/next-phase-delta id :beat))

      (< ticks (long swing-ticks))
      (td/delta [(td/assoc-in-op id [:job :ticks] ticks)])

      :else
      (td/delta [(td/assoc-in-op id [:job :ticks] 0)
                 (td/pour-op [cell] {:flame (- (double swing))})]))))

(defn- places-to-stand
  "The cells beside `cell` from which its fire can be fought without burning."
  [world cell]
  (remove #(pathgrid/shuns? world %) (think/adjacent-passable world cell)))

(defn- give-fight
  "The nearest fire that nobody has taken on yet."
  [world {:keys [id pos] :as pawn} ctx]
  (when (pos? (health/capacity pawn :manipulation))
    (->> @(:to-fight ctx)
         (filter #(reservation/reservable? (:claims ctx) [:fire %] id))
         (sort-by (juxt #(think/manhattan pos %) identity))
         (some (fn [cell]
                 (when-let [stand (think/cheapest (places-to-stand world cell)
                                                  #(think/manhattan pos %)
                                                  #(regions/reachable? world pos %))]
                   (fight-fire cell stand)))))))

(defn- fights?
  "Does `pawn` fight fires at all?"
  [_world pawn]
  (pos? (long (:fire (think/pawn-priorities pawn) 0))))

;; ---------------------------------------------------------------------------
;; Getting them there
;; ---------------------------------------------------------------------------

(defn- alarm?
  "Does anything burn at all? Which of it matters, `to-fight` says."
  [world]
  (or (seq (:fires world)) (some :burning (entity/colonists world))))

(def ^:private goes-on "What nobody leaves for a fire: a life hangs on it, or theirs does."
  #{:fight-fire :tend :rescue :get-out})

(defn- stays?
  "Has `pawn` something to do that comes before a fire?"
  [world {:keys [pos job] :as pawn}]
  (or (nil? pos)
      (goes-on (:type job))
      ;; whoever is in from the cold stays in, unless it is that house that burns
      (and (= :shelter (:type job)) (not (fire/burning-room? world pos)))
      (:patient? job)
      (= :forced (:priority job))
      (some? (think/state-of world pawn))))

(defn alarm-system
  "Normal band, each of ours on their rare tick: a fire that nobody has taken on yet calls them."
  [world _due]
  (let [clock (long (:clock world 0))
        due   (when (alarm? world)
                (filter #(schedule/due? clock (:rare schedule/bands) (:id %)) (entity/colonists world)))]
    (first
     (reduce (fn [[w ctx :as acc] {:keys [id] :as pawn}]
               (if (or (stays? w pawn) (not (fights? w pawn)))
                 acc
                 (let [ctx (or ctx (think/context w))]
                   (if-let [job (give-fight w pawn ctx)]
                     (let [w (-> (entity/drop-carried w id)
                                 (entity/update-entity id assoc :idle-until nil)
                                 (job/assign id job))]
                       [w (think/note-assigned ctx (entity/entity w id))])
                     [w ctx]))))
             [world nil]
             due))))

;; ---------------------------------------------------------------------------

(plug/add! :work/type {:id :fire :order 5 :label "Fire" :sign :fire})
;; What makes Fire a work type. The reflex below is always there first.
(plug/add! :work/giver {:id :fight-fire :work {:fire 10} :give give-fight})
(plug/add! :think/view {:id :to-fight :view to-fight})
;; After those who bleed to death and their doctors, before all else that people do for themselves.
(plug/add! :think/reflex {:id :fight-fire :order 21 :when fights? :give give-fight})
(plug/add! :tick/normal {:id :fire-alarm :order 96 :run alarm-system})
(plug/add! :doing {:id :fight-fire :says "Fighting a fire"})
