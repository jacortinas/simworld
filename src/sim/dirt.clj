(ns sim.dirt
  "Dirt that people bring indoors on their boots, and how dirty that makes a room.

   Whoever walks over earth or grass gets some on their boots, and loses it bit by bit on every
   step they take under a roof. So a floor is dirtiest behind the door, and along the ways that
   people really take through the house.

   RimWorld's rules (Pawn_FilthTracker, RoomStatWorker_Cleanliness): on one step in ten somebody
   picks up a unit of dirt, and never has more than one on them; on one step in twenty they lose
   it; a cell holds five; a unit is gone after some 47 days; and a room is as clean as -5 for
   each unit, shared out over its cells.
   OURS: nobody rolls for it. Every step takes up a tenth of what is missing and leaves a
   twentieth of what is there, which comes to the same in the end but makes a trail instead of
   specks. And it lies on any ground that is indoors, as our houses stand on bare earth, and on
   the doorstep.
   NOT built: cleaning it up, minding it, trash, blood.

   State, plain and saved: (:dirt world), {cell {:at tick :by {[dx dy] units}}}, as it was at
   that tick. :by is the step it was walked in with, for whoever draws the prints
   (sim.render.dirt) and for whoever wants to know where people walk indoors. It fades by
   halves, worked out when somebody asks. And :dirt on a pawn, what is on their boots, 0 to 1.
   How fast it all goes is in dirt.edn, which ground makes boots dirty is :dirties? in
   terrain.edn."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.door     :as door]
   [sim.entity   :as entity]
   [sim.movement :as movement]
   [sim.plug     :as plug]
   [sim.rooms    :as rooms]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private forgotten "Units that are none, on a cell or on boots." 0.004)

;; ---------------------------------------------------------------------------
;; What lies where
;; ---------------------------------------------------------------------------

(defn- fading
  "What is left at `clock` of a unit that lay there at tick `at`."
  ^double [clock at]
  (let [days (/ (double (- (long clock) (long at))) (double calendar/ticks-per-day))]
    (Math/pow 0.5 (/ days (double (defs/rule :dirt-half-life))))))

(defn ways
  "The dirt on `cell` by the step it came with, {[dx dy] units}, or nil."
  [world cell]
  (when-let [{:keys [at by]} (get-in world [:dirt cell])]
    (let [k (fading (:clock world 0) at)]
      (update-vals by #(* k (double %))))))

(defn units
  "How much dirt lies on `cell`, 0 to :dirt-most."
  ^double [world cell]
  (reduce + 0.0 (vals (ways world cell))))

(defn- room-of [rooms-index [x y]] (rooms/room-at rooms-index x y))

(defn cleanliness
  "RimWorld's score of the room that `cell` is in: 0 is spotless, and it goes down from there.
   nil where it is no room indoors."
  [world [x y :as cell]]
  (let [ri (rooms/for-world world)
        id (long (room-of ri cell))]
    (when (and (<= 0 id) (rooms/indoors? world x y))
      (/ (* -5.0 (double (transduce (comp (filter #(= id (long (room-of ri %)))) (map #(units world %)))
                                    + 0.0 (keys (:dirt world)))))
         (double (:cell-count (rooms/room ri id)))))))

(defn describe
  "How clean the room of `cell` is, in RimWorld's words; nil where it is no room indoors."
  [world cell]
  (when-let [score (cleanliness world cell)]
    (condp <= (double score)
      -0.05 "Clean"
      -0.4  "Slightly dirty"
      -1.1  "Dirty"
      "Very dirty")))

(defn- note
  "For the hover panel, where a clean room goes without saying."
  [world cell]
  (when-let [words (describe world cell)]
    (when (not= "Clean" words) words)))

;; ---------------------------------------------------------------------------
;; How it gets there
;; ---------------------------------------------------------------------------

(defonce ^:private steps-memo (atom nil))   ; {:buildings ids :cells #{cell}}

(defn doorsteps
  "The cells round every door, where boots are stamped."
  [world]
  (let [ids (get-in world [:kinds :building])]
    (when-not (and @steps-memo (identical? ids (:buildings @steps-memo)))
      (reset! steps-memo
              {:buildings ids
               :cells (into #{} (for [d (door/doors world), :let [[x y] (:pos d)], dy [-1 0 1], dx [-1 0 1]]
                                  [(+ (long x) (long dx)) (+ (long y) (long dy))]))}))
    (:cells @steps-memo)))

(defn- shed
  "`world` with `n` units more on `cell`, that came with the step `way`. When a cell is full,
   the older dirt makes room."
  [world cell way n]
  (let [by    (update (or (ways world cell) {}) way (fnil + 0.0) n)
        total (double (reduce + 0.0 (vals by)))
        most  (double (defs/rule :dirt-most))]
    (assoc-in world [:dirt cell]
              {:at (:clock world 0)
               :by (if (< most total) (update-vals by #(* (/ most total) (double %))) by)})))

(defn- walk
  "What one step of `pawn` does: to the boots, and to the ground."
  [world {:keys [id pos move dirt]}]
  (let [[x y]   pos
        [fx fy] (:from move)
        boots   (double (or dirt 0.0))
        in?     (rooms/indoors? world x y)
        due     (* boots (double (defs/rule :dirt-left)))
        ;; the last of it stays on, or it would be lost on the way to the floor
        lost    (if (and (< (double forgotten) due) (or in? (contains? (doorsteps world) pos))) due 0.0)
        boots'  (- boots lost)
        boots'  (if (and (not in?) (:dirties? (defs/terrain (tile/tile-at (:grid world) x y))))
                  (+ boots' (* (double (defs/rule :dirt-taken)) (- 1.0 boots')))
                  boots')]
    (cond-> world
      (pos? lost)          (shed pos [(- (long x) (long fx)) (- (long y) (long fy))] lost)
      (not= boots boots') (entity/update-entity id assoc :dirt boots'))))

(defn- faded
  "`world` without the dirt that nothing is left of."
  [world]
  (update world :dirt #(into {} (filter (fn [[cell _]] (< (double forgotten) (units world cell)))) %)))

(defn dirt-system
  "Normal-band system: whoever begins a step takes dirt up or leaves some. Once a day what has
   faded is forgotten."
  [world _due]
  (let [world (reduce (fn [w pawn] (if (movement/stepped? pawn) (walk w pawn) w))
                      world
                      (entity/pawns world))]
    (if (zero? (rem (long (:clock world 0)) (long calendar/ticks-per-day)))
      (faded world)
      world)))

;; ---------------------------------------------------------------------------

(defs/add-content! "defs/dirt.edn")

(plug/add! :state {:id :dirt :fresh (constantly {})})
;; Once everybody has gone where they go in this tick.
(plug/add! :tick/normal {:id :dirt :order 126 :run dirt-system})
(plug/add! :tile-note {:id :dirt :note note})
