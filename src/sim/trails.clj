(ns sim.trails
  "Where people walk again and again the grass wears down, and it grows back when they stop.
   Nobody plans a trail: it shows where the colony really goes. So a stroll does not count: it
   leads nowhere, and many of them would wear a round bald spot instead of a way.

   ONLY TO LOOK AT, and it has to stay so: what is worth walking on is what the player BUILDS.
   No rule of the game reads :trails. A worn cell is walked as fast as any, no route prefers it
   and it grows the same plants. If roads come, they are a system of their own.

   OURS, not RimWorld's.

   Which ground wears is content, `:wears` in terrain.edn; how fast is in trails.edn. World
   state, plain and saved: (:trails world), {cell [steps tick]}, the steps taken on a cell as
   they stood at that tick. They fade by halves, which is worked out when somebody asks, so
   grass that heals costs nothing. sim.render.layers.trails draws it."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.job      :as job]
   [sim.plug     :as plug]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private forgotten "Fewer steps than this are none." 0.5)

(defn- wears
  "How much of the wear shows on `cell`, 0 to 1."
  ^double [grid [x y]]
  (double (:wears (defs/terrain (tile/tile-at grid x y)) 0.0)))

(defn- left
  "What is left at `clock` of the steps in `trail`."
  ^double [[steps tick] clock]
  (let [days (/ (double (- (long clock) (long tick))) (double calendar/ticks-per-day))]
    (* (double steps) (Math/pow 0.5 (/ days (double (defs/rule :trail-half-life)))))))

(defn worn
  "How worn the ground of `cell` is, 0 to 1."
  ^double [{:keys [grid trails clock] :or {clock 0}} cell]
  (if-let [trail (get trails cell)]
    (let [from (double (defs/rule :trail-from))
          full (double (defs/rule :trail-full))]
      (* (wears grid cell)
         (max 0.0 (min 1.0 (/ (- (left trail clock) from) (- full from))))))
    0.0))

(defn- stepping?
  "Has `pawn`, on the way to somewhere, begun a step in this very tick? A step begins with the part of a tick that the
   last one left over, and every tick after that adds a whole one (sim.movement)."
  [{:keys [move carried-by job]}]
  (and move (nil? carried-by) (not (job/stroll? job)) (< (double (:elapsed move)) 1.0)))

(defn- tread
  "One more step on `cell`. Past the point where it is bare it gets no worse, or a busy spot
   would take for ever to heal."
  [world cell]
  (let [clock (:clock world 0)
        steps (if-let [trail (get-in world [:trails cell])] (left trail clock) 0.0)]
    (assoc-in world [:trails cell] [(min (double (defs/rule :trail-full)) (inc steps)) clock])))

(defn- healed
  "`world` without the trails that nothing is left of."
  [{:keys [grid clock] :as world}]
  (update world :trails
          (fn [trails]
            (into {} (filter (fn [[cell trail]]
                               (and (pos? (wears grid cell)) (<= (double forgotten) (left trail clock)))))
                  trails))))

(defn trails-system
  "Normal-band system: whoever begins a step wears the cell they step on. Once a day what has
   healed is forgotten."
  [world _due]
  (let [grid  (:grid world)
        world (reduce (fn [w {:keys [pos] :as pawn}]
                        (if (and (stepping? pawn) (pos? (wears grid pos))) (tread w pos) w))
                      world
                      (entity/pawns world))]
    (if (zero? (rem (long (:clock world 0)) (long calendar/ticks-per-day)))
      (healed world)
      world)))

;; ---------------------------------------------------------------------------

(defs/add-content! "defs/trails.edn")

(plug/add! :state {:id :trails :fresh (constantly {})})
;; Once everybody has gone where they go in this tick.
(plug/add! :tick/normal {:id :trails :order 125 :run trails-system})
