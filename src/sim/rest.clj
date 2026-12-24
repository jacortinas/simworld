(ns sim.rest
  "Sleep: who is tired, who is asleep, and what happens when rest runs out.

   RimWorld's rules make the day:
     - Tired by day, or just not fresh after dark, a colonist goes to bed: their own, else
       a free one, else the bare ground right where they are.
     - Asleep, they rest until they are fresh again. A poor place only makes that slower.
     - Kept from sleeping (by orders, or a mental break), somebody whose rest is gone
       falls asleep on the spot sooner or later.

   Lying down is not the same as sleeping. The wounded lie down to be treated and then to
   heal (`keeps-to-bed?`), and the downed lie where they fell. Both hold a job that says
   whether they are :awake? meanwhile.

   This ns answers questions. Choosing a bed is sim.think's, sleeping is sim.job's :sleep,
   and who has run out of rest is watched by sim.simulation."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.rooms    :as rooms]))

(set! *warn-on-reflection* true)

(defn level
  "How rested `pawn` is, 0..1. One without the need reads as fresh."
  ^double [pawn]
  (double (get-in pawn [:needs :rest] 1.0)))

(defn tired?
  "Would `pawn` go to sleep now? After dark the bar is higher."
  [world pawn]
  (let [need (defs/need :rest)
        bar  (or (when (calendar/night? world) (:seek-below-night need))
                 (:seek-below need)
                 0.0)]
    (< (level pawn) (double bar))))

(defn- lying-down?
  "Does `pawn`'s job have them on their back, awake or not (and not still walking to bed)?"
  [{{:keys [type phase]} :job}]
  (or (= :downed type) (and (= :sleep type) (= :asleep phase))))

(defn asleep? [pawn]
  (and (lying-down? pawn) (not (:awake? (:job pawn)))))

(defn bed-of
  "The id of the bed `pawn` is lying in, asleep or not; nil anywhere else."
  [pawn]
  (when (lying-down? pawn) (:bed-id (:job pawn))))

(defn bedridden?
  "Should others bring `pawn` their food? The downed cannot fetch it, and the wounded in a
   bed should not."
  [pawn]
  (or (health/downed? pawn)
      (boolean (and (bed-of pawn) (health/wounded? pawn)))))

(defn bed?
  "Is `e` a finished building one can sleep in?"
  [e]
  (boolean (and e (entity/built? e) (:sleep-quality (defs/thing (:def e))))))

(defn quality
  "How good a sleep `bed` gives; nil is the bare ground."
  ^double [bed]
  (double (if bed
            (:sleep-quality (defs/thing (:def bed)) 1.0)
            (defs/rule :ground-sleep))))

(defn after-rare-tick
  "`pawn` after one more rare tick lying in `bed` (nil: on the bare ground): their :rest,
   and whether they are now :awake?. Only sleep gives rest. It ends when they are fresh;
   somebody lying awake dozes off once they are not."
  [pawn bed]
  (let [need    (defs/need :rest)
        asleep? (asleep? pawn)
        rest    (if asleep?
                  (min 1.0 (+ (level pawn) (* (quality bed) (double (:refill need 0.0)))))
                  (level pawn))]
    {:rest   rest
     :awake? (>= (double rest) (if asleep? 1.0 (double (:seek-below-night need 0.0))))}))

(defn to-feed?
  "Is `pawn` hungry, with nobody but others to feed them?"
  [pawn]
  (and (bedridden? pawn)
       (<= (double (get-in pawn [:needs :food] 1.0))
           (double (or (:feed-below (defs/need :food)) 0.0)))))

(defn others-need-care?
  "Does anybody but `pawn` have a wound to dress, or wait to be fed?"
  [world pawn]
  (boolean (some #(and (not= (:id %) (:id pawn))
                       (or (health/needs-tending? %) (to-feed? %)))
                 (entity/pawns world))))

(defn keeps-to-bed?
  "Should the wounded `pawn`, lying in `bed` (nil: on the ground), stay down? Yes until
   every wound is dressed. Then, if this is a real bed, until they have healed, unless
   somebody else needs care: that may have to be them."
  [world pawn bed]
  (or (health/needs-tending? pawn)
      (boolean (and bed (health/wounded? pawn) (not (others-need-care? world pawn))))))

(def ^:const ^:private open-air
  "This many cells under the sky make a room feel like the outdoors."
  300)

(defn outside?
  "Does somebody lying on `cell` sleep outside? The room decides, not the roof overhead: it
   has 300 cells under the open sky, or it reaches the map's edge with half its cells open.
   So a small walled yard is not outside, and a lone roof in a field is no shelter."
  [world [x y]]
  (let [index (rooms/for-world world)
        id    (rooms/room-at index x y)
        {:keys [cell-count touches-edge?]} (rooms/room index id)]
    (cond
      (nil? cell-count)                                (not (roof/roofed? world x y))   ; a doorway
      (and (not touches-edge?) (< cell-count open-air)) false
      :else
      (let [{:keys [width height]} (:grid world)
            open (count (take open-air
                              (for [cy (range height), cx (range width)
                                    :when (and (= id (rooms/room-at index cx cy))
                                               (not (roof/roofed? world cx cy)))]
                                cx)))]
        (or (= open open-air)
            (and touches-edge? (>= (* 2 open) (long cell-count))))))))

(defn- roll
  "A seeded 0..1 for `pawn` at this tick, its own stream per `salt`."
  ^double [world pawn salt]
  (first (rng/next-double (rng/derive-seed (:rng-seed world 0) (:clock world 0)
                                           (:id pawn) (hash salt)))))

(defn night-from
  "Lying down now, the tick from which `pawn` will remember it as a night: one to four hours
   on. A shorter rest is only a nap."
  ^long [world pawn]
  (+ (long (:clock world 0))
     (long (* calendar/ticks-per-hour (+ 1.0 (* 3.0 (roll world pawn :night)))))))

(defn- collapse-chance
  "The chance per rare tick that somebody `spent` ticks without any rest left falls asleep.
   None for the first 500; about five hours on average."
  ^double [^long spent]
  (cond (<= spent 500)  0.0
        (< spent 7500)  (/ 1.0 60)
        (< spent 15000) (/ 1.0 30)
        (< spent 22500) (/ 1.0 20)
        :else           (/ 1.0 15)))

(defn collapses?
  "Does `pawn`, whose rest ran out at tick :spent-since, fall asleep on the spot in this
   rare tick? Not on the way to bed, nor in somebody's arms."
  [world {:keys [spent-since job carried-by] :as pawn}]
  (boolean (and spent-since
                (not (asleep? pawn))
                (not= :sleep (:type job))
                (not carried-by)
                (< (roll world pawn :collapse)
                   (collapse-chance (- (long (:clock world 0)) (long spent-since)))))))

(def ^:const ^:private earshot 7)               ; cells
(def ^:const ^:private quiet-again 150)          ; ticks before the same sleeper is disturbed again

(defn- within-earshot? [[ax ay] [bx by]]
  (let [dx (- (long ax) (long bx))
        dy (- (long ay) (long by))]
    (<= (+ (* dx dx) (* dy dy)) (* (long earshot) (long earshot)))))

(defn disturbed-by
  "Those of `sleepers` (pawn ids) that `walker`'s footsteps disturb: near, in the same room,
   and not just disturbed already."
  [world walker sleepers]
  (let [index   (rooms/for-world world)
        room-of (fn [{[x y] :pos}] (rooms/room-at index x y))
        clock   (long (:clock world 0))]
    (filter (fn [{:keys [pos disturbed-at] :as p}]
              (and pos
                   (within-earshot? pos (:pos walker))
                   (not (health/downed? p))
                   (or (nil? disturbed-at) (>= (- clock (long disturbed-at)) (long quiet-again)))
                   (= (room-of p) (room-of walker))))
            (map #(entity/entity world %) sleepers))))
