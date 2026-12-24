(ns sim.mental
  "Mental breaks (RimWorld's elastic-failure beat): when a pawn's mood sits at or
   below a threshold it RISKS a break -- a state that interrupts its work and makes
   it loiter aimlessly until it recovers. A break is a seeded probability roll on
   the rare band (the 'mood has been low for a while' model), so same-seed runs
   break identically.

   Two halves. This ns owns the TRIGGER + TIMER: a rare-throttled system that starts
   a break, counts it down, and ends it. The BEHAVIOR rides the think-tree's
   reserved reflex slot (sim.think): the in-mental-break? reflex routes a breaking
   pawn to aimless wandering, ABOVE even eating, so the break preempts all work.

   The break state is plain pawn data (:mental-state {:id :rare-left}), so it saves
   for free and the inspect pane reads it. Release is automatic: clearing the flag
   ends the break, and the pawn re-deliberates normally."
  (:require
   [sim.entity   :as entity]
   [sim.letters  :as letters]
   [sim.log      :as log]
   [sim.mood     :as mood]
   [sim.health   :as health]
   [sim.rng      :as rng]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(def ^:const break-threshold
  "Mood at/below which a pawn risks a break. With hunger as the only mood driver
   today this fires for a starving pawn; more drivers (rest, memory thoughts) will
   make breaks more common and organic without touching this system."
  0.30)

(def ^:const break-chance
  "Per-rare-tick probability a sub-threshold pawn breaks (~one roll / 4.2s), so a
   sustained low mood breaks after a while, not instantly."
  0.04)

(def breaks
  "Break-state catalog: a code registry (like sim.mood/situational); promote to a
   mental-breaks.edn def when there are enough to mod. Each {:id :label
   :duration-rare}, duration in rare ticks (~4.2s each)."
  [{:id :sad-wander :label "Sad wandering" :duration-rare 6}])

(defn break-def
  "The break-state spec for `id`, or nil."
  [id]
  (first (filter #(= id (:id %)) breaks)))

(defn mood-band
  "Coarse display bucket for a 0..1 mood: :breaking (at or under
   break-threshold, so a break is possible right now), :low, :content, :happy.
   The ONE mapping from a mood number to a bucket, so the colonist bar and any
   future mood UI can never disagree about when a colonist looks to be in
   trouble.

   It lives HERE rather than in sim.mood because :breaking is keyed off
   break-threshold, which this ns owns; putting it in sim.mood would need a
   require back into sim.mental and cycle the graph (sim.mental -> sim.mood is
   the existing direction)."
  [m]
  (let [m (double m)]
    (cond
      (<= m (double break-threshold)) :breaking
      (< m 0.45)                      :low
      (< m 0.75)                      :content
      :else                           :happy)))

(defn pick-break
  "Which break a pawn suffers. MVP: always sad-wander (severity tiers arrive with
   more break types). Pure; takes the pawn for future trait/severity branching."
  [_pawn]
  (first breaks))

(defn break-label
  "Display label for `pawn`'s current mental break, or nil if it is not breaking.
   The read the inspect pane uses so the player sees the breakdown."
  [pawn]
  (some-> (:id (:mental-state pawn)) break-def :label))

(defn should-break?
  "Pure + deterministic: does `pawn` break THIS due tick? True iff its mood is at or
   below the threshold AND a seeded roll lands under break-chance. The roll is keyed
   on (world seed, clock, pawn id), so it is reproducible and independent of
   iteration order (the determinism the parallel path needs; see sim.rng)."
  [world pawn]
  (and (<= (mood/mood world pawn) (double break-threshold))
       (< (double (first (rng/next-double
                          (rng/derive-seed (:rng-seed world 0) (:clock world 0) (:id pawn)))))
          (double break-chance))))

(defn start-break
  "Pure: put `pawn` into mental break `break`. Drops any carried item where it
   stands (a clean interrupt: a haul/deliver in flight is abandoned, not orphaned),
   clears the job, sets :mental-state, and logs the start. The cleared job releases
   any reservation automatically (reservations are derived)."
  [world pawn break]
  (let [pid (:id pawn)]
    (-> world
        (entity/drop-carried pid)
        (entity/update-entity pid assoc
                              :mental-state {:id (:id break) :rare-left (:duration-rare break)}
                              :job nil
                              :idle-until nil)
        (letters/post {:def :mental-break :subject (:name pawn) :targets [pid]})
        (log/append {:type :mental/break-start :pawn pid :break (:id break)}))))

(defn- tick-break
  "Pure: count pawn `pid`'s active break down by one due tick; when it expires, clear
   the flag, leave a `:catharsis` memory thought (a relief that lifts mood for a
   while, so the pawn does not immediately re-break), and log the recovery. The pawn
   then re-deliberates normally. Being downed ends a break at once."
  [world pid]
  (let [pawn (entity/entity world pid)
        left (dec (long (:rare-left (:mental-state pawn) 0)))]
    (if (and (pos? left) (not (health/downed? pawn)))
      (entity/update-entity world pid assoc-in [:mental-state :rare-left] left)
      (-> world
          (entity/update-entity pid (fn [p]
                                      (-> p
                                          (dissoc :mental-state)
                                          (assoc :thoughts (mood/add-thought (:thoughts p) :catharsis)))))
          (log/append {:type :mental/break-end :pawn pid})))))

(defn mental-break-system
  "Normal + sub-throttled (rare): per DUE pawn, count down an active break or roll a
   new one when mood is low. Registered BEFORE advance-jobs/redeliberate so a break
   started this tick clears the job and the reflex routes the pawn into wandering the
   SAME tick. Threads world (seeded RNG), like redeliberate-idle-system."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w stale]
              (let [id (:id stale)]
                (if (schedule/due? clock interval id)
                  (let [pawn (entity/entity w id)]
                    (cond
                      (nil? pawn)            w
                      (:mental-state pawn)   (tick-break w id)
                      (health/lying? pawn)   w          ; nor does anybody off their feet
                      (should-break? w pawn) (start-break w pawn (pick-break pawn))
                      :else                  w))
                  w)))
            world
            (entity/pawns world))))
