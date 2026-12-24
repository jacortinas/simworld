(ns sim.rest
  "Sleep: who is tired, who is asleep, and what happens when rest runs out.

   Three rules make the day:
     - Tired by day, or just not fresh after dark, a colonist goes to a free bed.
     - With no free bed they work on until their rest is gone, then lie down where they
       stand. Beds are what buys a colony its evenings.
     - The place decides the sleep. A bed's :sleep-quality is both how fast one rests
       and how rested one can get; the bare ground is worse at both.

   The wounded lie down too, to be treated and then to heal (`keeps-to-bed?`).

   This ns answers questions and owns the moment rest runs out. Choosing a bed is
   sim.think's, sleeping is sim.job's :sleep."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.log      :as log]
   [sim.research :as research]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(defn level
  "How rested `pawn` is, 0..1. One without the need reads as fresh."
  ^double [pawn]
  (double (get-in pawn [:needs :rest] 1.0)))

(defn tired?
  "Would `pawn` go to bed now if there were one? After dark the bar is higher."
  [world pawn]
  (let [need (defs/need :rest)
        bar  (or (when (calendar/night? world) (:seek-below-night need))
                 (:seek-below need)
                 0.0)]
    (< (level pawn) (double bar))))

(defn exhausted? [pawn] (<= (level pawn) 0.0))

(defn- sleep-job? [pawn] (= :sleep (:type (:job pawn))))

(defn asleep?
  "Is `pawn` lying down asleep (not still walking to bed)?"
  [pawn]
  (and (sleep-job? pawn) (= :asleep (:phase (:job pawn)))))

(defn bed-of
  "The id of the bed `pawn` is lying in, asleep or downed; nil anywhere else."
  [pawn]
  (let [{:keys [type phase bed-id]} (:job pawn)]
    (when (or (= :downed type) (and (= :sleep type) (= :asleep phase)))
      bed-id)))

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
  "`pawn`'s rest after one more rare tick asleep at quality `q`. Needs decay for sleepers
   too, so that is given back on top."
  ^double [pawn q]
  (min 1.0 (+ (level pawn)
              (defs/need-decay :rest)
              (* (double q) (double (:refill (defs/need :rest) 0.0))))))

(defn rested?
  "Has a sleeper at quality `q` had all the rest that place can give?"
  [rest-level q]
  (>= (double rest-level) (min 1.0 (double q))))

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

(defn- run-out
  "`pawn` drops what they were doing. The think-tree's exhausted reflex puts them to
   sleep the same tick, and the colony learns from it (the :exhausted deed)."
  [world {:keys [id]}]
  (-> world
      (entity/drop-carried id)
      (entity/update-entity id assoc :job nil)
      (research/count-deed :exhausted id)
      (log/append {:type :rest/ran-out :pawn id})))

(defn- saving-a-life?
  "Is `pawn` at the side of somebody who would bleed to death?"
  [world {:keys [job]}]
  (and (= :tend (:type job))
       (health/bleeding-out? (entity/entity world (:patient-id job)))))

(defn run-out-system
  "Normal band, each pawn on its rare tick: interrupt whoever has no rest left. Before
   advance-jobs and redeliberate, like a mental break. The downed and the breaking are
   left alone: they are past working already. So is a doctor until their patient is out of
   danger."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    ;; over the ids, not the pawns: only 1 in 125 is due, so only those are looked up
    (reduce (fn [w id]
              (if-let [pawn (when (schedule/due? clock interval id) (entity/entity w id))]
                (if (and (exhausted? pawn)
                         (not (sleep-job? pawn))
                         (not (:mental-state pawn))
                         (not (health/downed? pawn))
                         (not (saving-a-life? w pawn)))
                  (run-out w pawn)
                  w)
                w))
            world
            (get-in world [:kinds :pawn]))))
