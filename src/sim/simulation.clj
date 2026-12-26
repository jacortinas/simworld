(ns sim.simulation
  "The per-tick world transformation.

   `tick` is a PURE function: (tick world) -> new-world. It advances the clock
   then runs the staggered scheduler (sim.schedule), which dispatches the
   registered band systems. Most things do NOT run every tick — only :normal
   systems do; :rare/:long work runs over the staggered bucket due this tick."
  (:require
   [sim.ai         :as ai]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.door       :as door]
   [sim.entity     :as entity]
   [sim.events     :as events]
   [sim.finds]                       ; what is in a crate: registers its event
   [sim.flora      :as flora]
   [sim.health     :as health]
   [sim.job        :as job]
   [sim.letters    :as letters]
   [sim.log        :as log]
   [sim.mental     :as mental]
   [sim.mood       :as mood]
   [sim.research   :as research]
   [sim.rest       :as rest]
   [sim.roof-collapse :as roof-collapse]
   [sim.schedule   :as schedule]
   [sim.skill      :as skill]
   [sim.storyteller :as storyteller]
   [sim.store      :as store]
   [sim.think      :as think]
   [sim.tick-delta :as tick-delta]
   [sim.trigger    :as trigger]))

(set! *warn-on-reflection* true)

(defn advance-clock [world] (update world :clock inc))

;; ---------------------------------------------------------------------------
;; Systems. Each: (world due-entities) -> world. :normal systems get nil due
;; and select their own targets; :rare/:long get the due bucket's entities.
;; ---------------------------------------------------------------------------

(defn process-events-system
  "Normal: drain and apply the event queue."
  [world _due]
  (let [[evs world'] (events/drain world)]
    (events/apply-events world' evs)))

(defn- need-loss
  "What `pawn` loses of need `k`, now at `level`, in one rare tick. The rate is content
   (resources/defs/needs.edn); the malnourished get hungry faster. Nobody tires asleep, and
   boredom also waits out a mental break."
  ^double [pawn k level]
  (if (or (and (= :rest k) (rest/asleep? pawn))
          (and (= :recreation k) (or (rest/asleep? pawn) (:mental-state pawn))))
    0.0
    (cond-> (defs/need-decay k level)
      (= :food k) (* (health/hunger-factor pawn)))))

(defn- decay-needs-map
  "`pawn`'s `needs` after one more rare tick. Pure needs-map -> needs-map."
  [pawn needs]
  (reduce-kv
   (fn [m k v] (assoc m k (max 0.0 (- (double v) (need-loss pawn k v)))))
   {} needs))

(defn decay-needs-system
  "Normal + sub-throttled: decay each pawn's needs on its staggered rare tick.
   Expressed COLUMNARLY (sim.store): read the :needs column over pawns, decay the
   due ones into a {id needs'} map, then bulk-write it back in one pass. Behavior
   is identical to the old per-pawn update-entity reduce -- needs decay is
   independent per pawn, so the columnar gather/scatter commutes -- but the hot
   path now speaks columns, ready for an array-backed :needs to slide in behind
   sim.store with no change here."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))
        decayed  (store/reduce-column
                  world :pawn :needs
                  (fn [m id needs]
                    (if (schedule/due? clock interval id)
                      (assoc m id (decay-needs-map (entity/entity world id) needs))
                      m))
                  {})]
    (store/assoc-column world :needs decayed)))

(defn age-thoughts-system
  "Normal + sub-throttled (rare): age each due pawn's memory thoughts by the rare
   interval, dropping any that expired (sim.mood/age-thoughts). Mirrors decay-needs'
   cadence; only pawns that actually carry a thought do any work."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w stale]
              (let [id (:id stale)]
                (if (schedule/due? clock interval id)
                  (let [pawn (entity/entity w id)]
                    (if (seq (:thoughts pawn))
                      (entity/update-entity w id assoc :thoughts (mood/age-thoughts pawn interval))
                      w))
                  w)))
            world
            (entity/pawns world))))

(defn mood-system
  "Normal + sub-throttled (rare): each due pawn's mood takes a step toward what their life
   is worth to them now (sim.mood/drift). In sleep it stays as it is."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w id]
              (if-let [pawn (when (schedule/due? clock interval id) (entity/entity w id))]
                (entity/update-entity w id assoc :mood
                                      (if (rest/asleep? pawn) (mood/mood w pawn) (mood/drift w pawn)))
                w))
            world
            (get-in world [:kinds :pawn]))))

(defn collapse-system
  "Normal + sub-throttled (rare): watch whoever has no rest left. When their luck runs out
   (sim.rest/collapses?) they drop what they hold and fall asleep right there, even with a
   bed next to them; it ends a mental break too (sim.mental). Somebody downed simply falls
   asleep where they lie."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    ;; over the ids, not the pawns: only 1 in 125 is due, so only those are looked up
    (reduce (fn [w id]
              (if-let [pawn (when (schedule/due? clock interval id) (entity/entity w id))]
                (cond
                  (pos? (rest/level pawn))
                  (cond-> w (:spent-since pawn) (entity/update-entity id dissoc :spent-since))

                  (nil? (:spent-since pawn))
                  (entity/update-entity w id assoc :spent-since clock)

                  (not (rest/collapses? w pawn)) w

                  (= :downed (:type (:job pawn)))
                  (entity/update-entity w id assoc-in [:job :awake?] false)

                  :else
                  (-> (entity/drop-carried w id)
                      (job/assign id (job/sleep nil))
                      (log/append {:type :rest/collapsed :pawn id})))
                w))
            world
            (get-in world [:kinds :pawn]))))

(defn fade-skills-system
  "Normal + sub-throttled (rare): high skills fade a little (sim.skill/fade). A pawn's
   first due after midnight starts its new day of learning."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))
        days     (/ (double interval) (double calendar/ticks-per-day))
        midnight (long (calendar/tick-of 0 0))
        new-day? (< (mod (- clock midnight) (long calendar/ticks-per-day)) interval)
        faded    (store/reduce-column
                  world :pawn :skills
                  (fn [m id skills]
                    (if (schedule/due? clock interval id)
                      (let [skills' (skill/fade skills days new-day?)]
                        (if (identical? skills skills') m (assoc m id skills')))
                      m))
                  {})]
    (store/assoc-column world :skills faded)))

(defn advance-jobs-system
  "Normal: every pawn advances its job for one tick. Each pawn's advance PROPOSES
   a delta (sim.tick-delta); reconcile applies them ascending-by-id into the
   threaded world, so the result is bit-identical to the old per-pawn
   world-threading reduce while each per-pawn step is now snapshot-pure (the seam
   the future parallel tick needs: fan out advance-job-delta, reconcile the deltas)."
  [world _due]
  (tick-delta/reconcile world ai/advance-job-delta))

(def ^:const ^:private noisy-step 12)

(defn footsteps-system
  "Normal: every 12th cell somebody walks makes a noise, and spoils the sleep of those near
   enough to hear it. It does not wake them. Runs right after the jobs, so a walker whose
   step has not gone on for a whole tick is one who entered a new cell this tick."
  [world _due]
  (let [sleepers (delay (mapv :id (filter rest/asleep? (entity/pawns world))))]
    (store/reduce-column
     world :pawn :steps
     (fn [w id steps]
       (if-let [walker (when (zero? (rem (long steps) (long noisy-step)))
                         (entity/entity w id))]
         (let [elapsed (:elapsed (:move walker))]
           (if (and elapsed (< (double elapsed) 1.0))  ; what the last step left over, at most
             (reduce (fn [w sleeper]
                       (entity/update-entity w (:id sleeper) assoc
                                             :disturbed-at (:clock w)
                                             :thoughts (mood/add-thought (:thoughts sleeper)
                                                                         :disturbed-sleep)))
                     w
                     (rest/disturbed-by w walker @sleepers))
             w))
         w))
     world)))

(defn redeliberate-idle-system
  "Normal band: every pawn with no job, unless it is standing about for a while
   (ai/idle?), picks one. This runs after advance-jobs, so a pawn whose job ended this
   tick has the next one at the end of it.

   The O(pawns) deliberation context (who claims what, who needs a doctor) is built
   ONCE, by the first pawn that deliberates this tick, then carried forward with
   each new claim folded in: rebuilding it per pawn would make this pass quadratic in
   colony size. Later pawns still see earlier pawns' same-tick claims, so the choices
   are identical."
  [world _due]
  (first
   (reduce (fn [[w ctx :as acc] pawn]
             (if (ai/idle? w pawn)
               (let [ctx (or ctx (think/context w))
                     w'  (ai/redeliberate w pawn ctx)]
                 [w' (think/note-assigned ctx (entity/entity w' (:id pawn)))])
               acc))
           [world nil]
           (entity/pawns world))))

(def ^:const ^:private sees-to 12)   ; cells

(defn- witnessed?
  "Did `pawn` see what happened at `at`: awake, and near enough? Walls are not considered."
  [pawn at]
  (let [[x y] (:pos pawn) [ax ay] at]
    (boolean (and x ax
                  (not (rest/asleep? pawn))
                  (let [dx (- (long x) (long ax)) dy (- (long y) (long ay))]
                    (<= (+ (* dx dx) (* dy dy)) (* sees-to sees-to)))))))

(defmethod events/handle :pawn-died
  [world {:keys [name at cause]}]
  ;; Colony-wide grief: every remaining colonist remembers it, those who saw it worse
  ;; than those who heard. Registered HERE (not in sim.health) so health stays below sim.mood
  ;; in the require graph; Phase 4's social fallout becomes another consumer of
  ;; the same event. The death letter posts here too, same reasoning: the event
  ;; already carries the name (the pawn entity is gone, only its corpse item
  ;; remains), and letters stay a consumer, not a health dependency.
  (-> (reduce (fn [w p]
                (entity/update-entity w (:id p) update :thoughts mood/add-thought
                                      (if (witnessed? p at) :witnessed-death :colonist-died)))
              world
              (entity/pawns world))
      (letters/post {:def     (if (= :malnutrition cause) :colonist-starved :colonist-died)
                     :subject name
                     :targets (when at [at])})))

(defn spoil-system
  "Long-band system: food that has been kept too long is thrown out. A stack in somebody's
   hands goes once it is put down."
  [{:keys [clock] :as world} due]
  (reduce (fn [w {:keys [id pos spoils-at material count]}]
            (if (and pos spoils-at (<= (long spoils-at) (long clock)))
              (-> (entity/remove-entity w id)
                  (log/append {:type :item/spoiled :item id :material material :count count :at pos}))
              w))
          world
          due))

;; ---------------------------------------------------------------------------
;; Registration. Idempotent across reloads (register-system! replaces by name).
;; Order within :normal: events -> decay -> age-thoughts -> fade-skills -> mood ->
;; mental-break -> collapse -> health -> give-up-waiting -> advance-jobs -> footsteps -> research -> tick-doors ->
;; roof-collapse -> trigger -> redeliberate, so needs decay, memory thoughts age and mood
;; drifts before any decision. mental-break runs BEFORE advance-jobs/redeliberate so a break
;; started this tick clears the pawn's job and the in-mental-break? reflex routes it
;; into wandering the SAME tick (no idle gap); collapse (rest is gone) does the same with
;; sleep. research runs AFTER advance-jobs, so the tick that puts in the last point is the
;; tick that finishes the node. tick-doors runs AFTER advance-jobs so a
;; pawn that stalls at a closed door THIS tick is seen as waiting THIS tick and the
;; door starts opening at once. roof-collapse runs AFTER advance-jobs so a cell mined
;; out THIS tick (a removed holder) is seen by the support check; it self-throttles
;; to every 30 ticks, so it costs nothing on the other ticks. (Registration order = run order; a hot reload appends
;; a NEW system name at the end, so a system-order change needs a fresh start.)
;;
;; The :rare band carries the growing of plants (trees are :ticker-type :rare): only
;; the rare bucket firing this tick grows. New ones come up in refill, on the normal band
;; but once an hour. The :long band, where items live, is where food spoils.
;; ---------------------------------------------------------------------------

;; storyteller runs BEFORE process-events so a beat enqueued at its check tick
;; is executed by the SAME tick's drain (no one-tick latency); it self-throttles
;; to every 600 ticks, so it costs one mod check otherwise.
(schedule/register-system! :normal ::storyteller    storyteller/storyteller-system)
(schedule/register-system! :normal ::process-events process-events-system)
(schedule/register-system! :normal ::decay-needs    decay-needs-system)
(schedule/register-system! :normal ::age-thoughts   age-thoughts-system)
(schedule/register-system! :normal ::fade-skills    fade-skills-system)
(schedule/register-system! :normal ::mood           mood-system)
(schedule/register-system! :normal ::mental-break   mental/mental-break-system)
(schedule/register-system! :normal ::collapse       collapse-system)
;; health runs BEFORE advance-jobs: a pawn that bleeds out or goes down this
;; tick is dead/interrupted before it can take another work tick.
(schedule/register-system! :normal ::health         health/health-system)
(schedule/register-system! :normal ::give-up-waiting think/give-up-waiting-system)
(schedule/register-system! :normal ::advance-jobs   advance-jobs-system)
(schedule/register-system! :normal ::footsteps      footsteps-system)
(schedule/register-system! :normal ::research       research/research-system)
(schedule/register-system! :normal ::tick-doors     door/tick-doors-system)
(schedule/register-system! :normal ::roof-collapse  roof-collapse/roof-collapse-system)
;; trigger runs AFTER advance-jobs and roof-collapse, so what was dug open this tick has its
;; contents this tick, and BEFORE redeliberate, so nobody plans with a map that is about to
;; change.
(schedule/register-system! :normal ::trigger        trigger/trigger-system)
(schedule/register-system! :normal ::redeliberate   redeliberate-idle-system)
(schedule/register-system! :normal ::refill         flora/refill-system)
(schedule/register-system! :rare   ::grow           flora/grow-system)
(schedule/register-system! :rare   ::frost          flora/frost-system)
(schedule/register-system! :long   ::spoil          spoil-system)

;; ---------------------------------------------------------------------------

(defn tick
  "Advance the world one fixed-timestep tick: bump the clock, then run the
   staggered scheduler over the registered systems."
  [world]
  (-> world advance-clock schedule/run))
