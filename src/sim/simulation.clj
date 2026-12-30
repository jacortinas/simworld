(ns sim.simulation
  "The per-tick world transformation.

   `tick` is a PURE function: (tick world) -> new-world. It advances the clock
   then runs the staggered scheduler (sim.schedule), which dispatches the
   band systems plugged in at :tick/normal, :tick/rare and :tick/long (sim.plug). Most things do NOT run every tick, only :normal
   systems do; :rare/:long work runs over the staggered bucket due this tick."
  (:require
   [sim.ai         :as ai]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.door       :as door]
   [sim.entity     :as entity]
   [sim.events     :as events]
   [sim.flora      :as flora]
   [sim.gloom]                           ; what a light has shown of the dark
   [sim.health     :as health]
   [sim.job        :as job]
   [sim.letters    :as letters]
   [sim.log        :as log]
   [sim.maps       :as maps]
   [sim.mental     :as mental]
   [sim.mood       :as mood]
   [sim.movement   :as movement]
   [sim.person]                      ; whose is what of a person
   [sim.plug       :as plug]
   [sim.record     :as record]
   [sim.research   :as research]
   [sim.rest       :as rest]
   [sim.roof-collapse :as roof-collapse]
   [sim.schedule   :as schedule]
   [sim.skill      :as skill]
   [sim.storyteller :as storyteller]
   [sim.store      :as store]
   [sim.systems]                     ; everything that plugs in from a file of its own
   [sim.terms      :as terms]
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
                  (-> (job/assign w id (job/sleep nil))
                      (record/noted {:kind :fell-asleep :who id})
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
        fading   (terms/value world :fading)
        faded    (store/reduce-column
                  world :pawn :skills
                  (fn [m id skills]
                    (if (schedule/due? clock interval id)
                      (let [skills' (skill/fade skills days new-day? fading)]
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

(defn- footsteps
  "Every 12th cell somebody walks makes a noise, and spoils the sleep of those near enough to
   hear it. It does not wake them."
  [world walkers]
  (let [sleepers (delay (mapv :id (filter rest/asleep? (entity/pawns world))))
        noisy?   (fn [{:keys [steps]}] (and steps (zero? (rem (long steps) (long noisy-step)))))]
    (reduce (fn [w walker]
              (reduce (fn [w sleeper]
                        (entity/update-entity w (:id sleeper) assoc
                                              :disturbed-at (:clock w)
                                              :thoughts (mood/add-thought (:thoughts sleeper)
                                                                          :disturbed-sleep)))
                      w
                      (rest/disturbed-by w walker @sleepers)))
            world
            (filter noisy? walkers))))

(plug/add! :step {:id :footsteps :order 10 :run footsteps})

(defn steps-system
  "Normal: what the steps begun in this tick lead to (point :step)."
  [world _due]
  (let [walkers (movement/walkers world)]
    (reduce (fn [w {:keys [run]}] (run w walkers)) world (plug/entries :step))))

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

;; Listeners, not a part of sim.health: that stays below sim.mood in the require graph.

(defn- grieve
  "Every colonist remembers the death of one of their own, those who saw it worse than those
   who heard."
  [world {:keys [at faction fact]}]
  (if faction
    world
    (reduce (fn [w p]
              (entity/update-entity w (:id p) update :thoughts mood/add-thought
                                    (if (witnessed? p at) :witnessed-death :colonist-died) fact))
            world
            (entity/colonists world))))

(defn- tell-of-death
  "A letter says who of the colony died, and how (sim.record.words). The event carries the name, for
   the pawn is gone."
  [world {:keys [name at cause faction fact]}]
  (if faction
    world
    (letters/post world {:def     (:death-letter (defs/hediff cause) :colonist-died)
                         :subject name
                         :targets (when at [at])
                         :fact    fact})))

(plug/add-all! :event
  [{:id :grief        :on :pawn-died :hear grieve}
   {:id :death-letter :on :pawn-died :hear tell-of-death}])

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
;; What the core does each tick, in :order. The numbers are spelled out, so that a system
;; elsewhere can put itself between two of them.
;; ---------------------------------------------------------------------------

(doseq [[order id run]
        [;; Before :events, so that what it decides on happens in the same tick.
         [10  :storyteller     storyteller/storyteller-system]
         [20  :events          process-events-system]
         ;; First how they are, then what they do about it.
         [30  :needs           decay-needs-system]
         [40  :thoughts        age-thoughts-system]
         [50  :skills          fade-skills-system]
         [60  :mood            mood-system]
         ;; Whoever breaks down, collapses, bleeds to death or goes down in this tick does no
         ;; more work in it, and :choose finds them something else at once.
         [70  :mental-break    mental/mental-break-system]
         [80  :collapse        collapse-system]
         [90  :health          health/health-system]
         [100 :give-up-waiting think/give-up-waiting-system]
         [110 :jobs            advance-jobs-system]
         ;; What this tick's work and walking lead to: a noise, a trail, a finished node, a door
         ;; that opens for whoever stopped at it, a roof whose last hold was dug away.
         [120 :steps           steps-system]
         [130 :research        research/research-system]
         [140 :doors           door/tick-doors-system]
         [150 :roof-collapse   roof-collapse/roof-collapse-system]
         ;; After all that opens a place, and before anybody plans with a map that is about to
         ;; change.
         [160 :triggers        trigger/trigger-system]
         [170 :choose          redeliberate-idle-system]
         [180 :new-plants      flora/refill-system]]]
  (plug/add! :tick/normal {:id id :order order :run run}))

;; Plants are of :ticker-type :rare, items of :ticker-type :long.
(plug/add-all! :tick/rare [{:id :grow  :run flora/grow-system}
                           {:id :frost :run flora/frost-system}])
(plug/add-all! :tick/long [{:id :spoil :run spoil-system}])
(plug/add! :catch-up {:id :spoil :order 20 :run (fn [world _missed] (spoil-system world (entity/items world)))})

;; ---------------------------------------------------------------------------

(defn- tick-each
  "The tick of a game with several maps: by their ids, whichever is in view."
  [world]
  (let [world (assoc world :home-map (maps/home world))
        now   (long (:clock world))]
    (-> (reduce (fn [w id]
                  (if (maps/live? w id)
                    (schedule/run (maps/awake (maps/view w id) (dec now)))
                    (maps/asleep w id)))
                world (maps/ids world))
        (maps/view (maps/here world)))))

(defn tick
  "Advance the world one fixed-timestep tick: bump the clock, then run the
   staggered scheduler over everything that is plugged in. If the game has several maps, each that is
   live has its turn, see sim.maps."
  [world]
  (let [world (advance-clock world)]
    (if (maps/several? world) (tick-each world) (schedule/run world))))
