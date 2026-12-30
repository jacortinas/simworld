(ns breakdowns.breakdowns
  "Mental breaks: somebody whose mood stays low long enough stops working and wanders off
   until they have pulled themselves together. RimWorld's rules and numbers, per day.

   Every colonist has a LINE (35% before traits); under 4/7 of it they are in deep trouble,
   under 1/7 in the deepest. A breakdown takes three things: about an hour under a line
   without a pause, a while since the last one, and bad luck, worse the deeper they are.

   Two halves. WHEN: a rare-throttled system that counts, starts a break and ends it. And WHAT they
   do meanwhile: a state (point :think/state) that has them wander, above work and even above eating.

   All of it is plain pawn data, so it saves for free:
     :mental-state {:id :age}     while it lasts, :age in ticks
     :low-for      {depth ticks}  how long mood has been under each line it is under now
     :calm-left    ticks          waking time before the next one can start"
  (:require
   [sim.calendar :as calendar]
   [sim.entity   :as entity]
   [sim.letters  :as letters]
   [sim.log      :as log]
   [sim.health   :as health]
   [sim.mood     :as mood]
   [sim.plug     :as plug]
   [sim.job      :as job]
   [sim.record   :as record]
   [sim.rest     :as rest]
   [sim.rng      :as rng]
   [sim.schedule :as schedule]
   [sim.stats    :as stats]
   [sim.think    :as think]))

(set! *warn-on-reflection* true)

(def ^:const ^:private rare (long (:rare schedule/bands)))

(def depths
  "How deep a mood can sink, deepest first: under which share of the colonist's line it
   is, and how many days somebody there holds out on average. Each depth is meant to have
   breakdowns of its own; until there are more kinds, every one gives the same."
  [{:id :extreme :share (/ 1.0 7.0) :mean-days 0.5}
   {:id :major   :share (/ 4.0 7.0) :mean-days 0.8}
   {:id :minor   :share 1.0         :mean-days 4.0}])

(def ^:const ^:private low-before-break 1000)   ; ticks under a line before it can happen
(def ^:const ^:private calm-after       7500)   ; waking ticks after one before the next

(def breaks
  "Break-state catalog: a code registry (like sim.mood/situational); promote to a
   mental-breaks.edn def when there are enough to mod. In ticks: a break lasts at least
   :min-ticks, then :mean-more on average, and never over :max-ticks."
  [{:id :sad-wander :label "Sad wandering"
    :min-ticks 20000 :mean-more 5000 :max-ticks 30000}])

(defn break-def
  "The break-state spec for `id`, or nil."
  [id]
  (first (filter #(= id (:id %)) breaks)))

(defn break-line
  "The mood under which `pawn` risks a breakdown. Traits move it."
  ^double [pawn]
  (stats/stat pawn :mental-break-threshold))

(defn- under?
  "Is mood `m` as low as this one of the `depths`, for somebody with this break `line`?"
  [m line depth]
  (< (double m) (* (double line) (double (:share depth)))))

(defn- depths-under
  "The `depths` that `pawn`'s mood is under now, deepest first."
  [world pawn]
  (let [m (mood/mood world pawn) line (break-line pawn)]
    (filterv #(under? m line %) depths)))

(defn break-risk
  "How deep `pawn` has sunk: :extreme, :major or :minor. Nil above their line, and once
   they are breaking down already."
  [world pawn]
  (when-not (:mental-state pawn)
    (let [m (mood/mood world pawn) line (break-line pawn)]
      (some #(when (under? m line %) (:id %)) depths))))

(defn mood-band
  "Coarse display bucket for `pawn`'s mood `m`: :breaking (under their line, so a break is
   possible), :low (not far above it), :content, :happy. The ONE mapping from a mood to a
   bucket, so no two parts of the UI can disagree about who is in trouble."
  [pawn m]
  (let [m (double m) line (break-line pawn)]
    (cond
      (< m line)         :breaking
      (< m (+ line 0.1)) :low
      (< m 0.75)         :content
      :else              :happy)))

(defn pick-break
  "Which break a pawn suffers: there is one kind so far."
  [_pawn]
  (first breaks))

(defn break-label
  "Display label for `pawn`'s current mental break, or nil if it is not breaking.
   The read the inspect pane uses so the player sees the breakdown."
  [pawn]
  (some-> (:id (:mental-state pawn)) break-def :label))

(defn- strikes?
  "Does something that takes `mean-ticks` on average happen in this rare tick? Seeded by
   the world, the clock, the pawn and a `salt`, so it does not depend on who is asked first."
  [world pawn mean-ticks salt]
  (< (double (first (rng/next-double
                     (rng/for-game world (:clock world 0) (:id pawn) salt))))
     (/ (double rare) (double mean-ticks))))

(defn- low-long-enough
  "The deepest of `depths` that `pawn`'s mood has been under for long enough, or nil."
  [pawn]
  (first (filter #(< low-before-break (long (get-in pawn [:low-for (:id %)] 0))) depths)))

(defn should-break?
  "Pure + deterministic: does `pawn` break THIS due tick? Never while calm lasts or they
   are off their feet or asleep."
  [world pawn]
  (boolean
   (when-let [depth (and (not (pos? (long (:calm-left pawn 0))))
                         (not (health/downed? pawn))
                         (not (rest/asleep? pawn))
                         (low-long-enough pawn))]
     (strikes? world pawn (* (double (:mean-days depth)) (double calendar/ticks-per-day)) 0xB4EA))))

(defn start-break
  "Pure: put `pawn` into mental break `break`. Drops any carried item where it
   stands (a clean interrupt: a haul/deliver in flight is abandoned, not orphaned),
   clears the job, sets :mental-state, writes down what weighed most on them, and logs the start.
   The cleared job releases any reservation automatically (reservations are derived)."
  [world pawn break]
  (let [pid          (:id pawn)
        burdens      (mood/burdens world pawn)
        [world fact] (record/note world {:kind    :breakdown :who pid :reasons (mapv :label burdens)
                                         :because (mapcat #(mood/because-of world pawn %) burdens)})]
    (-> world
        (job/interrupt pid)
        (entity/update-entity pid assoc :mental-state {:id (:id break) :age 0})
        (letters/post {:def :mental-break :subject (:name pawn) :targets [pid] :fact fact})
        (log/append {:type :mental/break-start :pawn pid :break (:id break)}))))

(defn- end-break
  "Pure: `pawn` is themselves again, relieved (a `:catharsis` memory) and calm for a while.
   They put down what they hold, stop wandering and choose anew, once they have stood about for as
   long as they meant to. Unless they are lying down: then they stay there."
  [world {:keys [id idle-until] :as pawn}]
  (-> (if (health/lying? pawn) world (job/interrupt world id {:idle-until idle-until}))
      (entity/update-entity id #(-> %
                                    (dissoc :mental-state)
                                    (assoc :calm-left calm-after)
                                    (update :thoughts mood/add-thought :catharsis)))
      (log/append {:type :mental/break-end :pawn id})))

(defn- tick-break
  "Pure: `pawn`'s break is one rare tick older. It ends when they fall or fall asleep, by
   itself some time after its :min-ticks, or at its :max-ticks."
  [world pawn]
  (let [{:keys [id age]} (:mental-state pawn)
        {:keys [min-ticks mean-more max-ticks]} (break-def id)
        age (+ (long (or age 0)) rare)]
    (if (or (health/downed? pawn)
            (rest/asleep? pawn)
            (>= age (long max-ticks))
            (and (>= age (long min-ticks)) (strikes? world pawn mean-more 0xCA1A)))
      (end-break world pawn)
      (entity/update-entity world (:id pawn) assoc-in [:mental-state :age] age))))

(defn- wear
  "`pawn` one rare tick on: longer under each line their mood is below, and less calm left
   if they are awake to use it up."
  [world pawn]
  (let [low  (into {}
                   (map (fn [{:keys [id]}] [id (+ (long (get-in pawn [:low-for id] 0)) rare)]))
                   (depths-under world pawn))
        calm (cond-> (long (:calm-left pawn 0)) (not (rest/asleep? pawn)) (- rare))]
    (cond-> (dissoc pawn :low-for :calm-left)
      (seq low)   (assoc :low-for low)
      (pos? calm) (assoc :calm-left calm))))

(defn mental-break-system
  "Normal + sub-throttled (rare): per DUE pawn, age an active break, or count how long
   mood has been low and maybe start one. Registered BEFORE advance-jobs/redeliberate so a
   break started this tick clears the job and the reflex routes the pawn into wandering the
   SAME tick. Threads world (seeded RNG), like redeliberate-idle-system."
  [world _due]
  (let [clock (long (:clock world))]
    (reduce (fn [w stale]
              (let [id   (:id stale)
                    pawn (when (schedule/due? clock rare id) (entity/entity w id))]
                (cond
                  (nil? pawn)          w
                  (:mental-state pawn) (tick-break w pawn)
                  :else (let [pawn (wear w pawn)
                              w    (entity/update-entity w id (constantly pawn))]
                          (if (should-break? w pawn)
                            (start-break w pawn (pick-break pawn))
                            w)))))
            world
            (entity/colonists world))))

;; --- what they do meanwhile ------------------------------------------------

(def ^:private breaking-point
  "Below how much of a need somebody in a mental break sees to it after all."
  {:food 0.05 :rest 0.15})

(defn- give-mental-break
  "Behavior while in a mental break: stroll about, from wherever they are, until the break is
   over. No work, and no food or sleep before they are close to dropping. Once asleep they are
   over it."
  [world pawn ctx]
  (let [out-of? (fn [k] (<= (double (get-in pawn [:needs k] 1.0)) (double (breaking-point k))))]
    (or (when (out-of? :food) (think/reflex :eat world pawn ctx))
        (when (out-of? :rest) (think/give-sleep world pawn ctx))
        (think/give-wander world pawn ctx (:pos pawn)))))

(plug/add-all! :person
  [{:id :mental-state :what "The breakdown they are in"}
   {:id :calm-left    :what "For how long they cannot break down again"}
   {:id :low-for      :what "For how long their mood has been under each line"}])

;; Before the jobs of the tick, so that whoever breaks down does no more work in it.
(plug/add! :tick/normal {:id :mental-break :order 70 :run mental-break-system})

;; Right after those who are down, and before any other state.
(plug/add! :think/state {:id :mental-break :order 20 :beside-themselves? true
                         :when (fn [_world pawn] (some? (:mental-state pawn))) :give give-mental-break})
