(ns sim.think
  "The pawn think-tree: a DATA priority tree walked depth-first, first valid
   leaf wins (RimWorld's ThinkNode_Priority model). Nodes reference predicates
   and job-givers by KEYWORD, resolved through the `preds`/`givers` registries —
   so the tree's structure is inert data (EDN-ready, moddable later) while the
   behavior lives in code, exactly as RimWorld's XML references class names.

   `deliberate` is pure: (world, pawn) -> job-or-nil. A leaf JobGiver mints a
   job (pure data); `sim.ai/redeliberate` routes it through `sim.job/assign`.
   Adding a behavior = add a node + register one giver; the walker never changes."
  (:require
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.regions     :as regions]
   [sim.research    :as research]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.rng         :as rng]
   [sim.roof-plan   :as roof-plan]
   [sim.schedule    :as schedule]
   [sim.tile        :as tile]
   [sim.zone        :as zone]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Predicates — (world, pawn) -> boolean. Referenced by keyword from the tree.
;; ---------------------------------------------------------------------------

(defn- hungry?
  "True when the pawn's :food need is below the food def's :seek-below threshold
   (content, from resources/defs/needs.edn). Absent threshold -> never hungry."
  [_world pawn]
  (let [food      (double (get-in pawn [:needs :food] 1.0))
        threshold (double (or (:seek-below (defs/need :food)) 0.0))]
    (< food threshold)))

(defn- in-mental-break?
  "True when the pawn is in a mental break (sim.mental sets :mental-state). The
   reflex pred that lets a break preempt all work AND eating."
  [_world pawn]
  (some? (:mental-state pawn)))

(defn- downed?
  "True when the pawn cannot act (sim.health capacities under threshold). The
   topmost reflex: a downed pawn does not eat, work, or even break down."
  [_world pawn]
  (health/downed? pawn))

(declare pawn-priorities)

(defn- most-urgent?
  "Is work type `id` among those the pawn puts first? Only then does a life at stake in it
   come before their own food and sleep."
  [pawn id]
  (let [on (filter pos? (vals (pawn-priorities pawn)))
        p  (long (get (pawn-priorities pawn) id 0))]
    (and (pos? p) (<= p (long (apply min on))))))

(def preds
  {::hungry?          hungry?
   ::bleeding-out?    (fn [_world pawn] (and (health/bleeding-out? pawn) (most-urgent? pawn :patient)))
   ::on-call?         (fn [_world pawn] (most-urgent? pawn :doctor))
   ::in-mental-break? in-mental-break?
   ::downed?          downed?
   ::tired?           rest/tired?})

;; ---------------------------------------------------------------------------
;; Job-givers: (world, pawn, ctx) -> job-or-nil. Referenced by keyword from the
;; tree. `ctx` is the shared per-pass view (see `context`): a giver reads claims
;; from it and never rebuilds them, since every giver runs for every idle pawn.
;; ---------------------------------------------------------------------------

(defn context
  "The view of `world` shared by every giver across one deliberation PASS:
     :claims      target -> claiming pawn-id (sim.reservation/claims)
     :patients    delay of the hurt who are off their feet, ascending by id
     :bed-owners  delay of bed id -> the colonist whose bed it is
   Each costs O(pawns) to build, so a pass over many idle pawns builds ONE context
   and calls `note-assigned` after each assignment. Assignment writes only a pawn's
   :job (and the log), so :claims is the only part it can change; the rest holds
   for the whole pass."
  [world]
  {:claims   (reservation/claims world)
   ;; Kept on the pawn (the bed they last lay down in), so a bed is free again when its
   ;; owner dies or moves to another.
   :bed-owners (delay (into {} (keep (fn [p] (when (:own-bed p) [(:own-bed p) (:id p)])))
                            (entity/pawns world)))
   :patients (delay (filterv #(and (:pos %) (health/impaired? %) (health/lying? %))
                             (entity/pawns world)))})

(defn note-assigned
  "Fold `pawn`'s just-assigned job into `ctx`, so the next pawn in the pass sees
   the new claim. Pass the pawn as it is AFTER the assignment."
  [ctx pawn]
  (update ctx :claims reservation/claim pawn))

(defn- manhattan ^long [[ax ay] [bx by]]
  (+ (Math/abs (- (long ax) (long bx)))
     (Math/abs (- (long ay) (long by)))))

(defn- nearest-food
  "Among ground food items this pawn can reserve AND reach, the nearest by Manhattan
   distance (ties broken by id for determinism), or nil.
   Without the reach check, walled-off food nearer than the rest is picked, fails,
   and is picked again until the pawn starves. Pathing is deferred to job
   execution, so this stays cheap (reachable? is O(1), no per-candidate A*)."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)]
    (->> (entity/items world)
         (filter #(job/edible? world claims pawn %))
         (sort-by (juxt #(manhattan pos (:pos %)) :id))
         first)))

(defn- give-eat
  "Go and eat the nearest food."
  [world pawn ctx]
  (some-> (nearest-food world pawn ctx) :id job/eat))

(defn- material-needs
  "Blueprint b's outstanding material bill: material -> units still needed
   (cost - delivered), positive entries only. Reads :cost from the def."
  [b]
  (let [cost      (:cost (defs/thing (:def b)) {})
        delivered (:delivered b {})]
    (into {} (keep (fn [[m n]]
                     (let [r (- (long n) (long (get delivered m 0)))]
                       (when (pos? r) [m r])))
                   cost))))

(defn- in-flight-deliveries
  "Map of [blueprint-id material] -> total UNITS of that material in active :deliver
   jobs heading to that blueprint (summing each carried stack's :count). This is the
   OVER-DELIVERY guard reservations can't give: a claim is per-item, so without this
   two pawns would both fetch wood for a blueprint that needs only one more unit. It
   sums :count, not job-count, so a single in-flight STACK of 6 satisfies a 5-unit
   bill and no second pawn is dispatched."
  [world]
  (reduce (fn [m p]
            (let [j (:job p)]
              (if (and j (= :deliver (:type j))
                       (not (#{:complete :failed} (:state j))))
                (if-let [item (entity/entity world (:item-id j))]
                  (update m [(:blueprint-id j) (:material item)] (fnil + 0) (long (:count item 1)))
                  m)
                m)))
          {}
          (entity/pawns world)))

(defn- give-deliver
  "Among loose material items this pawn can reserve whose material some blueprint
   still wants (its bill minus what is already delivered AND already in flight),
   pick the nearest to the pawn (Manhattan, ties by :id) and deliver it to the
   nearest still-wanting blueprint to that item. Nil when nothing is wanted or no
   matching reservable item exists, so the tree falls through. The in-flight cap
   stops the colony over-fetching for a site that's nearly satisfied. In RimWorld
   terms this is the Construction WorkType's haul-to-blueprint WorkGiver."
  [world pawn ctx]
  (let [bps (entity/blueprints world)]
    (when (seq bps)
      (let [in-flight (in-flight-deliveries world)
            ;; per blueprint, the UNCOMMITTED need: outstanding bill minus in-flight
            wants     (->> bps
                           (map (fn [b]
                                  [b (into {} (keep (fn [[m r]]
                                                      (let [u (- (long r) (long (get in-flight [(:id b) m] 0)))]
                                                        (when (pos? u) [m u])))
                                                    (material-needs b)))]))
                           (remove (fn [[_ w]] (empty? w))))]
        (when (seq wants)
          (let [wanted-mats (into #{} (mapcat (comp keys second)) wants)
                claims      (:claims ctx)
                pos         (:pos pawn)
                items       (->> (entity/items world)
                                 (filter #(and (:pos %)
                                               (contains? wanted-mats (:material %))
                                               (reservation/reservable? claims (:id %) (:id pawn))
                                               (regions/reachable? world pos (:pos %)))))]
            (when (seq items)
              (let [item    (first (sort-by (juxt #(manhattan pos (:pos %)) :id) items))
                    mat     (:material item)
                    ;; only sites this item can actually reach, so a picked-up
                    ;; delivery never dead-ends (which, pre-fix, would drop-and-retry
                    ;; the same item forever).
                    targets (->> wants
                                 (filter (fn [[b w]] (and (contains? w mat)
                                                          (regions/reachable? world (:pos item) (:pos b)))))
                                 (map first))
                    bp      (first (sort-by (juxt #(manhattan (:pos item) (:pos %)) :id) targets))]
                (when bp
                  (job/deliver (:id item) (:id bp)))))))))))

(defn- adjacent-stand-cells
  "Passable cells 8-adjacent to building b's footprint (but not on it) where a
   pawn can stand to work. A wall promotes to a path blocker, so the builder must
   work from OUTSIDE; this is the set of candidate standing spots."
  [world b]
  (let [{:keys [width height] :as grid} (:grid world)
        fp (set (entity/footprint b))]
    (->> fp
         (mapcat (fn [[x y]]
                   (for [dx [-1 0 1] dy [-1 0 1]
                         :let  [nx (+ (long x) dx) ny (+ (long y) dy) c [nx ny]]
                         :when (and (not (and (zero? dx) (zero? dy)))
                                    (not (fp c))
                                    (tile/in-bounds? width height nx ny)
                                    (tile/passable? (tile/tile-at grid nx ny)))]
                     c)))
         distinct)))

(defn- give-construct
  "Among READY blueprints (material bill fully delivered) this pawn can reserve,
   pick the nearest and mint a :construct job that stands at the nearest passable
   adjacent cell and builds it. Nil when nothing is ready or no standing cell
   exists, so the tree falls through to deliver/haul. The :construct reservation
   then stops two pawns building one site. RimWorld's Construction WorkType
   finish-the-frame WorkGiver."
  [world pawn ctx]
  (let [claims (:claims ctx)
        pos    (:pos pawn)
        ready  (->> (entity/blueprints world)
                    (filter #(and (empty? (material-needs %))
                                  (reservation/reservable? claims (:id %) (:id pawn)))))
        ;; Pair each ready site with its nearest REACHABLE adjacent stand cell, and
        ;; drop sites with none (boxed in / unreachable). Without this a single
        ;; un-standable ready ghost would mask every buildable site nearer to it,
        ;; and a doomed construct would walk-fail then re-pick the same site forever.
        candidates (keep (fn [b]
                           (when-let [stand (->> (adjacent-stand-cells world b)
                                                 (filter #(regions/reachable? world pos %))
                                                 (sort-by (juxt #(manhattan pos %) identity))
                                                 first)]
                             [b stand]))
                         ready)]
    (when (seq candidates)
      (let [[bp stand] (first (sort-by (fn [[b _]] [(manhattan pos (:pos b)) (:id b)]) candidates))]
        (job/construct (:id bp) stand)))))

(defn- give-chop
  "Among chop-DESIGNATED trees (:chop? set by the player's chop designator) this
   pawn can reserve and reach, pick the nearest (Manhattan, ties by :id) and mint
   a :chop job. Nil when nothing is marked or reachable, so the tree falls through.
   The :chop reservation then keeps two pawns off one tree. RimWorld's PlantCut/
   Fell WorkGiver, the SUPPLY side of the wood loop."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        marked (->> (entity/trees world)
                    (filter #(and (:chop? %)
                                  (reservation/reservable? claims (:id %) (:id pawn))
                                  (regions/reachable? world pos (:pos %)))))]
    (when (seq marked)
      (let [target (first (sort-by (juxt #(manhattan pos (:pos %)) :id) marked))]
        (job/chop (:id target))))))

(defn- adjacent-passable
  "Passable, in-bounds cells 8-adjacent to rock `cell` where a miner can stand
   (rock is impassable, so mining is done from outside)."
  [world [x y]]
  (let [{:keys [width height] :as grid} (:grid world)
        x (long x) y (long y)]
    (for [dx [-1 0 1] dy [-1 0 1]
          :let [nx (+ x dx) ny (+ y dy)]
          :when (and (not (and (zero? dx) (zero? dy)))
                     (tile/in-bounds? width height nx ny)
                     (tile/passable? (tile/tile-at grid nx ny)))]
      [nx ny])))

(defn- give-mine
  "Among designated rock cells (:mine-cells, still rock) this pawn can reserve and
   reach via a passable adjacent stand cell, pick the nearest and mint a :mine job
   standing at the nearest reachable adjacent cell. Cells with no reachable stand
   (sealed deep in rock) are dropped, so a miner never targets an unreachable face.
   RimWorld's Mining WorkGiver, the way you carve into a mountain."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        grid   (:grid world)
        cells  (->> (:mine-cells world)
                    (filter #(and (tile/mineable? (tile/tile-at grid (first %) (second %)))
                                  (reservation/reservable? claims % (:id pawn)))))
        candidates (keep (fn [cell]
                           (when-let [stand (->> (adjacent-passable world cell)
                                                 (filter #(regions/reachable? world pos %))
                                                 (sort-by (juxt #(manhattan pos %) identity))
                                                 first)]
                             [cell stand]))
                         cells)]
    (when (seq candidates)
      (let [[cell stand] (first (sort-by (fn [[c _]] [(manhattan pos c) c]) candidates))]
        (job/mine cell stand)))))

(defn- give-roof
  "Among cells that WANT a roof (auto-roof over enclosed rooms + the manual roof
   area, not yet roofed; sim.roof-plan/pending-cells) this pawn can RESERVE and
   REACH, pick the nearest and mint a :build-roof job standing on that cell. Nil
   when nothing needs roofing or none is reachable, so the tree falls through.
   RimWorld's BuildRoof WorkGiver, a Construction job."
  [world pawn ctx]
  (let [pos     (:pos pawn)
        pending (roof-plan/pending-cells world)]
    (when (seq pending)
      (let [claims (:claims ctx)
            cells  (filter #(and (reservation/reservable? claims % (:id pawn))
                                 (regions/reachable? world pos %))
                           pending)]
        (when (seq cells)
          (job/build-roof (first (sort-by (fn [c] [(manhattan pos c) c]) cells))))))))

(defn- give-unroof
  "Among thin-roofed cells the player marked No-Roof (sim.roof-plan/removal-cells)
   this pawn can RESERVE and REACH, pick the nearest and mint a :remove-roof job.
   The teardown twin of give-roof; also a Construction job."
  [world pawn ctx]
  (let [pos     (:pos pawn)
        removal (roof-plan/removal-cells world)]
    (when (seq removal)
      (let [claims (:claims ctx)
            cells  (filter #(and (reservation/reservable? claims % (:id pawn))
                                 (regions/reachable? world pos %))
                           removal)]
        (when (seq cells)
          (job/remove-roof (first (sort-by (fn [c] [(manhattan pos c) c]) cells))))))))

(def ^:const ^:private wander-radius 5)

(defn- wander-target
  "A passable cell within wander-radius of the pawn, or nil if boxed in. Seeded
   deterministically from (world :rng-seed, tick, pawn id): the choice is a pure
   function of (world, pawn) — same inputs pick the same cell, and it varies
   across pawns and across ticks WITHOUT coupling to entity iteration order
   (the determinism the parallel-job path needs; see sim.rng)."
  [world pawn]
  (let [{:keys [width height] :as grid} (:grid world)
        [x y]  (:pos pawn)
        cells  (for [dx (range (- wander-radius) (inc wander-radius))
                     dy (range (- wander-radius) (inc wander-radius))
                     :let  [nx (+ (long x) dx) ny (+ (long y) dy)]
                     :when (and (not (and (zero? dx) (zero? dy)))
                                (tile/in-bounds? width height nx ny)
                                (tile/passable? (tile/tile-at grid nx ny)))]
                 [nx ny])
        seed   (rng/derive-seed (:rng-seed world 0) (:clock world 0) (:id pawn))]
    (first (rng/pick seed cells))))

(defn- give-wander
  "Mint a go-to job to a random nearby passable cell (the aimless fallback)."
  [world pawn _ctx]
  (when-let [c (wander-target world pawn)]
    (job/go-to c)))

(defn- give-mental-break
  "Behavior while in a mental break: wander aimlessly (refusing work and eating).
   Reuses the wander target picker; the reflex re-fires it each time the previous
   wander completes, so a breaking pawn loiters until sim.mental ends the break."
  [world pawn ctx]
  (give-wander world pawn ctx))

(defn- give-haul
  "Among grounded items NOT already in a stockpile that this pawn can reserve and
   reach, pick the nearest to the pawn (Manhattan, ties by :id) and haul it to the
   nearest REACHABLE stockpile cell to that item (ties by [x y]). Nil when there is
   nothing to haul or no stockpile can be reached, so the tree falls through to wander. An item
   already on a stockpile cell is excluded, so a hauled item is never re-picked
   (self-terminating). In RimWorld terms this is the :hauling WorkType's first
   WorkGiver."
  [world pawn ctx]
  (let [pos   (:pos pawn)
        cells (zone/stockpile-cells world)
        ;; what the pawn can reach is what an item it can reach could be carried to
        dests (filter #(regions/reachable? world pos %) cells)]
    (when (seq dests)
      (let [claims (:claims ctx)
            loose  (->> (entity/items world)
                        (filter #(and (:pos %)
                                      (not (contains? cells (:pos %)))
                                      (reservation/reservable? claims (:id %) (:id pawn))
                                      (regions/reachable? world pos (:pos %)))))]
        (when (seq loose)
          (let [item (first (sort-by (juxt #(manhattan pos (:pos %)) :id) loose))
                dest (first (sort-by (juxt #(manhattan (:pos item) %) identity) dests))]
            (job/haul (:id item) dest)))))))

(defn- give-be-downed
  "Behavior while downed: the :downed job, which lies where it fell doing
   nothing until sim.health's capacities recover (the job self-completes)."
  [_world _pawn _ctx]
  (job/be-downed nil))

(defn- free-doctor?
  "Could `d` come and treat `patient`? Not while waiting for a bandage of their own. Somebody
   bandaged and resting gets up for it, and somebody asleep only to save a life."
  [world patient d]
  (and (:pos d)
       (not= (:id d) (:id patient))
       (not (health/downed? d))
       (not (:mental-state d))
       (or (not= :sleep (:type (:job d)))
           (if (:patient? (:job d))
             (not (health/needs-tending? d))
             (health/bleeding-out? patient)))
       (pos? (long (:doctor (pawn-priorities d) 0)))
       (regions/reachable? world (:pos d) (:pos patient))))

(defn- bed-for
  "The bed this pawn would lie down in, or nil: their own, else the best one that is
   nobody's, and of those the nearest. It must be free and within reach."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        owner  #(get @(:bed-owners ctx) (:id %))
        taken? #(some-> (owner %) (not= (:id pawn)))]
    (->> (entity/buildings world)
         (filter #(and (rest/bed? %)
                       (not (taken? %))
                       (reservation/reservable? (:claims ctx) (:id %) (:id pawn))
                       (regions/reachable? world pos (:pos %))))
         (sort-by (juxt #(if (owner %) 0 1)
                        #(- (rest/quality %))
                        #(manhattan pos (:pos %))
                        :id))
         first)))

(defn- give-patient
  "With a wound to dress and somebody to dress it, lie down and wait: a doctor cannot work
   on a patient who walks about. In a bed, or with none free, right here."
  [world pawn ctx]
  (when (and (health/needs-tending? pawn)
             (some #(free-doctor? world pawn %) (entity/pawns world)))
    (job/lie-up (:id (bed-for world pawn ctx)))))

(defn- give-recover
  "The wounded stay in bed until they have healed, where it goes twice as fast. Only in a
   real bed, and only while nobody else needs care."
  [world pawn ctx]
  (when (and (health/wounded? pawn) (not (rest/others-need-care? world pawn)))
    (when-let [bed (bed-for world pawn ctx)]
      (job/lie-up (:id bed)))))

(defn- bed-to-carry-to
  "The bed that the downed `patient` should be carried to, or nil when they are in one,
   somebody has them already, or there is none for them."
  [world patient ctx]
  (when (and (health/downed? patient)
             (nil? (rest/bed-of patient))
             (nil? (:carried-by patient))
             (nil? (:mental-state patient)))
    (bed-for world patient ctx)))

(defn- patients-for
  "The patients, this pawn aside, that satisfy `wants?` and that nobody else is seeing to,
   nearest first."
  [pawn ctx wants?]
  (->> @(:patients ctx)
       (filter #(and (not= (:id %) (:id pawn))
                     (wants? %)
                     (reservation/reservable? (:claims ctx) (:id %) (:id pawn))))
       (sort-by (juxt #(manhattan (:pos pawn) (:pos %)) :id))))

(defn- bedside
  "The cell beside `patient` nearest to this pawn, of those they can reach, or nil."
  [world pawn patient]
  (let [pos (:pos pawn)]
    (->> (adjacent-passable world (:pos patient))
         (filter #(regions/reachable? world pos %))
         (sort-by (juxt #(manhattan pos %) identity))
         first)))

(defn- give-tend
  "The nearest patient with a wound to dress. RimWorld's Doctor WorkType: tending stops the
   bleeding and speeds healing; the tend work ticks train Medicine. Somebody downed is
   carried to a bed first, if there is one and they have the time."
  [world pawn ctx]
  (some (fn [q]
          (when-let [stand (bedside world pawn q)]
            (job/tend (:id q) stand)))
        (patients-for pawn ctx #(and (health/needs-tending? %)
                                     (or (health/bleeding-out? %)
                                         (nil? (bed-to-carry-to world % ctx)))))))

(defn- give-emergency-tend
  "The nearest patient who will be dead within hours without a bandage."
  [world pawn ctx]
  (give-tend world pawn (update ctx :patients #(delay (filterv health/bleeding-out? @%)))))

(defn- give-feed
  "The nearest hungry patient who cannot or should not get up to eat, and the food nearest
   to this pawn. Like treatment, it comes after a bed."
  [world pawn ctx]
  (when-let [patients (seq (patients-for pawn ctx #(and (rest/to-feed? %)
                                                        (nil? (bed-to-carry-to world % ctx)))))]
    (when-let [food (nearest-food world pawn ctx)]
      (some (fn [q]
              (when-let [stand (bedside world pawn q)]
                (job/feed (:id q) (:id food) stand)))
            patients))))

(defn- give-rescue
  "The nearest colonist lying where they fell, to carry to a bed."
  [world pawn ctx]
  (some (fn [q]
          (when (regions/reachable? world (:pos pawn) (:pos q))
            (when-let [bed (bed-to-carry-to world q ctx)]
              (job/rescue (:id q) (:id bed)))))
        (patients-for pawn ctx health/downed?)))

(defn- behind?
  "Is `cell` directly behind (north of) building `b`? A colonist working there faces the
   player over the bench instead of turning their back or hiding it."
  [b [x y]]
  (let [[ox oy] (:pos b)
        [w _]   (:size b [1 1])]
    (and (= (long y) (dec (long oy)))
         (<= (long ox) (long x) (+ (long ox) (long w) -1)))))

(defn- give-research
  "While something is being researched, the nearest free bench this pawn can work at,
   from behind it when there is room. The bench is reserved, so a bench is a seat: a
   second researcher needs a second bench."
  [world pawn ctx]
  (when (research/current world)
    (let [pos        (:pos pawn)
          claims     (:claims ctx)
          candidates (for [b     (entity/buildings world)
                           :when (and (research/bench? b)
                                      (reservation/reservable? claims (:id b) (:id pawn)))
                           :let  [stand (->> (adjacent-stand-cells world b)
                                             (filter #(regions/reachable? world pos %))
                                             (sort-by (juxt #(if (behind? b %) 0 1)
                                                            #(manhattan pos %)
                                                            identity))
                                             first)]
                           :when stand]
                       [b stand])]
      (when (seq candidates)
        (let [[b stand] (first (sort-by (fn [[b _]] [(manhattan pos (:pos b)) (:id b)])
                                        candidates))]
          (job/research (:id b) stand))))))

(defn- give-sleep
  "Go to bed, or with no bed to go to, lie down on the ground right here."
  [world pawn ctx]
  (job/sleep (:id (bed-for world pawn ctx))))

(defn- doctor-to-wake
  "The nearest doctor asleep who would get up for `patient`, or nil."
  [world patient]
  (->> (entity/pawns world)
       (filter #(and (rest/asleep? %)
                     (pos? (rest/level %))
                     (most-urgent? % :doctor)
                     (free-doctor? world patient %)))
       (sort-by (juxt #(manhattan (:pos patient) (:pos %)) :id))
       first))

(defn wake-doctor-system
  "Normal band, each pawn on its rare tick: somebody lying there bleeding to death, whom
   nobody is seeing to, wakes the nearest doctor. Looks for one only then."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w id]
              (let [pawn (when (schedule/due? clock interval id) (entity/entity w id))]
                (if-let [doctor (and pawn
                                     (health/bleeding-out? pawn)
                                     (health/lying? pawn)
                                     (nil? (reservation/claimant w id))
                                     (doctor-to-wake w pawn))]
                  (entity/update-entity w (:id doctor) assoc :job nil)
                  w)))
            world
            (get-in world [:kinds :pawn]))))

(def givers
  {::eat           give-eat
   ::sleep         give-sleep
   ::research      give-research
   ::construct     give-construct
   ::deliver       give-deliver
   ::roof          give-roof
   ::unroof        give-unroof
   ::mine          give-mine
   ::chop          give-chop
   ::haul          give-haul
   ::wander        give-wander
   ::mental-break  give-mental-break
   ::be-downed     give-be-downed
   ::patient       give-patient
   ::tend          give-tend
   ::emergency-tend give-emergency-tend
   ::feed          give-feed
   ::rescue        give-rescue
   ::recover       give-recover})

;; ---------------------------------------------------------------------------
;; Reflexes + the work-priority matrix (RimWorld's Work tab).
;;
;; Selection is three layers of DATA: (1) REFLEXES, always-first survival behaviors
;; that preempt work; (2) WORK TYPES, ordered groups of givers the pawn does in its
;; own PRIORITY order (the per-pawn matrix); (3) wander, the idle fallback. This
;; replaces the old fixed think-tree order: the WORK middle is now per-pawn data
;; (`:work-priorities` on the pawn), so the player sets who does what.
;; ---------------------------------------------------------------------------

(def reflexes
  "Always-first behaviors, in order: [pred-key giver-key]. They preempt all work
   (survival before chores). RimWorld's reflex/constant think nodes. Downed sits
   ABOVE everything (an incapacitated pawn does nothing at all); a mental break
   sits ABOVE hunger: a breaking pawn loiters and refuses even to eat until
   sim.mental ends the break. A life at stake comes next, before food and sleep:
   whoever is bleeding to death lies down for the doctor, and a doctor goes to them.
   Eating comes before sleep, however tired they are, so that hunger does not get them up
   again."
  [[::downed?          ::be-downed]
   [::in-mental-break? ::mental-break]
   [::bleeding-out?    ::patient]
   [::on-call?         ::emergency-tend]
   [::hungry?          ::eat]
   [::tired?           ::sleep]])

(def work-types
  "Ordered work types. The order is the COLUMN order, which is also the tiebreak
   WITHIN a priority level. Each work type is a group of givers tried top-to-bottom
   (RimWorld's WorkType -> WorkGivers). Add a work type here (then add its giver):
   Grow/Cook slot in unchanged. The first three are RimWorld's, in its order: be treated,
   treat others, then stay in bed until healed, all before building. Research sits above
   hauling, which never runs out: the bench seats one, so it costs the haulers one pair
   of hands and only while the player has chosen something to learn."
  [{:id :patient  :label "Patient"  :givers [::patient]}
   {:id :doctor   :label "Doctor"   :givers [::tend ::feed ::rescue]}
   {:id :bed-rest :label "Bed rest" :givers [::recover]}
   {:id :build  :label "Build"  :givers [::construct ::deliver ::roof ::unroof]}
   {:id :mine   :label "Mine"   :givers [::mine]}
   {:id :chop   :label "Chop"   :givers [::chop]}
   {:id :research :label "Research" :givers [::research]}
   {:id :haul   :label "Haul"   :givers [::haul]}])

(def ^:const default-priority 3)   ; 1 = highest .. 4 = lowest; 0 / absent = disabled

(def default-priorities
  "Default per-pawn priorities: every work type enabled at the middle level, so an
   un-customized pawn reproduces the previous fixed Build-then-Haul order."
  (zipmap (map :id work-types) (repeat default-priority)))

(def priority-cycle
  "Click-cycle order for a Work-tab cell: 1 (highest urgency) .. 4 (lowest), then
   off, then wrap."
  [1 2 3 4 0])

(defn next-priority
  "The priority a Work-tab cell takes when clicked: the next value in priority-cycle.
   nil/absent is treated as the default, so a first click moves off the default."
  [p]
  (let [p   (long (or p default-priority))
        idx (.indexOf ^java.util.List priority-cycle (long p))]
    (nth priority-cycle (mod (inc (max 0 idx)) (count priority-cycle)))))

(def ^:private work-column
  "work-type id -> its column index (the within-priority tiebreak)."
  (into {} (map-indexed (fn [i wt] [(:id wt) i]) work-types)))

(defn pawn-priorities
  "A pawn's work-type -> priority map, merged over the defaults. A priority of 0
   (or a work type the pawn explicitly disables) is OFF. Plain world state on the
   pawn, so it saves for free."
  [pawn]
  (merge default-priorities (:work-priorities pawn)))

(defn- enabled-work
  "The pawn's ENABLED work types (priority > 0), most-urgent first: sorted by
   (priority asc, column index), so a lower priority NUMBER wins and equal
   priorities fall back to the work-types order."
  [pawn]
  (let [prios (pawn-priorities pawn)]
    (->> work-types
         (filter #(pos? (long (get prios (:id %) 0))))
         (sort-by (juxt #(long (get prios (:id %))) #(work-column (:id %)))))))

(defn- work-job
  "First job from the pawn's enabled work types, scanned in priority order; within
   a work type the givers are tried in their listed order. Nil when no enabled work
   type yields a job."
  [world pawn ctx]
  (some (fn [wt]
          (some (fn [g] ((givers g) world pawn ctx)) (:givers wt)))
        (enabled-work pawn)))

(defn deliberate
  "Pure (world, pawn) -> job-or-nil. RimWorld's selection order: REFLEXES first
   (eat when hungry, always wins), then the highest-PRIORITY enabled WORK type that
   yields a job (the per-pawn :work-priorities matrix, see pawn-priorities), then
   wander. The work order is per-pawn data now, not a hardcoded tree.
   A caller deliberating for many pawns passes a shared `ctx` (see `context`); the
   2-arity builds a fresh one."
  ([world pawn] (deliberate world pawn (context world)))
  ([world pawn ctx]
   (or (some (fn [[pred-key giver-key]]
               (when ((preds pred-key) world pawn) ((givers giver-key) world pawn ctx)))
             reflexes)
       (work-job world pawn ctx)
       (give-wander world pawn ctx))))
