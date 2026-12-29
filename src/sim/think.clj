(ns sim.think
  "What a pawn does next, RimWorld's way: a list of questions asked in order, and the first
   that finds something for them wins.

     1. a STATE they cannot help (down, breaking down): it decides alone
     2. a REFLEX (bleeding to death, hungry, tired)
     3. WORK, by the priorities the player gave them; colonists only
     4. something to pass the time

   Each list is plugged in piece by piece (sim.plug, the points :think/* and :work/*), here
   by the core and elsewhere by the systems. Which of 1, 2 and 4 somebody has depends on
   their MIND: :mind on the pawn, :colonist when it is not there. So a guest, a raider or a
   muffalo is a pawn with a mind of its own, and a file that says what it wants.

   `deliberate` is pure: (world, pawn) -> job-or-nil. A giver mints a job (plain data);
   `sim.ai/redeliberate` routes it through `sim.job/assign`."
  (:require
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.farming     :as farming]
   [sim.flora       :as flora]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.pathgrid    :as pathgrid]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.research    :as research]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.rng         :as rng]
   [sim.roof-plan   :as roof-plan]
   [sim.schedule    :as schedule]
   [sim.tile        :as tile]
   [sim.trigger     :as trigger]
   [sim.zone        :as zone]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Conditions: (world, pawn) -> boolean.
;; ---------------------------------------------------------------------------

(defn- hungry?
  "True when the pawn's :food need is below the food def's :seek-below threshold
   (content, from resources/defs/needs.edn). Absent threshold -> never hungry."
  [_world pawn]
  (let [food      (double (get-in pawn [:needs :food] 1.0))
        threshold (double (or (:seek-below (defs/need :food)) 0.0))]
    (< food threshold)))

(defn very-hungry?
  "Is `pawn` so hungry that they take what they would else leave, :raw? food for one (needs.edn)?"
  [pawn]
  (< (double (get-in pawn [:needs :food] 1.0))
     (double (:raw-below (defs/need :food) 0.0))))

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

(defn- hands? [pawn] (pos? (double (health/capacity pawn :manipulation))))

(defn- most-urgent?
  "Is work type `id` among those the pawn puts first? Only then does a life at stake in it
   come before their own food and sleep."
  [pawn id]
  (let [on (filter pos? (vals (pawn-priorities pawn)))
        p  (long (get (pawn-priorities pawn) id 0))]
    (and (pos? p) (<= p (long (apply min on))))))

(defn- bleeding-out? [_world pawn]
  (and (health/bleeding-out? pawn) (most-urgent? pawn :patient)))

(defn- on-call? [_world pawn]
  (and (most-urgent? pawn :doctor) (hands? pawn)))

;; ---------------------------------------------------------------------------
;; Job-givers: (world, pawn, ctx) -> job-or-nil. `ctx` is the shared per-pass view (see
;; `context`): a giver reads claims from it and never rebuilds them, since every giver runs
;; for every idle pawn. The ones that are not private are for the systems too: a guest eats
;; and sleeps like anybody.
;; ---------------------------------------------------------------------------

(defn- note-delivery
  "Add what `pawn` is on their way to deliver, if anything, to a :deliveries map. This is
   the OVER-DELIVERY guard reservations can't give: a claim is on a stack, so without it
   two pawns would both fetch wood for a blueprint that needs only one more unit."
  [deliveries {:keys [job]}]
  (if (and (= :deliver (:type job)) (not (job/done? job)))
    (reduce (fn [m {:keys [id count]}] (update m [id (:material job)] (fnil + 0) (long count)))
            deliveries (:sites job))
    deliveries))

(defn- obstacles
  "Blueprint id -> what has to go before it can be built: any tree on its site, and any
   item too, except where a door will stand. Trees first, each kind ascending by id."
  [world]
  (let [site (into {} (for [b (entity/blueprints world) c (entity/footprint b)] [c b]))]
    (if (empty? site)
      {}
      (reduce (fn [m thing]
                (let [b (site (:pos thing))]
                  (if (and b (or (= :tree (:kind thing)) (not (:portal? (defs/thing (:def b))))))
                    (update m (:id b) (fnil conj []) thing)
                    m)))
              {}
              (concat (sort-by :id (keep #(flora/plant-at world %) (keys site)))
                      (entity/items world))))))

(defn context
  "The view of `world` shared by every giver across one deliberation PASS:
     :claims     target -> claiming pawn-id (sim.reservation/claims)
     :deliveries [blueprint-id material] -> units on their way there
     :patients   delay of the hurt who are off their feet, ascending by id
     :bed-owners delay of bed id -> the colonist whose bed it is
     :ground     delay of what is in the way of putting things down (entity/ground)
     :storage    delay of the usable stockpile cells
     :loose      delay of the items to be brought to a stockpile, ascending by id
     :food       delay of the food that lies somewhere, ascending by id
     :stacks     delay of material -> the items of it that lie somewhere, ascending by id
     :obstacles  delay of blueprint-id -> the trees and items on its site
     :lain-on    delay of the cells somebody lies on
     :marked     delay of the trees to fell and the bushes to pick, ascending by id
     :to-harvest delay of the ripe crops (sim.farming/to-harvest)
     :to-sow     delay of the bare cells of the fields, as [cell crop]
     :to-roof    delay of the cells to roof (sim.roof-plan/ready-cells)
     :no-roof    delay of cell -> the tree to fell before it can be roofed
     :taken      delay of cell -> how many pawns stand there or are on their way to it
     :new-goals  where the pawns assigned during the pass are going
     :people, :gather-spots, :walls  delays of what an idle pawn keeps close to; the walls
                 of a ruin are none of theirs
   and what the systems add (point :think/view), delays all.
   Each costs O(pawns), O(items), O(trees) or O(buildings) to build, so a pass over many
   idle pawns builds ONE context and calls `note-assigned` after each assignment. What hangs
   only on where the trees stand is kept from one pass to the next (sim.flora).
   Assignment writes only a pawn's :job (and the log), so :claims, :deliveries and
   :new-goals are all it can change; the rest holds for the whole pass."
  [world]
  (let [pawns  (entity/pawns world)
        ours   (filterv entity/ours? pawns)
        ground (delay (entity/ground world))]
    (into
     {:claims     (reservation/claims world)
      :deliveries (reduce note-delivery {} pawns)
      :patients   (delay (filterv #(and (:pos %) (health/impaired? %) (health/lying? %)) ours))
      ;; Kept on the pawn (the bed they last lay down in), so a bed is free again when its
      ;; owner dies or moves to another.
      :bed-owners (delay (into {} (keep (fn [p] (when (:own-bed p) [(:own-bed p) (:id p)]))) pawns))
      :ground     ground
      :storage    (delay (let [stored  (zone/stockpile-cells world)
                               sites   (:sites @ground)
                               climbed (flora/climbed-cells world)]
                           (reduce disj stored (filter #(or (sites %) (climbed %)) stored))))
      ;; the dead are left where they fell until there is a grave to bring them to
      :loose      (delay (let [stored (zone/stockpile-cells world)]
                           (filterv #(and (:pos %) (not (stored (:pos %))) (not= :corpse (:def %)))
                                    (entity/items world))))
      :food       (delay (filterv #(and (:pos %) (job/food? %)) (entity/items world)))
      :stacks     (delay (group-by :material (filter :pos (entity/items world))))
      :obstacles  (delay (obstacles world))
      :lain-on    (delay (into #{} (comp (filter health/lying?) (map :pos)) pawns))
      :marked       (delay (filterv :chop? (entity/trees world)))
      :to-harvest   (delay (farming/to-harvest world))
      :to-sow       (delay (farming/to-sow world (:sites @ground)))
      :to-roof      (delay (roof-plan/ready-cells world))
      :no-roof      (delay (flora/blocking-roofs world))
      :taken        (delay (frequencies (map #(or (peek (:path (:job %))) (:pos %)) pawns)))
      :new-goals    #{}
      :people       (delay ours)
      :gather-spots (delay (filterv #(and (entity/built? %) (:gather-spot? (defs/thing (:def %))))
                                    (entity/buildings world)))
      :walls        (delay (filterv #(and (:blocks-path? %) (not (:found-only? (defs/thing (:def %)))))
                                    (entity/buildings world)))}
     (map (fn [{:keys [id view]}] [id (delay (view world))]))
     (plug/entries :think/view))))

(defn note-assigned
  "Fold `pawn`'s just-assigned job into `ctx`, so the next pawn in the pass sees
   the new claim and the new goal. Pass the pawn as it is AFTER the assignment."
  [ctx pawn]
  (let [goal (peek (:path (:job pawn)))]
    (cond-> (-> ctx
                (update :claims reservation/claim pawn)
                (update :deliveries note-delivery pawn))
      goal (update :new-goals conj goal))))

(defn manhattan ^long [[ax ay] [bx by]]
  (+ (Math/abs (- (long ax) (long bx)))
     (Math/abs (- (long ay) (long by)))))

(defn cheapest
  "The one of `things` with the lowest (cost thing), a whole number, of those that are `ok?`;
   the first of equals. `ok?` is asked only about one that would win, so it may be dear."
  [things cost ok?]
  (loop [things (seq things) best nil lowest Long/MAX_VALUE]
    (if-let [[thing & more] things]
      (let [c (long (cost thing))]
        (if (and (< c lowest) (ok? thing))
          (recur more thing c)
          (recur more best lowest)))
      best)))

(defn nearest-stand
  "Of `cells`, all beside some job, the one for this pawn to do it from, or nil: a cell they
   can reach, then by `rank` (lower is better), then the nearest. Ground with a tree or
   furniture on it comes last, and so does a building site: two builders on each other's
   sites would both wait for the other to leave."
  ([world pawn ctx cells] (nearest-stand world pawn ctx cells (constantly 0)))
  ([world pawn ctx cells rank]
   (let [pos     (:pos pawn)
         on-site (:sites @(:ground ctx))
         clear?  #(and (not (on-site %)) (pathgrid/standable? world %))]
     (->> cells
          (filter #(regions/goes-to? world pos %))
          (sort-by (juxt #(if (clear? %) 0 1) rank #(manhattan pos %) identity))
          first))))

(def ^:const ^:private use-it-up
  "How many cells further somebody goes for food that will spoil within half a day."
  12)

(defn food-for
  "The food that `pawn` fetches for `eater`, who may be themself, or nil: of all they can
   reserve AND reach, the nearest by Manhattan distance, give or take the def's :appeal
   (ties broken by id for determinism). Nobody eats :raw? food before they are very hungry.
   Without the reach check, walled-off food nearer than the rest is picked, fails,
   and is picked again until the pawn starves. Pathing is deferred to job
   execution, so this stays cheap (reachable? is O(1), no per-candidate A*)."
  [world pawn eater ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        soon   (+ (long (:clock world 0)) (quot (long calendar/ticks-per-day) 2))
        raw?   (very-hungry? eater)
        walk   (fn [item]
                 (- (long (manhattan pos (:pos item)))
                    (long (:appeal (defs/thing (:def item)) 0))
                    (if (< (long (:spoils-at item soon)) soon) (long use-it-up) 0)))]
    (cheapest @(:food ctx) walk
              #(and (or raw? (not (:raw? (defs/thing (:def %)))))
                    (job/edible? world claims pawn %)))))

(defn give-eat
  "Go and eat."
  [world pawn ctx]
  (some-> (food-for world pawn pawn ctx) :id job/eat))

(defn adjacent-stand-cells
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

(def ^:const ^:private round-radius
  "How far from the first site a delivery looks for others to serve."
  8)

(defn- delivery-round
  "The stops of one delivery of `item`: the wanting site nearest to it that this pawn can
   reach, then the others around that one, each with its share, until the load is used up.
   `sites` are [blueprint units-wanted]. Nil when none can be reached: a load for such a
   site would be put down and picked up again forever."
  [world pawn ctx item sites]
  (let [there  (assoc pawn :pos (:pos item))              ; they come from the stack
        stand  (fn [[b _]] (nearest-stand world there ctx (adjacent-stand-cells world b)))
        by     (fn [pos] (fn [[b _]] [(manhattan pos (:pos b)) (:id b)]))
        [b _]  (first (filter stand (sort-by (by (:pos item)) sites)))]
    (when b
      (loop [left  (min (long (:count item 1)) (job/carry-limit pawn item))
             stops []
             [[b' units :as site] & more]
             (->> sites
                  (filter (fn [[b' _]] (<= (manhattan (:pos b) (:pos b')) (long round-radius))))
                  (sort-by (by (:pos b))))]
        (if (or (nil? site) (zero? left))
          stops
          (if-let [cell (stand site)]
            (let [n (min left (long units))]
              (recur (- left n) (conj stops {:id (:id b') :count n :stand cell}) more))
            (recur left stops more)))))))

(defn- give-deliver
  "The nearest stack of a material that some blueprint still wants, beyond what is already
   on its way, brought to the sites that want it (see delivery-round). In RimWorld terms
   this is the Construction and the Hauling WorkType's haul-to-blueprint WorkGiver."
  [world pawn ctx]
  (let [{:keys [claims deliveries]} ctx
        pos   (:pos pawn)
        ;; material -> [[blueprint units-still-to-fetch] ...]
        wants (reduce (fn [m [b material units]] (update m material (fnil conj []) [b units]))
                      {}
                      (for [b            (remove (comp @(:obstacles ctx) :id) (entity/blueprints world))
                            [material n] (job/material-needs b)
                            :let         [left (- (long n) (long (get deliveries [(:id b) material] 0)))]
                            :when        (pos? left)]
                        [b material left]))
        near  #(vector (manhattan pos (:pos %)) (:id %))]
    (when (seq wants)
      (->> (keys wants)
           (keep (fn [material]                       ; the nearest stack of each material
                   (cheapest (get @(:stacks ctx) material)
                             #(manhattan pos (:pos %))
                             #(and (reservation/reservable? claims (:id %) (:id pawn))
                                   (regions/goes-to? world pos (:pos %))))))
           (sort-by near)
           (some (fn [item]
                   (some->> (delivery-round world pawn ctx item (wants (:material item)))
                            (job/deliver item))))))))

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
                    (filter #(and (empty? (job/material-needs %))
                                  (not (@(:obstacles ctx) (:id %)))
                                  (not-any? @(:lain-on ctx) (entity/footprint %))
                                  (reservation/reservable? claims (:id %) (:id pawn)))))
        ;; Pair each ready site with its nearest REACHABLE adjacent stand cell, and
        ;; drop sites with none (boxed in / unreachable). Without this a single
        ;; un-standable ready ghost would mask every buildable site nearer to it,
        ;; and a doomed construct would walk-fail then re-pick the same site forever.
        candidates (keep (fn [b]
                           (when-let [stand (nearest-stand world pawn ctx (adjacent-stand-cells world b))]
                             [b stand]))
                         ready)]
    (when (seq candidates)
      (let [[bp stand] (first (sort-by (fn [[b _]] [(manhattan pos (:pos b)) (:id b)]) candidates))]
        (job/construct (:id bp) stand)))))

(defn adjacent-passable
  "Passable, in-bounds cells 8-adjacent to `cell`, to work on it from (rock is
   impassable, and a tree falls)."
  [world [x y]]
  (let [{:keys [width height] :as grid} (:grid world)
        x (long x) y (long y)]
    (for [dx [-1 0 1] dy [-1 0 1]
          :let [nx (+ x dx) ny (+ y dy)]
          :when (and (not (and (zero? dx) (zero? dy)))
                     (tile/in-bounds? width height nx ny)
                     (tile/passable? (tile/tile-at grid nx ny)))]
      [nx ny])))

(defn- give-deconstruct
  "The nearest building the player wants gone, to take down from beside it. One in use (a
   bed slept in, a bench worked at) waits until it is free, and a sealed container until it
   has been opened."
  [world pawn ctx]
  (->> (entity/buildings world)
       (filter #(and (:deconstruct? %)
                     (not (entity/sealed? %))
                     (reservation/reservable? (:claims ctx) (:id %) (:id pawn))))
       (sort-by (juxt #(manhattan (:pos pawn) (:pos %)) :id))
       (some (fn [b]
               (when-let [stand (nearest-stand world pawn ctx (adjacent-stand-cells world b))]
                 (job/deconstruct (:id b) stand))))))

(defn open-job
  "The job of `pawn` to open container `c`, or nil when they have not the hands for it, or no
   way to it."
  [world pawn ctx c]
  (when (hands? pawn)
    (when-let [stand (nearest-stand world pawn ctx (adjacent-stand-cells world c))]
      (job/open (:id c) stand))))

(defn- open-one-of
  "The job of opening the nearest container that is `wanted`. One under a roof that is to come
   down waits for that."
  [world pawn ctx wanted]
  (->> (entity/buildings world)
       (filter #(and (wanted %)
                     (entity/sealed? %)
                     (not (roof-plan/to-come-down? world (:pos %)))
                     (reservation/reservable? (:claims ctx) (:id %) (:id pawn))))
       (sort-by (juxt #(manhattan (:pos pawn) (:pos %)) :id))
       (some #(open-job world pawn ctx %))))

(defn- give-open
  "The nearest container the player wants opened."
  [world pawn ctx]
  (open-one-of world pawn ctx :open?))

(defn- give-open-first
  "The nearest container the player wants taken down, which is a builder's work from the start,
   with nobody else to open it."
  [world pawn ctx]
  (open-one-of world pawn ctx :deconstruct?))

(defn- chop-job [world pawn ctx tree]
  (when-let [stand (nearest-stand world pawn ctx (adjacent-passable world (:pos tree)))]
    (job/chop (:id tree) stand)))

(defn- clear-job
  "`chop-job` for a plant that has to go, marked or not."
  [world pawn ctx plant]
  (some-> (chop-job world pawn ctx plant) (assoc :clears? true)))

(defn- give-chop
  "Among the MARKED plants (:chop? set by the player's chop and harvest orders) this
   pawn can reserve and get beside, pick the nearest (Manhattan, ties by :id) and mint
   a :chop job. Nil when nothing is marked or reachable, so the tree falls through.
   The :chop reservation then keeps two pawns off one plant. RimWorld's PlantCut
   WorkGiver, the SUPPLY side of the wood loop, and of berries."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        marked (->> @(:marked ctx)
                    (filter #(reservation/reservable? claims (:id %) (:id pawn))))]
    (some #(chop-job world pawn ctx %)
          (sort-by (juxt #(manhattan pos (:pos %)) :id) marked))))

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
                           (when-let [stand (nearest-stand world pawn ctx (adjacent-passable world cell))]
                             [cell stand]))
                         cells)]
    (when (seq candidates)
      (let [[cell stand] (first (sort-by (fn [[c _]] [(manhattan pos c) c]) candidates))]
        (job/mine cell stand)))))

(defn- stand-at
  "Where to work on open `cell` from, to roof it or to sow it: on it or beside it."
  [world pawn ctx cell]
  (nearest-stand world pawn ctx (conj (adjacent-passable world cell) cell)))

(defn- give-roof
  "The nearest cell that wants a roof (sim.roof-plan: closed rooms and the player's roof
   area) and would hold one, or the tree that stands in its way. RimWorld's BuildRoof
   WorkGiver, a Construction job."
  [world pawn ctx]
  (let [pos   (:pos pawn)
        free? #(reservation/reservable? (:claims ctx) % (:id pawn))]
    (->> @(:to-roof ctx)
         (filter free?)
         (sort-by (juxt #(manhattan pos %) identity))
         (some (fn [cell]
                 (if-let [tree (@(:no-roof ctx) cell)]
                   (when (free? (:id tree))
                     (clear-job world pawn ctx tree))
                   (when-let [stand (stand-at world pawn ctx cell)]
                     (job/build-roof cell stand))))))))

(defn- give-unroof
  "The next roof to come down in the player's No-Roof area (sim.roof-plan/removal-cells and
   removal-order), the nearest of those. The teardown twin of give-roof."
  [world pawn ctx]
  (->> (roof-plan/removal-cells world)
       (filter #(reservation/reservable? (:claims ctx) % (:id pawn)))
       (sort-by (juxt #(roof-plan/removal-order world %) #(manhattan (:pos pawn) %) identity))
       (some (fn [cell]
               (when-let [stand (stand-at world pawn ctx cell)]
                 (job/remove-roof cell stand))))))

(defn- give-harvest
  "The nearest plant to harvest in a growing zone. Nobody has to order it."
  [world pawn ctx]
  (->> @(:to-harvest ctx)
       (filter #(reservation/reservable? (:claims ctx) (:id %) (:id pawn)))
       (sort-by (juxt #(manhattan (:pos pawn) (:pos %)) :id))
       (some #(some-> (chop-job world pawn ctx %) (assoc :unasked? true)))))

(defn- give-sow
  "The nearest bare cell of a growing zone to sow, or the plant in its way to clear. Anybody
   can fell a tree for a crop that is beyond them."
  [world pawn ctx]
  (let [free? #(reservation/reservable? (:claims ctx) % (:id pawn))]
    (->> @(:to-sow ctx)
         (filter (fn [[cell _]] (free? cell)))
         (sort-by (fn [[cell _]] [(manhattan (:pos pawn) cell) cell]))
         (some (fn [[cell crop]]
                 (let [plant (farming/in-the-way world cell)
                       able? (farming/skilled-enough? pawn crop)]
                   (cond
                     (and plant (or able? (farming/blocks-sowing? plant)))
                     (when (free? (:id plant))
                       (clear-job world pawn ctx plant))

                     (and able? (nil? plant))
                     (when-let [stand (stand-at world pawn ctx cell)]
                       (job/sow crop cell stand)))))))))

;; ---------------------------------------------------------------------------
;; Strolling. Somebody with nothing to do walks a little way, stands about, and walks
;; again, always around the colony. Every choice is a seeded draw from (world seed, tick,
;; pawn id), so it varies across pawns and ticks WITHOUT coupling to entity iteration
;; order (see sim.rng).
;; ---------------------------------------------------------------------------

(def ^:const ^:private stroll-radius 7)

(def ^:private stroll-offsets
  "[dx dy] of every cell within stroll-radius."
  (vec (for [dy (range (- stroll-radius) (inc stroll-radius))
             dx (range (- stroll-radius) (inc stroll-radius))
             :when (<= (+ (* dx dx) (* dy dy)) (* stroll-radius stroll-radius))]
         [dx dy])))

(def ^:const ^:private wall-near
  "A wall within this many cells is as good as any other to stroll around."
  35)

(def ^:const ^:private too-rough
  "Nobody ends a stroll on a cell that a route planner counts more than this for."
  10.0)

(def ^:private stroll-salt {:spot 7001 :wall 7002 :side 7003 :person 7004 :cell 7005 :pause 7006})

(defn- draws
  "`n` seeded picks from the vector `v`, lazily; nothing from an empty one."
  [world pawn salt n v]
  (when (seq v)
    (let [seed (rng/derive-seed (:rng-seed world 0) (:clock world 0) (:id pawn) (stroll-salt salt))]
      (->> (iterate (fn [[_ state]] (rng/pick state v)) (rng/pick seed v))
           (map first)
           (take n)))))

(defn- shift [[x y] [dx dy]]
  [(+ (long x) (long dx)) (+ (long y) (long dy))])

(def ^:private around
  (vec (for [dy [-1 0 1] dx [-1 0 1] :when (not= 0 dx dy)] [dx dy])))

(defn- colony-spot
  "Somewhere in the colony for `pawn` to stroll around: a gathering spot; with none, beside
   a wall, one nearby if possible; with none of those either, a colonist, who may be
   themselves."
  [world pawn ctx]
  (let [pos       (:pos pawn)
        reach?    #(regions/reachable? world pos %)
        near?     (fn [[x y]] (let [[px py] pos
                                    dx (- (long x) (long px))
                                    dy (- (long y) (long py))]
                                (<= (+ (* dx dx) (* dy dy)) (* wall-near wall-near))))
        by-walls  (->> (map (fn [wall side] (shift (:pos wall) side))
                            (draws world pawn :wall 40 @(:walls ctx))
                            (draws world pawn :side 40 around))
                       (filter #(and (pathgrid/standable? world %) (reach? %))))
        reachable #(->> % (map :pos) (filter reach?) first)]
    (or (reachable (draws world pawn :spot 20 @(:gather-spots ctx)))
        (first (filter near? by-walls))
        (first by-walls)
        (reachable (draws world pawn :person 20 @(:people ctx)))
        pos)))

(defn- stroll-goal
  "A cell near `spot` to stroll to: easy ground to stop on, that nobody else has taken.
   Failing that, any they can reach but a doorway or a place that is not safe, or nil."
  [world pawn ctx spot]
  (let [cells (->> (draws world pawn :cell 35 stroll-offsets)
                   (map #(shift spot %))
                   (filter #(and (regions/goes-to? world (:pos pawn) %)
                                 (not (trigger/unsafe? world %))
                                 (not (pathgrid/portal? (pathgrid/for-world world) (first %) (second %))))))
        free? #(not (or (contains? @(:taken ctx) %) (contains? (:new-goals ctx) %)))
        easy? #(and (pathgrid/standable? world %) (<= (pathgrid/plan-cost world %) too-rough))]
    (or (first (filter #(and (easy? %) (free? %)) cells))
        (first (filter free? cells))
        (first cells))))

(defn stroll-pause
  "The tick until which `pawn` stands about after a stroll."
  [world pawn]
  (+ (long (:clock world 0))
     (long (first (draws world pawn :pause 1 (vec (range 62 101)))))))

(defn give-wander
  "Nothing to do: a stroll around the colony, or around `spot`. nil right after one, which
   makes them stand about for a while, unless somebody else stands on the same cell."
  ([world pawn ctx] (give-wander world pawn ctx nil))
  ([world pawn ctx spot]
   (when (or (not (:strolled? pawn))
             (< 1 (long (get @(:taken ctx) (:pos pawn) 0))))
     (some-> (stroll-goal world pawn ctx (or spot (colony-spot world pawn ctx))) job/stroll))))

(defn- places-for
  "The storage cells that take some of `item`, best first: where the whole load fits, then
   the nearest to it. `open` are the cells to choose from."
  [ctx pawn item open]
  (let [ground @(:ground ctx)
        load   (min (long (:count item 1)) (job/carry-limit pawn item))]
    (->> open
         (filter #(pos? (entity/room ground item %)))
         (sort-by (juxt #(if (>= (entity/room ground item %) load) 0 1)
                        #(manhattan (:pos item) %)
                        identity)))))

(defn- give-haul
  "The nearest item lying about for which a stockpile has room, to the best cell for it.
   With no room it stays where it is. In RimWorld terms this is the Hauling WorkType's
   main WorkGiver."
  [world pawn ctx]
  (let [pos     (:pos pawn)
        claims  (:claims ctx)
        stacks  (:stacks @(:ground ctx))
        usable? (fn [target cell] (and (reservation/reservable? claims target (:id pawn))
                                       (regions/goes-to? world pos cell)))]
    (when (seq @(:loose ctx))
      (when-let [open (seq (filter #(and (usable? % %)
                                         (let [there (stacks %)]
                                           (or (nil? there)
                                               (< (long (:count there 1)) (entity/stack-limit there)))))
                                   @(:storage ctx)))]
        (->> @(:loose ctx)
             (filter #(usable? (:id %) (:pos %)))
             (sort-by (juxt #(manhattan pos (:pos %)) :id))
             (some (fn [item]
                     (when-let [dest (first (places-for ctx pawn item open))]
                       (job/haul (:id item) dest)))))))))

(defn- give-merge
  "Two part stacks of one kind in the same stockpile become one: the smaller is brought to
   the larger, which frees its cell. RimWorld's Merge WorkGiver, the last of Hauling."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        free?  #(and (reservation/reservable? (:claims ctx) (:id %) (:id pawn))
                     (reservation/reservable? (:claims ctx) (:pos %) (:id pawn))
                     (regions/goes-to? world pos (:pos %)))
        stacks (:stacks @(:ground ctx))
        size   #(long (:count % 1))]
    (some (fn [zone]
            (let [part (->> (:cells zone)
                            (filter @(:storage ctx))
                            (keep stacks)
                            (filter #(and (< (size %) (entity/stack-limit %)) (free? %)))
                            (sort-by (juxt #(manhattan pos (:pos %)) :id)))]
              (some (fn [item]
                      (some #(when (and (not= (:id %) (:id item))
                                        (= (:def %) (:def item))
                                        (>= (size %) (size item)))
                               (job/haul (:id item) (:pos %)))
                            part))
                    part)))
          (zone/zones world :stockpile))))

(defn- give-clear
  "Make room for the buildings to come: fell the nearest tree that stands on a site, or
   carry the nearest item off it, to the first cell around that has room."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        free?  #(reservation/reservable? claims % (:id pawn))]
    (->> (vals @(:obstacles ctx))
         (into [] (comp cat (filter #(and (free? (:id %)) (regions/goes-to? world pos (:pos %))))))
         (sort-by (juxt #(manhattan pos (:pos %)) :id))
         (some (fn [thing]
                 (if (= :tree (:kind thing))
                   (clear-job world pawn ctx thing)
                   (when-let [aside (->> (entity/outward world (:pos thing))
                                         (filter #(and (free? %)
                                                       (pos? (entity/room @(:ground ctx) thing %))))
                                         first)]
                     (job/haul (:id thing) aside))))))))

(defn- give-be-downed
  "Behavior while downed: the :downed job, which lies where it fell doing
   nothing until sim.health's capacities recover (the job self-completes)."
  [_world _pawn _ctx]
  (job/be-downed nil))

(defn- for-mind?
  "Is `entry` for somebody with `mind`?"
  [mind {:keys [minds]}]
  (cond (nil? minds)   (= :colonist mind)
        (= :all minds) true
        :else          (contains? minds mind)))

(defn state-of
  "The state that `pawn` cannot help being in right now, an entry of :think/state, or nil.
   Somebody in one does not do as they are told either."
  [world pawn]
  (let [mind (:mind pawn :colonist)]
    (first (filter #(and (for-mind? mind %) ((:when %) world pawn))
                   (plug/entries :think/state)))))

(defn obeys?
  "Does `pawn` do as they are told? Nobody does in a state they cannot help, but for one that says
   :takes-orders?."
  [world pawn]
  (let [state (state-of world pawn)]
    (or (nil? state) (boolean (:takes-orders? state)))))

(defn- free-doctor?
  "Could `d` come and treat `patient`? Not in their sleep, nor while waiting for a bandage of
   their own. Somebody bandaged and resting gets up for it."
  [world patient d]
  (and (:pos d)
       (not= (:id d) (:id patient))
       (nil? (state-of world d))
       (or (not= :sleep (:type (:job d)))
           (and (:patient? (:job d)) (not (health/needs-tending? d))))
       (pos? (long (:doctor (pawn-priorities d) 0)))
       (hands? d)
       (regions/reachable? world (:pos d) (:pos patient))))

(defn bed-for
  "The bed this pawn would lie down in, or nil: their own, else the best one that is
   nobody's, and of those the nearest. It must be free and within reach. One that is unfit to
   lie in, as things are now (point :unfit-bed), comes after all others."
  [world pawn ctx]
  (let [pos    (:pos pawn)
        unfit? (fn [bed] (some #((:unfit? %) world (:pos bed)) (plug/entries :unfit-bed)))
        owner  #(get @(:bed-owners ctx) (:id %))
        taken? #(some-> (owner %) (not= (:id pawn)))]
    (->> (entity/buildings world)
         (filter #(and (rest/bed? %)
                       (not (taken? %))
                       (reservation/reservable? (:claims ctx) (:id %) (:id pawn))
                       (regions/goes-to? world pos (:pos %))))
         (sort-by (juxt #(if (unfit? %) 1 0)
                        #(if (owner %) 0 1)
                        #(- (rest/quality %))
                        #(manhattan pos (:pos %))
                        :id))
         first)))

(defn give-patient
  "With a wound to dress and somebody to dress it, lie down and wait: a doctor cannot work
   on a patient who walks about. In a bed, or with none free, right here."
  [world pawn ctx]
  (when (and (health/needs-tending? pawn)
             (or (health/bleeding-out? pawn)
                 (some #(free-doctor? world pawn %) (entity/colonists world))))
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

(defn- give-tend
  "The nearest patient with a wound to dress. RimWorld's Doctor WorkType: tending stops the
   bleeding and speeds healing; the tend work ticks train Medicine. Somebody downed is
   carried to a bed first, if there is one and they have the time."
  [world pawn ctx]
  (some (fn [q]
          (when-let [stand (nearest-stand world pawn ctx (adjacent-passable world (:pos q)))]
            (job/tend (:id q) stand)))
        (patients-for pawn ctx #(and (health/needs-tending? %)
                                     (or (health/bleeding-out? %)
                                         (nil? (bed-to-carry-to world % ctx)))))))

(defn- give-emergency-tend
  "The nearest patient who will be dead within hours without a bandage."
  [world pawn ctx]
  (give-tend world pawn (update ctx :patients #(delay (filterv health/bleeding-out? @%)))))

(defn- give-feed
  "The nearest hungry patient who cannot or should not get up to eat, and food for them. Like
   treatment, it comes after a bed."
  [world pawn ctx]
  (some (fn [q]
          (when-let [food (food-for world pawn q ctx)]
            (when-let [stand (nearest-stand world pawn ctx (adjacent-passable world (:pos q)))]
              (job/feed (:id q) (:id food) stand))))
        (patients-for pawn ctx #(and (rest/to-feed? %)
                                     (nil? (bed-to-carry-to world % ctx))))))

(defn- give-rescue
  "The nearest colonist lying where they fell, to carry to a bed."
  [world pawn ctx]
  (some (fn [q]
          (when (regions/goes-to? world (:pos pawn) (:pos q))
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
                           :let  [stand (nearest-stand world pawn ctx (adjacent-stand-cells world b)
                                                       #(if (behind? b %) 0 1))]
                           :when stand]
                       [b stand])]
      (when (seq candidates)
        (let [[b stand] (first (sort-by (fn [[b _]] [(manhattan pos (:pos b)) (:id b)])
                                        candidates))]
          (job/research (:id b) stand))))))

(defn give-sleep
  "Go to bed, or with no bed to go to, lie down on the ground right here."
  [world pawn ctx]
  (job/sleep (:id (bed-for world pawn ctx))))

(def ^:private breaking-point
  "Below how much of a need somebody in a mental break sees to it after all."
  {:food 0.05 :rest 0.15})

(defn- give-mental-break
  "Behavior while in a mental break: stroll about, from wherever they are, until sim.mental
   ends the break. No work, and no food or sleep before they are close to dropping. Once
   asleep they are over it."
  [world pawn ctx]
  (let [out-of? (fn [k] (<= (double (get-in pawn [:needs k] 1.0)) (double (breaking-point k))))]
    (or (when (out-of? :food) (give-eat world pawn ctx))
        (when (out-of? :rest) (give-sleep world pawn ctx))
        (give-wander world pawn ctx (:pos pawn)))))

(defn give-up-waiting-system
  "Normal band, each pawn on its rare tick: somebody who lay down on the bare ground for a
   doctor gets up again when there is none to come any more. One in a bed is as well off
   there, and one bleeding to death stays down whatever happens."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w id]
              (let [pawn (when (schedule/due? clock interval id) (entity/entity w id))
                    job  (:job pawn)]
                (if (and (:patient? job)
                         (nil? (:bed-id job))
                         (health/needs-tending? pawn)
                         (not (health/bleeding-out? pawn))
                         (nil? (reservation/claimant w id))
                         (not-any? #(free-doctor? w pawn %) (entity/colonists w)))
                  (entity/update-entity w id assoc :job nil :idle-until nil)
                  w)))
            world
            (get-in world [:kinds :pawn]))))

;; ---------------------------------------------------------------------------
;; What the core plugs in. The order is RimWorld's, between the types of work and within them.
;; ---------------------------------------------------------------------------

(def ^:const last-resort
  "The :order of what comes after everything else, whatever a system adds."
  10000)

;; The downed do nothing at all. Somebody breaking down loiters, and eats or goes to bed only
;; when close to dropping, until sim.mental ends it.
(plug/add-all! :think/state
  [{:id :downed       :when downed?          :give give-be-downed :minds :all}
   {:id :mental-break :when in-mental-break? :give give-mental-break}])

;; A life at stake comes before food and sleep: whoever is bleeding to death lies down for the
;; doctor, and a doctor goes to them. Eating comes before sleep, however tired they are, so
;; that hunger does not get them up again.
(plug/add-all! :think/reflex
  [{:id :bleeding :when bleeding-out? :give give-patient}
   {:id :on-call  :when on-call?      :give give-emergency-tend}
   {:id :eat      :when hungry?       :give give-eat}
   {:id :sleep    :when rest/tired?   :give give-sleep}])

(plug/add! :think/idle {:id :stroll :order last-resort :give give-wander})

;; First be treated, treat others, then stay in bed until healed, then what takes a moment and
;; no skill (Basic: opening things), all before building. Research is what is left to do when
;; all else is done, so a colony that wants to learn faster gives somebody a better priority
;; for it.
(plug/add-all! :work/type
  [{:id :patient  :label "Patient"  :sign :patient  :handless? true}
   {:id :doctor   :label "Doctor"   :sign :doctor}
   {:id :bed-rest :label "Bed rest" :sign :bed      :handless? true}
   {:id :basic    :label "Basic"    :sign :basic}
   {:id :build    :label "Build"    :sign :build}
   {:id :grow     :label "Grow"     :sign :grow}
   {:id :mine     :label "Mine"     :sign :mine}
   {:id :chop     :label "Plants"   :sign :plants}
   {:id :haul     :label "Haul"     :sign :haul}
   {:id :research :label "Research" :sign :research}])

;; Haulers bring material to building sites too, once nothing is left lying about.
(plug/add-all! :work/giver
  [{:id :patient     :work {:patient 10}         :give give-patient}
   {:id :tend        :work {:doctor 10}          :give give-tend}
   {:id :feed        :work {:doctor 20}          :give give-feed}
   {:id :rescue      :work {:doctor 30}          :give give-rescue}
   {:id :recover     :work {:bed-rest 10}        :give give-recover}
   {:id :open        :work {:basic 10}           :give give-open}
   {:id :roof        :work {:build 10}           :give give-roof}
   {:id :unroof      :work {:build 20}           :give give-unroof}
   {:id :clear       :work {:build 30 :haul 20}  :give give-clear}
   {:id :construct   :work {:build 40}           :give give-construct}
   {:id :deliver     :work {:build 50 :haul 30}  :give give-deliver}
   {:id :open-first  :work {:build 60}           :give give-open-first}
   {:id :deconstruct :work {:build 70}           :give give-deconstruct}
   {:id :harvest     :work {:grow 10}            :give give-harvest}
   {:id :sow         :work {:grow 20}            :give give-sow}
   {:id :mine        :work {:mine 10}            :give give-mine}
   {:id :chop        :work {:chop 10}            :give give-chop}
   {:id :haul        :work {:haul 10}            :give give-haul}
   {:id :merge       :work {:haul 40}            :give give-merge}
   {:id :research    :work {:research 10}        :give give-research}])

;; ---------------------------------------------------------------------------
;; The work-priority matrix (the Work pane).
;; ---------------------------------------------------------------------------

(defn work-types
  "The kinds of work, {:id :label :handless?}, in the order of the columns, which also
   decides between two of the same priority."
  []
  (plug/entries :work/type))

(def ^:private givers
  "() -> {work-type [give ...]}, each in the order they are asked."
  (plug/view :work/giver
             (fn [entries]
               (reduce (fn [m [_ _ work-type give]] (update m work-type (fnil conj []) give))
                       {}
                       (sort-by (juxt first second)
                                (for [{:keys [id work give]} entries, [work-type order] work]
                                  [order id work-type give]))))))

(def ^:const default-priority 3)   ; 1 = highest .. 4 = lowest; 0 / absent = disabled

(def default-priorities
  "() -> the priorities of somebody nobody has given any: every work type at the middle
   level, so they work in the order of `work-types`."
  (plug/view :work/type #(zipmap (map :id %) (repeat default-priority))))

(def priority-cycle
  "Click-cycle order for a cell of the Work pane: 1 (highest urgency) .. 4 (lowest), then
   off, then wrap."
  [1 2 3 4 0])

(defn next-priority
  "The priority a cell of the Work pane takes when clicked: the next value in priority-cycle.
   nil/absent is treated as the default, so a first click moves off the default."
  [p]
  (let [p   (long (or p default-priority))
        idx (.indexOf ^java.util.List priority-cycle (long p))]
    (nth priority-cycle (mod (inc (max 0 idx)) (count priority-cycle)))))

(defn pawn-priorities
  "A pawn's work-type -> priority map, merged over the defaults. A priority of 0
   (or a work type the pawn explicitly disables) is OFF. Plain world state on the
   pawn, so it saves for free."
  [pawn]
  (merge (default-priorities) (:work-priorities pawn)))

(defn sower?
  "Is there anybody who can and will sow `crop`?"
  [world crop]
  (boolean (some #(and (not (health/downed? %))
                       (pos? (long (:grow (pawn-priorities %) 0)))
                       (farming/skilled-enough? % crop))
                 (entity/colonists world))))

(defn- enabled-work
  "The pawn's ENABLED work types (priority > 0) that it has the hands for, most-urgent
   first: a lower priority NUMBER wins, and equal ones keep the order of work-types."
  [pawn]
  (let [prios (pawn-priorities pawn)
        hands (hands? pawn)]
    (->> (work-types)
         (filter #(and (pos? (long (get prios (:id %) 0)))
                       (or hands (:handless? %))))
         (sort-by #(long (get prios (:id %)))))))

(defn- work-job
  "First job from the pawn's enabled work types, scanned in priority order; within
   a work type the givers are tried in their order. Nil when no enabled work
   type yields a job."
  [world pawn ctx]
  (let [givers (givers)]
    (some (fn [{:keys [id]}]
            (some (fn [give] (give world pawn ctx)) (givers id)))
          (enabled-work pawn))))

(defn deliberate
  "Pure (world, pawn) -> job-or-nil: a STATE they cannot help, which decides alone, even
   when it has nothing for them; else a REFLEX; else, for a colonist, the highest-PRIORITY
   enabled WORK type that yields a job; else something to pass the time.
   A caller deliberating for many pawns passes a shared `ctx` (see `context`); the
   2-arity builds a fresh one."
  ([world pawn] (deliberate world pawn (context world)))
  ([world pawn ctx]
   (let [mind   (:mind pawn :colonist)
         holds? (fn [entry] (and (for-mind? mind entry) ((:when entry) world pawn)))
         give   (fn [entry] ((:give entry) world pawn ctx))]
     (if-let [state (state-of world pawn)]
       (give state)
       (or (some #(when (holds? %) (give %)) (plug/entries :think/reflex))
           (when (= :colonist mind) (work-job world pawn ctx))
           (some #(when (for-mind? mind %) (give %)) (plug/entries :think/idle)))))))
