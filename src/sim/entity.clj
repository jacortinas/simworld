(ns sim.entity
  "Pawn/entity creation and queries.

   Entities are persistent maps keyed by integer id in `(:entities world)`.
   This is the 'maps of components' strategy from the architecture notes —
   readable, REPL-friendly, fine up to a few hundred entities. When we later
   need 10k+ entities we'll move to column-store, but the public API in this
   namespace is what callers depend on, so it stays stable.

   Three DERIVED indexes ride alongside `(:entities world)`, all rebuilt on load
   and stripped on save (the map of entities is the only source of truth):
   `:ticker-type` (:never/:rare/:long) places an entity in the scheduler's
   rare/long bucket index (see sim.schedule); `:kind` (:pawn/:item/:tree) places
   it in the `:kinds` index, a per-kind sorted set of ids that pawns/items/trees
   read, turning their O(all-entities) filter into an O(of-that-kind) lookup; and
   `:item-cells` maps a cell to the ids of the items lying in it, which is asked at
   every step anybody takes.
   add-entity/remove-entity are the lifecycle chokepoint that keeps them in sync
   (update-entity too, for items that move); reindex/`reindex-kinds` rebuild them."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:private template-keys
  "Thing-def keys copied verbatim onto a constructed entity (construction-time
   content — designer-tunable). Engine fields (:id/:def/:pos) and runtime
   scaffolding (:job/:carrying/:carried-by, added by the typed wrappers) are NOT
   here: content and mechanism never mix in one map. Keep in sync with
   sim.defs/::thing-entry's opt-keys — a content key absent here is silently
   dropped at construction (acceptable at small scale; derive one from the other
   when thing-defs proliferate)."
  [:kind :ticker-type :move-ticks :needs :material :traits :skills :graphic :blocks-path? :portal? :open-ticks :size :standing?])

(defn make-thing
  "Construct an entity instance of thing-def `def-id` at [x y]. Reads the
   immutable def for construction-time content (kind, ticker-type, needs,
   move-ticks, material, traits, skills) and stamps the engine fields (:def
   back-ref, pos). The :id is NOT stamped here: it is minted later, at insertion,
   by add-entity (mint-at-add), so the id counter can live in the world rather
   than a process-global atom. Pure: does NOT insert into the world (use
   sim.world/spawn-pawn, sim.entity/add-entity, or sim.entity/spawn).

   Throws if `def-id` is unknown: constructing an undefined type is a caller bug,
   not a degraded runtime reference (contrast defs/terrain, which falls back to
   grass). This fail-fast asymmetry is what makes construction-time def reads
   safe: a silent fallback would spawn the wrong entity."
  [def-id [x y]]
  (let [d (or (defs/thing def-id)
              (throw (ex-info (str "Unknown thing-def: " def-id) {:def-id def-id})))]
    (-> (select-keys d template-keys)
        (assoc :def def-id :pos [x y]))))

;; ---------------------------------------------------------------------------
;; Typed constructors — thin wrappers over make-thing. They add only runtime
;; scaffolding (never content): a pawn starts with no job and carries nothing;
;; a ground item is carried by no one.
;;
;; An item lives at `:pos [x y]` while on the ground. On pickup its `:pos`
;; becomes nil and `:carried-by` is the pawn's id; the pawn's `:carrying` is the
;; item's id; drop reverses both. The item stores only its `:material` keyword
;; (copied from the thing-def); the material DEFS (weight/char) are content in
;; sim.defs (resources/defs/materials.edn), resolved at use time.
;; ---------------------------------------------------------------------------

(defn make-pawn
  "Construct a new pawn (the :colonist thing-def) named `name` at [x y].
   Pure — does NOT insert into the world. Use `sim.world/spawn-pawn` for that."
  [name pos]
  (-> (make-thing :colonist pos)
      (assoc :name name :job nil :carrying nil)))

(defn make-item
  "Construct an item of thing-def `def-id` at [x y], a STACK of `count` units
   (default 1). `def-id` is the item thing-def id (== material keyword for the
   current 1:1 content: :wood/:food/:stone). The :count is the stack size:
   colonists take what they need of it (`pick-up`), and `place` puts it down."
  ([def-id pos] (make-item def-id pos 1))
  ([def-id pos count]
   (assoc (make-thing def-id pos) :carried-by nil :count (long count))))

;; Trees are passable flora: one can push through, at a price (sim.pathgrid), but not
;; stop there (RimWorld's model: walk through, chop later), unless it is a :standable? bush.
;; They GROW and come up by themselves (sim.flora), and are felled for wood or picked for
;; berries (sim.job :chop).
(defn make-flora
  "Construct flora of thing-def `def-id` (any :kind :tree def: an oak, a
   sunflower) at [x y]. Stamps :growth (runtime state, like a pawn's :job)
   defaulting to 1.0 = MATURE; what comes up wild starts low (sim.flora). Pure: does NOT
   insert.

   The def-id parameter is what lets a second species exist at all: the older
   make-tree hardcoded :tree, so a sunflower was unconstructible."
  ([def-id pos] (make-flora def-id pos 1.0))
  ([def-id pos growth] (assoc (make-thing def-id pos) :growth (double growth))))

(defn make-tree
  "Construct an ordinary tree (the :tree thing-def) at [x y]. The common case of
   make-flora, kept as its own name because worldgen and sim.flora read as prose
   with it. Pure: does NOT insert."
  ([pos] (make-flora :tree pos 1.0))
  ([pos growth] (make-flora :tree pos growth)))

;; A built structure: the finished form of a buildable def, with its path flags
;; (:blocks-path? / :portal? / :open-ticks) intact from the def. A door (any def
;; with :open-ticks) starts CLOSED (:open 0, dynamic movement state driven by
;; sim.door, never in the PathGrid). This is the PROMOTION target a blueprint
;; becomes (sim.job's :construct) and the generic make-building/make-door delegate
;; to, so all three share one definition of "built".
(defn make-built
  "Construct the BUILT form of buildable def `def-id` at [x y]: the finished
   structure (:state :built) with its path flags restored from the def; a door
   also starts CLOSED. Pure -- does NOT insert."
  [def-id pos]
  (cond-> (assoc (make-thing def-id pos) :state :built)
    (:open-ticks (defs/thing def-id)) (assoc :open 0)))

(defn promote-blueprint
  "The BUILT form of blueprint `b`, REUSING its id and pos. Re-applies the def
   template so the path flags make-blueprint stripped (:blocks-path? / :portal? /
   :open-ticks) are restored; a door re-closes (:open 0); a multi-cell :size is
   preserved. Promotion is remove-entity + add-entity of this value: reusing the id
   mints NO new id (so the tick stays a pure world->world fn, no global-counter
   side effect mid-tick), yet disj-then-conj still changes the (:kinds :building)
   set OBJECT, so the identity-keyed sim.pathgrid memo rebuilds and the finished
   wall blocks paths. Pure."
  [b]
  (let [def-id (:def b)
        d      (defs/thing def-id)]
    (cond-> (-> (select-keys d template-keys)
                (assoc :id (:id b) :def def-id :pos (:pos b) :state :built))
      (:size b)       (assoc :size (:size b))
      (:open-ticks d) (assoc :open 0))))

(defn make-building
  "Construct a built wall (the :wall thing-def) at [x y]. Pure -- does NOT insert."
  [pos]
  (make-built :wall pos))

(defn make-door
  "Construct a built door (the :door thing-def) at [x y], CLOSED. Pure -- does
   NOT insert."
  [pos]
  (make-built :door pos))

;; A blueprint: a building DESIGNATED but not yet built. Same :kind :building as
;; the finished structure (so it rides the :kinds index, footprint, and selection
;; for free), but in :state :blueprint and with its path-affecting flags STRIPPED
;; (:blocks-path?/:portal?/:open-ticks): a ghost must not block pathing, act as a
;; region portal, or be animated as a door. Those flags are restored only when the
;; blueprint is PROMOTED to its built form (sim.job's :construct), which goes
;; through remove-entity + add-entity so the (:kinds :building) set identity
;; changes and the sim.pathgrid memo rebuilds (an in-place update would leave the
;; finished wall non-blocking). :delivered tallies materials hauled to the site so
;; far (material-kw -> count); :work-done accumulates construction labor. The bill
;; (:cost) and labor target (:work-to-build) are read from the def at job time,
;; never stamped on the instance.
(defn make-blueprint
  "Construct a blueprint of buildable def `def-id` at [x y]: a :state :blueprint
   building that neither blocks paths nor acts as a portal while ghosted. Pure --
   does NOT insert."
  [def-id pos]
  (-> (make-thing def-id pos)
      (dissoc :blocks-path? :portal? :open-ticks)
      (assoc :state :blueprint :delivered {} :work-done 0)))

(defn blueprint?
  "Is this entity an unbuilt blueprint?"
  [e]
  (= :blueprint (:state e)))

(defn built?
  "Is this entity a finished, built structure?"
  [e]
  (= :built (:state e)))

(defn sealed?
  "Is this entity a container that nobody has opened yet? What is in it is its :holds
   (places.finds)."
  [e]
  (some? (:holds e)))

;; ---------------------------------------------------------------------------
;; Queries — operate on the world map.
;; Defined before any helpers that consume them so a cold-start load resolves
;; forward references correctly (REPL reloads are forgiving; `clj -M` is not).
;; ---------------------------------------------------------------------------

(defn entity
  "Look up an entity by id. Returns nil if not present."
  [world id]
  (get (:entities world) id))

(defn all-entities
  "Sequence of all entities in the world."
  [world]
  (vals (:entities world)))

;; pawns/items/trees read the derived :kinds index, NOT (vals :entities): an
;; O(of-that-kind) lookup, ascending by id (the index is a sorted-set per kind).
;; `keep` (not `map`) defensively skips an id missing from :entities, mirroring
;; sim.schedule/due-entities. The ascending order makes per-kind iteration
;; deterministic without a per-call sort.

(defn pawns
  "Sequence of all pawn entities, ascending by id."
  [world]
  (keep #(entity world %) (get-in world [:kinds :pawn])))

(defn faction
  "The side `pawn` is on: :colony, or the id of a :faction def. On the pawn it is :faction,
   which our own people do not have."
  [pawn]
  (:faction pawn :colony))

(defn ours?
  "Is `pawn` one of the colony?"
  [pawn]
  (nil? (:faction pawn)))

(defn side
  "What the player reads for the side `pawn` is on; nil for one of ours."
  [pawn]
  (when-not (ours? pawn)
    (:label (defs/entry :faction (faction pawn)) "Stranger")))

(defn colonists
  "Sequence of the colony's own people, ascending by id. `pawns` is everybody on the map:
   take that for what is true of any body (it stands in the way, it bleeds, it makes a
   noise), and this one for what the colony does, knows or cares about."
  [world]
  (filter ours? (pawns world)))

(defn items
  "Sequence of all item entities, ascending by id."
  [world]
  (keep #(entity world %) (get-in world [:kinds :item])))

(defn trees
  "Sequence of all tree entities, ascending by id."
  [world]
  (keep #(entity world %) (get-in world [:kinds :tree])))

(defn buildings
  "Sequence of all building entities, ascending by id."
  [world]
  (keep #(entity world %) (get-in world [:kinds :building])))

(defn blueprints
  "Sequence of all unbuilt blueprint buildings, ascending by id. Blueprints share
   :kind :building with finished structures, so this filters `buildings` by
   :state; callers wanting only built structures filter on `built?`."
  [world]
  (filter blueprint? (buildings world)))

;; ---------------------------------------------------------------------------
;; Building footprints. A building occupies its :size [w h] rectangle anchored at
;; :pos (the minimum corner), extending +x/+y. :size defaults to [1 1], so an
;; ordinary single-tile building (a wall, today's door) behaves exactly as
;; before. Multi-cell support concentrates here + in sim.pathgrid (which stamps
;; every footprint cell); regions/rooms ride the PathGrid and need no change.
;; ---------------------------------------------------------------------------

(defn footprint
  "The cells a building occupies (its :size [w h] rect from :pos), as a seq of
   [x y]. Pure."
  [building]
  (let [[ox oy] (:pos building)
        [w h]   (:size building [1 1])
        ox (long ox) oy (long oy)]
    (for [dy (range h) dx (range w)]
      [(+ ox (long dx)) (+ oy (long dy))])))

(defn building-covers?
  "True iff `building`'s footprint includes cell [x y]. O(1) rectangle test (no
   footprint seq allocation)."
  [building [x y]]
  (let [[ox oy] (:pos building)
        [w h]   (:size building [1 1])
        x (long x) y (long y) ox (long ox) oy (long oy)]
    (and (<= ox x (+ ox (long w) -1))
         (<= oy y (+ oy (long h) -1)))))

(defn building-at
  "First building whose footprint covers [x y], or nil. Footprint-aware: a
   multi-cell building is found from ANY of its cells, not just its origin."
  [world [x y]]
  (first (filter #(building-covers? % [x y]) (buildings world))))

(defn items-at
  "Sequence of all items currently at [x y], ascending by id."
  [world pos]
  (keep #(entity world %) (get-in world [:item-cells pos])))

(defn entity-at
  "Return the first entity at [x y], or nil. Linear scan — fine at toy scale,
   will need a spatial index later."
  [world pos]
  (->> (all-entities world)
       (filter #(= pos (:pos %)))
       first))

;; ---------------------------------------------------------------------------
;; Kind index — DERIVED state mirroring :schedule: a per-kind sorted set of ids,
;; maintained at the add-entity/remove-entity chokepoint, rebuilt from :entities
;; by reindex-kinds on load (sim.save strips it before freezing). Sorted sets
;; (not hash sets) make pawns/items/trees iterate ascending by id.
;; ---------------------------------------------------------------------------

(def ^:private known-kinds [:pawn :item :tree])

(defn empty-kinds
  "Fresh :kinds value: an empty sorted-set per known kind. add-entity fnil-creates
   any kind absent here, so a future kind indexes itself without editing this."
  []
  (zipmap known-kinds (repeat (sorted-set))))

(defn- lay
  "Note in :item-cells that item `id` lies at `pos` (nil when it is being carried)."
  [world id pos]
  (cond-> world pos (update-in [:item-cells pos] (fnil conj (sorted-set)) id)))

(defn- lift
  "Undo `lay`; an emptied cell leaves the map."
  [world id pos]
  (let [left (disj (get-in world [:item-cells pos] #{}) id)]
    (if (seq left)
      (assoc-in world [:item-cells pos] left)
      (update world :item-cells dissoc pos))))

(defn- index-kind
  "Add an entity's id to its kind's set, creating the set if absent."
  [world {:keys [id kind pos]}]
  (cond-> (update-in world [:kinds kind] (fnil conj (sorted-set)) id)
    (= :item kind) (lay id pos)))

(defn- dated
  "`entity` with the tick it :spoils-at, if it is a new stack of something that spoils."
  [world entity]
  (let [days (when-not (:spoils-at entity) (:keeps-days (defs/thing (:def entity))))]
    (cond-> entity
      days (assoc :spoils-at (+ (long (:clock world 0))
                                (long (* (double days) (long calendar/ticks-per-day))))))))

(defn- unindex-kind
  "Remove an entity's id from its kind's set. No-op on a world without :kinds."
  [world {:keys [id kind pos]}]
  (cond-> world
    (get-in world [:kinds kind]) (update-in [:kinds kind] disj id)
    (= :item kind)               (lift id pos)))

(defn reindex-kinds
  "Rebuild :kinds and :item-cells from scratch from (:entities world). Idempotent. Used
   on load and as a repair when the index might be stale or absent."
  [world]
  (reduce index-kind
          (assoc world :kinds (empty-kinds) :item-cells {})
          (vals (:entities world))))

;; max-entity-id is defined BEFORE its caller add-entity so a cold-start compile
;; (clj -M, top-to-bottom, no forgiving reload) resolves it: add-entity's mint
;; fallback calls it when a world lacks :next-entity-id.
(defn max-entity-id
  "Highest entity id in `world`, or 0 if there are none. Pure."
  ^long [world]
  (reduce max 0 (keys (:entities world))))

;; ---------------------------------------------------------------------------
;; Updates: return modified world maps
;; ---------------------------------------------------------------------------

(defn add-entity
  "Insert an entity and register it in the derived indexes (the lifecycle
   chokepoint): the :kinds set for its kind and the schedule bucket for its
   ticker-type. index-kind fnil-creates a missing :kinds; schedule/register is a
   no-op on a world without :schedule.

   The id MINT POINT (mint-at-add): an entity arriving WITHOUT an :id is minted a
   fresh one from the world's :next-entity-id counter. The counter lives in the
   world (like :next-zone-id), so it saves for free and needs no process-global
   atom. An entity that ALREADY carries an :id is honored as-is and mints nothing:
   that is promote-blueprint (which reuses the blueprint id) and every entity
   thawed from a save. The :id is stamped BEFORE index-kind/schedule/register,
   both of which read it. On a world lacking :next-entity-id (an old save, or a
   defonce'd world surviving a code reload), the mint self-heals to
   (inc (max-entity-id world)): derive the id once and set the counter FROM it, so
   the absent-key case lands at max+2 (monotonic, collision-free) rather than
   resetting."
  [world entity]
  (if (:id entity)
    (-> world
        (assoc-in [:entities (:id entity)] entity)
        (index-kind entity)
        (schedule/register entity))
    (let [id (or (:next-entity-id world) (inc (max-entity-id world)))
          e  (assoc (dated world entity) :id id)]
      (-> world
          (assoc :next-entity-id (inc id))
          (assoc-in [:entities id] e)
          (index-kind e)
          (schedule/register e)))))

(defn remove-entity
  "Remove an entity and unregister it from both derived indexes."
  [world id]
  (if-let [e (get-in world [:entities id])]
    (-> world
        (update :entities dissoc id)
        (unindex-kind e)
        (schedule/unregister e))
    world))

(defn update-entity
  "Apply f to the entity with the given id; (f entity & args) -> new-entity."
  [world id f & args]
  (if-let [e (get-in world [:entities id])]
    (let [e' (apply f e args)
          w  (assoc-in world [:entities id] e')]
      (if (and (= :item (:kind e)) (not= (:pos e) (:pos e')))
        (-> w (lift id (:pos e)) (lay id (:pos e')))
        w))
    world))

;; ---------------------------------------------------------------------------
;; Stacks on the ground: one to a cell, and no more units than its :stack-limit.
;; Everything put down goes through `place`, which never loses a unit.
;; ---------------------------------------------------------------------------

(defn stack-limit
  "The most units of `item` that one cell holds."
  ^long [item]
  (long (:stack-limit (defs/thing (:def item)) 1)))

(defn ground
  "What is in the way of putting things down, for `room`: :stacks (cell -> the item on it)
   and :sites (every cell of a building, finished or planned). O(items + buildings), so
   build it once for many cells."
  [world]
  {:stacks (into {} (keep #(when (:pos %) [(:pos %) %])) (items world))
   :sites  (into #{} (mapcat footprint) (buildings world))})

(defn alike?
  "Are the stacks `a` and `b` of one kind, so that they can be one stack? Not if one has another :mark, plain
   data that whoever made it put there and that is true of all of it."
  [a b]
  (and (= (:def a) (:def b)) (= (:mark a) (:mark b))))

(defn room
  "How many more units of `item` fit on `cell`."
  ^long [{:keys [stacks sites]} item cell]
  (let [there (stacks cell)]
    (cond
      (sites cell)                  0
      (nil? there)                  (stack-limit item)
      (= (:id there) (:id item))    0
      (alike? there item)           (max 0 (- (stack-limit item) (long (:count there 1))))
      :else                         0)))

(defn outward
  "`cell`, then the cells one can walk to from it, nearest first. Straight steps only, so
   it never looks past the corner of a wall."
  [world cell]
  (let [{:keys [width height] :as grid} (:grid world)
        walls (into #{} (comp (filter :blocks-path?) (mapcat footprint)) (buildings world))
        open? (fn [[x y :as c]]
                (and (tile/in-bounds? width height x y)
                     (tile/passable? (tile/tile-at grid x y))
                     (not (walls c))))
        rings (fn rings [ring seen]
                (when (seq ring)
                  (lazy-cat ring
                            (let [ring' (distinct
                                         (for [[x y] ring
                                               [dx dy] [[0 -1] [-1 0] [1 0] [0 1]]
                                               :let  [c [(+ (long x) (long dx)) (+ (long y) (long dy))]]
                                               :when (and (not (seen c)) (open? c))]
                                           c))]
                              (rings ring' (into seen ring'))))))]
    (rings [cell] #{cell})))

(defn- join
  "`stack` with `n` units of `item` added. What spoils then keeps for as long as the two did
   on average, by how much there is of each, and what they suffered is shared the same way."
  [stack item n]
  (let [n       (long n)
        there   (long (:count stack 1))
        all     (+ there n)
        average (fn [a b] (/ (+ (* there a) (* n b)) all))
        fresh   (:spoils-at item)]
    (cond-> (assoc stack :count all)
      fresh                               (assoc :spoils-at (long (average (:spoils-at stack fresh) fresh)))
      (or (:damage stack) (:damage item)) (assoc :damage (average (:damage stack 0.0) (:damage item 0.0))))))

(defn place
  "Put `item` on the ground at `cell`: a carried stack, one lying somewhere else, or a new
   one without an :id. It joins stacks of its kind, and what does not fit goes to the
   nearest cells with room. With none anywhere it all lies on `cell`."
  [world item cell]
  (let [ground (ground world)
        item   (if (:id item) (entity world (:id item)) (dated world item))]
    (loop [world world
           left  (long (:count item 1))
           own   (:id item)                      ; until the item itself has a new place
           cells (outward world cell)]
      (let [c     (first cells)
            n     (if c (min left (room ground item c)) left)
            there (get-in ground [:stacks c])
            stack {:count n :pos (or c cell) :carried-by nil}]
        (cond
          (nil? item)            world
          (zero? left)           (if own (remove-entity world own) world)
          (zero? n)              (recur world left own (rest cells))
          there                  (recur (update-entity world (:id there) join item n)
                                        (- left n) own (rest cells))
          own                    (recur (update-entity world own merge stack) (- left n) nil (rest cells))
          :else                  (recur (add-entity world (merge (dissoc item :id) stack))
                                        (- left n) nil (rest cells)))))))

(defn drop-carried
  "Pawn `id` lets go of whatever they carry, where they stand (see `place`): the clean way
   to interrupt a haul, so the item is left behind rather than orphaned."
  [world id]
  (let [{:keys [carrying pos]} (entity world id)
        held  (entity world carrying)
        world (if carrying (update-entity world id assoc :carrying nil) world)]
    (cond
      (nil? held)            world
      (= :item (:kind held)) (place world held pos)
      :else                  (update-entity world carrying assoc :carried-by nil :pos pos))))   ; somebody

;; Takes from a stack: `spawn` (below) is what hands back the new half's id.
(declare spawn)

(defn pick-up
  "Pawn `id` takes `n` units of the grounded stack `item-id` into their hands: the whole
   stack when that is all of it, else a new stack split off. A no-op if it is gone."
  [world id item-id n]
  (let [{:keys [pos] :as item} (entity world item-id)
        have (long (:count item 1))
        n    (long n)]
    (cond
      (nil? pos)
      world

      (>= n have)
      (-> world
          (update-entity item-id assoc :carried-by id :pos nil)
          (update-entity id assoc :carrying item-id))

      :else
      (let [[world' taken] (spawn (update-entity world item-id assoc :count (- have n))
                                  (-> (dissoc item :id)
                                      (assoc :count n :carried-by id :pos nil)))]
        (update-entity world' id assoc :carrying (:id taken))))))

(defn move-entity
  "Set the position of an entity to [x y]."
  [world id pos]
  (update-entity world id assoc :pos pos))

(defn spawn
  "Alloc + stamp + insert `entity` into `world`, returning [world' stamped-entity].
   For setup/REPL/test callers that need the id-bearing value back (add-entity
   alone returns only the world, since the tick path never needs the value).
   Robust to either add-entity branch: an id-less entity is minted (the just-minted
   id is (dec (:next-entity-id world')) after a single add); a pre-stamped entity
   (promotion/thawed) is honored and recovered by its own :id."
  [world entity]
  (let [w' (add-entity world entity)
        id (or (:id entity) (dec (long (:next-entity-id w'))))]
    [w' (get-in w' [:entities id])]))
