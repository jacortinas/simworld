(ns sim.storyteller
  "The event director (RimWorld's AI Storyteller): decides WHEN a story beat
   fires and WHAT it is, then ENQUEUES it; execution is events/handle, so the
   decision and the effect stay separately testable and every incident logs
   through the existing pipeline.

   Pacing is CONTENT (storytellers.edn), so a Randy/Phoebe analogue is an EDN
   entry. The incident POOL is content too (incidents.edn); the executors here
   are code matched by id, the think-tree's content-points-at-code seam.

   RimWorld's rules: one certain incident to open with, then a mean time between
   them. Each one first rolls whether it brings a newcomer, which gets rarer the more
   people there are and just after somebody joined; otherwise it is drawn from the rest
   by weight, and what came lately is unlikely to come again.

   Three incidents ride systems that already exist:
     :wanderer-joins  somebody (sim.pawngen) asks to join, in a letter that waits a day.
                      They exist only in that letter until the player says yes; then they
                      walk in at the map edge.
     :resource-drop   cargo pods: stacks of one material come down around a spot under
                      the open sky.
     :cold-snap       a lingering weather beat in :active-incidents; while it
                      lasts, OUTDOOR pawns are cold (sim.mood).

   Determinism: every roll derives from (:rng-seed world) + clock + a salt via
   rng/derive-seed, so a same-seed run replays the same incident timeline.
   World state, plain data, saves for free:
     :storyteller      {:def         storyteller-id
                        :last-joined tick          ; when somebody last joined
                        :fired       {incident tick}
                        :recent      [incident ...]}  ; the last five, newest first
     :active-incidents [{:def :since :until} ...]
   The system is normal-band + self-throttled (the roof-collapse pattern), one cheap
   mod check per tick."
  (:require
   [clojure.string :as str]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.events  :as events]
   [sim.letters :as letters]
   [sim.log     :as log]
   [sim.mood    :as mood]
   [sim.pathgrid :as pathgrid]
   [sim.pawngen :as pawngen]
   [sim.regions :as regions]
   [sim.research :as research]
   [sim.rng     :as rng]
   [sim.roof    :as roof]
   [sim.tile    :as tile]))

(set! *warn-on-reflection* true)

(def ^:const check-interval
  "Ticks between director checks (~20 s at 30 Hz): the pacing quantum. The MTB
   roll is scaled by it, so the expected incident rate is check-independent."
  600)

;; Distinct salts so each decision draws an independent seeded stream
;; (rng/derive-seed coords are numbers).
(def ^:private ^:const due-salt      1)
(def ^:private ^:const pick-salt     2)
(def ^:private ^:const fire-salt     3)
(def ^:private ^:const newcomer-salt 4)
(def ^:private ^:const entry-salt    5)

(defn- seed-for
  "The seed of this tick's roll for `salt`."
  ^long [world salt]
  (rng/derive-seed (:rng-seed world 0) (:clock world 0) salt))

(defn- st-def
  "The active storyteller's pacing def (nil = no director, a quiet sandbox)."
  [world]
  (defs/storyteller (get-in world [:storyteller :def] :cassandra)))

(defn active?
  "Is lingering incident `id` currently active (an unexpired :active-incidents
   entry)? Readers check :until themselves, so pruning is pure hygiene."
  [world id]
  (let [clock (long (:clock world 0))]
    (boolean (some (fn [{:keys [def until]}]
                     (and (= def id) (< clock (long until))))
                   (:active-incidents world)))))

;; ---------------------------------------------------------------------------
;; Places: where somebody can walk in, and where cargo can come down.
;; ---------------------------------------------------------------------------

(defn- open-edge
  "The walkable cells along the edge of the map."
  [world]
  (let [{:keys [width height]} (:grid world)
        w  (long width) h (long height)
        pg (pathgrid/for-world world)]
    (filterv (fn [[x y]] (pathgrid/passable? pg x y))
             (-> []
                 (into (mapcat (fn [x] [[x 0] [x (dec h)]])) (range w))
                 (into (mapcat (fn [y] [[0 y] [(dec w) y]])) (range 1 (dec h)))))))

(defn- entry-cells
  "The edge cells from which somebody can walk to a colonist; all the walkable ones when
   there is no colonist left to walk to."
  [world]
  (let [edge   (open-edge world)
        people (keep :pos (entity/pawns world))]
    (if (seq people)
      (filterv (fn [cell] (some #(regions/reachable? world cell %) people)) edge)
      edge)))

(defn- drop-cells
  "Every cell cargo could lie on: walkable and dry, with no building or other item on it,
   and no mountain overhead, which nothing falls through."
  [world]
  (let [{:keys [width height] :as grid} (:grid world)
        pg    (pathgrid/for-world world)
        taken (-> #{}
                  (into (keep :pos) (entity/items world))
                  (into (mapcat entity/footprint) (entity/buildings world)))]
    (for [y (range height), x (range width)
          :when (and (pathgrid/passable? pg x y)
                     (not= :water (tile/tile-at grid x y))
                     (not (taken [x y]))
                     (not= :thick (some-> (:roof-grid world) (roof/roof-at x y))))]
      [x y])))

;; ---------------------------------------------------------------------------
;; When, and which.
;; ---------------------------------------------------------------------------

(defn- fired-lately?
  "Is it too soon for incident `id` to come again (its :min-refire)?"
  [world id]
  (let [wait  (:min-refire (defs/incident id))
        fired (get-in world [:storyteller :fired id])]
    (boolean (and wait fired
                  (< (- (long (:clock world 0)) (long fired)) (long wait))))))

(defn- has-room?
  "Is there a place on the map for incident `id` to happen?"
  [world id]
  (boolean (case id
             :wanderer-joins (seq (entry-cells world))
             :resource-drop  (seq (drop-cells world))
             true)))

(defn- possible-incidents
  "Incident ids that can happen NOW, sorted for a deterministic pick."
  [world]
  (filterv (fn [id] (and (not (active? world id))
                         (not (fired-lately? world id))
                         (has-room? world id)))
           (sort (defs/ids :incident))))

(defn due?
  "Should a beat fire at this check? Never before the end of the grace period, then a
   seeded mean-time-between roll: P(fire per check) = check-interval / mtb-ticks, so
   expected spacing is mtb-ticks regardless of the check cadence."
  [world]
  (let [{:keys [grace-ticks mtb-ticks] :or {grace-ticks 0} :as st} (st-def world)]
    (boolean
     (and st
          (>= (long (:clock world 0)) (long grace-ticks))
          (< (double (first (rng/next-double (seed-for world due-salt))))
             (/ (double check-interval) (double mtb-ticks)))))))

(defn- opening?
  "Is this the check at which the storyteller's one certain incident comes?"
  [world]
  (when-let [tick (:first-event (st-def world))]
    (<= 0 (- (long (:clock world 0)) (long tick)) (dec check-interval))))

(defn- curve
  "The value at `x` of the line through `points` ([x y], x rising), flat beyond its ends."
  ^double [points x]
  (let [x (double x)
        [x0 y0] (last (take-while (fn [[px]] (<= (double px) x)) points))
        [x1 y1] (first (drop-while (fn [[px]] (<= (double px) x)) points))]
    (cond
      (nil? x0) (double y1)
      (nil? x1) (double y0)
      :else     (+ (double y0) (* (- (double y1) (double y0))
                                  (/ (- x (double x0)) (- (double x1) (double x0))))))))

(defn- wanted
  "How much the storyteller wants more people in the colony; below zero, fewer."
  ^double [world]
  (let [{:keys [wanted-by-colonists settle-ticks]} (st-def world)
        want  (curve wanted-by-colonists (count (get-in world [:kinds :pawn])))
        since (- (long (:clock world 0)) (long (get-in world [:storyteller :last-joined] 0)))]
    (if (pos? want)
      (* want (min 1.0 (/ (double since) (double settle-ticks))))
      want)))

(defn newcomer-chance
  "The chance that an incident coming now brings a newcomer."
  ^double [world]
  (curve (:newcomer-share (st-def world)) (wanted world)))

(def ^:private repeat-factors
  "What the weight of an incident is multiplied by for being the last one that came, the
   one before that, and so on."
  [0.01 0.3 0.5 0.7 0.9])

(defn- weight
  "How likely incident `id` is to be drawn from a mixed pool."
  ^double [world id]
  (let [{:keys [weight newcomer?]} (defs/incident id)]
    (cond-> (reduce * (double weight)
                    (map (fn [past factor] (if (= id past) factor 1.0))
                         (get-in world [:storyteller :recent]) repeat-factors))
      newcomer? (* (max 0.05 (- (wanted world) 0.4))))))

(defn- draw
  "Seeded pick from incidents `ids` by weight; nil when there are none."
  [world ids]
  (when (seq ids)
    (let [weights (mapv #(weight world %) ids)
          [r _]   (rng/next-double (seed-for world pick-salt))
          target  (* (double r) (double (reduce + weights)))]
      (loop [i 0, acc 0.0]
        (let [acc' (+ acc (double (nth weights i)))]
          (if (or (< target acc') (= i (dec (count ids))))
            (nth ids i)
            (recur (inc i) acc')))))))

(defn pick-incident
  "The incident that comes now, or nil when none can: a newcomer as often as the colony's
   size asks for, else one of the others by weight. When the side that was rolled has
   nothing to offer, anything goes."
  [world]
  (let [ids       (possible-incidents world)
        newcomer? #(boolean (:newcomer? (defs/incident %)))
        [r _]     (rng/next-double (seed-for world newcomer-salt))
        side      (< (double r) (newcomer-chance world))]
    (or (draw world (filterv #(= side (newcomer? %)) ids))
        (draw world ids))))

;; ---------------------------------------------------------------------------
;; Incident executors (events/handle :incident). Each is (world) -> world; a
;; world with no valid site logs :incident/fizzled rather than forcing one.
;; ---------------------------------------------------------------------------

(defn- best-skill
  "[skill-id level] of what `pawn` does best."
  [pawn]
  (->> (:skills pawn)
       (map (fn [[id {:keys [level]}]] [id level]))
       (sort-by (fn [[id level]] [(- (long level)) id]))
       first))

(defn- trade
  "What `pawn` was before they came: their grown-up past, or their childhood."
  [pawn]
  (some #(:title (defs/backstory (get-in pawn [:backstory %]))) [:adulthood :childhood]))

(defn- fire-wanderer
  "Somebody asks to join. They are generated now and wait in the letter, so what it says
   about them is true, and are nowhere on the map until they are let in."
  [world]
  (let [[p _]         (pawngen/pawn (seed-for world fire-salt) nil)
        [skill level] (best-skill p)]
    (-> world
        (letters/post {:def     :wanderer-joins
                       :subject (:name p)
                       :joiner  (dissoc p :pos)
                       :expires (+ (long (:clock world 0))
                                   (long (:answer-within (defs/incident :wanderer-joins))))
                       :params  {:name   (:name p)
                                 :gender (name (:gender p))
                                 :age    (:age p)
                                 :trade  (trade p)
                                 :skill  (:label (defs/skill skill))
                                 :level  level}})
        (log/append {:type :incident/wanderer-asks :name (:name p)}))))

(defn welcome
  "The person asking in letter `letter-id` joins: they walk in at the map edge, and the
   letter is answered. Where the colony has shut itself in, they come as near as they can."
  [world letter-id]
  (let [joiner (:joiner (letters/by-id world letter-id))
        cells  (when joiner (or (seq (entry-cells world)) (open-edge world)))
        [cell] (rng/pick (rng/derive-seed (seed-for world entry-salt) letter-id) cells)]
    (if-not cell
      world
      (let [[w {:keys [id name]}] (entity/spawn world (assoc joiner :pos cell))]
        (-> w
            (letters/dismiss letter-id)
            (assoc-in [:storyteller :last-joined] (long (:clock world 0)))
            (letters/post {:def :newcomer :subject name :targets [id] :params {:name name}})
            (research/bring-ideas id)
            (log/append {:type :incident/wanderer-joins :name name :at cell}))))))

(defn turn-away
  "The person asking in letter `letter-id` is sent off, and every colonist remembers it.
   (Letting the letter lapse costs nothing.)"
  [world letter-id]
  (if (:joiner (letters/by-id world letter-id))
    (reduce (fn [w p]
              (entity/update-entity w (:id p) update :thoughts mood/add-thought :turned-away))
            (letters/dismiss world letter-id)
            (entity/pawns world))
    world))

(defn- roll-cargo
  "What a cargo drop holds: [item-def [units-in-a-stack ...] seed']."
  [seed]
  (let [{:keys [contents budget stack max-stacks]} (defs/incident :resource-drop)
        [[id worth] s0] (rng/pick seed (sort contents))
        [r s1]          (rng/next-double s0)
        [least most]    budget
        [few many]      stack
        worth           (double worth)
        limit           (long (:stack-limit (defs/thing id) 75))]
    (loop [silver (+ (double least) (* (double r) (- (double most) (double least))))
           sizes  []
           s      (long s1)]
      (if (or (<= silver worth) (= (count sizes) (long max-stacks)))
        [id sizes s]
        (let [[k s'] (rng/next-int s (inc (- (long many) (long few))))
              n      (min (+ (long few) (long k)) limit (long (/ silver worth)))]
          (recur (- silver (* n worth)) (conj sizes n) (long s')))))))

(def ^:const ^:private scatter 5)       ; cells from the spot within which pods come down
(def ^:const ^:private max-scatter 16)  ; and how far they may go when it is crowded there

(defn- cells-around
  "The `cells` that pods meant for `spot` come down on, in seeded order: near it first, then
   further out, and through a roof only when there is nothing else."
  [world seed cells [sx sy :as spot]]
  (let [roofed? (fn [[x y]] (roof/roofed? world x y))
        far     (fn [[x y]] (max (Math/abs (- (long x) (long sx)))
                                 (Math/abs (- (long y) (long sy)))))
        near    (filterv #(and (<= (long (far %)) max-scatter)
                               (regions/reachable? world spot %))
                         cells)]
    (sort-by (fn [cell] [(roofed? cell) (max scatter (long (far cell)))])
             (first (rng/shuffle seed near)))))

(defn- land-stack
  "`n` units of `item` come down on `cell`, through the roof if there is one."
  [world item [x y :as cell] n]
  (cond-> (entity/add-entity world (entity/make-item item cell n))
    (roof/roofed? world x y) (roof/set-roof-in x y nil)))

(defn- fire-resource-drop
  "Cargo pods: stacks of one material come down around a seeded spot under the open sky,
   or, where there is no such spot, through a roof."
  [world]
  (let [cells     (drop-cells world)
        [spot s0] (rng/pick (seed-for world fire-salt)
                            (or (seq (remove (fn [[x y]] (roof/roofed? world x y)) cells))
                                cells))]
    (if-not spot
      (log/append world {:type :incident/fizzled :incident :resource-drop})
      (let [[item sizes s1] (roll-cargo s0)
            stacks (map vector (cells-around world s1 cells spot) sizes)
            total  (reduce + (map second stacks))
            world' (reduce (fn [w [cell n]] (land-stack w item cell n)) world stacks)]
        (-> world'
            (letters/post {:def     :resource-drop
                           :subject (str total " " (str/lower-case (defs/thing-label item)))
                           :targets (range (:next-entity-id world) (:next-entity-id world'))})
            (log/append {:type :incident/resource-drop :material item :count total :at spot}))))))

(defn- fire-cold-snap
  "Start the lingering cold snap: an :active-incidents entry from now until a seeded
   tick. sim.mood reads it (outdoor pawns only)."
  [world]
  (let [clock           (long (:clock world 0))
        [least longest] (:lasts (defs/incident :cold-snap))
        [n _]           (rng/next-int (seed-for world fire-salt)
                                      (inc (- (long longest) (long least))))
        until           (+ clock (long least) (long n))]
    (-> world
        (update :active-incidents (fnil conj []) {:def :cold-snap :since clock :until until})
        (letters/post {:def :cold-snap})
        (log/append {:type :incident/cold-snap :until until}))))

(defmethod events/handle :incident
  [world {:keys [incident]}]
  (case incident
    :wanderer-joins (fire-wanderer world)
    :resource-drop  (fire-resource-drop world)
    :cold-snap      (fire-cold-snap world)
    (log/append world {:type :incident/unknown :incident incident})))

;; ---------------------------------------------------------------------------
;; The band system.
;; ---------------------------------------------------------------------------

(defn- end-incidents
  "Drop the :active-incidents that have run their time, each with a letter if its def has
   an :end-letter. (Readers check :until themselves.)"
  [world]
  (let [clock  (long (:clock world 0))
        active (:active-incidents world)
        over?  (fn [{:keys [until]}] (<= (long until) clock))]
    (if (some over? active)
      (reduce (fn [w {:keys [def]}]
                (if-let [letter (:end-letter (defs/incident def))]
                  (letters/post w {:def letter})
                  w))
              (assoc world :active-incidents (filterv (complement over?) active))
              (filter over? active))
      world)))

(defn- note-fired
  "Remember that incident `id` came now."
  [world id]
  (-> world
      (assoc-in [:storyteller :fired id] (long (:clock world 0)))
      (update-in [:storyteller :recent]
                 #(vec (take (count repeat-factors) (cons id %))))))

(defn storyteller-system
  "Normal-band, self-throttled to every check-interval ticks (the roof-collapse
   pattern; ignores the due list, it is world-scope). Clears away what has run out, then,
   when a beat is due, ENQUEUES the incident event (executed by events/handle on the next
   process-events pass) and remembers it."
  [world _due]
  (if (zero? (mod (long (:clock world 0)) (long check-interval)))
    (let [w (letters/lapse (end-incidents world))]
      (if-let [id (cond
                    (opening? w) (draw w (possible-incidents w))
                    (due? w)     (pick-incident w))]
        (-> w
            (events/enqueue (events/event :incident {:incident id}))
            (note-fired id))
        w))
    world))
