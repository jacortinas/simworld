(ns sim.storyteller
  "The event director (RimWorld's AI Storyteller): decides WHEN a story beat
   fires and WHAT it is, then ENQUEUES it; execution is events/handle, so the
   decision and the effect stay separately testable and every incident logs
   through the existing pipeline.

   Pacing is CONTENT (storytellers.edn: grace period, mean-time-between,
   min-interval), so a Randy/Phoebe analogue is an EDN entry. The incident POOL
   is content too (incidents.edn: weight/duration/stacks); the executors here
   are code matched by id, the think-tree's content-points-at-code seam.

   Three MVP incidents ride systems that already exist:
     :wanderer-joins  a generated colonist (sim.pawngen) walks in at a passable
                      map-edge cell: population is drama.
     :resource-drop   cargo pods: a material stack lands on a passable OUTDOOR
                      cell (drops come through open sky).
     :cold-snap       a lingering weather beat in :active-incidents; while it
                      lasts, OUTDOOR pawns take the Chilled mood hit (sim.mood).
                      The first consumer of the roof layer's shelter signal:
                      indoors now means something.

   Determinism: every roll derives from (:rng-seed world) + clock + a salt via
   rng/derive-seed, so a same-seed run replays the same incident timeline.
   World state: :storyteller {:def :last-incident} + :active-incidents, plain
   data, saves for free. The system is normal-band + self-throttled (the
   roof-collapse pattern), one cheap mod check per tick."
  (:require
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.events  :as events]
   [sim.letters :as letters]
   [sim.log     :as log]
   [sim.pawngen :as pawngen]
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
(def ^:private ^:const due-salt  1)
(def ^:private ^:const pick-salt 2)
(def ^:private ^:const cell-salt 3)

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

(defn- possible-incidents
  "Incident ids eligible NOW, sorted for a deterministic pick: the whole pool
   minus lingering (:duration) incidents already active."
  [world]
  (->> (sort (defs/ids :incident))
       (filterv (fn [id]
                  (not (and (:duration (defs/incident id))
                            (active? world id)))))))

(defn due?
  "Should a beat fire at this check? Grace period first, then the hard
   min-interval since the last incident, then a seeded mean-time-between roll:
   P(fire per check) = check-interval / mtb-ticks, so expected spacing is
   mtb-ticks regardless of the check cadence."
  [world]
  (let [{:keys [grace-ticks mtb-ticks min-interval]
         :or   {grace-ticks 0 min-interval 0}
         :as   st} (st-def world)
        clock (long (:clock world 0))
        last-fired (long (get-in world [:storyteller :last-incident] 0))]
    (boolean
     (and st
          (>= clock (long grace-ticks))
          (>= (- clock last-fired) (long min-interval))
          (< (double (first (rng/next-double
                             (rng/derive-seed (:rng-seed world 0) clock due-salt))))
             (/ (double check-interval) (double mtb-ticks)))))))

(defn pick-incident
  "Seeded weighted pick over the currently-possible incidents; nil when the
   pool is empty."
  [world]
  (let [ids (possible-incidents world)]
    (when (seq ids)
      (let [weights (mapv (fn [id] (double (:weight (defs/incident id) 1.0))) ids)
            total   (reduce + weights)
            [r _]   (rng/next-double
                     (rng/derive-seed (:rng-seed world 0) (:clock world 0) pick-salt))
            target  (* (double r) (double total))]
        (loop [i 0, acc 0.0]
          (let [acc' (+ acc (double (nth weights i)))]
            (if (or (< target acc') (= i (dec (count ids))))
              (nth ids i)
              (recur (inc i) acc'))))))))

;; ---------------------------------------------------------------------------
;; Incident executors (events/handle :incident). Each is (world) -> world; a
;; world with no valid site logs :incident/fizzled rather than forcing one.
;; ---------------------------------------------------------------------------

(defn- edge-cells
  "The grid's perimeter cells (where a wanderer can walk in)."
  [{:keys [width height]}]
  (let [w (long width) h (long height)]
    (-> []
        (into (mapcat (fn [x] [[x 0] [x (dec h)]])) (range w))
        (into (mapcat (fn [y] [[0 y] [(dec w) y]])) (range 1 (dec h))))))

(defn- fire-wanderer
  "A generated colonist arrives at a seeded passable map-edge cell."
  [world]
  (let [grid  (:grid world)
        cells (filterv (fn [[x y]] (tile/passable? (tile/tile-at grid x y)))
                       (edge-cells grid))]
    (if (empty? cells)
      (log/append world {:type :incident/fizzled :incident :wanderer-joins})
      (let [seed      (rng/derive-seed (:rng-seed world 0) (:clock world 0) cell-salt)
            [cell s1] (rng/pick seed cells)
            [p _]     (pawngen/pawn s1 cell)
            world'    (entity/add-entity world p)
            ;; the id was minted at add (mint-at-add), so recover it for the letter
            pid       (dec (long (:next-entity-id world')))]
        (-> world'
            (letters/post {:def :wanderer-joins :subject (:name p) :targets [pid]})
            (research/bring-ideas pid)
            (log/append {:type :incident/wanderer-joins :name (:name p) :at cell}))))))

(defn- fire-resource-drop
  "Cargo pods: one seeded material stack lands on a seeded passable OUTDOOR
   cell (rejection-sampled; pods come through open sky)."
  [world]
  (let [stacks (sort (:stacks (defs/incident :resource-drop) {:wood 8}))
        grid   (:grid world)
        gw     (long (:width grid))
        gh     (long (:height grid))
        seed   (rng/derive-seed (:rng-seed world 0) (:clock world 0) cell-salt)
        [[mat n] s1] (rng/pick seed stacks)
        cell   (loop [s (long s1), tries 0]
                 (when (< tries 40)
                   (let [[x s2] (rng/next-int s gw)
                         [y s3] (rng/next-int s2 gh)]
                     (if (and (tile/passable? (tile/tile-at grid x y))
                              (roof/outdoors? world x y))
                       [x y]
                       (recur (long s3) (inc tries))))))]
    (if cell
      (let [world' (entity/add-entity world (entity/make-item mat cell n))
            iid    (dec (long (:next-entity-id world')))]
        (-> world'
            (letters/post {:def :resource-drop
                           :subject (str n " " (name mat))
                           :targets [iid]})
            (log/append {:type :incident/resource-drop :material mat :count n :at cell})))
      (log/append world {:type :incident/fizzled :incident :resource-drop}))))

(defn- fire-cold-snap
  "Start the lingering cold snap: an :active-incidents entry with an :until
   tick. sim.mood's Chilled detector reads it (outdoor pawns only)."
  [world]
  (let [until (+ (long (:clock world 0))
                 (long (:duration (defs/incident :cold-snap) 5400)))]
    (-> world
        (update :active-incidents (fnil conj []) {:def :cold-snap :until until})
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

(defn- prune-active
  "Drop expired :active-incidents entries (readers check :until themselves;
   this just keeps the vector from growing)."
  [world]
  (let [clock (long (:clock world 0))
        act   (:active-incidents world)]
    (if (seq act)
      (assoc world :active-incidents
             (filterv (fn [{:keys [until]}] (< clock (long until))) act))
      world)))

(defn storyteller-system
  "Normal-band, self-throttled to every check-interval ticks (the roof-collapse
   pattern; ignores the due list, it is world-scope). When a beat is due it
   ENQUEUES the incident event (executed by events/handle on the next
   process-events pass) and stamps :last-incident."
  [world _due]
  (if (zero? (mod (long (:clock world 0)) (long check-interval)))
    (let [w (prune-active world)]
      (if (due? w)
        (if-let [id (pick-incident w)]
          (-> w
              (events/enqueue (events/event :incident {:incident id}))
              (assoc-in [:storyteller :last-incident] (long (:clock w 0))))
          w)
        w))
    world))
