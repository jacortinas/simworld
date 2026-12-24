(ns sim.roof-collapse
  "Roof collapse: the cave-in. When a holder is removed (a wall deconstructed, rock
   mined out), any roof tile that loses support (sim.roof-support) falls. Because a
   pawn never BUILDS unsupportable roof (sim.roof-plan intersects pending with the
   supported set), collapse fires ONLY on removal, so in steady state this is a
   no-op.

   What falls decides what happens (RimWorld's two kinds):
     - A thin roof breaks on the heads of those below, 15 to 30 points of :crush on
       whatever is uppermost (sim.health/apply-damage). It is gone, and what is left of
       it is of no use to anybody.
     - An overhead mountain buries its cell. Everybody and everything there is gone, the
       cell is rock again (:collapsed-rocks), and the mountain is still overhead, now
       held up by what fell. Dig that out with nothing else to hold it, and it falls again.
   One letter per cave-in names whoever was underneath.

   A normal-band system, self-throttled to every `check-interval` ticks: the
   support field it reads is memoized on PathGrid identity, so a tick with no holder
   change is cheap, and a real cave-in lands within ~1 s of the dig. PURE
   (world -> world); deterministic (doomed cells processed in sorted order, and each
   blow derives from (rng-seed, clock, cell, pawn-id), so same-seed runs wound
   identically)."
  (:require
   [clojure.string   :as str]
   [sim.entity       :as entity]
   [sim.health       :as health]
   [sim.letters      :as letters]
   [sim.log          :as log]
   [sim.rng          :as rng]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.tile         :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private check-interval 30)   ; ~1 s; collapse is a no-op unless a holder changed
(def ^:const ^:private least-damage 15)     ; a thin roof does this much to a head,
(def ^:const ^:private most-damage  30)     ; to this much

(defn- pawns-at [world cell]
  (filterv #(= cell (:pos %)) (entity/pawns world)))

(defn- strike
  "Thin roof tile `cell` comes down on pawn `id`."
  [world [cx cy] id]
  (let [seed     (rng/derive-seed (:rng-seed world 0) (:clock world 0) cx cy id)
        [n seed] (rng/next-int seed (- (inc (long most-damage)) (long least-damage)))]
    (health/apply-damage world id :crush (+ (long least-damage) (long n)) seed :top?)))

(defn- bury
  "The mountain comes down on `cell`. One death at a time, looking again after each:
   somebody carried is let go of there when their carrier dies. The bodies go with the rest."
  [world [cx cy :as cell]]
  (if-let [pawn (first (pawns-at world cell))]
    (recur (health/kill world pawn) cell)
    (-> (reduce entity/remove-entity world
                (for [e (entity/all-entities world) :when (and (:pos e) (entity/building-covers? e cell))]
                  (:id e)))
        (update :grid tile/set-tile cx cy :collapsed-rocks))))

(defn collapse-cell
  "Cave in roof tile `cell`, on whoever and whatever is under it. Returns world'."
  [world [cx cy :as cell]]
  (let [under (mapv :id (pawns-at world cell))
        world (log/append world {:type :roof/collapse :cell cell :crushed under})]
    (if (= :thick (roof/roof-at (:roof-grid world) cx cy))
      (bury world cell)
      (reduce #(strike %1 cell %2) (roof/set-roof-in world cx cy nil) under))))

(defn- cave-in
  "Every roof tile in `cells` falls, and the player hears of it if anybody was there."
  [world cells]
  (let [fallen (set cells)
        under  (filterv #(contains? fallen (:pos %)) (entity/pawns world))
        world' (reduce collapse-cell world cells)]
    (if (empty? under)
      world'
      (letters/post world' {:def     :roof-collapse
                            :params  {:names (str/join ", " (map #(:name % "a colonist") under))}
                            :targets [(:pos (first under))]}))))

(defn roof-collapse-system
  "Normal + self-throttled (every check-interval ticks): cave in every roof tile
   that has lost support, in sorted order."
  [world _due]
  (if (zero? (mod (long (:clock world)) (long check-interval)))
    (cave-in world (sort (roof-support/unsupported-roof-cells world)))
    world))
