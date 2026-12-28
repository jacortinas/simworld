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
   One letter per cave-in names whoever was underneath, and what is buried. In the record it is a
   fact, with whoever took away what held the roof as its cause (sim.record.hands).

   A normal-band system, self-throttled to every `check-interval` ticks: the support
   field it reads is memoized (sim.roof-support), so a tick with no holder change is cheap, and a real cave-in lands within ~1 s of the dig. PURE
   (world -> world); deterministic (doomed cells processed in sorted order, and each
   blow derives from (rng-seed, clock, cell, pawn-id), so same-seed runs wound
   identically)."
  (:require
   [clojure.string   :as str]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.health       :as health]
   [sim.letters      :as letters]
   [sim.log          :as log]
   [sim.record       :as record]
   [sim.record.hands :as hands]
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

(defn- things-at
  "Everything but people that lies or stands on `cell`."
  [world cell]
  (filterv #(and (:pos %) (not= :pawn (:kind %)) (entity/building-covers? % cell))
           (entity/all-entities world)))

(defn- think-again
  "Whoever is bleeding to death from the blow lets go of what they were doing at once, to lie
   down for the doctor. Not somebody lying down already, nor under orders."
  [world id]
  (let [{:keys [job] :as pawn} (entity/entity world id)]
    (if (and job
             (health/bleeding-out? pawn)
             (not (health/downed? pawn))
             (not (#{:sleep :downed} (:type job)))
             (not= :forced (:priority job)))
      (-> (entity/drop-carried world id)
          (entity/update-entity id assoc :job nil :idle-until nil))
      world)))

(defn- strike
  "Thin roof tile `cell` comes down on pawn `id`, in the cave-in with the id `fact`."
  [world [cx cy] id fact]
  (let [seed     (rng/derive-seed (:rng-seed world 0) (:clock world 0) cx cy id)
        [n seed] (rng/next-int seed (- (inc (long most-damage)) (long least-damage)))]
    (-> (health/apply-damage world id {:kind :crush :amount (+ (long least-damage) (long n)) :because [fact]}
                             seed :top?)
        (think-again id))))

(defn- bury
  "The mountain comes down on `cell`, first on what lies there, so that nothing is pushed
   aside by a body. One death at a time, looking again after each: somebody carried is let go
   of there when their carrier dies. The bodies go with the rest."
  [world [cx cy :as cell] fact]
  (let [world (transduce (map :id) (completing entity/remove-entity) world (things-at world cell))]
    (if-let [pawn (first (pawns-at world cell))]
      (recur (health/kill world pawn {:kind :crush :because [fact]}) cell fact)
      (-> world
          (update :grid tile/set-tile cx cy :collapsed-rocks)
          (update :mine-cells (fnil disj #{}) cell)))))   ; no order was ever given for this rock

(defn collapse-cell
  "Cave in roof tile `cell`, on whoever and whatever is under it, as part of the cave-in with the id
   `fact`. Returns world'."
  [world [cx cy :as cell] fact]
  (let [under (mapv :id (pawns-at world cell))
        world (log/append world {:type :roof/collapse :cell cell :crushed under})]
    (if (= :thick (roof/roof-at (:roof-grid world) cx cy))
      (bury world cell fact)
      (reduce #(strike %1 cell %2 fact) (roof/set-roof-in world cx cy nil) under))))

(defn- buried
  "The goods and buildings that go when the tiles in `cells` fall, ascending by id: all that
   is under an overhead mountain."
  [world cells]
  (->> cells
       (filter (fn [[x y]] (= :thick (roof/roof-at (:roof-grid world) x y))))
       (mapcat #(things-at world %))
       (filter #(or (= :item (:kind %)) (entity/built? %)))
       (into (sorted-map) (map (juxt :id identity)))
       vals))

(defn- written
  "[world id]: the fall of the roof over `cells`, somebody or something on `cell` being under it."
  [world cells cell]
  (let [[world because] (hands/cause world)]
    (record/note world {:kind :cave-in :cell cell :because because
                        :roof (into #{} (map (fn [[x y]] (roof/roof-at (:roof-grid world) x y))) cells)})))

(defn cave-in
  "Every roof tile in `cells` falls. The player hears of it, by the letter `letter`, if
   anybody was there, or anything was lost."
  [world cells letter]
  (let [fallen (set cells)
        under  (filterv #(contains? fallen (:pos %)) (entity/pawns world))
        lost   (buried world cells)
        names  (concat (map #(:name % "a colonist") under)
                       (map #(str/lower-case (defs/thing-label (:def %))) lost))
        fall   (fn [world fact] (reduce #(collapse-cell %1 %2 fact) world cells))]
    (if-let [{cell :pos} (first (concat under lost))]
      (let [[world fact] (written world cells cell)]
        (letters/post (fall world fact) {:def     letter
                                         :params  {:names (str/join ", " (distinct names))}
                                         :targets [cell]}))
      (fall world nil))))

(defn roof-collapse-system
  "Normal + self-throttled (every check-interval ticks): cave in every roof tile
   that has lost support, in sorted order."
  [world _due]
  (if (zero? (mod (long (:clock world)) (long check-interval)))
    (if-let [loose (seq (sort (roof-support/unsupported-roof-cells world)))]
      (cave-in world loose :roof-collapse)
      (hands/at-rest world))
    world))
