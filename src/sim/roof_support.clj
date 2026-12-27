(ns sim.roof-support
  "What keeps a roof up. RimWorld's two rules:

     - a holder within 6.9 cells: 6 straight ahead, 4 by 5 across. What holds one says so
       in content (:holds-roof?): walls and doors once they are built, rock, and rock that
       has fallen in. Never what merely is in the way: a campfire, deep water.
     - joined to a holder, edge to edge, through other roof. A loose patch falls.

   Pure functions of the world, kept by sim.derived: what the holders reach, what is joined to
   them, and what is neither. When a holder or a roof comes or goes, only what is in its reach
   and the piece of roof it is part of are looked at again.

   Three consumers: sim.roof-plan, so that nobody builds a roof that cannot stand,
   sim.roof-collapse, which brings down what `unsupported-roof-cells` finds, and the
   :remove-roof job, by `take-down`."
  (:require
   [sim.defs    :as defs]
   [sim.derived :as derived]
   [sim.entity  :as entity]
   [sim.roof    :as roof]
   [sim.tile    :as tile])
  (:import
   (java.util ArrayList BitSet)))

(set! *warn-on-reflection* true)

(def ^:private in-reach
  "[dx dy] of every cell within 6.9 cells of a holder, the nearest first."
  (vec (sort-by (fn [[dx dy]] (+ (* dx dx) (* dy dy)))
                (for [dy (range -6 7) dx (range -6 7)
                      :when (<= (+ (* dx dx) (* dy dy)) 47)]
                  [dx dy]))))

(def ^:private ^"[I" reach-dx (int-array (map first in-reach)))
(def ^:private ^"[I" reach-dy (int-array (map second in-reach)))

(defn- some-in-reach?
  "Is (f j) true for some cell j within reach of cell `i`? Asks no further than the first."
  [i width height f]
  (let [width (long width) height (long height)
        x (rem (long i) width) y (quot (long i) width)]
    (loop [k 0]
      (if (< k (alength reach-dx))
        (let [nx (+ x (aget reach-dx k)) ny (+ y (aget reach-dy k))]
          (if (and (tile/in-bounds? width height nx ny) (f (tile/idx width nx ny)))
            true
            (recur (inc k))))
        false))))

(defn- lay-holders
  "For each cell, in tile order: does something there hold up a roof? `old` with only `cells`
   done again, or all if they are nil."
  ^booleans [tiles standing ^booleans old cells]
  (let [holds (if cells (aclone old) (boolean-array (count tiles)))]
    (derived/each-cell cells (count tiles)
                       (fn [i] (aset holds (int i) (boolean (tile/holds-roof? (nth tiles i))))))
    (derived/each-standing standing cells
                           (fn [i b]
                             (when (and (entity/built? b) (:holds-roof? (defs/thing (:def b))))
                               (aset holds (int i) true))))
    (derived/or-same old holds)))

(defn- near-holder
  "For each cell: is a holder in reach?"
  ^booleans [^booleans holds width height]
  (let [near  (aclone holds)
        n     (alength holds)
        mark  (fn [j] (aset near (int j) true) false)]
    (dotimes [i n]
      (when (aget holds i)
        ;; the nearest holder to any bare cell has a bare cell beside it, so the inside of a
        ;; mountain need not be asked
        (let [bare? (volatile! false)]
          (derived/beside i width n #(when-not (aget holds (int %)) (vreset! bare? true)))
          (when @bare? (some-in-reach? i width height mark)))))
    near))

(defn- mend-near
  "`near` as it is now that the holders are `holds` and not `before`, which may differ in `cells`."
  ^booleans [^booleans near ^booleans before ^booleans holds cells width height]
  (let [now    (aclone near)
        holds? (fn [j] (aget holds (int j)))]
    (derived/each-cell
     cells 0
     (fn [i]
       (when-not (= (aget before (int i)) (aget holds (int i)))
         (some-in-reach? i width height
                         (fn [j]
                           (aset now (int j) (boolean (or (holds? i) (some-in-reach? j width height holds?))))
                           false)))))
    (derived/or-same near now)))

(defonce ^:private cache (atom nil))
(defonce ^:private joined-cache (atom nil))
(defonce ^:private loose-cache (atom nil))

(defn- reach
  "{:holds :near} of `world`, see lay-holders and near-holder. Each stays the same object for as
   long as it holds the same."
  [world]
  (let [{:keys [width height tiles]} (:grid world)
        buildings (derived/standing world :building)]
    (derived/kept cache [tiles width buildings (defs/content)]
                  (fn [_]
                    (let [holds (lay-holders tiles buildings nil nil)]
                      {:holds holds :near (near-holder holds width height)}))
                  (fn [{:keys [holds near] :as old} cells _]
                    (let [now (lay-holders tiles buildings holds cells)]
                      (if (identical? holds now)
                        old
                        {:holds now :near (mend-near near holds now cells width height)}))))))

(defn holders
  "For each cell, in tile order: does something there hold up a roof? For whoever asks about
   many cells; not to be written to."
  ^booleans [world]
  (:holds (reach world)))

(defn- settle!
  "Writes into `joined` whether the piece of roof that cell `i` is part of has a holder beside
   it, for all of that piece, which is then `done`. A holder is joined, and a cell with neither
   is not."
  [^booleans joined ^BitSet done ^booleans holds roofs width i]
  (let [i (int i)]
    (cond
      (aget holds i)             (aset joined i true)
      (nil? (nth roofs i nil))   (aset joined i false)
      (not (.get done i))
      (let [piece (ArrayList.)
            held? (volatile! false)
            look  (fn [j]
                    (let [j (int j)]
                      (cond
                        (aget holds j) (vreset! held? true)
                        (and (some? (nth roofs j nil)) (not (.get done j)))
                        (do (.set done j) (.add piece j)))))]
        (look i)
        (loop [k 0]
          (when (< k (.size piece))
            (derived/beside (.get piece k) width (alength holds) look)
            (recur (inc k))))
        (run! #(aset joined (int %) (boolean @held?)) piece)))))

(defn- joined
  "For each cell: a holder, or roof joined to one."
  ^booleans [world]
  (let [holds (holders world)
        roofs (:cells (:roof-grid world))
        width (:width (:grid world))
        n     (alength holds)]
    (derived/kept joined-cache [holds roofs width]
                  (fn [_]
                    (let [joined (boolean-array n) done (BitSet.)]
                      (dotimes [i n] (settle! joined done holds roofs width i))
                      joined))
                  (fn [^booleans old cells _]
                    (let [joined (aclone old)
                          done   (BitSet.)
                          settle #(settle! joined done holds roofs width %)]
                      (derived/each-cell cells 0 (fn [i] (settle i) (derived/beside i width n settle)))
                      (derived/or-same old joined))))))

(defn- at
  "Is `cells` true at (x, y)? False off the map."
  [world ^booleans cells x y]
  (let [{:keys [width height]} (:grid world)]
    (and (tile/in-bounds? width height x y)
         (aget cells (tile/idx width x y)))))

(defn holds?
  "Does something at (x, y) hold up a roof?"
  [world x y]
  (at world (holders world) x y))

(defn in-reach?
  "Is a holder near enough for a roof at (x, y), once it is joined on?"
  [world x y]
  (at world (:near (reach world)) x y))

(defn supported?
  "Would a roof put up at (x, y) stand?"
  [world x y]
  (let [x (long x) y (long y)
        joined (joined world)]
    (and (in-reach? world x y)
         (or (at world joined x y)
             (at world joined (dec x) y) (at world joined (inc x) y)
             (at world joined x (dec y)) (at world joined x (inc y))))))

(defn unsupported-roof-cells
  "The cells whose roof, thin or thick, has nothing to hold it: what caves in. A set."
  [world]
  (let [^booleans near   (:near (reach world))
        ^booleans joined (joined world)
        roofs  (:cells (:roof-grid world))
        width  (long (:width (:grid world)))
        cell   (fn [i] [(rem (long i) width) (quot (long i) width)])
        loose? (fn [i] (and (nth roofs i nil) (not (and (aget near (int i)) (aget joined (int i))))))]
    (derived/kept loose-cache [near joined roofs width]
                  (fn [_] (into #{} (comp (filter loose?) (map cell)) (range (count roofs))))
                  (fn [old cells _]
                    (let [loose (volatile! old)]
                      (derived/each-cell cells 0 (fn [i] (vswap! loose (if (loose? i) conj disj) (cell i))))
                      @loose)))))

(defn take-down
  "World with the roof over `cell` taken down by somebody who means to. Whatever thin roof that
   leaves with nothing to hold it comes away with it and hurts nobody, as in RimWorld; an
   overhead mountain still falls."
  [world [x y]]
  (let [loose  (unsupported-roof-cells world)
        world  (roof/set-roof-in world x y nil)
        came   (remove loose (unsupported-roof-cells world))]
    (reduce (fn [w [x y]]
              (if (= :thin (roof/roof-at (:roof-grid w) x y)) (roof/set-roof-in w x y nil) w))
            world came)))
