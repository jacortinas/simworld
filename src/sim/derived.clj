(ns sim.derived
  "Maps worked out from the world (who can walk where, what has been seen, what holds a roof):
   kept while nothing they are made from changes, and MENDED in the few cells where something
   did, for making one anew costs milliseconds on a large map.

   Nobody says what changed, and nothing about it is saved. All that a map is made from is
   immutable, so what it was made from last time is COMPARED with what it is made from now
   (`changed`), and what the two share is skipped. So any two worlds can be compared, also an
   older one with a newer, and a map cannot go stale. A game can have several maps (sim.maps) that
   take turns, so what is mended is the latest one that is near enough, which is that of the same map.

   The rules for a map that is `kept`:
     - it is made from its inputs and from nothing else
     - to mend is to COPY and change the copy: others still hold the old one
     - what came out the same is handed on as the same object (`or-same`), for the maps above
       it are kept by that
   What a map is made from: a vector with one value for each cell, an array of booleans or floats
   of the same kind, a number, or what is `standing`. If anything else is another object, or more than
   `most` cells changed, the map is made in full.

   Depends on nothing in sim, so that any map can use it."
  (:import
   (clojure.lang Indexed PersistentVector PersistentVector$Node)
   (java.util ArrayList Arrays BitSet)))

(set! *warn-on-reflection* true)

(def ^:const ^:private most
  "With more changed cells than this a map is made in full."
  400)

(def ^:const ^:private keep-of-one
  "How many are kept of those that were mended one from the other, which is to say of one map of
   the game: the clock and the window ask about different worlds."
  4)

(def ^:const ^:private keep-last
  "How many are kept in all."
  12)

;; ---------------------------------------------------------------------------
;; Whole worlds
;; ---------------------------------------------------------------------------

(defn of-world
  "(f old world), kept in `cache`, an atom that starts as nil, for the last two worlds that were asked
   about: one is drawn while the next is made ready. `old` is what the latest one gave, or nil."
  [cache world f]
  (let [[[w1 v1] [w2 v2] :as kept] @cache]
    (cond (and kept (identical? world w1)) v1
          (and kept (identical? world w2)) v2
          :else (let [now (f v1 world)]
                  (reset! cache [[world now] [w1 v1]])
                  now))))

;; ---------------------------------------------------------------------------
;; One for each map
;; ---------------------------------------------------------------------------

(defn latest
  "What was `remember!`ed last in `cache`, an atom that starts as nil, for the map that `world` shows.
   For whoever keeps a single value and checks by themselves whether it still holds: several maps
   take turns, and would take it away from each other."
  [cache world]
  (get @cache (:map-id world)))

(defn remember!
  "Keep `value` in `cache` as the `latest` for the map that `world` shows, and give it back."
  [cache world value]
  (let [id (:map-id world)]
    (swap! cache (fn [by-map]
                   ;; maps that are long gone must not hold on to their worlds for ever
                   (if (or (contains? by-map id) (< (count by-map) keep-last))
                     (assoc by-map id value)
                     {id value})))
    value))

;; ---------------------------------------------------------------------------
;; Cells
;; ---------------------------------------------------------------------------

(defn each-cell
  "Calls (f i) for every index in `cells`, or for all `n` there are if that is nil."
  [^BitSet cells ^long n f]
  (if cells
    (loop [i (.nextSetBit cells 0)]
      (when (<= 0 i)
        (f i)
        (recur (.nextSetBit cells (inc i)))))
    (dotimes [i n] (f i))))

(defn beside
  "Calls (f j) for every cell j that shares a side with cell `i` of a map `width` wide with `n`
   cells."
  [^long i ^long width ^long n f]
  (let [x (rem i width)]
    (when (pos? x)           (f (dec i)))
    (when (< (inc x) width)  (f (inc i)))
    (when (<= width i)       (f (- i width)))
    (when (< (+ i width) n)  (f (+ i width)))))

(defn round
  "`cells` and the eight round each of them, on a map of `width` by `height`."
  ^BitSet [^BitSet cells ^long width ^long height]
  (let [out (BitSet.)]
    (each-cell cells 0
               (fn [i]
                 (let [i (long i) x (rem i width) y (quot i width)]
                   (loop [ny (max 0 (dec y))]
                     (when (<= ny (min (dec height) (inc y)))
                       (.set out (int (+ (* ny width) (max 0 (dec x)))) (int (inc (+ (* ny width) (min (dec width) (inc x))))))
                       (recur (inc ny)))))))
    out))

(defn or-same
  "`old` if the boolean array `new` holds the same, else `new`."
  ^booleans [^booleans old ^booleans new]
  (if (and old (Arrays/equals old new)) old new))

;; ---------------------------------------------------------------------------
;; What stands on the map
;; ---------------------------------------------------------------------------

(defn standing-of
  "What is `standing` when it is these `entities`, ascending by id: one entry for each cell of
   the map that one of them covers, the index of the cell in :cells and the entity in :entities."
  [{:keys [width height]} entities]
  (let [width (long width) height (long height)
        cells (ArrayList.)
        found (ArrayList.)]
    (run! (fn [e]
            (when-let [pos (:pos e)]
              (let [ox   (long (nth pos 0))
                    oy   (long (nth pos 1))
                    size (:size e)]
                (dotimes [dy (long (if size (nth size 1) 1))]
                  (dotimes [dx (long (if size (nth size 0) 1))]
                    (let [x (+ ox dx) y (+ oy dy)]
                      (when (and (< -1 x width) (< -1 y height))
                        (.add cells (+ x (* y width)))
                        (.add found e))))))))
          entities)
    {:width width :height height :cells (int-array cells) :entities (object-array found)}))

(defn each-standing
  "Calls (f i e) for every cell i in `cells` (nil: any) and everything standing there, e,
   ascending by id."
  [{at :cells :keys [entities]} ^BitSet cells f]
  (let [^ints at at ^objects entities entities]
    (dotimes [k (alength at)]
      (let [i (aget at k)]
        (when (or (nil? cells) (.get cells i))
          (f i (aget entities k)))))))

(defn- stands-the-same?
  "Does no map care which of the two it is? Of a plant only its def counts. Of a building also
   its id, by which a map may name it (:sites of sim.pathgrid): in a world that was made for
   itself another one may stand there, and the id be that of something else."
  [a b]
  (or (identical? a b)
      (and (= (:pos a) (:pos b))
           (= (:def a) (:def b))
           (or (= :tree (:kind a) (:kind b))
               (and (= (:id a) (:id b))
                    (= (:state a) (:state b))
                    (= (:size a) (:size b))
                    (= (:blocks-path? a) (:blocks-path? b))
                    (= (:portal? a) (:portal? b))
                    (= (:open-ticks a) (:open-ticks b)))))))

(defn- pair-up
  "Walks the entries of two `standing`, side by side by id: (same k j) for one that stands the
   same in both, by its place in each, and (gone k), (came j) for the others. It ends as soon as one of
   these two gives true."
  [a b same gone came]
  (let [^objects as (:entities a) ^objects bs (:entities b)
        na (alength as) nb (alength bs)]
    (loop [k 0 j 0]
      (cond
        (== k na) (when (< j nb) (when-not (true? (came j)) (recur k (inc j))))
        (== j nb) (when-not (true? (gone k)) (recur (inc k) j))
        :else
        (let [ea (aget as k) eb (aget bs j)]
          (if (stands-the-same? ea eb)
            (do (same k j) (recur (inc k) (inc j)))
            (let [ia (long (:id ea)) ib (long (:id eb))]
              (when-not (or (and (<= ia ib) (true? (gone k)))
                            (and (<= ib ia) (true? (came j))))
                (recur (if (<= ia ib) (inc k) k) (if (<= ib ia) (inc j) j))))))))))

;; ---------------------------------------------------------------------------
;; What changed
;; ---------------------------------------------------------------------------

;; Each of these stops when there are more than `most`, and then gives false: what belongs to another
;; map is found out to be no use after a few looks.

(defn- few? [^BitSet out] (<= (.cardinality out) most))

(defn- compare-nodes!
  "Sets in `out` the places where two branches of persistent vectors differ. They are the same
   shape, and whatever they share is not looked into."
  [^BitSet out ^objects as ^objects bs shift base]
  (let [shift (long shift) base (long base) n (alength as)]
    (loop [k 0]
      (if (== k n)
        true
        (let [a (aget as k) b (aget bs k)]
          (if (identical? a b)
            (recur (inc k))
            (let [at (+ base (bit-shift-left k shift))]
              (if (zero? shift)
                (do (.set out (int at)) (recur (inc k)))
                (when (and (compare-nodes! out (.array ^PersistentVector$Node a) (.array ^PersistentVector$Node b)
                                           (- shift 5) at)
                           (few? out))
                  (recur (inc k)))))))))))

(defn- compare-vectors! [^BitSet out ^PersistentVector a ^PersistentVector b]
  (and (compare-nodes! out (.array ^PersistentVector$Node (.root a)) (.array ^PersistentVector$Node (.root b)) (.shift a) 0)
       (compare-nodes! out (.tail a) (.tail b) 0 (- (count a) (alength (.tail a))))))

(defn- compare-booleans! [^BitSet out ^booleans a ^booleans b]
  (let [n (alength a)]
    (loop [i 0 found 0]
      (let [k (if (< i n) (long (Arrays/mismatch a i n b i n)) -1)]
        (cond (neg? k)       true
              (< most found) false
              :else          (do (.set out (+ i k))
                                 (recur (+ i k 1) (inc found))))))))

(defn- compare-floats! [^BitSet out ^floats a ^floats b]
  (let [n (alength a)]
    (loop [i 0 found 0]
      (let [k (if (< i n) (long (Arrays/mismatch a i n b i n)) -1)]
        (cond (neg? k)       true
              (< most found) false
              :else          (do (.set out (+ i k))
                                 (recur (+ i k 1) (inc found))))))))

(defn- compare-standing! [^BitSet out a b]
  (let [^ints as (:cells a) ^ints bs (:cells b)
        found (volatile! 0)
        mark! (fn [i]
                (.set out (int i))
                ;; one cell may come up more than once, so the count alone does not decide
                (and (< most (long (vswap! found inc))) (not (few? out))))]
    (pair-up a b
             (fn [_ _])
             (fn [k] (mark! (aget as (int k))))
             (fn [j] (mark! (aget bs (int j)))))
    (few? out)))

(defn- same? [a b]
  (or (identical? a b)
      (and (instance? Long a) (.equals ^Long a b))))

(def ^:private boolean-array-class (class (boolean-array 0)))

(defn- alike-booleans? [a b]
  (and (instance? boolean-array-class a) (instance? boolean-array-class b)
       (= (alength ^booleans a) (alength ^booleans b))))

(def ^:private float-array-class (class (float-array 0)))

(defn- alike-floats? [a b]
  (and (instance? float-array-class a) (instance? float-array-class b)
       (= (alength ^floats a) (alength ^floats b))))

(defn- alike-vectors? [a b]
  (and (instance? PersistentVector a) (instance? PersistentVector b)
       (= (count a) (count b))
       (= (.shift ^PersistentVector a) (.shift ^PersistentVector b))))

(defn- alike-standing? [a b]
  (and (map? a) (map? b) (:entities a) (:entities b)
       (= (:width a) (:width b)) (= (:height a) (:height b))))

(defn changed
  "The cells in which the inputs `was` differ from the inputs `now`, pair by pair. nil if there
   is no telling, or too many."
  ^BitSet [was now]
  (let [out (BitSet.)]
    (when (and (= (count was) (count now))
               (every? true?
                       (map (fn [a b]
                              (cond
                                (same? a b)           true
                                (alike-vectors? a b)  (compare-vectors! out a b)
                                (alike-booleans? a b) (compare-booleans! out a b)
                                (alike-floats? a b)   (compare-floats! out a b)
                                (alike-standing? a b) (compare-standing! out a b)
                                :else                 false))
                            was now))
               (few? out))
      out)))

;; ---------------------------------------------------------------------------
;; Keeping
;; ---------------------------------------------------------------------------

(defn- made-from?
  "Were these the inputs? Some maps are asked about for every cell of a picture, so this is
   the one place here where a few nanoseconds count."
  [^Indexed was ^Indexed from]
  (let [n (count from)]
    (and (== n (count was))
         (loop [i 0]
           (or (== i n)
               (let [a (.nth was (unchecked-int i)) b (.nth from (unchecked-int i))]
                 (and (or (identical? a b) (same? a b))
                      (recur (inc i)))))))))

(defn- entry-for
  "The one of `entries` that was made from `from`, or nil."
  [^Indexed entries from]
  (let [n (count entries)]
    (loop [k 0]
      (when (< k n)
        (let [entry (.nth entries (unchecked-int k))]
          (if (made-from? (.nth ^Indexed entry 0) from)
            entry
            (recur (inc k))))))))

(defn- without-the-last-of
  "`entries` without the oldest one of `line`."
  [entries line]
  (let [k (loop [k (dec (count entries))] (if (identical? line (nth (nth entries k) 2)) k (recur (dec k))))]
    (into (subvec entries 0 k) (subvec entries (inc k)))))

(defn- with-entry
  "`entries` with a new `one` in front. Of a line, those that were mended one from the other, only the
   latest few are kept, and when there are too many in all, the longest line gives one up. So a map
   where much is dug does not drive out one where nothing happens."
  [entries [_ _ line :as one]]
  (let [all  (into [one] entries)
        many (frequencies (map #(System/identityHashCode (nth % 2)) all))
        size (fn [entry] (long (many (System/identityHashCode (nth entry 2)))))]
    (cond (< keep-of-one (long (size one)))  (without-the-last-of all line)
          (< keep-last (count all))          (without-the-last-of all (nth (apply max-key size all) 2))
          :else                              all)))

(defn- nearest
  "The latest of `entries` from which `from` differs in few enough cells, as [entry those cells]."
  [entries from]
  (some (fn [[was :as entry]] (when-let [cells (changed was from)] [entry cells])) entries))

(defn kept
  "The map that is made from the inputs `from`, out of `cache`, an atom that starts as nil.
   If none there was made from these: the latest one that is near enough if nothing in them differs,
   else (mend old cells was), with that one, the cells that changed and what it was made from,
   or (build old) where there is no mending. `old` may be nil there or that of another map, and is for
   whoever can use some of it again. When two threads make the same map, both get the first."
  ([cache from build] (kept cache from build nil))
  ([cache from build mend]
   (if-let [entry (entry-for @cache from)]
     (nth entry 1)
     (let [entries @cache
           [[was old line] ^BitSet cells] (when mend (nearest entries from))
           made (cond (nil? cells)     (build (second (first entries)))
                      (.isEmpty cells) old
                      :else            (mend old cells was))
           one  [from made (or line (Object.))]]
       (nth (entry-for (swap! cache (fn [entries] (if (entry-for entries from) entries (with-entry entries one))))
                       from)
            1)))))

(def ^:const ^:private a-few
  "What came and went at the most between two worlds of the same map that are asked about one after the other."
  40)

(defn- as-it-stood
  "`now`, a `standing`, or `old` if it is the same; nil if they have little to do with each other."
  [old now]
  (let [differ            (volatile! 0)
        differs           (fn [_] (< a-few (long (vswap! differ inc))))
        ^objects entities (:entities now)]
    ;; one that stands as it did stays the same object: the next to compare is quick
    (pair-up old now
             (fn [k j] (aset entities (int j) (aget ^objects (:entities old) (int k))))
             differs differs)
    (cond (zero? (long @differ))      old
          (<= (long @differ) a-few)   now)))

(defonce ^:private standing-caches {:building (atom nil) :tree (atom nil)})

(defn standing
  "What stands on the map of `world`, of `kind` :building or :tree. The same object as before
   if what came, went or changed is of no matter to any map: a plant that grew, a door that
   opened. So for which materials lie at a site and the like, ask the world."
  [world kind]
  (let [{:keys [width height] :as grid} (:grid world)
        ids (get-in world [:kinds kind])]
    (kept (standing-caches kind) [ids width height]
          (fn [_]
            (let [now (standing-of grid (eduction (keep (:entities world {})) ids))]
              (or (some (fn [[_ old]] (when (alike-standing? old now) (as-it-stood old now)))
                        @(standing-caches kind))
                  now))))))
