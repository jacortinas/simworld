(ns sim.field
  "A number for every cell of the map that flows from cell to cell, as warmth does. This knows
   nothing of what it is: sim.heat is the first to use it, and smoke can be the next.

   A FIELD is {:width :height :cells}, the cells in tile order, whole thousandths of whatever it
   measures. Whole numbers, so that the same game always comes out the same.

   It is plain saved state. :cells is a java.nio.IntBuffer, for two reasons: two of them with the
   same content are equal, as all of the world is, which arrays are not; and being Java's own it
   is still the same type after the code was loaded anew. It is never written to once a world
   holds it. `flow` makes a new one.

   How much gets from one cell to the next is given as SHARES, {:side :up}, arrays in tile order,
   parts in 4096 of the difference: :side to the four beside it, the smaller of the two cells'
   counting, and :up through the roof, to what is `outside`. Four times :side and :up may not
   come to more than 4096, or the field would swing instead of settling."
  (:require
   [taoensso.nippy :as nippy])
  (:import
   (java.io DataInput DataOutput)
   (java.nio IntBuffer)))

(set! *warn-on-reflection* true)

(nippy/extend-freeze IntBuffer :sim.field/ints [^IntBuffer ints ^DataOutput out]
  (.writeInt out (.capacity ints))
  (dotimes [i (.capacity ints)] (.writeInt out (.get ints i))))

(nippy/extend-thaw :sim.field/ints [^DataInput in]
  (let [n (.readInt in)
        a (int-array n)]
    (dotimes [i n] (aset a i (.readInt in)))
    (IntBuffer/wrap a)))

(defn field
  "The field whose cells are the array `cells`, which nobody may write to from now on."
  [width height ^ints cells]
  {:width width :height height :cells (IntBuffer/wrap cells)})

(defn cells
  "The numbers of `field`, in tile order: to read, and never to write to."
  ^ints [field]
  (.array ^IntBuffer (:cells field)))

(defn fits?
  "Is `field` one for a map of this size?"
  [field {:keys [width height]}]
  (and (= width (:width field)) (= height (:height field))))

(def ^:const of-all "What a share is a part of." 4096)

(defmacro ^:private passes
  "What goes from a cell with `a` to one with `b` in a step, by their shares."
  [a b share]
  `(quot (* (- ~a ~b) ~share) ~of-all))

(defn flow
  "The cells of `field` one step later, as a new array: each side between two cells is looked at
   once, and what leaves one of them is what the other gets, so nothing is lost but through the
   roof. Nothing goes past the edge of the map."
  ^ints [field {:keys [side up]} outside]
  (let [^ints in   (cells field)
        ^ints side side
        ^ints up   up
        width      (long (:width field))
        height     (long (:height field))
        outside    (long outside)
        out        (int-array (alength in))
        from-above (int-array width)]
    (loop [y 0]
      (when (< y height)
        (let [row     (* y width)
              last    (dec (+ row width))
              below?  (< (inc y) height)]
          (loop [i row, from-left 0]
            (when (<= i last)
              (let [x     (- i row)
                    here  (long (aget in i))
                    share (long (aget side i))
                    right (if (< i last)
                            (passes here (long (aget in (inc i))) (min share (long (aget side (inc i)))))
                            0)
                    down  (if below?
                            (passes here (long (aget in (+ i width))) (min share (long (aget side (+ i width)))))
                            0)]
                (aset out i (unchecked-int (- (+ here from-left (long (aget from-above x))
                                                 (passes outside here (long (aget up i))))
                                              (+ right down))))
                (aset from-above x (unchecked-int down))
                (recur (inc i) right))))
          (recur (inc y)))))
    out))
