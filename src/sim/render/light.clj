(ns sim.render.light
  "Which of the lights on the map (sim.light) are to be drawn, and where they fall.

   Pure, headless-tested; sim.render.layers.glow is the dumb blitter over it."
  (:require
   [sim.light       :as sim-light]
   [sim.render.cull :as cull]
   [sim.render.roof-shade :as roof-shade]
   [sim.render.zsort :as zsort]
   [sim.roof-support :as roof-support]
   [sim.tile        :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(defn lights
  "The lights that can be seen within `bounds` (the cull rect), ascending by id.

   Culling is per light, against the bounds grown by that light's OWN radius: a
   fire just off the left edge still spills onto the screen, and dropping it would
   pop a pool of light in and out as the camera pans."
  [world bounds]
  (->> (sim-light/lights world)
       (filter (fn [{:keys [pos radius]}]
                 (cull/in-bounds? (zsort/expand-bounds bounds (long (Math/ceil (double radius)))) pos)))
       (sort-by :id)
       vec))

(defn runs
  "Where `light` falls, as stretches [x y n dim?] of `n` cells from (x, y) to the right: what
   is joined to it edge to edge within its radius, and the walls round that. What holds a roof
   up stops it, be it a wall, a door or rock. dim? is true of cells under a roof, and of the
   walls round those: there the light shows by day.
   (Arrays over the square of its radius: every light in sight asks again after each rock dug.)"
  [world {[cx cy] :pos :keys [radius]}]
  (let [{:keys [width height]} (:grid world)
        r      (long (Math/ceil (double radius)))
        d      (inc (* 2 r))
        x0     (- (long cx) r)
        y0     (- (long cy) r)
        on-map (boolean-array (* d d))
        wall   (boolean-array (* d d))
        lit    (boolean-array (* d d))
        dim    (boolean-array (* d d))
        queue  (ArrayDeque.)
        start  (+ r (* d r))]
    (dotimes [k (* d d)]
      (let [x (+ x0 (rem k d)) y (+ y0 (quot k d))]
        (when (tile/in-bounds? width height x y)
          (aset on-map k true)
          (aset wall k (boolean (roof-support/holds? world x y))))))
    (aset lit start true)
    (.add queue start)
    (while (.peek queue)
      (let [k     (long (.poll queue))
            i     (rem k d)
            j     (quot k d)
            dark? (roof-shade/shaded? world (+ x0 i) (+ y0 j))]
        (when dark? (aset dim k true))
        (dotimes [n 9]
          (let [di (dec (rem n 3)) dj (dec (quot n 3))
                ni (+ i di) nj (+ j dj) nk (+ ni (* d nj))]
            (when (and (< -1 ni d) (< -1 nj d) (aget on-map nk))
              (cond
                (aget wall nk) (do (aset lit nk true) (when dark? (aset dim nk true)))
                (and (zero? (* di dj)) (not (aget lit nk))) (do (aset lit nk true) (.add queue nk))))))))
    (loop [k 0, from -1, acc []]
      (let [end?  (= k (* d d))
            ;; a stretch ends with its row, where the light does, and where a roof does
            ends? (and (<= 0 from)
                       (or end? (zero? (rem k d)) (not (aget lit k)) (not= (aget dim k) (aget dim from))))
            acc   (if ends? (conj acc [(+ x0 (rem from d)) (+ y0 (quot from d)) (- k from) (aget dim from)]) acc)
            from  (long (if ends? -1 from))]
        (if end?
          acc
          (recur (inc k) (long (if (and (neg? from) (aget lit k)) k from)) acc))))))
