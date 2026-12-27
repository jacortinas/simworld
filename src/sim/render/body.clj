(ns sim.render.body
  "Where a person is on the map as DRAWN: where their picture goes, and the body in it.
   Drawing, clicking, the selection box and the hitbox overlay all ask here, so what you
   see is what you hit. (A pawn's :pos will not do: it is already the next cell when a step
   begins, and people are taller and slimmer than a cell.)

   Pure. In world pixels, y up, for tiles of `ts` pixels; a `ts` of 1 gives tiles."
  (:require
   [sim.art.person    :as person]
   [sim.entity        :as entity]
   [sim.health        :as health]
   [sim.render.interp :as interp]
   [sim.rest          :as rest]))

(set! *warn-on-reflection* true)

(defn pose
  "How `pawn` is drawn: :standing, :lying across a cell, or :tucked-in in a bed."
  [world pawn]
  (cond
    (:carried-by pawn)                         :lying
    (not (health/lying? pawn))                 :standing
    (entity/entity world (rest/bed-of pawn))   :tucked-in
    :else                                      :lying))

;; ---------------------------------------------------------------------------
;; The bottom-left corner of the picture (person/draw-size) in each pose.
;; ---------------------------------------------------------------------------

(defn- centred-x
  "Left edge of a picture centred on the column of cells that starts at `px`."
  [px ts]
  (- (double px) (* 0.5 (double ts) (- (double (first person/draw-size)) 1.0))))

(defn standing-corner
  "On the cell whose corner is [px py]."
  [[px py] ts]
  [(centred-x px ts) (- (double py) (* 0.06 (double ts)))])

(defn bed-corner
  "Bottom-left corner of `bed` itself."
  [bed ts height]
  (let [[x y] (:pos bed)
        [_ h] (:size bed [1 1])
        ts    (double ts)]
    [(* (double x) ts) (* ts (- (double height) (double y) (double h)))]))

(defn tucked-in-corner
  "In the two-tile bed whose corner is [px py], with the head on the pillow."
  [[px py] ts]
  [(centred-x px ts) (+ (double py) (* 0.72 (double ts)))])

(defn lying-corner
  "Across the cell whose corner is [px py], BEFORE the picture is turned a quarter to the
   left about its middle, which is the middle of the cell."
  [[px py] ts]
  (let [ts    (double ts)
        [w h] person/draw-size]
    [(+ (double px) (* 0.5 ts (- 1.0 (double w))))
     (+ (double py) (* 0.5 ts (- 1.0 (double h))))]))

;; ---------------------------------------------------------------------------
;; The body.
;; ---------------------------------------------------------------------------

(defn lying-rect
  "[x y w h] of the body of whoever lies across the cell whose corner is [px py]."
  [[px py] ts]
  (let [[iw ih]       [person/width person/height]
        [bx by bw bh] person/body-box
        [w h]         (map #(* (double ts) (double %)) person/draw-size)
        unit          (/ (double w) (double iw))
        mx            (+ (double px) (* 0.5 (double ts)))
        my            (+ (double py) (* 0.5 (double ts)))
        left          (* unit (double bx))
        foot          (* unit (- (double ih) (double by) (double bh)))
        bw            (* unit (double bw))
        bh            (* unit (double bh))]
    ;; a quarter turn to the left: up becomes left, right becomes up
    [(- (+ mx (* 0.5 (double h))) foot bh)
     (+ (- my (* 0.5 (double w))) left)
     bh bw]))

(defn rect
  "[x y w h] of `pawn`'s body as drawn right now, on a map `height` cells high."
  [world pawn ts height]
  (let [[iw ih]       [person/width person/height]
        [bx by bw bh] person/body-box
        [w _]         (map #(* (double ts) (double %)) person/draw-size)
        unit          (/ (double w) (double iw))
        ;; the body in the upright picture, from its bottom-left corner
        left          (* unit (double bx))
        foot          (* unit (- (double ih) (double by) (double bh)))
        bw            (* unit (double bw))
        bh            (* unit (double bh))
        cell          #(interp/draw-pos (interp/as-carried world pawn) ts height)
        upright       (fn [[cx cy]] [(+ (double cx) left) (+ (double cy) foot) bw bh])]
    (case (pose world pawn)
      :standing  (upright (standing-corner (cell) ts))
      :tucked-in (upright (tucked-in-corner
                           (bed-corner (entity/entity world (rest/bed-of pawn)) ts height) ts))
      :lying     (lying-rect (cell) ts))))

(defn- miss
  "How far the point lies outside the rect; 0 within."
  ^double [[x y w h] px py]
  (let [out (fn [from len p] (max 0.0 (- (double from) (double p)) (- (double p) (double from) (double len))))]
    (Math/hypot (double (out x w px)) (double (out y h py)))))

(defn under
  "The people whose drawn body is at `point`, or within `slack` cells of it: first who is
   really under it, then whoever's middle is nearest. `point` is [x y] in cells as the map
   counts them, y down, with fractions. `people` are by default those of the colony."
  ([world point slack] (under world (entity/pawns world) point slack))
  ([world people [x y] slack]
   (let [height (double (:height (:grid world)))
         px     (double x)
         py     (- height (double y))]
     (->> people
          (keep (fn [p]
                  (let [[bx by bw bh :as r] (rect world p 1.0 height)
                        off (miss r px py)]
                    (when (<= off (double slack))
                      [[off
                        (Math/hypot (- (+ (double bx) (* 0.5 (double bw))) px)
                                    (- (+ (double by) (* 0.5 (double bh))) py))
                        (:id p)]
                       p]))))
          (sort-by first)
          (mapv second)))))
