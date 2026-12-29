(ns sim.choosing
  "What a click or a box takes. PURE.

   There are five KINDS of what one can choose, and what is chosen is always of one kind:
     :ours :others :goods :buildings :plants
   So whoever shows the chosen, or does something with them, never has a mixture before them. With Shift
   one adds more of the kind that is chosen; what is of another is passed over. Zones are no part of this.

   What is chosen is kept as a vector of ids in sim.ui-state; the first one leads."
  (:require
   [sim.entity      :as entity]
   [sim.gloom       :as gloom]
   [sim.render.body :as body]))

(set! *warn-on-reflection* true)

(def kinds "The best first." [:ours :others :goods :buildings :plants])

(defn kind-of
  "Which of the kinds entity `e` is, or nil."
  [e]
  (case (:kind e)
    :pawn     (if (entity/ours? e) :ours :others)
    :item     :goods
    :building :buildings
    :tree     :plants
    nil))

(defn entities
  "The entities of `ids` that there still are, in that order."
  [world ids]
  (into [] (keep #(entity/entity world %)) ids))

(defn kind
  "The kind of what is chosen, `ids`, or nil."
  [world ids]
  (some-> (first (entities world ids)) kind-of))

(def ^:const most "How many can be chosen at once." 200)

(defn toggled
  "`ids` after a click with Shift on what lies under the mouse, `there`, the topmost first: the first of the
   kind that is chosen comes to them, or goes if it is one of them. None comes if there are as many as can be."
  [world ids there]
  (let [k (kind world ids)]
    (if-let [{:keys [id]} (first (if k (filter #(= k (kind-of %)) there) there))]
      (cond
        (some #{id} ids)                    (filterv #(not= id %) ids)
        (< (count ids) (long most))         (conj (vec ids) id)
        :else                               ids)
      ids)))

;; ---------------------------------------------------------------------------
;; Many at once.
;; ---------------------------------------------------------------------------

(defn- area
  "[left top right bottom] of `e` in cells, y down: the body of a person as drawn, the cells of all else."
  [world e]
  (if (= :pawn (:kind e))
    (let [height      (double (:height (:grid world)))
          [x y w h]   (body/rect world e 1.0 height)
          top         (- height (double y) (double h))]
      [x top (+ (double x) (double w)) (+ top (double h))])
    (let [[x y] (:pos e) [w h] (if (= :building (:kind e)) (:size e [1 1]) [1 1])]
      [x y (+ (long x) (long w)) (+ (long y) (long h))])))

(defn- away
  "How far the middle of an area is from the point [px py], squared."
  ^double [[x0 y0 x1 y1] [px py]]
  (let [dx (- (/ (+ (double x0) (double x1)) 2.0) (double px))
        dy (- (/ (+ (double y0) (double y1)) 2.0) (double py))]
    (+ (* dx dx) (* dy dy))))

(defn- in-reach
  "Those of `es` that one can see and of which some part lies between the corners [ax ay] and [bx by], those
   nearest to the first corner in front. How they are numbered matters only between two equally near."
  [world es [ax ay :as from] [bx by]]
  (let [x0 (min (double ax) (double bx)) x1 (max (double ax) (double bx))
        y0 (min (double ay) (double by)) y1 (max (double ay) (double by))
        hides? (gloom/hides? world)]
    (->> es
         (keep (fn [e]
                 (when (:pos e)
                   (let [[l t r b :as at] (area world e)]
                     (when (and (< (double l) x1) (< x0 (double r)) (< (double t) y1) (< y0 (double b)) (not (hides? e)))
                       [(away at from) (:id e)])))))
         sort
         (mapv second))))

(defn- all-of [world kind]
  (case kind
    :ours      (entity/colonists world)
    :others    (remove entity/ours? (entity/pawns world))
    :goods     (entity/items world)
    :buildings (entity/buildings world)
    :plants    (entity/trees world)))

(defn- at-most
  "[ids how-many-were-left-out]"
  [ids]
  [(vec (take most ids)) (max 0 (- (count ids) (long most)))])

(defn boxed
  "[ids left-out] chosen after a box from corner to corner, points in cells: the best kind that is in it.
   With `add?` they come to `ids`, which have their own kind already; a box without anything in it then
   changes nothing."
  [world ids from to add?]
  (let [ids   (if add? ids [])
        k     (kind world ids)
        found (some #(seq (in-reach world (all-of world %) from to)) (if k [k] kinds))]
    (at-most (distinct (concat ids found)))))

(defn- alike?
  "Is `e` of the same sort as `one`? All of ours are; else it goes by what they are, and a plan is not
   the building itself."
  [one e]
  (if (= :pawn (:kind one))
    true
    (and (= (:def one) (:def e)) (= (:material one) (:material e))
         (or (not= :building (:kind one)) (= (entity/blueprint? one) (entity/blueprint? e))))))

(defn alike
  "[ids left-out]: the one with `id`, and all like it in view, that is between two corners."
  [world id from to]
  (when-let [one (entity/entity world id)]
    (let [[x0 y0 x1 y1] (area world one)
          middle [(/ (+ (double x0) (double x1)) 2.0) (/ (+ (double y0) (double y1)) 2.0)]
          near   (into {} (map (fn [e] [(:id e) (away (area world e) middle)]))
                       (filter #(and (:pos %) (alike? one %)) (all-of world (kind-of one))))
          seen   (in-reach world (filter #(near (:id %)) (all-of world (kind-of one))) from to)]
      (at-most (distinct (cons id (sort-by (juxt near identity) seen)))))))
