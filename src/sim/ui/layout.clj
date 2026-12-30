(ns sim.ui.layout
  "Where the panes lie, for a room of any size. PURE: every function is given the room, [w h] in
   units, y down from the top.

   They stand still, so that the hand finds them: stock at the top left, people at the top
   middle, the map with its list down the right side, one bar along the bottom, and ONE place
   for whatever is open, at the bottom left over the bar. The middle of the map stays free."
  (:require
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.plug     :as plug]
   [sim.ui-state :as ui]
   [sim.ui.kit   :as kit]
   [sim.zone     :as zone]))

(set! *warn-on-reflection* true)

(def ^:const edge "Between the panes and the edge of the room." 8)
(def ^:const gap 8)
(def ^:const bar-h "The bar at the bottom." 40)
(def ^:const column-w "The column at the right." 208)
(def ^:const stock-w 176)
(def ^:const map-h 168)
(def ^:const short-h "A pane that shows one line only." 68)

(def ^:const need-w "The column of a need in the table of people." 84)

(def ^:private pane-w
  "How wide what is open at the bottom left is. Everything is `kit/pane-h` high."
  {:build 752 :work 848 :research 688 :zone 560 :colonist 480 :chosen 480})

(defn- pane-of
  "The pane that opens with `e`, the one thing that is chosen: that of people, or what the def of a finished
   building :opens, if there is such a pane."
  [{:keys [kind def] :as e}]
  (case kind
    :pawn     :colonist
    :building (when (entity/built? e) (:id (plug/entry :pane (:opens (defs/thing def)))))
    nil))

(defn showing
  "What is open at the bottom left in this frame: what the player opened, else what goes with the
   selection, :colonist, the pane of a building, :chosen (several) or :zone; nil if there is nothing."
  [{:keys [world] view :ui}]
  (or (:open view)
      (pane-of (get (:entities world) (ui/the-one view)))
      (when (next (filter (:entities world) (:chosen view))) :chosen)
      (when (some->> (:selected-zone view) (zone/zone world)) :zone)))

(defn- size-of
  "[w h] of pane `id`. One that is not of the core says how wide it is in its entry, :w."
  [id short?]
  [(if (= :people id) (+ 596 (* (long need-w) (count (plug/entries :need-bar)))) (or (pane-w id) (:w (plug/entry :pane id)) 480))
   (if (and short? (= :colonist id)) short-h kit/pane-h)])

(defn bottom-left
  "The place of what is open, `id`."
  ([room id] (bottom-left room id false))
  ([[rw rh] id short?]
   (let [[w h] (size-of id short?)]
     [edge (- (long rh) (long bar-h) edge (long h)) (min (long w) (- (long rw) 16)) h])))

(def ^:const stock-top "y where the stock begins." 8)

(defn stock-h
  "The height the stock has at most: it ends over whatever is open at the bottom left."
  ^long [[_ rh]]
  (- (long rh) (long bar-h) edge (long kit/pane-h) gap (long stock-top)))

(defn right "x of the column at the right." ^long [[rw _]] (- (long rw) edge (long column-w)))

(def ^:const action-w 76)
(def ^:const action-h 64)
(def ^:const ^:private action-gap 4)

(defn actions
  "The places of `n` buttons beside `id`, which is open, or in its place if that is nothing: a list of
   rows, the lowest first. A row ends at the column on the right, and the next one stands on it."
  [[_ rh :as room] id short? n]
  (let [x0   (if id (let [[x _ w] (bottom-left room id short?)] (+ (long x) (long w) gap)) edge)
        step (+ (long action-w) (long action-gap))
        fits (max 1 (quot (+ (- (right room) gap x0) (long action-gap)) step))
        foot (- (long rh) (long bar-h) edge)]
    (map-indexed (fn [row is]
                   (mapv (fn [i] [(+ x0 (* step (long i)))
                                  (- foot (long action-h) (* (long row) (+ (long action-h) (long action-gap))))
                                  action-w action-h])
                         (range (count is))))
                 (partition-all fits (range n)))))

(defn little-map [room] [(right room) edge column-w map-h])

(defn overlay-row [room] [(right room) (+ edge (long map-h) gap) column-w kit/button-h])

(defn side-list
  "The place the list at the right has at most, beside what is open: it stays clear of a pane that
   reaches under it."
  [[_ rh :as room] id short?]
  (let [x      (right room)
        top    (+ edge (long map-h) gap (long kit/button-h) gap)
        [px py pw] (when id (bottom-left room id short?))
        bottom (if (and id (< (- x gap) (+ (long px) (long pw))))
                 (- (long py) gap)
                 (- (long rh) (long bar-h) edge))]
    [x top column-w (- bottom top)]))

(defn bar [[rw rh]] [0 (- (long rh) (long bar-h)) rw bar-h])

(defn top-band
  "[x w] between stock and map, for the people."
  [room]
  (let [x (+ edge (long stock-w) gap)]
    [x (- (right room) gap x)]))

(defn note-corner
  "[x y] of what is told of the cell under the mouse, `h` units high: over what is open at the
   bottom left, or over the `n` actions if they are all there is, and beside the stock, which ends at
   `stock-foot`, where that is in the way."
  [[_ rh :as room] id short? n stock-foot h]
  (let [foot (if (or (nil? id) (and short? (= :colonist id)))
               (- (long rh) (long bar-h) edge
                  (cond id                (+ (long short-h) gap)
                        (pos? (long n)) (+ (* (count (actions room id short? n)) (+ (long action-h) (long action-gap))) 4)
                        :else             0))
               (- (long (second (bottom-left room id short?))) gap))
        y    (- (long foot) (long h))]
    [(if (< y (+ (long stock-foot) gap)) (+ edge (long stock-w) gap) edge) y]))

(defn middle
  "A place of w x h in the middle of the room."
  [[rw rh] w h]
  [(* 4 (quot (- (long rw) (long w)) 8)) (max 0 (* 4 (quot (- (long rh) (long h)) 8))) w h])
