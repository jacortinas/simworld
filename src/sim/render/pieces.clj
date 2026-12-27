(ns sim.render.pieces
  "The sharp ground near the camera, as plain data: which square pieces of the map are wanted, in
   what order, which place each one gets, and what of them has to be painted again when cells
   change. Painting them is sim.render.sharp's.

   The whole map at 128 pixels a tile would be 32,000 pixels wide, so only what is looked at is
   there. A piece is `side` pixels square whatever its density (pixels a tile), which makes one
   place as good as another. Its name is [density px py], counted in pieces from the map's top
   left corner.

   A piece in its place:
     :name, :seen    what it shows, and the frame it was last looked at in
     :due            the cells still to be painted, [x0 y0 x1 y1] inclusive, or nil
     :job            {:id :cells :grid} while its rock is being worked out
     :whole?         every cell has been painted at least once, so it can be shown
     :alpha          how far it has come in, 0 to 1

   A cell that changes while a piece is being made is due again when that is done, and what is
   shown stays until the new cells are ready. Pure."
  (:require
   [clojure.set :as set]))

(set! *warn-on-reflection* true)

(def ^:const side "Pixels along one side of a piece." 512)

(defn across "Cells along one side of a piece." ^long [density] (quot (long side) (long density)))

(defn cells
  "The cells of the piece, whether or not the map goes that far."
  [[density px py]]
  (let [n (across density) x (* n (long px)) y (* n (long py))]
    [x y (+ x n -1) (+ y n -1)]))

(defn both
  "The cells that are in both rects, nil if none are."
  [[ax0 ay0 ax1 ay1] [bx0 by0 bx1 by1]]
  (let [x0 (max (long ax0) (long bx0)) y0 (max (long ay0) (long by0))
        x1 (min (long ax1) (long bx1)) y1 (min (long ay1) (long by1))]
    (when (and (<= x0 x1) (<= y0 y1)) [x0 y0 x1 y1])))

(defn- around
  "The smallest rect with both in it."
  [a b]
  (cond (nil? a) b
        (nil? b) a
        :else (let [[ax0 ay0 ax1 ay1] a [bx0 by0 bx1 by1] b]
                [(min (long ax0) (long bx0)) (min (long ay0) (long by0)) (max (long ax1) (long bx1)) (max (long ay1) (long by1))])))

;; ---------------------------------------------------------------------------
;; Which pieces.
;; ---------------------------------------------------------------------------

(defn view
  "The part of the map in sight, [x0 y0 x1 y1] in cells with fractions, y down. `vw` and `vh` are
   the size of the window in its own pixels."
  [{:keys [x y zoom]} vw vh tile-size height]
  (let [cells (fn [n] (/ (double n) (double tile-size)))
        hw (* 0.5 (cells vw) (double zoom)) hh (* 0.5 (cells vh) (double zoom))
        cx (cells x) cy (- (double height) (double (cells y)))]
    [(- cx hw) (- cy hh) (+ cx hw) (+ cy hh)]))

(defn- names-in
  "The pieces that touch `view` on a map of `w` by `h` cells, and `more` rows of them all round."
  [density [x0 y0 x1 y1] [w h] more]
  (let [n    (double (across density))
        at   (fn [v] (long (Math/floor (/ (double v) n))))
        last (fn [size] (at (dec (long size))))
        more (long more)]
    (for [py (range (max 0 (- (at y0) more)) (inc (min (long (last h)) (+ (at y1) more))))
          px (range (max 0 (- (at x0) more)) (inc (min (long (last w)) (+ (at x1) more))))]
      [density px py])))

(defn- by-distance [[x0 y0 x1 y1] names]
  (let [cx (* 0.5 (+ (double x0) (double x1))) cy (* 0.5 (+ (double y0) (double y1)))]
    (sort-by (fn [[density px py :as name]]
               (let [n (double (across density))]
                 [(+ (Math/abs (- (* n (+ 0.5 (long px))) cx)) (Math/abs (- (* n (+ 0.5 (long py))) cy))) name]))
             names)))

(defn wanted
  "The pieces to have, the most urgent first: {:seen [...] :soon [...]}. Those in sight from the
   middle out; then those just beyond, from where the view will be when it has moved by `ahead`,
   [cells cells]."
  [density view ahead size]
  (let [seen (vec (by-distance view (names-in density view size 0)))
        half (fn [a b] (* 0.5 (- (double b) (double a))))
        [x0 y0 x1 y1] view
        [dx dy] ahead
        dx   (max (- (half x0 x1)) (min (half x0 x1) (double dx)))
        dy   (max (- (half y0 y1)) (min (half y0 y1) (double dy)))
        then [(+ (double x0) dx) (+ (double y0) dy) (+ (double x1) dx) (+ (double y1) dy)]]
    {:seen seen
     :soon (vec (by-distance then (remove (set seen) (names-in density then size 1))))}))

(defn room-for
  "How many places a screen of `pw` by `ph` real pixels needs: all it can show at the smallest
   size, in pixels a tile, of any of `levels` ([density smallest] ...), and a quarter more for
   what lies ahead."
  ^long [levels pw ph]
  (long (Math/ceil
         (* 1.25 (double (reduce max (for [[density px] levels
                                           :let [n (fn [real] (+ 1.0 (Math/ceil (/ (double real) (double px) (across density)))))]]
                                       (* (double (n pw)) (double (n ph))))))))))

(defn give-places
  "[[place name] ...] for those of `seen` and `soon` that have none. `places` is a vector of
   pieces, nil where nothing is yet. Empty places go first, then those not looked at for longest;
   `backing` are the names that are still shown under the new ones: they give way only to what is
   in sight."
  [places {:keys [seen soon]} backing]
  (let [need    (into (set seen) soon)
        have    (into #{} (keep :name) places)
        backing (set/difference (set backing) need)
        free    (->> (range (count places))
                     (remove #(need (:name (nth places %))))
                     (sort-by (fn [i] (let [{:keys [name seen]} (nth places i)]
                                        [(if (backing name) 1 0) (if name 1 0) (or seen 0) i]))))
        spare   (remove #(backing (:name (nth places %))) free)
        first-  (remove have seen)
        taken   (map vector free first-)]
    (into (vec taken) (map vector (drop (count taken) spare) (remove have soon)))))

;; ---------------------------------------------------------------------------
;; What has to be painted.
;; ---------------------------------------------------------------------------

(defn fresh
  "An empty piece called `name` on a map of `size` cells: all of it is due."
  [name [w h]]
  {:name name :seen 0 :alpha 0.0 :whole? false :job nil
   :due (both (cells name) [0 0 (dec (long w)) (dec (long h))])})

(defn soil
  "`piece` after the cells in `rects` have come to look different. The rects have to say
   all that can be seen of a change (sim.render.terrain-cache/dirty-rects)."
  [piece rects]
  (let [mine (cells (:name piece))]
    (reduce (fn [p rect] (if-let [hit (both mine rect)] (update p :due around hit) p)) piece rects)))

(defn begin
  "`piece` with what is due under way, as it is in `grid`."
  [piece id grid]
  (assoc piece :job {:id id :cells (:due piece) :grid grid} :due nil))

(defn done "`piece` with its job painted." [piece]
  (assoc piece :job nil :whole? true))
