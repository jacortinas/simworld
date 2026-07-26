(ns sim.render.gridfx
  "Pure grid -> grid transforms: the pixel-art craft that is mechanical enough to
   be code. A GRID is a vector of equal-length strings, one char per art pixel; a
   space or a dot is TRANSPARENT (the same convention sim.render.pixel-art renders
   with, so a transformed grid is still hand-editable text).

   These exist to collapse the expensive parts of hand authoring:
     mirror-x    author the left half of a symmetric sprite, get the right half
     outline     author flat color masses, get the uniform 1px silhouette
     drop-shade  author flat masses, get one consistent top-left light direction
     recolor     one shape becomes N assets (the bloom trick, generalized)

   Why a namespace of its own rather than living in sim.render.pixel-art (where the
   forge plan first put it): sim.render.artgen's generators need the transforms,
   and pixel-art's sprite registry needs artgen, so the transforms must sit BELOW
   both or the require graph cycles. Dependency direction is the whole reason;
   there is nothing GL, nothing stateful, and nothing impure here.")

(set! *warn-on-reflection* true)

(def ^:const blank \space)

(defn blank?
  "Is `ch` transparent? A space, a dot (the readable stand-in the hand grids use),
   or nil (off the edge of the grid, which every neighbor test wants to read as
   empty rather than having to bounds-check first)."
  [ch]
  (or (nil? ch) (= ch \space) (= ch \.)))

(defn filled? [ch] (not (blank? ch)))

(defn cells
  "Grid (vector of strings) -> vector of vectors of chars, the shape painting and
   neighbor math want. `rows` inverts it."
  [grid]
  (mapv vec grid))

(defn rows
  "Vector of char vectors -> a grid (vector of strings)."
  [cs]
  (mapv #(apply str %) cs))

(defn blank-cells
  "A `w` x `h` char-vector surface of transparent cells, the canvas a generator
   paints into."
  [^long w ^long h]
  (vec (repeat h (vec (repeat w blank)))))

(defn paint
  "Set [x y] of a cell surface to `ch`, IGNORING out-of-bounds writes. Silent
   clipping is deliberate: generators compute shapes with real arithmetic (a leaf
   swinging off the edge, a flame lick past the top row) and clipping at the
   canvas edge is what a painter expects, not an exception."
  [cs ^long x ^long y ch]
  (if (and (>= y 0) (< y (count cs)) (>= x 0) (< x (count (nth cs y))))
    (assoc-in cs [y x] ch)
    cs))

(defn at
  "The char at [x y], or nil off the grid (see blank?)."
  [cs ^long x ^long y]
  (when (and (>= y 0) (< y (count cs)) (>= x 0) (< x (count (nth cs y))))
    (nth (nth cs y) x)))

(defn pad
  "Grow a grid by `n` transparent cells on every side. The outline transform needs
   room to stamp when a shape touches the border, and a generator that grew its
   shape to the canvas edge would otherwise lose its silhouette."
  [grid ^long n]
  (let [w  (long (reduce max 0 (map count grid)))
        w' (+ w (* 2 n))
        empty-row (apply str (repeat w' blank))
        side      (apply str (repeat n blank))]
    (vec (concat (repeat n empty-row)
                 (map #(str side % side) grid)
                 (repeat n empty-row)))))

(defn mirror-x
  "Reflect a grid left-to-right. `(mirror-x grid)` returns a grid of DOUBLE the
   width (each row followed by its reverse), the shape for an even-width sprite
   authored as its left half. `(mirror-x grid true)` overlaps the seam column, so
   an n-wide half becomes 2n-1 wide with a single center column, which is what an
   odd-width sprite (a stem, a butterfly body) needs.

   Halving the authored area is the single biggest token saving on symmetric art."
  ([grid] (mirror-x grid false))
  ([grid overlap-center?]
   (mapv (fn [^String row]
           (let [rev (apply str (reverse row))]
             (str row (if overlap-center? (subs rev 1) rev))))
         grid)))

(defn outline
  "Stamp `ch` on every transparent cell orthogonally adjacent to a filled one.
   Authors paint flat color masses and get a uniform 1px silhouette for free (the
   most labor-intensive part of a hand grid, and the part that drifts most between
   sprites).

   Orthogonal by default: an 8-neighbor outline fattens diagonal staircases into
   a mushy blob at 8-16px. Pass `diagonals?` for the rare shape that needs the
   corner sealed. Cells outside the grid are transparent, so pad first if the
   shape touches the border."
  ([grid ch] (outline grid ch false))
  ([grid ch diagonals?]
   (let [cs    (cells grid)
         h     (count cs)
         w     (long (reduce max 0 (map count cs)))
         probes (if diagonals?
                  [[-1 0] [1 0] [0 -1] [0 1] [-1 -1] [1 -1] [-1 1] [1 1]]
                  [[-1 0] [1 0] [0 -1] [0 1]])]
     (rows
      (reduce (fn [acc [x y]]
                (if (and (blank? (at cs x y))
                         (some (fn [[dx dy]] (filled? (at cs (+ (long x) (long dx))
                                                         (+ (long y) (long dy)))))
                               probes))
                  (paint acc x y ch)
                  acc))
              cs
              (for [y (range h) x (range w)] [x y]))))))

(defn drop-shade
  "Apply one light direction (TOP-LEFT, the direction every simworld sprite uses)
   to flat color masses. `shade` maps a body char to [shadow-char light-char]: a
   body cell whose UP or LEFT neighbor is transparent becomes the light char (it
   catches the light), one whose DOWN or RIGHT neighbor is transparent becomes the
   shadow char (it turns away). Lighting wins when both apply, so a 1px-wide sliver
   reads as lit rather than as a shadow smear.

   Neighbors are tested against the ORIGINAL grid, so shading cannot cascade off
   its own output."
  [grid shade]
  (let [cs (cells grid)]
    (rows
     (mapv (fn [y row]
             (vec (map-indexed
                   (fn [x ch]
                     (if-let [[dark lit] (shade ch)]
                       (let [x (long x) y (long y)]
                         (cond
                           (or (blank? (at cs x (dec y))) (blank? (at cs (dec x) y))) lit
                           (or (blank? (at cs x (inc y))) (blank? (at cs (inc x) y))) dark
                           :else ch))
                       ch))
                   row)))
           (range) cs))))

(defn recolor
  "Substitute chars through `mapping` (char -> char), leaving unmapped chars alone.
   The grid-side half of a ramp swap: pair it with sim.render.palette/palette-of
   against a different ramp key and one authored shape yields a whole species list."
  [grid mapping]
  (mapv (fn [^String row] (apply str (map #(get mapping % %) row))) grid))
