(ns sim.art.forge
  "Builds every image file under graphics/ and judges it. The drawing code and this
   registry are the source of truth; the PNGs are committed build output.

     (forge/build!)          rewrite graphics/*.png
     (forge/problems)        the automatic review, [] when clean
     (forge/sheet! path)     everything on one page, for the human review

   An image is a grid of equal cells, laid out left to right, top to bottom; the
   graphic def says how a cell is chosen. Colonists are not here: their combinations
   are endless, so sim.render.people composes them while the game runs. Nor is mountain
   rock, whose outline follows the map (sim.render.rock)."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.art.ink     :as ink]
   [sim.art.person  :as person]
   [sim.art.systems]
   [sim.art.things  :as t]
   [sim.look        :as look]
   [sim.plug        :as plug])
  (:import
   (java.awt Color Font Graphics2D RenderingHints)
   (java.awt.image BufferedImage)
   (javax.imageio ImageIO)))

(set! *warn-on-reflection* true)

(def ^:private core-images
  "name -> {:draw (fn [g i]) :cell [w h] in units :grid [cols rows]
            :fills? the art may touch the cell's edge (ground, walls)}"
  (merge
   {:grass      {:draw t/grass!  :grid [8 1] :fills? true}
    :dirt       {:draw t/dirt!   :grid [8 1] :fills? true}
    :gravel     {:draw t/gravel! :grid [8 1] :fills? true}
    :water      {:draw t/water!  :grid [8 1] :fills? true}
    :ground-edge   {:draw t/edge!   :grid [4 4] :fills? true}
    :ground-corner {:draw t/corner! :grid [4 4] :fills? true}
    :ground-fillet {:draw t/fillet! :grid [4 4] :fills? true}
    :wall-stone {:draw t/stone-wall! :grid [4 4] :fills? true}
    :wall-wood  {:draw t/wood-wall!  :grid [4 4] :fills? true}
    :wall-old   {:draw t/old-wall!   :grid [4 4] :fills? true}
    :wall-vault {:draw t/vault-wall! :grid [4 4] :fills? true}
    :old-floor  {:draw t/old-floor!  :grid [8 1] :fills? true}
    :old-crate  {:draw t/old-crate!  :grid [2 1]}
    :casket     {:draw t/casket!     :grid [2 1] :cell [128 256]}
    :gravestone {:draw t/gravestone! :grid [3 1]}
    :door       {:draw t/door!      :fills? true}
    :door-side  {:draw t/door-side! :fills? true}
    :campfire   {:draw t/campfire!  :grid [4 1]}
    :research-bench {:draw t/research-bench! :cell [256 128]}
    :bed        {:draw t/bed!       :grid [3 1] :cell [128 256]}
    :bed-cover  {:draw t/bed-cover! :grid [3 1] :cell [128 256]}
    :tree       {:draw t/tree!      :grid [8 1] :cell [192 288]}
    :sunflower  {:draw t/sunflower! :grid [4 1] :cell [128 256]}
    :berry-bush {:draw t/berry-bush! :grid [4 3] :cell [160 144]}
    :rice-plant       {:draw t/rice-plant!       :grid [4 3] :cell [128 144]}
    :potato-plant     {:draw t/potato-plant!     :grid [4 3] :cell [128 144]}
    :corn-plant       {:draw t/corn-plant!       :grid [4 3] :cell [128 208]}
    :strawberry-plant {:draw t/strawberry-plant! :grid [4 3] :cell [128 128]}
    :wood       {:draw t/wood!          :grid [3 1]}
    :stone      {:draw t/stone-chunks!  :grid [3 1]}
    :food       {:draw t/meals!         :grid [3 1]}
    :berries    {:draw t/berries!       :grid [3 1]}
    :rice       {:draw t/rice!          :grid [3 1]}
    :potatoes   {:draw t/potatoes!      :grid [3 1]}
    :corn       {:draw t/corn!          :grid [3 1]}
    :clutter-tuft         {:draw t/tuft!   :grid [4 1] :cell [32 32]}
    :clutter-bloom-white  {:draw (t/bloom! [238 234 222]) :grid [3 1] :cell [32 32]}
    :clutter-bloom-yellow {:draw (t/bloom! [236 200 92])  :grid [3 1] :cell [32 32]}
    :clutter-bloom-pink   {:draw (t/bloom! [206 128 158]) :grid [3 1] :cell [32 32]}
    :clutter-pebble       {:draw t/pebble! :grid [4 1] :cell [32 32]}
    :butterfly  {:draw t/butterfly! :grid [2 1] :cell [32 32]}
    :smoke      {:draw t/smoke!     :grid [3 1] :cell [64 64]}}
   (into {} (map (fn [[k f]] [(keyword (str "icon-" (name k))) {:draw f}])) t/icons)))

(defn images
  "Every image, those of the systems (point :image) included."
  []
  (into core-images (map (juxt :id identity)) (plug/entries :image)))

(defn- cell-of [spec] (:cell spec [128 128]))
(defn- cells-in [spec] (apply * (:grid spec [1 1])))

(defn- bleed!
  "Give the clear pixels around the art its color (still clear). Scaling averages
   neighbouring pixels, and black hiding in the clear ones would rim light art."
  ^BufferedImage [^BufferedImage im]
  (let [w (.getWidth im) h (.getHeight im)]
    (dotimes [_ 4]
      (let [^ints src (.getRGB im 0 0 w h nil 0 w)
            out (aclone src)]
        (dotimes [i (alength src)]
          (when (zero? (aget src i))
            (let [x (rem i w) y (quot i w)
                  near (for [[dx dy] [[-1 0] [1 0] [0 -1] [0 1]]
                             :let [nx (+ x (long dx)) ny (+ y (long dy))]
                             :when (and (< -1 nx w) (< -1 ny h))
                             :let [c (aget src (+ nx (* ny w)))]
                             :when (not (zero? c))]
                         c)]
              (when (seq near)
                (let [avg (fn [sh] (quot (long (reduce + (map #(bit-and (bit-shift-right (long %) (long sh)) 255) near))) (count near)))]
                  (aset out i (unchecked-int (bit-or (bit-shift-left (long (avg 16)) 16)
                                                     (bit-shift-left (long (avg 8)) 8) (long (avg 0))))))))))
        (.setRGB im 0 0 w h out 0 w)))
    im))

(defn cell-image "One cell of image `spec`." ^BufferedImage [spec i]
  (let [[w h] (cell-of spec)] (bleed! (ink/render w h #((:draw spec) % i)))))

(defn image "The whole grid of `spec` as one image." ^BufferedImage [spec]
  (let [[cols rows] (:grid spec [1 1])
        cs   (mapv #(cell-image spec %) (range (cells-in spec)))
        w    (.getWidth ^BufferedImage (cs 0)) h (.getHeight ^BufferedImage (cs 0))
        out  (BufferedImage. (* w (long cols)) (* h (long rows)) BufferedImage/TYPE_INT_ARGB)]
    (doseq [i (range (count cs))]
      (.setData (.getSubimage out (int (* w (rem (long i) (long cols)))) (int (* h (quot (long i) (long cols)))) w h)
                (.getData ^BufferedImage (cs i))))
    out))

(defn path [k] (str "graphics/" (name k) ".png"))

(defn build!
  "Write every image. Run from the project root. Returns the paths."
  []
  (mapv (fn [[k spec]]
          (io/make-parents (path k))
          (ImageIO/write (image spec) "png" (io/file (path k)))
          (path k))
        (sort-by key (images))))

;; --- the automatic review ------------------------------------------------------

(defn- argb [^BufferedImage i] (.getRGB i 0 0 (.getWidth i) (.getHeight i) nil 0 (.getWidth i)))
(defn- alpha ^long [p] (bit-and (bit-shift-right (long p) 24) 255))
(defn- luma ^double [p]
  (let [p (long p)]
    (+ (* 0.30 (bit-and (bit-shift-right p 16) 255)) (* 0.59 (bit-and (bit-shift-right p 8) 255)) (* 0.11 (bit-and p 255)))))

(defn difference
  "Mean per-pixel difference of two same-size images, 0 (identical) to 255."
  ^double [a b]
  (let [^ints a (argb a) ^ints b (argb b) n (alength a)]
    (/ (double (areduce a i acc 0.0
                        (+ acc (double (max (Math/abs (- (alpha (aget a i)) (alpha (aget b i))))
                                            (if (and (> (alpha (aget a i)) 40) (> (alpha (aget b i)) 40))
                                              (Math/abs (- (luma (aget a i)) (luma (aget b i)))) 0))))))
       n)))

(def ^:const ^:private grass-luma 121.0)

(defn cell-problems
  "What is wrong with one cell image, as strings."
  [^BufferedImage im {:keys [fills?]}]
  (let [ps    (argb im) w (.getWidth im) h (.getHeight im)
        solid (filterv #(> (alpha (aget ^ints ps (int %))) 40) (range (alength ^ints ps)))
        edge? (fn [i] (let [x (rem (long i) w) y (quot (long i) w)] (or (zero? x) (zero? y) (= x (dec w)) (= y (dec h)))))]
    (cond-> []
      (< (count solid) (* 0.01 w h)) (conj "nearly empty")
      (and (not fills?) (some edge? solid)) (conj "cut off at the edge of its cell")
      ;; readable on grass: enough of it is clearly darker or lighter than the ground
      (and (seq solid) (not fills?)
           (< (count (filter #(> (Math/abs (- (luma (aget ^ints ps (int %))) grass-luma)) 28.0) solid)) (* 0.25 (count solid))))
      (conj "blends into grass"))))

(defn problems
  "Automatic review of every image: [[name cell problem] ...]."
  []
  (vec (for [[k spec] (sort-by key (images))
             :let [cs (mapv #(cell-image spec %) (range (cells-in spec)))]
             [i probs] (map-indexed (fn [i im]
                                      [i (cond-> (cell-problems im spec)
                                           (some #(< (difference im (cs %)) 0.4) (range i)) (conj "near-copy of an earlier cell"))])
                                    cs)
             pr probs]
         [k i pr])))

;; --- the human review ------------------------------------------------------------

(defn sheet!
  "Every image, labelled and on grass, then a crowd of colonists with their facings.
   Shown at 1.5x the closest in-game size, plus a small copy at normal zoom."
  [file]
  (let [W 1500 s 1.5
        rows (atom 30)
        out  (BufferedImage. W 4000 BufferedImage/TYPE_INT_RGB)
        g    (.createGraphics out)
        put  (fn [^BufferedImage i x y k] (.drawImage g i (int x) (int y) (int (* (double k) (.getWidth i))) (int (* (double k) (.getHeight i))) nil))]
    (.setRenderingHint g RenderingHints/KEY_INTERPOLATION RenderingHints/VALUE_INTERPOLATION_BICUBIC)
    (.setColor g (Color. 98 142 78)) (.fillRect g 0 0 W 4000)
    (.setFont g (Font. "SansSerif" Font/BOLD 14))
    (reduce (fn [[x y row-h] [k spec]]
              (let [im (image spec) w (* s (.getWidth im)) h (* s (.getHeight im)) full (+ w 14 (* 0.5 (.getWidth im)))
                    [x y row-h] (if (> (+ (double x) full) W) [14 (+ (double y) (double row-h) 30) 0] [x y row-h])]
                (.setColor g Color/WHITE)
                (.drawString g ^String (name k) (int x) (int (- (double y) 6)))
                (put im x y s)
                (put im (+ (double x) w 8) (+ (double y) (* 0.67 h)) 0.5)
                (reset! rows (+ (double y) (max (double row-h) h) 30))
                [(+ (double x) (max full 110) 16) y (max (double row-h) h)]))
            [14 30 0] (sort-by (fn [[k spec]] [(str/starts-with? (name k) "icon") (second (cell-of spec)) (name k)]) (images)))
    (dotimes [n 45]
      (let [l (look/roll {:name (str "Sheet " n) :gender (if (even? n) :female :male) :age (+ 18 (rem (* n 7) 60))})
            f (if (< n 30) :south (nth [:south :east :north] (rem n 3)))]
        (put (person/image l f) (+ 8 (* 99 (rem n 15))) (+ (double @rows) (* 124 (quot n 15))) s)))
    (.dispose ^Graphics2D g)
    (io/make-parents file)
    (ImageIO/write (.getSubimage out 0 0 W (int (min 4000 (+ (double @rows) 380)))) "png" (io/file file))
    file))
