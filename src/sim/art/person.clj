(ns sim.art.person
  "Compose a colonist from a look (sim.look): layered parts from looks.edn, shaded
   by sim.art.ink. Pure data -> image, no GL.

   Clothes are cut out of the body's own outline (grown a little, clipped to a band),
   which is why one coat entry fits every body type and facing."
  (:require
   [sim.art.ink :as ink]
   [sim.defs    :as defs])
  (:import
   (java.awt Graphics2D)
   (java.awt.image BufferedImage)))

(set! *warn-on-reflection* true)

(def ^:const width  128)
(def ^:const height 160)
(def ^:const ^:private px-per-unit 0.625)   ; 80 x 100 px
(def ^:const ^:private lift 30)   ; looks.edn's y 0 sits this far down the canvas

(def draw-size
  "Tiles covered by one composed image. A little larger than life: people are what the
   player looks for."
  [1.2 1.5])
(def image-size
  "[w h] in PIXELS of one composed image."
  [(int (* width px-per-unit)) (int (* height px-per-unit))])
(def body-box
  "[x y w h] in PIXELS of the body in any upright image: the middle course between a bald
   head and a big hat, a thin coat and a wide one. What a click has to hit."
  [17 20 46 74])
(def face-box
  "[x y w h] in PIXELS of the head and shoulders in a :south image: the portrait."
  [14 11 52 52])

(defn- part [look layer] (defs/look (get look layer)))
(defn- rgb  [look layer] (:rgb (part look layer) [220 40 200]))   ; magenta: a content gap

(defn body-outline
  "The naked body for half-widths [shoulder waist hip], as an Area."
  [[s w h] facing grow flare]
  (let [k    (if (= :east facing) 0.74 1.0)
        [s w h] (map #(+ (* k (double %)) (double grow)) [s w h])
        t    (- 60.0 (* 0.5 (double grow)))
        b    117.0
        f    (double flare)
        side (fn [d]
               (let [x (fn [v] (+ 64.0 (* (double d) (double v))))]
                 (format "M64 %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f L64 %.1f Z"
                         t
                         (x (* s 0.72)) t (x s) (+ t 5) (x s) (+ t 19)
                         (x s) (+ t 27) (x w) (+ t 27) (x w) (+ t 36)
                         (x w) (+ t 42) (x (+ h f)) (+ t 43) (x (+ h f)) (- b 9)
                         (x (+ h f)) (- b 1) (x (* 0.7 (+ h f))) b (x (* 0.6 h)) b
                         b)))]
    (ink/plus (side 1) (side -1))))

(defn- mark!
  "One mark from looks.edn. `strength` pushes the part's color toward ink, or toward
   white when negative. A :fill may end in an alpha, to let what is under it show."
  [g tint [op & args]]
  (let [tone (fn [s] (let [s (double s)]
                       (if (neg? s) (ink/mix tint [255 255 255] (- s)) (ink/mix tint ink/ink s))))]
    (case op
      :line (let [[p w s] args] (ink/line! g p (tone s) w))
      :fill (let [[p s a] args] (ink/fill! g p (tone s) (or a 1.0)))
      :dot  (let [[x y rx ry s] args] (ink/fill! g (ink/oval x y rx ry) (tone s))))))

(defn- drawn!
  "Draw one looks.edn facing: a path string or {:shape :marks}. `keep` (optional
   Area) confines both."
  [g view tint keep]
  (when view
    (let [{:keys [shape marks]} (if (string? view) {:shape view} view)
          a (when shape (cond-> (ink/area shape) keep (ink/both keep)))]
      (when a (ink/part! g a tint))
      (ink/clipped g (or a keep (ink/box -20 -40 168 200))
                   #(doseq [m marks] (mark! g tint m))))))

(defn- pattern! [g kind tint]
  (let [dark (ink/mix tint ink/ink 0.34) lite (ink/mix tint [255 255 255] 0.26)
        row  (fn [y] (format "M16 %d Q64 %d 112 %d" (long y) (+ 5 (long y)) (long y)))]
    (case kind
      :check  (do (doseq [y (range 64 100 11)] (ink/line! g (row y) dark 3.4 0.8))
                  (doseq [x (range 25 110 11)] (ink/line! g (format "M%d 54 L%d 100" x x) dark 3.0 0.55))
                  (doseq [y (range 69 100 11)] (ink/line! g (row y) lite 1.4 0.8)))
      :stripe (doseq [y (range 68 102 9)] (ink/line! g (row y) lite 4.0))
      :knit   (do (doseq [y (range 72 95 7)] (ink/line! g (row y) dark 1.8 0.5))
                  (ink/line! g (row 95) dark 3.0 0.8))
      :plate  (doseq [y [76 87]] (ink/line! g (row y) dark 3.0))
      :band   (do (ink/line! g (row 84) lite 5.0) (ink/line! g (row 76) dark 2.6))
      nil)))

(defn- garment! [g entry tint widths facing]
  (when (:to entry)
    (let [{:keys [from to grow flare open pattern marks]} entry
          a (cond-> (ink/both (body-outline widths facing (or grow 0) (or flare 0))
                              (ink/box -10 from 148 (- (double to) (double from))))
              (get open facing) (ink/minus (get open facing)))]
      (ink/part! g a tint)
      (ink/clipped g a (fn []
                         (pattern! g pattern tint)
                         (doseq [m (get marks facing)] (mark! g tint m)))))))

(def ^:private nape
  "Where short hair may show below a hat from behind: it tapers to the neck, with skin
   either side. Cut straight across, it reads as a mask."
  (ink/area "M34 0 L94 0 L92 36 C88 41 80 42 76 50 C72 57 56 57 52 50 C48 42 40 41 36 36 Z"))

(defn- short-hair? [view]
  (when-let [s (if (string? view) view (:shape view))]
    (< (.getMaxY (.getBounds2D (ink/area s))) 68.0)))

(def ^:private asleep
  "The face of anybody asleep, whatever their own is like."
  {:marks [[:line "M50 45 Q55 49 60 45" 2.6 0.85] [:line "M68 45 Q73 49 78 45" 2.6 0.85]
           [:line "M51 38 Q55 37 59 39" 2.2 0.5] [:line "M69 39 Q73 37 77 38" 2.2 0.5]
           [:line "M66 49 Q68 53 64 54" 2.2 0.34] [:line "M60 60 Q64 62 68 60" 2.4 0.45]]})

(defn- draw-facing! [g look facing face]
  (let [widths (:widths (part look :body) [24 20 20])
        body   (body-outline widths facing 0 0)
        skin   (rgb look :skin)
        hair   (rgb look :hair-color)
        pants  (rgb look :pants-color)
        hat    (part look :hat)
        view   (fn [layer] (get (part look layer) facing))
        ;; a hat hides the hair above its brim
        under  (when-let [y (:brim hat)] (ink/box -20 y 168 200))]
    (ink/part! g body skin)
    (let [legs (ink/both body (ink/box 0 94 128 40))]
      (ink/part! g legs pants)
      (when-not (= :east facing)
        (ink/line! g "M64 106 L64 117" (ink/mix pants ink/ink 0.75) 3.4))
      (ink/clipped g body #(ink/fill! g (ink/box 0 112 128 8) (ink/mix pants ink/ink 0.5))))
    (garment! g (part look :shirt) (rgb look :shirt-color) widths facing)
    (garment! g (part look :coat) (rgb look :coat-color) widths facing)
    ;; the head's shadow on the shoulders separates the two
    (ink/clipped g (body-outline widths facing 6 0)
                 #(ink/fill! g (ink/oval 64 63 22 10) ink/shade 0.28))
    (drawn! g (get (part look :head) (if (= :north facing) :south facing)) skin nil)
    (when-not (= :north facing)
      (drawn! g (or face (view :face)) skin nil)
      (drawn! g (view :beard) hair nil))
    (drawn! g (view :hair) hair (if (and under (= :north facing) (short-hair? (view :hair)))
                                  (ink/both under nape)
                                  under))
    (drawn! g (get hat facing) (rgb look :hat-color) nil)))

(defn image
  "The composed `look` facing :south, :east, :north or :west (:east mirrored), or
   :asleep: from the front, eyes closed and hat off."
  ^BufferedImage [look facing]
  (ink/render width height
              (fn [^Graphics2D g]
                (when (= :west facing)
                  (.translate g (double width) 0.0)
                  (.scale g -1.0 1.0))
                (.translate g 0.0 (double lift))
                (case facing
                  :asleep (draw-facing! g (dissoc look :hat) :south asleep)
                  :west   (draw-facing! g look :east nil)
                  (draw-facing! g look facing nil)))
              px-per-unit))
