(ns sim.art.ink
  "The drawing kit every simworld graphic is made with: vector shapes plus ONE
   shading rule, so art written on different days still looks like one hand.

   Units: 128 per tile, y down. Images are rendered at 128 px per tile, so a unit is
   one pixel, which is what the closest zoom shows on a normal screen. Shapes are SVG path strings (absolute M L C Q Z), any
   java.awt.Shape, or combinations built with plus / minus / both.

   Java2D, no GL: it runs headless in tests and in the forge, and at runtime for
   colonists (sim.render.people)."
  (:import
   (java.awt BasicStroke Color Graphics2D RenderingHints Shape)
   (java.awt.geom AffineTransform Area Ellipse2D$Double Path2D$Double
                  Rectangle2D$Double RoundRectangle2D$Double)
   (java.awt.image BufferedImage)))

(set! *warn-on-reflection* true)

;; The game window owns the macOS main thread; a non-headless AWT would fight it.
(System/setProperty "java.awt.headless" "true")

(def ^:const px-per-unit 1.0)
(def ink   [34 27 31])      ; outlines: near-black and warm, never pure black
(def shade [38 31 54])      ; shadows lean cool
(def glow  [255 244 208])   ; lights lean warm

;; --- shapes ----------------------------------------------------------------

(def ^:private arity {"M" 2 "L" 2 "Q" 4 "C" 6 "Z" 0})

(defn path
  "Parse an SVG path string. Throws on anything but absolute M L C Q Z with whole
   coordinate groups: a malformed path is an authoring error."
  ^Path2D$Double [^String s]
  (let [p (Path2D$Double.)]
    (when-not (re-matches #"[MLCQZ\d\s,.\-]+" s)
      (throw (ex-info "bad path: only absolute M L C Q Z" {:path s})))
    (doseq [[_ c args] (re-seq #"([MLCQZ])([^MLCQZ]*)" s)]
      (let [n (mapv parse-double (re-seq #"-?\d*\.?\d+" args))
            k (long (arity c))]
        (when-not (if (zero? k) (empty? n) (and (seq n) (zero? (rem (count n) k))))
          (throw (ex-info "bad path: wrong number of coordinates" {:path s :command c})))
        (case c
          "M" (let [[x y] n] (.moveTo p (double x) (double y)))
          "L" (doseq [[x y] (partition 2 n)] (.lineTo p (double x) (double y)))
          "Q" (doseq [[a b x y] (partition 4 n)]
                (.quadTo p (double a) (double b) (double x) (double y)))
          "C" (doseq [[a b d e x y] (partition 6 n)]
                (.curveTo p (double a) (double b) (double d) (double e) (double x) (double y)))
          "Z" (.closePath p))))
    p))

(defn shape ^Shape [s] (if (string? s) (path s) s))
(defn area ^Area [s] (Area. (shape s)))
(defn moved ^Area [s dx dy]
  (.createTransformedArea (area s) (AffineTransform/getTranslateInstance (double dx) (double dy))))
(defn scaled "Scaled about [cx cy]." ^Area [s cx cy sx sy]
  (.createTransformedArea (area s)
                          (doto (AffineTransform/getTranslateInstance (double cx) (double cy))
                            (.scale (double sx) (double sy))
                            (.translate (- (double cx)) (- (double cy))))))
(defn turned "Rotated `deg` clockwise about [cx cy]." ^Area [s cx cy deg]
  (.createTransformedArea (area s)
                          (AffineTransform/getRotateInstance (Math/toRadians (double deg))
                                                             (double cx) (double cy))))
(defn plus  ^Area [& ss] (reduce (fn [^Area o s] (doto o (.add (area s)))) (Area.) ss))
(defn minus ^Area [a b] (doto (area a) (.subtract (area b))))
(defn both  ^Area [a b] (doto (area a) (.intersect (area b))))
(defn box   [x y w h] (Rectangle2D$Double. (double x) (double y) (double w) (double h)))
(defn round [x y w h r]
  (RoundRectangle2D$Double. (double x) (double y) (double w) (double h) (double r) (double r)))
(defn oval  "Ellipse centered on [cx cy]." [cx cy rx ry]
  (Ellipse2D$Double. (- (double cx) (double rx)) (- (double cy) (double ry))
                     (* 2.0 (double rx)) (* 2.0 (double ry))))
(defn poly "Closed polygon through `points`." [points]
  (path (str "M" (apply str (interpose " L" (map (fn [[x y]] (format "%.2f %.2f" (double x) (double y)))
                                                 points)))
             "Z")))

;; --- color -----------------------------------------------------------------

(defn mix "Blend rgb `a` toward `b` by `t`." [a b t]
  (let [t (double t)] (mapv (fn [x y] (+ (* (double x) (- 1.0 t)) (* (double y) t))) a b)))
(defn color
  (^Color [rgb] (color rgb 1.0))
  (^Color [[r g b] a]
   (let [c (fn [v] (int (max 0 (min 255 (Math/round (double v))))))]
     (Color. (int (c r)) (int (c g)) (int (c b)) (int (c (* 255.0 (double a))))))))

;; --- marks -----------------------------------------------------------------

(defn fill!
  ([g s rgb] (fill! g s rgb 1.0))
  ([^Graphics2D g s rgb alpha]
   (.setColor g (color rgb alpha))
   (.fill g (shape s))))

(defn line!
  ([g s rgb width] (line! g s rgb width 1.0))
  ([^Graphics2D g s rgb width alpha]
   (.setColor g (color rgb alpha))
   (.setStroke g (BasicStroke. (float width) BasicStroke/CAP_ROUND BasicStroke/JOIN_ROUND))
   (.draw g (shape s))))

(defn clipped "Run (f) with drawing confined to `s`." [^Graphics2D g s f]
  (let [old (.getClip g)]
    (.clip g (shape s))
    (f)
    (.setClip g old)))

(defn part!
  "THE shading rule. Draw `s` as a solid object of color `rgb`: an ink outline, the
   body, a cool shadow down the lower right and a warm light along the upper left.
   Opts: :line outline width (4.6), :depth how far the shadow reaches in (7),
   :light and :dark their strengths."
  ([g s rgb] (part! g s rgb nil))
  ([^Graphics2D g s rgb {:keys [line depth light dark] :or {line 4.6 depth 7 light 0.22 dark 0.30}}]
   (let [a (area s)
         d (double depth)]
     ;; the stroke straddles the edge, and the fill covers its inner half
     (when (pos? (double line)) (line! g a ink (* 2.0 (double line) 0.62)))
     (fill! g a rgb)
     (fill! g (minus a (moved a (- d) (* -0.75 d))) (mix rgb shade dark))
     (fill! g (minus a (moved a (* 0.45 d) (* 0.45 d))) (mix rgb glow light)))))

;; --- images ----------------------------------------------------------------

(defn- canvas "[image graphics] for a `w` x `h` UNIT canvas." [w h px]
  (let [px (double px)
        i (BufferedImage. (int (Math/ceil (* (double w) px)))
                          (int (Math/ceil (* (double h) px)))
                          BufferedImage/TYPE_INT_ARGB)
        g (.createGraphics i)]
    (.setRenderingHint g RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
    (.setRenderingHint g RenderingHints/KEY_STROKE_CONTROL RenderingHints/VALUE_STROKE_PURE)
    (.scale g px px)
    [i g]))

(defn render
  "Draw (f g) on a `w` x `h` unit canvas -> BufferedImage, at `px` pixels per unit."
  (^BufferedImage [w h f] (render w h f px-per-unit))
  (^BufferedImage [w h f px]
   (let [[i ^Graphics2D g] (canvas w h px)]
     (f g)
     (.dispose g)
     i)))
