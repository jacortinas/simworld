(ns sim.ui.panel
  "Draws the parts of sim.ui.kit, and the ONE place where the interface has colors.

   Every color has a name for what it is FOR, and all widgets use the names: there is no other
   (Color. ...) in src/sim/ui or src/sim/screens, which a test holds.

   A part says where it is in units with y down from the top of the room. Here that is turned
   over and put on whole pixels, edge by edge, so that two parts that touch in units touch in
   pixels, and no line is ever thinner than one.

   GL thread only."
  (:require
   [sim.defs              :as defs]
   [sim.render.fonts      :as fonts]
   [sim.render.people     :as people]
   [sim.render.sprites    :as sprites]
   [sim.text              :as text]
   [sim.ui.kit            :as kit]
   [sim.ui.size           :as size])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

;; --- colors -----------------------------------------------------------------

(defn- rgb ^Color [n]
  (let [n (long n)]
    (Color. (/ (bit-and 255 (bit-shift-right n 16)) 255.0)
            (/ (bit-and 255 (bit-shift-right n 8)) 255.0)
            (/ (bit-and 255 n) 255.0)
            1.0)))

(defn- see-through ^Color [n alpha]
  (let [c (rgb n)] (set! (.a c) (float alpha)) c))

(def colors
  "Neutral, belonging to no age: the pictures and the words say what a thing is. The last three
   are the only ones that mean something, and never stand without a sign or a word."
  {:panel    (rgb 0x282b2d)      ; the surface of a pane
   :sunk     (rgb 0x1b1d1f)      ; what lies lower: strips, bars, explanations
   :raise    (rgb 0x363a3d)      ; what can be pressed
   :hover    (rgb 0x454a4e)      ; the same under the mouse
   :line     (rgb 0x474c4f)
   :edge     (rgb 0x7b8286)      ; around a pane
   :out      (rgb 0x0d0e0f)      ; around that, against the map
   :ink      (rgb 0xf2f3f1)      ; text
   :dim      (rgb 0xb9bec0)      ; text that matters less
   :off      (rgb 0x8b9194)      ; what cannot be done
   :pick     (rgb 0xeceeea)      ; what is chosen
   :onpick   (rgb 0x1b1d1f)      ; text on that
   :calm     (rgb 0x8b9194)      ; how full, when that is fine
   :good     (rgb 0x83c276)
   :warn     (rgb 0xe9b44c)
   :bad      (rgb 0xf08672)
   ;; on the map
   :stranger (rgb 0x85ccdf)      ; somebody who is not of the colony
   :shadow   (see-through 0x000000 0.85)
   :veil     (see-through 0x000000 0.55)   ; over the map while the game is stopped
   :night    (rgb 0x141617)})    ; behind the menus

(defn color
  "The color called `id`; that of text if there is none."
  ^Color [id]
  (or (colors id) (colors :ink)))

;; --- whole pixels -------------------------------------------------------------

(defn- snap
  "`u` units, moved to where a pixel begins."
  ^double [u]
  (let [fine (double (:fine @size/now))]
    (/ (double (Math/round (* (double u) fine))) fine)))

(defn- upside
  "A place with y down as [x y w h] with y up, its edges on whole pixels."
  [[x y w h]]
  (let [top (double (size/height))
        x0  (snap x)          x1 (snap (+ (double x) (double w)))
        y0  (snap (- top (+ (double y) (double h)))) y1 (snap (- top (double y)))]
    [x0 y0 (- x1 x0) (- y1 y0)]))

(defn- fill!
  [^SpriteBatch batch x y w h]
  (.draw batch (fonts/white) (float x) (float y) (float w) (float h)))

;; --- the simple parts ----------------------------------------------------------

(def ^:private all-sides #{:top :right :bottom :left})

(defn- dashes!
  "A line of dashes, `along` units long, `t` thick."
  [batch x y along t down?]
  (let [along (double along)]
    (loop [a 0.0]
      (when (< a along)
        (let [l (min 4.0 (- along a))]
          (if down?
            (fill! batch x (+ (double y) a) t (snap l))
            (fill! batch (+ (double x) a) y (snap l) t)))
        (recur (+ a 8.0))))))

(defn- outline!
  [batch [x y w h] t sides dashed?]
  (let [x (double x) y (double y) w (double w) h (double h) t (double t)
        across (if dashed? #(dashes! batch %1 %2 w t false) #(fill! batch %1 %2 w t))
        upward (if dashed? #(dashes! batch %1 %2 h t true) #(fill! batch %1 %2 t h))]
    (when (sides :bottom) (across x y))
    (when (sides :top)    (across x (- (+ y h) t)))
    (when (sides :left)   (upward x y))
    (when (sides :right)  (upward (- (+ x w) t) y))))

(defn- to-the-edge
  "A place with y up, going on to where the window ends at the right."
  [[x y _ h]]
  [x y (- (Math/ceil (double (first (:full @size/now)))) (double x)) h])

(defn- draw-box!
  [^SpriteBatch batch {:keys [rect fill line sides dashed? thick? out? over? bleed?]} lit?]
  (let [[x y w h :as r] (cond-> (upside rect) bleed? to-the-edge)
        hair  (double (:hairline @size/now))
        lit?  (and lit? over?)
        fill  (if lit? :hover fill)]
    (when out?
      (.setColor batch (color :out))
      (fill! batch (- (double x) hair) (- (double y) hair) (+ (double w) hair hair) (+ (double h) hair hair)))
    (when fill
      (.setColor batch (color fill))
      (fill! batch x y w h))
    (when line
      (.setColor batch (color (if (and lit? (= :line line) (not sides)) :edge line)))
      (outline! batch r (if thick? (snap 2.0) hair) (or sides all-sides) dashed?))))

(def ^:const ^:private cap "How high a capital of PT Sans is, for its size." 0.7)

(defonce ^:private room-for-corners (atom (float-array 1000)))

(defn- corners
  "An array for `n` numbers or more, always the same one. GL thread only."
  ^floats [n]
  (let [^floats a @room-for-corners]
    (if (<= (long n) (alength a)) a (reset! room-for-corners (float-array (* 2 (long n)))))))

(defn text!
  "Write `s` with its left end at `x` and the middle of its capitals at `y`, y UP: what the
   interface and the labels on the map share."
  [^SpriteBatch batch ^String s x y size bold? ^Color c]
  (let [x    (float (snap x))
        y    (float (snap (+ (double y) (* 0.5 (double cap) (double size)))))
        bits (.toFloatBits c)]
    (doseq [[^Texture texture ^floats at-0] (fonts/written s size bold?)]
      (let [n   (alength at-0)
            out (corners n)]
        (loop [i 0]
          (when (< i n)
            (aset out i       (+ x (aget at-0 i)))
            (aset out (+ i 1) (+ y (aget at-0 (+ i 1))))
            (aset out (+ i 2) bits)
            (aset out (+ i 3) (aget at-0 (+ i 3)))
            (aset out (+ i 4) (aget at-0 (+ i 4)))
            (recur (+ i 5))))
        (.draw batch texture out (int 0) (int n))))))

(defn text-over-map!
  "The same with a shadow, to be read on any ground."
  [batch s x y size bold? c]
  (let [d (max (double (:hairline @size/now)) 1.0)]
    (text! batch s (+ (double x) d) (- (double y) d) size bold? (color :shadow))
    (text! batch s x y size bold? c)))

(defonce ^:private paler (Color.))

(defn- faint
  "The color `id` with only `much` of it, 0 to 1. Good until the next one is asked for."
  ^Color [id much]
  (let [^Color c paler]
    (.set c (color id))
    (set! (.a c) (float (* (.a c) (double much))))
    c))

(defn name-plate!
  "The name `s` on a plate over the map, its bottom-left corner at [x y], y UP. how: :fill and :ink, the
   colors of the plate and the name; :under? a line under it; :much how much of it one sees, 0 to 1."
  [^SpriteBatch batch s [x y w h] beside {:keys [fill ink under? much]}]
  ;; its size does not hang on where it is, or the plate would tremble under somebody who walks
  (let [x (snap x) y (snap y) w (snap w) h (snap h)]
    (.setColor batch (faint fill much))
    (fill! batch x y w h)
    (text! batch s (+ x (double beside)) (+ y (* 0.5 h)) 14 false (faint ink much))
    (when under?
      (.setColor batch (faint ink much))
      (fill! batch (snap (+ x (double beside))) (snap (+ y 1.0)) (- w (* 2.0 (double beside))) (snap 1.0)))
    (.setColor batch Color/WHITE)))

(defn- draw-text!
  [^SpriteBatch batch {:keys [rect ^String s size bold? align under? on-map?] c :color}]
  (let [[x y w h] rect
        x    (double x)
        tw   (if (and (= :left align) (not under?)) 0.0 (text/width s size bold?))
        tx   (case align
               :right  (- (+ x (double w)) tw)
               :center (+ x (/ (- (double w) tw) 2.0))
               x)
        mid  (- (size/height) (+ (double y) (/ (double h) 2.0)))]
    ((if on-map? text-over-map! text!) batch s tx mid size bold? (color c))
    (when under?
      (.setColor batch (color :edge))
      (fill! batch (snap tx) (snap (- mid (* 0.5 (double size)) 1.0)) (snap tw) (:hairline @size/now)))))

(defn- middle
  "Where something of w x h units goes in the middle of `rect`, y up and on a whole pixel."
  [rect w h]
  (let [[x y rw rh] rect
        x (+ (double x) (/ (- (double rw) (double w)) 2.0))
        y (+ (double y) (/ (- (double rh) (double h)) 2.0))]
    [(snap x) (snap (- (size/height) (+ y (double h))))]))

(defn- draw-sign!
  [^SpriteBatch batch {:keys [rect sign size] c :color}]
  (when-let [^TextureRegion r (fonts/sign sign size)]
    (let [fine (double (:fine @size/now))
          [x y] (middle rect size size)]
      (.setColor batch (color c))
      (.draw batch r (float x) (float y) (float (/ (.getRegionWidth r) fine)) (float (/ (.getRegionHeight r) fine))))))

(defn- draw-picture!
  [^SpriteBatch batch {:keys [rect graphic dim? count]} now-ms]
  (when-let [r (some-> (defs/graphic graphic) (sprites/graphic-region {:now-ms now-ms :count (or count 99)}))]
    (let [^TextureRegion r r
          [_ _ w h] rect
          k   (min (/ (double w) (.getRegionWidth r)) (/ (double h) (.getRegionHeight r)))
          pw  (* k (.getRegionWidth r)) ph (* k (.getRegionHeight r))
          [x y] (middle rect pw ph)]
      (.setColor batch (float 1) (float 1) (float 1) (float (if dim? 0.45 1.0)))
      (.draw batch r (float x) (float y) (float pw) (float ph)))))

(defn- draw-face!
  [^SpriteBatch batch {:keys [rect pawn]}]
  (let [[x y w h] (upside rect)]
    (.setColor batch (color :sunk))
    (fill! batch x y w h)
    ;; for a frame or two after somebody came there is no picture of them yet
    (when-let [r (people/face pawn (* (double w) (double (:fine @size/now))))]
      (.setColor batch Color/WHITE)
      (.draw batch ^TextureRegion r (float x) (float y) (float w) (float h)))))

;; --- panes ----------------------------------------------------------------------

(defn- fade!
  "The last 28 units of `rect` going over into the pane: there is more below."
  [^SpriteBatch batch [x y w h] ground]
  (let [^Color c (color ground)
        top (- (+ (double y) (double h)) 28.0)]
    (dotimes [i 14]
      (.setColor batch (.r c) (.g c) (.b c) (float (/ (inc i) 14.0)))
      (let [[x y w h] (upside [x (+ top (* 2.0 i)) w 2])] (fill! batch x y w h)))))

(defn- clip!
  "Let nothing show outside of `rect` while `f` draws."
  [^SpriteBatch batch rect f]
  (let [[x y w h] (upside rect)
        fine (double (:fine @size/now))
        px   (fn [u] (int (Math/round (* (double u) fine))))
        gl   Gdx/gl]
    (.flush batch)
    (.glEnable gl GL20/GL_SCISSOR_TEST)
    (.glScissor gl (px x) (px y) (px w) (px h))
    (f)
    (.flush batch)
    (.glDisable gl GL20/GL_SCISSOR_TEST)))

(declare draw-parts!)

(defn- draw-scroll!
  [batch {:keys [id rect h parts ground]} {:keys [mouse scrolled] :as how}]
  (let [[x y w rh] rect
        rh   (double rh)
        most (- (double h) rh)
        off  (max 0.0 (min most (double (scrolled id 0))))
        in?  (and mouse (kit/inside? rect mouse))
        seen (fn [{[_ py _ ph] :rect}]
               (and (< (- (double py) off) (+ (double y) rh)) (< (double y) (- (+ (double py) (double ph)) off))))]
    (clip! batch rect
           #(do (draw-parts! batch
                             (into [] (comp (filter seen)
                                            (map (fn [p] (kit/moved p 0 (- off)))))
                                   parts)
                             (assoc how :mouse (when in? mouse)))
                (when (< off (- most 0.5)) (fade! batch rect (or ground :panel)))))
    ;; the thumb
    (let [track (- rh 8.0)
          tall  (max 16.0 (* track (/ rh (double h))))
          bx    (- (+ (double x) (double w)) 8.0)]
      (.setColor ^SpriteBatch batch (color :sunk))
      (let [[x y w h] (upside [bx (+ (double y) 4.0) 8 track])] (fill! batch x y w h))
      (.setColor ^SpriteBatch batch (color :edge))
      (let [[x y w h] (upside [bx (+ (double y) 4.0 (* (- track tall) (/ off most))) 8 tall])] (fill! batch x y w h)))))

(defn- draw-parts!
  [^SpriteBatch batch parts {:keys [mouse now-ms] :as how}]
  (doseq [{:keys [part rect] :as p} parts]
    (case part
      :box     (draw-box! batch p (and mouse (kit/inside? rect mouse)))
      :mark    (let [[x y w h] (upside rect)] (.setColor batch (color (:color p))) (fill! batch x y w h))
      :text    (draw-text! batch p)
      :sign    (draw-sign! batch p)
      :picture (draw-picture! batch p now-ms)
      :face    (draw-face! batch p)
      :scroll  (draw-scroll! batch p how)
      :paint   ((:draw p) batch (upside rect) (assoc how :color color :fill! (partial fill! batch)))
      nil)))

(defn draw-pane!
  "Draw `pane`. how: :mouse where the mouse is if this is the pane under it, :scrolled {id units}
   for its scrolls, :now-ms the time that moves pictures. Leaves the batch white."
  [^SpriteBatch batch pane how]
  (draw-parts! batch (:parts pane) how)
  (.setColor batch Color/WHITE))

(defn cover!
  "Lay the color `id` over everything."
  [^SpriteBatch batch id]
  (let [[w h] (:full @size/now)]
    (.setColor batch (color id))
    (fill! batch 0 0 (+ (double w) 1) (+ (double h) 1))
    (.setColor batch Color/WHITE)))
