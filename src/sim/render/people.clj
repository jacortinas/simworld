(ns sim.render.people
  "Colonists on screen: composed once per look and facing by sim.art.person, then
   kept in shared atlas pages, so a crowd draws from one texture instead of
   switching per person. Also the portraits (the head of the same image), the sleeping
   and the dead (the same person, lying down).

   Composing costs about a millisecond, so each frame spends at most `budget-ns` on
   new images and the rest wait their turn; meanwhile a colonist shows another
   facing, or for the first frames nothing.

   Pages are only freed in tidy!, between frames: a SpriteBatch may hold unsent
   quads that use them. GL thread only, except refresh!; dispose! from gdx."
  (:require
   [sim.art.person :as person]
   [sim.look       :as look]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (java.awt.image BufferedImage)))

(set! *warn-on-reflection* true)

(def ^:const ^:private page-px 2048)
(def ^:const ^:private slot-w 88)          ; an 80 x 100 image plus room for mipmaps to blur into
(def ^:const ^:private slot-h 108)
(def ^:const ^:private cols (quot page-px slot-w))
(def ^:const ^:private per-page (* cols (quot page-px slot-h)))
(def ^:const ^:private max-pages 4)        ; about 300 colonists, all facings and asleep
(def ^:const ^:private budget-ns 4000000)

(defonce ^:private pages   (atom []))      ; [Texture ...], the last one filling up
(defonce ^:private regions (atom {}))      ; look -> {facing TextureRegion, :face TextureRegion}
(defonce ^:private used    (atom 0))       ; slots taken on the last page
(defonce ^:private spent   (atom {:frame -1 :ns 0}))
(defonce ^:private rolled  (atom {}))      ; identity -> look, for pawns that store none
(defonce ^:private stale?  (atom false))

(defn dispose!
  "Free the pages and forget every image."
  []
  (doseq [^Texture t @pages] (.dispose t))
  (reset! pages [])
  (reset! regions {})
  (reset! rolled {})
  (reset! used 0))

(defn refresh!
  "Recompose everybody from the next frame (looks.edn or the drawing code changed).
   Any thread."
  []
  (reset! stale? true)
  nil)

(defn- full? [] (and (= (count @pages) (long max-pages)) (>= (long @used) (long per-page))))

(defn tidy!
  "Once per frame, BEFORE any batch begins: start over if refreshed or full. Filling
   up takes hundreds of colonists seen, and costs a few recomposed frames."
  []
  (when (or @stale? (full?))
    (reset! stale? false)
    (dispose!)))

(defn- look-of
  "look/of, rolled once per identity: rolling sorts the whole parts library."
  [e]
  (or (:look e)
      (let [k (select-keys e [:name :gender :age])]
        (or (get @rolled k)
            (get (swap! rolled assoc k (look/of e)) k)))))

(defn- ->pixmap ^Pixmap [^BufferedImage im]
  (let [w (.getWidth im) h (.getHeight im)
        ^ints px (.getRGB im 0 0 w h nil 0 w)
        pm  (Pixmap. w h Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.order (.getPixels pm) java.nio.ByteOrder/BIG_ENDIAN))]
    ;; ARGB -> RGBA is a rotate left by one byte
    (dotimes [i (alength px)] (.put buf i (Integer/rotateLeft (aget px i) 8)))
    pm))

(defn- new-page! []
  (let [pm (Pixmap. (int page-px) (int page-px) Pixmap$Format/RGBA8888)
        t  (Texture. pm true)]
    (.setFilter t Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear)
    (.dispose pm)
    (swap! pages conj t)
    (reset! used 0)))

(defn- add!
  "Compose `look` at `facing`, upload it, and return its region."
  ^TextureRegion [look facing]
  (when (or (empty? @pages) (= (long @used) (long per-page))) (new-page!))
  (let [im   (person/image look facing)
        pm   (->pixmap im)
        ^Texture t (peek @pages)
        slot (long @used)
        x    (+ 4 (* (long slot-w) (rem slot (long cols))))
        y    (+ 4 (* (long slot-h) (quot slot (long cols))))
        r    (TextureRegion. t (int x) (int y) (int (.getWidth im)) (int (.getHeight im)))]
    (.draw t pm (int x) (int y))
    (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D)     ; .draw left `t` bound
    (.dispose pm)
    (swap! used inc)
    (swap! regions update look assoc facing r)
    (when (= :south facing)
      (let [[fx fy fw fh] person/face-box]
        (swap! regions assoc-in [look :face]
               (TextureRegion. t (int (+ x (long fx))) (int (+ y (long fy))) (int fw) (int fh)))))
    r))

(defn- in-budget? []
  (let [f (.getFrameId Gdx/graphics)]
    (when-not (= f (:frame @spent)) (reset! spent {:frame f :ns 0}))
    (< (long (:ns @spent)) (long budget-ns))))

(defn- region
  "The region for `look` at `facing`, composing it if this frame can afford to; else
   any facing already made, else nil."
  ^TextureRegion [look facing]
  (let [have (get @regions look)]
    (or (get have facing)
        (if (and (in-budget?) (not (full?)))
          (let [t0 (System/nanoTime)
                r  (add! look facing)]
            (swap! spent update :ns + (- (System/nanoTime) t0))
            r)
          (or (:south have) (:east have) (:north have) (:west have))))))

(defn face
  "`pawn`'s portrait: the head of their own sprite. nil until composed."
  ^TextureRegion [pawn]
  (let [l (look-of pawn)]
    (or (get-in @regions [l :face])
        (do (region l :south) (get-in @regions [l :face])))))

(defn draw-standing!
  "Blit `pawn` at its interpolated anchor, facing the way it is walking."
  [^SpriteBatch batch pawn tile-size height]
  (when-let [r (region (look-of pawn) (graphic/facing-for (get-in pawn [:job :move])))]
    (let [ts      (double tile-size)
          [px py] (interp/draw-pos pawn tile-size height)
          [w h]   person/draw-size]
      (.setColor batch Color/WHITE)
      (.draw batch r (float (- (double px) (* 0.5 ts (- (double w) 1.0)))) (float (- (double py) (* 0.06 ts)))
             (float (* ts (double w))) (float (* ts (double h)))))))

(defn draw-tucked-in!
  "Blit `pawn` asleep in a bed whose bottom-left corner is world-pixel [px py], placed
   so that the head lies on the pillow of a two-tile bed."
  [^SpriteBatch batch pawn [px py] tile-size]
  (when-let [r (region (look-of pawn) :asleep)]
    (let [ts    (double tile-size)
          [w h] person/draw-size]
      (.setColor batch Color/WHITE)
      (.draw batch r (float (- (double px) (* 0.5 ts (- (double w) 1.0)))) (float (+ (double py) (* 0.72 ts)))
             (float (* ts (double w))) (float (* ts (double h)))))))

(defn draw-lying!
  "Blit `who` on their back across their cell, drawn at `facing` and tinted `tint`."
  [^SpriteBatch batch who facing ^Color tint tile-size height]
  (when-let [r (region (look-of who) facing)]
    (let [ts      (double tile-size)
          [px py] (interp/draw-pos who tile-size height)
          [w h]   (map #(* ts (double %)) person/draw-size)
          x       (- (+ (double px) (/ ts 2.0)) (/ (double w) 2.0))
          y       (- (+ (double py) (/ ts 2.0)) (/ (double h) 2.0))]
      (.setColor batch tint)
      (.draw batch r (float x) (float y) (float (/ (double w) 2.0)) (float (/ (double h) 2.0))
             (float w) (float h) (float 1.0) (float 1.0) (float 90.0))
      (.setColor batch Color/WHITE))))

(def ^:private drained (Color. 0.74 0.74 0.80 1.0))

(defn draw-dead!
  "Blit `corpse`: lying down, drained of color."
  [^SpriteBatch batch corpse tile-size height]
  (draw-lying! batch corpse :south drained tile-size height))
