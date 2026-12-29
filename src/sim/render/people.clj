(ns sim.render.people
  "Colonists on screen: composed once per look and facing by sim.art.person, then
   kept in shared pages, so a crowd draws from one texture instead of
   switching per person. Also the portraits (the head of the same image), the sleeping
   and the dead (the same person, lying down).

   There are three sizes of picture (sim.render.detail/people), each on a shelf of pages of
   its own: large ones only of who is seen close, so that a thousand colonists far away take
   no more room than a few near ones. A shelf that is full gives up the picture that has
   not been drawn for the longest time, and never one of this frame or the last.

   Composing costs a millisecond or more, so it is done by sim.render.workers. What a frame
   misses it asks for, and shows the same person in another size or from another side until it
   is there, or for the first frames nothing.

   Pages change only in tidy!, between frames: a SpriteBatch may hold unsent
   quads that use them. GL thread only, except refresh!; dispose! from gdx."
  (:require
   [sim.art.person :as person]
   [sim.look       :as look]
   [sim.render.body    :as body]
   [sim.render.detail  :as detail]
   [sim.render.interp  :as interp]
   [sim.render.workers :as workers])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (java.awt.image BufferedImage)
   (java.util.concurrent ConcurrentLinkedQueue)))

(set! *warn-on-reflection* true)

(def ^:const ^:private page-px 2048)
(def ^:const ^:private border
  "Clear pixels round a picture. A pixel of halving number n is 2^n wide, so with places that are
   whole ones of number `halvings` no picture ever shows a trace of its neighbour."
  8)
(def ^:const ^:private halvings 3)
(def ^:private max-pages [3 5 2])          ; for each size; 3456, 1890 and 198 pictures
(def ^:const ^:private upload-ns 2000000)  ; a frame, for pictures that are done
(def ^:const ^:private max-asked 48)       ; pictures on their way at any time

(defn- shelf [{:keys [scale]} pages]
  (let [w     (long (* person/width (double scale)))
        h     (long (* person/height (double scale)))
        whole (bit-shift-left 1 halvings)
        fit   (fn [n] (* whole (long (Math/ceil (/ (double (+ (long n) (* 2 border) -2)) whole)))))
        sw    (long (fit w)) sh (long (fit h))
        cols  (quot page-px sw)]
    {:scale scale :w w :h h :slot-w sw :slot-h sh :cols cols
     :per-page (* cols (quot page-px sh)) :max-pages pages
     :pages    []                                                  ; [Texture ...]
     :taken    0                                                   ; places ever used
     :seen     (long-array (* cols (quot page-px sh) (long pages))) ; place -> frame it was last drawn in
     :who      {}                                                  ; place -> [look facing]
     :pictures {}}))                                               ; look -> {facing {:region :face :place}}

(defn- empty-shelves [] (mapv shelf detail/people max-pages))

(defonce ^:private shelves (atom (empty-shelves)))
(defonce ^:private frame   (atom 0))
(defonce ^:private room    (atom [0 0 0]))  ; per size: places that may be given away this frame
(defonce ^:private asked   (atom #{}))      ; [size look facing] on their way, or never to be had
(defonce ^:private age     (atom 0))        ; goes up when all pictures are to be made anew
(defonce ^:private rolled  (atom {}))       ; identity -> look, for pawns that store none
(defonce ^:private stale?  (atom false))
(defonce ^:private ^ConcurrentLinkedQueue done (ConcurrentLinkedQueue.)) ; {:age :key :pixmap}

(defn dispose!
  "Free the pages and forget every image."
  []
  (doseq [s @shelves ^Texture t (:pages s)] (.dispose t))
  (swap! age inc)
  (reset! shelves (empty-shelves))
  (reset! asked #{})
  (reset! rolled {}))

(defn refresh!
  "Recompose everybody from the next frame (looks.edn or the drawing code changed).
   Any thread."
  []
  (reset! stale? true)
  nil)

(defn- look-of
  "look/of, rolled once per identity: rolling sorts the whole parts library."
  [e]
  (or (:look e)
      (let [k (select-keys e [:name :gender :age])]
        (or (get @rolled k)
            (get (swap! rolled assoc k (look/of e)) k)))))

(defn ->pixmap
  "`im` as libGDX has pictures. Whoever asks disposes of it."
  ^Pixmap [^BufferedImage im]
  (let [w (.getWidth im) h (.getHeight im)
        ^ints px (.getRGB im 0 0 w h nil 0 w)
        pm  (Pixmap. w h Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.order (.getPixels pm) java.nio.ByteOrder/BIG_ENDIAN))]
    ;; ARGB -> RGBA is a rotate left by one byte
    (dotimes [i (alength px)] (.put buf i (Integer/rotateLeft (aget px i) 8)))
    pm))

;; ---------------------------------------------------------------------------
;; Between frames: what the workers have done goes on to the pages.
;; ---------------------------------------------------------------------------

(defn- new-page! ^Texture []
  (let [pm (Pixmap. (int page-px) (int page-px) Pixmap$Format/RGBA8888)
        t  (Texture. pm true)]
    (.setFilter t Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear)
    (.bind t)
    (.glTexParameteri Gdx/gl20 GL20/GL_TEXTURE_2D detail/GL_TEXTURE_MAX_LEVEL halvings)
    (.dispose pm)
    t))

(defn- idle?
  "Was `place` of `shelf` drawn neither in this frame nor in the last?"
  [shelf place]
  (< (aget ^longs (:seen shelf) (int place)) (dec (long @frame))))

(defn- free-places
  "How many more pictures `shelf` has room for, those counted that could go."
  ^long [{:keys [taken seen] :as shelf}]
  (let [taken (long taken)]
    (+ (- (alength ^longs seen) taken)
       (count (filter #(idle? shelf %) (range taken))))))

(defn- place-for
  "[shelf place]: a place that is free, on a new page if need be; else that of the picture
   nobody has drawn for the longest time, which is forgotten. nil if all are in use."
  [{:keys [pages taken per-page seen who] :as shelf}]
  (if (< (long taken) (alength ^longs seen))
    [(cond-> (update shelf :taken inc)
       (= (long taken) (* (long per-page) (count pages))) (update :pages conj (new-page!)))
     taken]
    (let [old (apply min-key #(aget ^longs seen (int %)) (range taken))]
      (when (idle? shelf old)
        (let [[look facing] (get who old)
              left (dissoc (get-in shelf [:pictures look]) facing)]
          [(if (empty? left)
             (update shelf :pictures dissoc look)
             (assoc-in shelf [:pictures look] left))
           old])))))

(defn- hang
  "`shelf` with `pm` on it, the picture of `look` from `facing`; and the page it went to."
  [shelf look facing ^Pixmap pm]
  (when-let [[{:keys [pages per-page cols slot-w slot-h w h scale] :as shelf} place] (place-for shelf)]
    (let [place (long place)
          n     (rem place (long per-page))
          x     (+ (long border) (* (long slot-w) (rem n (long cols))))
          y     (+ (long border) (* (long slot-h) (quot n (long cols))))
          ^Texture t (nth pages (quot place (long per-page)))
          part  (fn [px py pw ph]
                  (let [u #(float (/ (double %) page-px))]
                    (TextureRegion. t (float (u (+ x (double px)))) (float (u (+ y (double py))))
                                    (float (u (+ x (double px) (double pw)))) (float (u (+ y (double py) (double ph)))))))]
      (.draw t pm (int x) (int y))
      (aset ^longs (:seen shelf) (int place) (long @frame))
      [(-> shelf
           (assoc-in [:who place] [look facing])
           (assoc-in [:pictures look facing]
                     {:place  place
                      :region (part 0 0 w h)
                      :face   (when (= :south facing) (apply part (map #(* (double scale) (double %)) person/face-box)))}))
       t])))

(defn- hang-up-done!
  "Take what is done, for `upload-ns` at most, and halve the pages it went to once."
  []
  (let [t0      (System/nanoTime)
        touched (loop [touched #{}]
                  (if-let [{:keys [key ^Pixmap pixmap] :as job} (when (< (- (System/nanoTime) t0) (long upload-ns)) (.poll done))]
                    (let [[size look facing] key
                          fresh? (= (:age job) @age)
                          [shelf page] (when (and pixmap fresh?) (hang (nth @shelves size) look facing pixmap))]
                      (when pixmap (.dispose pixmap))
                      ;; one that could not be drawn stays asked for: once is enough
                      (when (and pixmap fresh?) (swap! asked disj key))
                      (when shelf (swap! shelves assoc size shelf))
                      (recur (cond-> touched page (conj page))))
                    touched))]
    (doseq [^Texture t touched]
      (.bind t)
      (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D))))

(defn tidy!
  "Once per frame, BEFORE any batch begins: start over if refreshed, and hang up the pictures
   that are done."
  []
  (when @stale?
    (reset! stale? false)
    (dispose!))
  (swap! frame inc)
  (hang-up-done!)
  (reset! room (mapv free-places @shelves)))

;; ---------------------------------------------------------------------------
;; In a frame.
;; ---------------------------------------------------------------------------

(defn- ask!
  "Have `look` drawn from `facing` in `size`, or in the next smaller one that has room."
  [size look facing]
  (when-let [size (first (filter #(pos? (long (nth @room %))) (range (long size) -1 -1)))]
    (let [k     [size look facing]
          scale (:scale (nth detail/people size))
          made  @age]
      (when-not (or (contains? @asked k) (get-in @shelves [size :pictures look facing])
                    (>= (count @asked) (long max-asked)))
        (swap! asked conj k)
        (swap! room update size dec)
        (workers/submit!
         (fn []
           (.add done {:age made :key k
                       :pixmap (try (->pixmap (person/image look facing scale))
                                    (catch Throwable e (.printStackTrace e)))})))))))

(defn- picture
  "The picture of `look` from `facing` in `size`. While that is being made: another size
   of it, then any other side, else nil."
  [look facing size]
  (let [size  (long size)
        all   @shelves
        of    (fn [size facing]
                (let [shelf (nth all size)]
                  (when-let [p (get (get (:pictures shelf) look) facing)]
                    (aset ^longs (:seen shelf) (int (:place p)) (long @frame))
                    p)))]
    (or (of size facing)
        (do (ask! size look facing)
            (first (for [facing [facing :south :east :north]
                         size   (range 2 -1 -1)
                         :let   [p (of size facing)]
                         :when  p]
                     p))))))

(defn- region ^TextureRegion [look facing]
  (:region (picture look facing (:people @detail/now))))

(defn face
  "`pawn`'s portrait to be shown `px` pixels wide: the head of their own picture. nil until
   it is made."
  ^TextureRegion [pawn px]
  (let [wide  (double (nth person/face-box 2))
        size  (or (first (filter #(<= (double px) (* wide (double (:scale (nth detail/people %))))) [1 2])) 2)]
    (:face (picture (look-of pawn) :south size))))

(defn draw-standing!
  "Blit `pawn` on the cell whose bottom-left corner is world-pixel `corner`; `there`, from 0 to 1, is how
   much of them one sees."
  [^SpriteBatch batch pawn facing corner tile-size & [there]]
  ;; the picture from the west is that from the east in a mirror, see sim.art.person/image
  (when-let [r (region (look-of pawn) (if (= :west facing) :east facing))]
    (let [ts    (double tile-size)
          [x y] (body/standing-corner corner ts)
          [w h] person/draw-size
          x     (double x) w (* ts (double w)) h (* ts (double h))]
      (.setColor batch (float 1) (float 1) (float 1) (float (or there 1.0)))
      (if (= :west facing)
        (.draw batch r (float (+ x w)) (float y) (float (- w)) (float h))
        (.draw batch r (float x) (float y) (float w) (float h)))
      (.setColor batch Color/WHITE))))

(defn draw-tucked-in!
  "Blit `pawn` asleep in a bed whose bottom-left corner is world-pixel `corner`."
  [^SpriteBatch batch pawn corner tile-size]
  (when-let [r (region (look-of pawn) :asleep)]
    (let [ts    (double tile-size)
          [x y] (body/tucked-in-corner corner ts)
          [w h] person/draw-size]
      (.setColor batch Color/WHITE)
      (.draw batch r (float x) (float y) (float (* ts (double w))) (float (* ts (double h)))))))

(defn draw-lying!
  "Blit `who` on their back across their cell, drawn at `facing` and tinted `tint`."
  [^SpriteBatch batch who facing ^Color tint tile-size height]
  (when-let [r (region (look-of who) facing)]
    (let [ts    (double tile-size)
          [w h] (map #(* ts (double %)) person/draw-size)
          [x y] (body/lying-corner (interp/draw-pos who tile-size height) ts)]
      (.setColor batch tint)
      (.draw batch r (float x) (float y) (float (/ (double w) 2.0)) (float (/ (double h) 2.0))
             (float w) (float h) (float 1.0) (float 1.0) (float 90.0))
      (.setColor batch Color/WHITE))))

(def ^:private drained (Color. 0.74 0.74 0.80 1.0))

(defn draw-dead!
  "Blit `corpse`: lying down, drained of color."
  [^SpriteBatch batch corpse tile-size height]
  (draw-lying! batch corpse :south drained tile-size height))
