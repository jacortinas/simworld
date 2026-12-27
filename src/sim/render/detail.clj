(ns sim.render.detail
  "How finely things are drawn, by how many pixels of the real screen a tile covers. All the
   levels and their limits stand here, and nobody else asks for the zoom to choose one.

   A tile is `tile-units` wide in the world, so px = 32 / zoom x density, where density is how
   many real pixels a pixel of the window has (2 on a high-density screen). Such a screen
   gets the finer level sooner, without a word about it anywhere.

   A level changes at its limit on the way in, and a little later on the way out (`dead-band`,
   wider than one step of the wheel), so that nobody who rests at a limit sees it flicker.

   Pure, but for `now`, which sim.screens.play sets once a frame with `look!`.")

(set! *warn-on-reflection* true)

(def ^:const tile-units 32)
(def ^:const art-px
  "Pixels a tile of everything the forge builds (sim.art.ink), and of the finest ground."
  128)

(def ^:const GL_TEXTURE_MAX_LEVEL
  "OpenGL's name for the last halving of a texture that may be used, which libGDX leaves out."
  0x813D)

(def ^:const GL_TEXTURE_BASE_LEVEL "The same for the first one." 0x813C)

(def ^:const dead-band
  "On the way out a level holds until this share of the limit."
  0.86)

(def people
  "The pictures made of a person, small to large: :scale is pixels for a unit of the drawing
   (128 to a tile's art, see sim.art.person), :below the px a tile up to which it will do."
  [{:scale 0.3125 :below 34.0}
   {:scale 0.625  :below 68.0}
   {:scale 1.25   :below ##Inf}])

(def ground
  "The ground close up (sim.render.sharp): pixels a tile of its pieces, and the px a tile :from
   which they are drawn. Below all of them the picture of the whole map does, which has 32. So
   no ground is ever enlarged by much more than a quarter."
  [{:density 64 :from 42.0}
   {:density 128 :from 82.0}])

(def ^:const far
  "Below this many px a tile what stands and lies still comes from pictures of whole blocks
   (sim.render.far), and only what moves or burns is drawn one by one."
  13.0)

(def ^:const soft-edges
  "The soft edges and shadows under things are there in full from this many px a tile up, and
   gone at `far`, where they would be a pixel or two."
  18.0)

(def ^:const far-soon
  "From this many px a tile down the pictures for `far` are made, a few in each frame, so that
   they are ready for whoever goes on zooming out."
  20.0)

(def ^:private paler
  "What nobody has seen is black from this many px a tile up, for the depth of a cave, and as pale as it gets
   from the second number down (rock/unseen-rgb)."
  [48.0 14.0])

(defn px-a-tile
  "Real pixels across one tile at `zoom`."
  ^double [zoom density]
  (* (/ (double tile-units) (double zoom)) (double density)))

(defn step
  "Which of the levels between the ascending `limits` holds at `px`, 0 below the first one.
   `was` is the level of the frame before, nil at the start."
  ^long [limits px was]
  (let [px (double px)]
    (count (take-while (fn [[i limit]]
                         (>= px (* (double limit) (if (and was (< (long i) (long was))) (double dead-band) 1.0))))
                       (map-indexed vector limits)))))

(def ^:private people-limits (mapv :below (butlast people)))

(defn levels
  "What holds at `px` pixels a tile, coming from the levels `was` (nil at the start)."
  [px was]
  {:px     (double px)
   :people (step people-limits px (:people was))
   :ground (step (map :from ground) px (:ground was))
   :far?   (zero? (step [far] px (when (some? (:far? was)) (if (:far? was) 0 1))))
   :afar   (let [[from to] paler] (max 0.0 (min 1.0 (/ (- (double from) (double px)) (- (double from) (double to))))))
   :edges  (max 0.0 (min 1.0 (/ (- (double px) (double far)) (- (double soft-edges) (double far)))))})

(defn ground-density
  "Pixels a tile of the sharp ground at `levels`, nil for none."
  [levels]
  (when (pos? (long (:ground levels))) (:density (nth ground (dec (long (:ground levels)))))))

(def ground-sizes
  "[density smallest px a tile it is shown at] of each kind of sharp ground."
  (mapv (fn [{:keys [density from]}] [density (* (double dead-band) (double from))]) ground))

(defonce ^{:doc "The levels of this frame."} now (atom (levels 40.0 nil)))

(defn look!
  "Once a frame, before anything is drawn."
  [zoom density]
  (swap! now #(levels (px-a-tile zoom density) %)))
