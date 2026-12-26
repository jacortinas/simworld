(ns sim.render.layers.roof-shade
  "The soft shade under every roof: one small texture for the whole map, stretched over it, so
   the graphics card does the softening (sim.render.roof-shade says how dark each point is).

   It is made again only when what it is made from is another object: the ground, the roofs,
   the set of buildings. Drawn over the bodies, since whoever stands under a roof is in the
   shade as well, and under the lights, which cut through it."
  (:require
   [sim.render.roof-shade :as roof-shade])
  (:import
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (java.nio ByteOrder)))

(set! *warn-on-reflection* true)

(defonce ^:private cache (atom nil))    ; {:made-from :texture}

(defn- upload
  "A white texture with the alpha of `levels`."
  ^Texture [{:keys [width height ^bytes alpha]}]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.order (.getPixels pix) ByteOrder/BIG_ENDIAN))]
    (dotimes [i (alength alpha)]
      (.put buf i (unchecked-int (bit-or 0xFFFFFF00 (bit-and 0xFF (long (aget alpha i)))))))
    (let [texture (Texture. pix)]
      (.setFilter texture Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pix)
      texture)))

(defn ensure!
  "Bring the texture up to date. Before any batch begins: the old one is let go of."
  [world]
  (let [now (roof-shade/made-from world)
        {:keys [made-from ^Texture texture]} @cache]
    (when-not (roof-shade/same? made-from now)
      (when texture (.dispose texture))
      (reset! cache {:made-from now
                     :texture   (when (:roof-grid world) (upload (roof-shade/levels world)))}))))

(defn draw
  "Lay the shade over the map."
  [world ^SpriteBatch batch tile-size]
  (when-let [^Texture texture (:texture @cache)]
    (let [ts   (double tile-size)
          ;; the first sample lies ON the edge of the map, and a sample is half a tile wide
          edge (* -0.25 ts)]
      (.setColor batch (float 0.0) (float 0.0) (float 0.0) (float roof-shade/strength))
      (.draw batch texture (float edge) (float edge)
             (float (* 0.5 ts (.getWidth texture))) (float (* 0.5 ts (.getHeight texture))))
      (.setColor batch Color/WHITE))))
