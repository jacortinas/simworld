(ns sim.render.layers.roof-designation
  "Translucent markers over the player's ROOF-AREA (:roof-cells, build a roof here)
   and NO-ROOF-AREA (:no-roof-cells, forbid/strip roof) designations, so the player
   sees what is queued before a pawn acts (RimWorld's roof-zone overlays). Drawn
   just above terrain like the mine/chop overlays. Pure cell readers are trivial;
   the GL fill mirrors mine-overlay and is not unit-tested."
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private roof-color    (Color. 0.80 0.66 0.40 0.35))   ; tan: build a roof here
(def ^:private no-roof-color (Color. 0.85 0.30 0.30 0.35))   ; red: no roof / tear down

(defn- cell-rect
  [tx ty height tile-size]
  (let [ts (double tile-size)]
    [(* (double tx) ts)
     (* (double (- (long height) 1 (long ty))) ts)
     ts ts]))

(defn- fill-cells
  [^SpriteBatch batch ^Texture pixel ^Color color cells height ts]
  (when (seq cells)
    (.setColor batch color)
    (doseq [[cx cy] cells]
      (let [[x y w h] (cell-rect cx cy height ts)]
        (.draw batch pixel (float x) (float y) (float w) (float h))))))

(defn draw
  "Tint roof-area cells tan and no-roof-area cells red. No-op when neither is set."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (let [height (long (:height (:grid world)))]
    (when (or (seq (:roof-cells world)) (seq (:no-roof-cells world)))
      (fill-cells batch pixel roof-color    (:roof-cells world)    height ts)
      (fill-cells batch pixel no-roof-color (:no-roof-cells world) height ts)
      (.setColor batch Color/WHITE))))
