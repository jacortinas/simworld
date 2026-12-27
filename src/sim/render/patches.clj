(ns sim.render.patches
  "The parts of the map that a layer has anything to draw in. A shader that asks every pixel
   whether there is water costs the graphics card a look at the whole screen, also where there is
   none for miles: so it is drawn in patches, only where its picture of the cells is not empty."
  (:import
   (com.badlogic.gdx.graphics Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

(def ^:const side "Cells along one side of the squares it is looked at in." 8)

(defn covering
  "PURE: [[x0 y0 x1 y1] ...], cells inclusive, that together hold every cell which is not 0 in `cells`
   (in tile order, `width` to a row) and all within two cells of one. None lies over another, and
   neighbors in a row are one."
  [^bytes cells width]
  (let [width  (long width)
        height (quot (alength cells) width)
        wide   (quot (+ width (dec side)) side)
        high   (quot (+ height (dec side)) side)
        there  (boolean-array (* wide high))
        near   2]
    (dotimes [i (alength cells)]
      (when-not (zero? (aget cells i))
        (let [x (rem i width) y (quot i width)]
          (doseq [by (range (quot (max 0 (- y near)) side) (inc (quot (min (dec height) (+ y near)) side)))
                  bx (range (quot (max 0 (- x near)) side) (inc (quot (min (dec width) (+ x near)) side)))]
            (aset there (+ (long bx) (* wide (long by))) true)))))
    (vec (for [by  (range high)
               run (partition-by #(aget there (+ (long %) (* wide (long by)))) (range wide))
               :when (aget there (+ (long (first run)) (* wide (long by))))]
           [(* side (long (first run))) (* side (long by))
            (min (dec width) (+ (* side (long (last run))) (dec side)))
            (min (dec height) (+ (* side (long by)) (dec side)))]))))

(defn picture
  "A picture of the whole map with a pixel for each of `cells`, a byte of red, soft from one to
   the next."
  ^Texture [{:keys [width height]} ^bytes cells]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)
        all (int-array (alength cells))]
    (dotimes [i (alength all)]
      (aset all i (unchecked-int (bit-or (bit-shift-left (bit-and 255 (aget cells i)) 24) 255))))
    (.put (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN)) all)
    (let [t (Texture. pix)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pix)
      t)))

(def ^:private vertex
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0;
   uniform mat4 u_projTrans; varying vec2 v_uv;
   void main() { v_uv = a_texCoord0; gl_Position = u_projTrans * a_position; }")

(defn shader
  "A shader to draw such a picture with. `v_uv` is 0 to 1 over the map, `what` is for whoever reads of a mistake in it."
  ^ShaderProgram [what ^String fragment]
  (let [s (ShaderProgram. ^String vertex fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of the " what " does not compile: " (.getLog s)) {})))
    s))

(defn draw!
  "Draw those of `patches` that are in sight of `bounds` out of `picture`, one of the whole map
   with its first row at the top, in the shader that `batch` has."
  [^SpriteBatch batch ^Texture picture patches [bx0 by0 bx1 by1] width height tile-size]
  (let [ts (double tile-size) width (double width) height (double height)
        bx0 (long bx0) by0 (long by0) bx1 (long bx1) by1 (long by1)]
    (doseq [[x0 y0 x1 y1] patches
            :let  [x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)]
            :when (and (<= x0 bx1) (<= bx0 x1) (<= y0 by1) (<= by0 y1))]
      ;; the corner that comes first is the lower one, and y goes up in the world
      (.draw batch picture
             (float (* ts x0)) (float (* ts (- height (inc y1))))
             (float (* ts (- (inc x1) x0))) (float (* ts (- (inc y1) y0)))
             (float (/ x0 width)) (float (/ (inc y1) height))
             (float (/ (inc x1) width)) (float (/ y0 height))))))
