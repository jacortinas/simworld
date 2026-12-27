(ns sim.render.endless
  "Small pictures of soft noise whose sides fit together, so that one goes on for ever: for shaders
   that want the ground or the air to be uneven. To look at one costs a tenth of working the noise
   out for each pixel."
  (:require
   [sim.rng :as rng])
  (:import
   (com.badlogic.gdx.graphics Pixmap Pixmap$Format Texture Texture$TextureFilter Texture$TextureWrap)))

(set! *warn-on-reflection* true)

(defn noise
  "PURE: (x y) -> 0 to 1, both 0 to 1 across the picture: soft lumps, `n` from side to side, another set for each
   `seed`."
  [seed n]
  (let [n    (long n)
        lots (float-array (* n n))
        _    (reduce (fn [s i] (let [[x s] (rng/next-double s)] (aset lots (int i) (float x)) s)) (rng/derive-seed seed n) (range (* n n)))
        at   (fn ^double [^long i ^long j] (aget lots (+ (long (mod i n)) (* n (long (mod j n))))))
        soft (fn ^double [^double t] (* t t (- 3.0 (* 2.0 t))))]
    (fn ^double [^double x ^double y]
      (let [x (* x n) y (* y n)
            i (long (Math/floor x)) j (long (Math/floor y))
            u (double (soft (- x i))) v (double (soft (- y j)))
            row (fn ^double [^long j] (let [a (double (at i j))] (+ a (* u (- (double (at (inc i) j)) a)))))
            a (double (row j))]
        (+ a (* v (- (double (row (inc j))) a)))))))

(defn picture
  "A picture of `side` by `side` pixels, a power of 2, with up to three such functions as its red, green and blue."
  ^Texture [side fs]
  (let [side (long side)
        pix  (Pixmap. (int side) (int side) Pixmap$Format/RGBA8888)]
    (dotimes [j side]
      (dotimes [i side]
        (let [x (/ (+ 0.5 i) side) y (/ (+ 0.5 j) side)
              [r g b] (map #(long (* 255.0 (double (% x y)))) fs)]
          (.drawPixel pix (int i) (int j)
                      (unchecked-int (bit-or (bit-shift-left (long r) 24) (bit-shift-left (long (or g 0)) 16)
                                             (bit-shift-left (long (or b 0)) 8) 255))))))
    (let [t (Texture. pix true)]
      (.dispose pix)
      (doto t
        (.setFilter Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear)
        (.setWrap Texture$TextureWrap/Repeat Texture$TextureWrap/Repeat)))))
