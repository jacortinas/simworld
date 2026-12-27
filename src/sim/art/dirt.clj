(ns sim.art.dirt
  "The pictures of dirt (sim.dirt): prints, thin mud, scuffs, lumps and grit. STAND-INS, until
   the game's graphics are done over; what lies where is not decided here (sim.render.dirt).

   Functions [g i] like those in sim.art.things, but drawn some four times as large as they are
   shown (:draw-size in dirt.edn), as people look at a floor from close by."
  (:require
   [sim.art.ink :as ink :refer [clipped fill! line! minus oval path plus]]
   [sim.plug    :as plug])
  (:import
   (java.util Random)))

(set! *warn-on-reflection* true)

(def ^:private mud   [84 60 40])
(def ^:private wet   [58 40 29])      ; where it is thick, and the rim of a wash
(def ^:private dry   [150 118 82])

(defn- rnd ^Random [salt i] (Random. (+ (* 7919 (long salt)) (* 104729 (inc (long i))))))
(defn- between ^double [^Random r a b] (+ (double a) (* (.nextDouble r) (- (double b) (double a)))))

(defn- blob
  "A closed curve about [x y], `rx` by `ry`, that goes in and out by the share `rough`."
  [^Random r [x y] rx ry rough n]
  (let [n   (long n)
        pts (vec (for [k (range n)
                       :let [a (/ (* 2.0 Math/PI (long k)) n)
                             s (between r (- 1.0 (double rough)) (+ 1.0 (double rough)))]]
                   [(+ (double x) (* s (double rx) (Math/cos a))) (+ (double y) (* s (double ry) (Math/sin a)))]))
        mid (fn [k] (let [[ax ay] (pts (mod (long k) n)) [bx by] (pts (mod (inc (long k)) n))]
                      [(/ (+ (double ax) (double bx)) 2) (/ (+ (double ay) (double by)) 2)]))
        [mx my] (mid (dec n))]
    (path (str (format "M%.1f %.1f" mx my)
               (apply str (for [k (range n) :let [[cx cy] (pts k) [ex ey] (mid k)]]
                            (format " Q%.1f %.1f %.1f %.1f" cx cy ex ey)))
               " Z"))))

;; --- a boot, toe up, 96 x 128 ---------------------------------------------------------

(defn- print! [g i]
  (let [r     (rnd 1 i)
        sole  (path "M48 8 C66 8 74 24 73 42 C72 60 66 74 60 82 L38 82 C32 72 24 58 24 40 C24 22 32 8 48 8 Z")
        heel  (path "M37 92 L61 92 C66 100 65 120 49 121 C33 120 32 100 37 92 Z")
        ;; the bars of the tread, which left nothing, and spots where the mud gave out
        tread (apply plus (for [k (range 5)]
                            (ink/turned (ink/box 18 (+ 18 (* 13 (long k))) 60 4.6) 48 (+ 18 (* 13 (long k))) (between r -9 -3))))
        gone  (apply plus (for [_ (range (+ 2 (* 2 (rem (long i) 3))))]
                            (blob r [(between r 22 74) (between r 10 118)] (between r 4 10) (between r 4 9) 0.35 7)))
        boot  (minus (minus (plus sole heel) (plus tread (ink/box 30 105 36 3.6))) gone)]
    (fill! g boot mud 0.80)
    (clipped g boot #(fill! g (blob r [(between r 38 58) (between r 24 60)] 22 26 0.3 8) wet 0.45))
    (line! g boot wet 2.2 0.65)
    (dotimes [_ 5]
      (let [s (between r 1.6 3.8)] (fill! g (oval (between r 14 82) (between r 12 118) s s) mud 0.7)))))

;; --- a wash of thin mud, 128 x 128 ----------------------------------------------------

(defn- wash! [g i]
  (let [r (rnd 2 i)
        a (blob r [64 64] 46 42 0.26 11)
        b (blob r [(between r 52 76) (between r 52 76)] 27 24 0.32 9)]
    (fill! g a mud 0.42)
    (clipped g a (fn []
                   (line! g a wet 7 0.16)
                   (fill! g b mud 0.30)
                   (line! g b wet 2.4 0.22)))
    (line! g a wet 2.2 0.38)
    (dotimes [_ 7]
      (let [t (between r 0 6.28) d (between r 48 56) s (between r 1.4 3.6)]
        (fill! g (oval (+ 64 (* d (Math/cos t))) (+ 64 (* d (Math/sin t))) s s) mud 0.55)))))

;; --- a scuff, where a foot slid, along the way of the walker, 64 x 128 ------------------

(defn- scuff! [g i]
  (let [r (rnd 3 i)]
    (dotimes [k 6]
      (let [x (+ 14 (* 7 k) (between r -2 2)) top (between r 12 48) end (between r 74 116) bend (between r -7 7)]
        (line! g (path (format "M%.1f %.1f Q%.1f %.1f %.1f %.1f" x top (+ x bend) (/ (+ top end) 2) (+ x (* 0.4 bend)) end))
               (if (even? k) mud wet) (between r 1.8 4.6) (between r 0.40 0.75))))))

;; --- lumps that fell off, with an outline, 128 x 128 -----------------------------------

(defn- clods! [g i]
  (let [r (rnd 4 i)]
    (doseq [[x y s] (nth [[[64 60 15] [36 84 9] [88 90 7]]
                          [[46 50 10] [82 70 14] [50 94 8]]
                          [[60 72 17] [94 46 8] [30 48 6] [92 98 6]]
                          [[40 66 12] [74 44 8] [84 88 11]]
                          [[62 58 11] [38 38 7] [84 82 9] [44 92 6]]
                          [[70 66 14] [34 60 8] [60 100 7]]] (long i))
            :let [lump (blob r [x y] s (* 0.8 (double s)) 0.22 8)]]
      (fill! g (ink/moved lump 3 4) ink/ink 0.30)
      (ink/part! g lump (ink/mix mud dry (between r 0.05 0.45)) {:line 2.6 :depth (* 0.35 (double s))}))
    (dotimes [_ 6]
      (let [s (between r 1.6 3)] (fill! g (oval (between r 18 110) (between r 22 108) s s) wet 0.75)))))

;; --- grit, crumbs and bits of straw, 128 x 128 ----------------------------------------

(defn- grit! [g i]
  (let [r (rnd 5 i)]
    (dotimes [_ 15]
      (let [s (between r 1.7 4.2)]
        (fill! g (blob r [(between r 12 116) (between r 12 116)] s (* 0.75 s) 0.3 6) (if (< (.nextDouble r) 0.65) wet dry) (between r 0.6 0.95))))
    (dotimes [_ (+ 1 (rem (long i) 3))]
      (let [x (between r 26 100) y (between r 26 100) t (between r 0 6.28) l (between r 9 16)
            straw (path (format "M%.1f %.1f Q%.1f %.1f %.1f %.1f" x y (+ x (* 0.5 l (Math/cos t)) (between r -4 4)) (+ y (* 0.5 l (Math/sin t)) (between r -4 4))
                                (+ x (* l (Math/cos t))) (+ y (* l (Math/sin t)))))]
        (line! g straw ink/ink 4.4 0.7)
        (line! g straw [188 160 96] 2.2)))))

(plug/add-all! :image
  [{:id :dirt-print :draw print! :grid [6 1] :cell [96 128]}
   {:id :dirt-wash  :draw wash!  :grid [6 1]}
   {:id :dirt-scuff :draw scuff! :grid [4 1] :cell [64 128]}
   {:id :dirt-clods :draw clods! :grid [6 1]}
   {:id :dirt-grit  :draw grit!  :grid [6 1]}])
