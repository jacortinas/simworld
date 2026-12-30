(ns places.art
  "What was here before the colony. Functions [g i] like those in sim.art.things: 128 units to a tile, y down."
  (:require
   [sim.art.ink    :as ink :refer [box clipped fill! line! mix oval part! round turned]]
   [sim.art.things :as things :refer [between dark light linen open? p pt rnd wall!]]
   [sim.plug       :as plug]))

(set! *warn-on-reflection* true)

(def ^:private weathered [138 132 120])
(def ^:private moss      [104 126 72])

(defn old-wall!
  "What time has left of a wall: big uneven blocks, cracks, and moss along the top." [g i]
  (let [r      (rnd 15 i)
        bottom (if (open? i :s) 84 128)]
    (wall! g i weathered
           (fn [_]
             (clipped g (box 0 0 128 bottom)
                      (fn []
                        (doseq [[y xs] [[0 [58]] [64 [30 96]]]]
                          (line! g (p "M0 %.1f L128 %.1f" (+ (long y) 64) (+ (long y) 64)) (dark weathered 0.44) 4)
                          (line! g (p "M0 %.1f L128 %.1f" (+ (long y) 4) (+ (long y) 4)) (light weathered 0.26) 2.4)
                          (doseq [x xs] (line! g (p "M%.1f %.1f L%.1f %.1f" x y x (+ (long y) 64)) (dark weathered 0.44) 4)))
                        (let [x (between r 30 90)]
                          (line! g (p "M%.1f 6 L%.1f 26 L%.1f 40 L%.1f 62" x (+ x 9) (- x 2) (+ x 7)) (dark weathered 0.56) 3))
                        (dotimes [_ 7] (fill! g (oval (between r 8 120) (between r 8 120) (between r 3 7) (between r 2 4))
                                              (dark weathered 0.2)))))))
    (clipped g (box 4 4 120 (- (long bottom) 4))
             #(dotimes [_ 4]
                (let [x (between r 8 120) y (between r 4 (- (long bottom) 14))]
                  (fill! g (oval x y (between r 9 17) (between r 5 9)) (dark moss 0.12))
                  (fill! g (oval (- x 2) (- y 2) (between r 6 11) (between r 3 6)) (light moss 0.12)))))))

(def ^:private plating  [104 118 130])
(def ^:private glow-ice [138 226 236])

(defn vault-wall!
  "Plates bolted together by people who meant it. The front has one light strip, still on."
  [g i]
  (wall! g i plating
         (fn [bottom]
           (clipped g (box 0 0 128 bottom)
                    (fn []
                      (line! g "M64 0 L64 128 M0 64 L128 64" (dark plating 0.5) 5)
                      (line! g "M68 0 L68 128 M0 68 L128 68" (light plating 0.3) 2.4)
                      (doseq [x [16 48 80 112] y [16 48 80 112]]
                        (fill! g (oval x y 4.4 4.4) (dark plating 0.42))
                        (fill! g (oval (- (long x) 1) (- (long y) 1) 2.4 2.4) (light plating 0.4)))))))
  (when (open? i :s)
    (fill! g (box 0 102 128 9) (dark plating 0.66))
    (fill! g (box 0 104 128 4.4) glow-ice)))

(defn old-floor! "Paving that has been walked on, and then not, for a very long time." [g i]
  (let [c [120 117 114] r (rnd 16 i)]
    (fill! g (box 0 0 128 128) c)
    (doseq [[x y] [[0 0] [64 0] [0 64] [64 64]]]
      (fill! g (box x y 64 64) (dark c (between r 0.0 0.07)))
      (line! g (box x y 64 64) (dark c 0.3) 3))
    (when (< (.nextDouble r) 0.6)
      (let [x (between r 16 90) y (between r 12 60)]
        (line! g (p "M%.1f %.1f L%.1f %.1f L%.1f %.1f" x y (+ x 12) (+ y 16) (+ x 8) (+ y 34)) (dark c 0.36) 2.6)))
    (dotimes [_ 2]
      (fill! g (oval (between r 6 122) (nth [2 64 126] (.nextInt r 3)) (between r 5 10) 3.4) (mix c moss 0.55)))))

;; Edge masks: white, tinted when drawn. One terrain creeping over the next. Every edge starts and ends at the same depth, so neighbouring cells meet.
;; --- what was here before: index 0 shut, 1 open --------------------------------

(defn old-crate! "Banded planks; open, its lid leans on it and there is straw left." [g i]
  (let [wood [146 112 76] band [98 98 102] body (round 18 44 92 70 6)]
    (if (zero? (long i))
      (do (part! g body wood)
          (line! g "M22 68 L106 68 M22 90 L106 90" (dark wood 0.44) 3)
          (part! g (round 12 26 104 26 6) (light wood 0.10))
          (line! g "M20 39 L108 39" (dark wood 0.36) 2.6)
          (doseq [x [30 86]]
            (part! g (box x 24 12 90) band {:line 3 :depth 3})
            (doseq [y [34 62 102]] (fill! g (oval (+ (long x) 6) y 2.6 2.6) (light band 0.5))))
          (part! g (round 54 46 20 22 4) (light band 0.12) {:line 3.4 :depth 3}))
      (do (part! g "M8 60 L34 14 L48 20 L24 70 Z" (light wood 0.10))
          (part! g (round 20 36 90 34 6) (dark wood 0.62) {:depth 2})
          (doseq [[x y d] [[38 58 -20] [56 54 14] [74 60 -8] [92 54 24] [64 62 4]]]
            (line! g (let [[a b] (pt x y 15 d)] (p "M%.1f %.1f L%.1f %.1f" x y a b)) [206 178 108] 4))
          (part! g (round 18 62 94 52 6) wood)
          (line! g "M22 88 L108 88" (dark wood 0.44) 3)
          (doseq [x [30 86]] (part! g (box x 62 12 52) band {:line 3 :depth 3}))))))

(defn casket!
  "Two tiles tall, the head up the screen. Shut, somebody might be behind the glass; open,
   the lid has slid down and there is only the padding." [g i]
  (let [shell [122 136 148] pane (round 32 34 64 96 30) shut? (zero? (long i))]
    (part! g (round 12 10 104 236 26) (dark shell 0.34))
    (part! g (round 20 18 88 218 22) shell)
    (part! g pane (if shut? [74 142 158] (light linen 0.1)) {:line 4 :depth 5})
    (if shut?
      (do (clipped g pane #(do (fill! g (oval 64 72 17 21) [58 112 128])            ; a head, and shoulders
                               (fill! g (oval 64 132 30 34) [58 112 128])
                               (line! g "M42 60 L62 38 M44 84 L80 42" [206 242 244] 5 0.6)))
          (fill! g (box 34 152 60 5) (dark shell 0.4))
          (fill! g (box 34 166 60 5) (dark shell 0.4)))
      (do (part! g (round 40 44 48 28 12) (light linen 0.4) {:line 3 :depth 3})
          (line! g "M44 88 L84 88 M44 106 L84 106" (dark linen 0.24) 3)
          (part! g (round 26 140 76 78 18) (light shell 0.10))
          (part! g (round 38 150 52 40 14) [92 150 160] {:line 3 :depth 3})))
    (part! g (round 46 204 36 20 6) (dark shell 0.5) {:line 3 :depth 2})
    (fill! g (oval 56 214 4.4 4.4) (if shut? glow-ice [92 98 104]))
    (fill! g (oval 72 214 4.4 4.4) (if shut? [150 226 130] [92 98 104]))))

(defn gravestone! "Three stones, none quite upright any more." [g i]
  (let [c [142 140 142]
        [stone lean] (nth [["M34 108 L34 48 C34 14 94 14 94 48 L94 108 Z" -3]
                           ["M32 108 L36 28 L92 24 L96 108 Z" 4]
                           ["M52 108 L52 66 L30 66 L30 42 L52 42 L52 18 L76 18 L76 42 L98 42 L98 66 L76 66 L76 108 Z" -5]]
                          (long i))
        body (turned stone 64 108 lean)]
    (fill! g (oval 64 108 46 10) [92 76 56])
    (part! g body c {:depth 9})
    (clipped g body #(do (when (< (long i) 2)
                           (line! g "M50 52 L78 52 M46 66 L82 66 M52 80 L76 80" (dark c 0.46) 4))
                         (fill! g (oval 44 106 18 9) moss)
                         (fill! g (oval 90 34 12 8) (light moss 0.1))))
    (doseq [[x k] [[26 -3] [100 4] [88 -2]]]
      (line! g (p "M%.0f 114 L%.1f 98" x (+ (long x) (long k))) (dark moss 0.1) 5))))

(run! #(plug/add! :image %)
      [{:id :wall-old   :draw old-wall!   :grid [4 4] :fills? true}
       {:id :wall-vault :draw vault-wall! :grid [4 4] :fills? true}
       {:id :old-floor  :draw old-floor!  :grid [8 1] :fills? true}
       {:id :old-crate  :draw old-crate!  :grid [2 1]}
       {:id :casket     :draw casket!     :grid [2 1] :cell [128 256]}
       {:id :gravestone :draw gravestone! :grid [3 1]}])
