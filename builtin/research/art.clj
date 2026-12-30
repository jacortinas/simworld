(ns research.art
  "The bench, and what stands for research on a button. Functions [g i] like those in sim.art.things: 128 units to a tile,
   y down."
  (:require
   [sim.art.ink    :refer [box clipped fill! line! oval part! round turned]]
   [sim.art.things :refer [dark light linen p steel timber]]
   [sim.plug       :as plug]))

(set! *warn-on-reflection* true)

(defn research-bench!
  "Two tiles wide, drawn from the front: whoever works here stands behind it." [g _]
  (let [top (light timber 0.10) front (dark timber 0.20)]
    (doseq [x [150 222]] (part! g (box x 78 18 42) front {:depth 4}))
    (part! g (box 16 74 92 46) front)                                        ; drawers
    (doseq [y [80 100]]
      (line! g (round 24 y 76 15 5) (dark timber 0.55) 3)
      (part! g (oval 62 (+ (long y) 7.5) 5 4) [206 174 96] {:line 2.6 :depth 2}))
    (part! g (round 8 34 240 46 9) top {:depth 5})                           ; the table
    (clipped g (round 8 34 240 46 9)
             #(do (doseq [y [48 62]] (line! g (p "M8 %.0f L248 %.0f" y y) (dark timber 0.30) 2.4))
                  (fill! g (box 8 72 240 10) (dark timber 0.34))))
    (part! g (turned (box 26 40 40 26) 46 53 -9) linen {:line 3.4 :depth 3})  ; notes
    (doseq [y [48 54 60]] (line! g (turned (box 32 y 27 0.1) 46 53 -9) [120 112 104] 2.2))
    (part! g "M92 42 C104 34 118 36 126 42 L126 68 C116 62 104 62 92 68 Z" linen {:line 3.8 :depth 3})   ; an open book
    (part! g "M160 42 C148 34 134 36 126 42 L126 68 C136 62 148 62 160 68 Z" linen {:line 3.8 :depth 5})
    (doseq [d ["M99 48 Q110 43 119 47" "M99 55 Q110 50 119 54" "M133 47 Q142 43 153 48" "M133 54 Q142 50 153 55"]]
      (line! g d [120 112 104] 2.2))
    (part! g "M178 30 L190 30 L190 42 C200 46 202 52 202 58 C202 66 194 68 184 68 C174 68 166 66 166 58 C166 52 168 46 178 42 Z" [104 142 152] {:line 3.8}) ; a flask
    (part! g (round 175 24 18 9 4) [176 132 84] {:line 3.2 :depth 2})
    (part! g (box 219 34 13 28) [236 226 196] {:line 3.4 :depth 4})          ; a candle
    (fill! g "M225.5 12 C232 20 233 26 225.5 32 C218 26 219 20 225.5 12 Z" [240 172 70])
    (part! g (oval 225.5 64 15 6) steel {:line 3.2 :depth 2})))

(defn- open-book! "For the button that builds the bench." [g _]
  (doseq [x [20 92]] (part! g (box x 66 16 48) (dark timber 0.2) {:depth 4}))
  (part! g (round 8 48 112 26 7) timber)
  (part! g "M28 22 C42 12 56 16 64 24 L64 52 C54 44 40 44 28 50 Z" linen {:depth 4})
  (part! g "M100 22 C86 12 72 16 64 24 L64 52 C74 44 88 44 100 50 Z" linen {:depth 6}))

(defn- flask! "For research as such." [g _]
  (part! g "M50 16 L78 16 L78 50 L110 100 C114 110 108 116 98 116 L30 116 C20 116 14 110 18 100 L50 50 Z" [206 216 214])
  (part! g "M38 76 L90 76 L106 101 C109 108 105 111 98 111 L30 111 C23 111 19 108 22 101 Z" [84 150 160] {:line 3})
  (part! g (round 42 8 44 14 6) [176 132 84])
  (doseq [[x y r] [[52 92 6] [72 98 4.6] [66 84 3.6]]] (fill! g (oval x y r r) [214 236 232])))

(run! #(plug/add! :image %)
      [{:id :research-bench      :draw research-bench! :cell [256 128]}
       {:id :icon-research-bench :draw open-book!}
       {:id :icon-tab-research   :draw flask!}])
