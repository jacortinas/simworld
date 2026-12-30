(ns torches.art
  "The pictures of torches.torches: a torch that stands, one in the hand, and the button. Functions
   [g i] like those in sim.art.things: 128 units to a tile, y down. The flame has four frames
   and is drawn small and bright: what makes it a fire is the light it throws, not its size."
  (:require
   [sim.art.flame :refer [flame!]]
   [sim.art.ink  :as ink :refer [line! part! round]]
   [sim.plug     :as plug]))

(set! *warn-on-reflection* true)

(def ^:private wood  [116 84 56])
(def ^:private cloth [92 74 66])

(defn- standing! "128 x 192: a post with an iron basket, its foot in the middle of the cell." [g i]
  (doseq [d ["M64 158 L42 172" "M64 158 L86 172" "M64 156 L64 176"]]
    (line! g d ink/ink 13) (line! g d wood 7))
  (part! g (round 58 72 12 94 5) wood {:line 4 :depth 4})
  (part! g "M46 60 L82 60 L75 82 L53 82 Z" [96 92 98] {:line 4 :depth 5})
  (flame! g 64 66 32 50 i))

(defn- in-hand! "64 x 128, held at the lower end." [g i]
  (part! g (round 27 58 10 62 5) wood {:line 4 :depth 3})
  (part! g (round 22 50 20 20 7) cloth {:line 4 :depth 4})
  (flame! g 32 56 26 44 i))

(defn- button! [g _]
  (part! g (ink/turned (round 56 60 16 58 6) 64 64 22) wood {:line 5 :depth 5})
  (part! g (ink/turned (round 50 48 28 24 8) 64 64 22) cloth {:line 5 :depth 5})
  (flame! g 71 56 42 48 1))

(plug/add-all! :image
  [{:id :torch         :draw standing! :grid [4 1] :cell [128 192]}
   {:id :torch-in-hand :draw in-hand!  :grid [4 1] :cell [64 128]}
   {:id :icon-torch    :draw button!}])
