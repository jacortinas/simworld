(ns sim.art.fire
  "The pictures of fire. Functions [g i] like those in sim.art.things: 128 units to a tile, y down.
   What every fire in the game is drawn with is in sim.art.flame."
  (:require
   [sim.art.flame :refer [tongue]]
   [sim.art.ink   :refer [fill!]]
   [sim.plug      :as plug]))

(set! *warn-on-reflection* true)

(def ^:private frames 6)

(def ^:private blazes
  "The tongues of a fire by how large it is, [x w h] each, the hindmost first. No outline: many
   stand side by side and have to run into one."
  [[[50 24 40] [76 26 46] [63 30 58]]
   [[38 34 70] [90 34 78] [64 46 104] [48 26 48] [80 28 54]]
   [[28 38 92] [98 40 104] [52 48 136] [78 46 152] [40 32 62] [90 32 70] [64 40 88]]])

(defn- blaze! "128 x 192. The rows are the sizes, the columns the frames." [g i]
  (let [size  (quot (long i) (long frames))
        frame (* 4.0 (/ (double (rem (long i) (long frames))) (double frames)))   ; once round
        layer (fn [narrow low rgb]
                (doseq [[k [x w h]] (map-indexed vector (blazes size))]
                  (fill! g (tongue x (- 178.0 (* 3.0 (double (rem (long k) 3)))) (* (double narrow) (double w)) (* (double low) (double h)) frame (* 1.7 (double k))) rgb)))]
    (layer 1.12 1.05 [176 52 28])
    (layer 0.92 0.90 [226 98 34])
    (layer 0.62 0.68 [246 168 56])
    (layer 0.34 0.42 [255 232 150])))

(plug/add! :image {:id :blaze :draw blaze! :grid [frames 3] :cell [128 192]})
