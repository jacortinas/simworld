(ns sim.mine-overlay-test
  "The mine-overlay's pure core: marked-cells must surface exactly the designated
   mine cells (the GL draw is untested, like every other layer's draw)."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.tile :as tile]
   [sim.world :as world]
   [sim.render.layers.mine-overlay :as overlay]))

(deftest marked-cells-are-the-mine-designations
  (let [w (-> (world/initial-world {})
              (update :grid #(-> % (tile/set-tile 2 2 :stone) (tile/set-tile 5 7 :stone)))
              (assoc :mine-cells #{[2 2] [5 7] [9 9]}))]
    (is (= #{[2 2] [5 7]} (set (overlay/marked-cells w [0 0 99 99]))) "and not where there is no rock")))
