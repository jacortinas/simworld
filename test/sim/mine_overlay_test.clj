(ns sim.mine-overlay-test
  "The mine-overlay's pure core: marked-cells must surface exactly the designated
   mine cells (the GL draw is untested, like every other layer's draw)."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.world :as world]
   [sim.render.layers.mine-overlay :as overlay]))

(deftest marked-cells-are-the-mine-designations
  (let [w (assoc (world/initial-world {}) :mine-cells #{[2 2] [5 7]})]
    (is (= #{[2 2] [5 7]} (overlay/marked-cells w)))))
