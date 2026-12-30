(ns sim.render.debug-hitboxes-test
  "Which shapes the hitbox overlay shows; the drawing itself is GL."
  (:require
   [clojure.test :refer [deftest is]]
   [triggers.areas]
   [sim.entity :as entity]
   [sim.render.body :as body]
   [sim.render.layers.debug-hitboxes :as hitboxes]
   [sim.world :as world]))

(deftest every-shape-is-the-one-a-click-has-to-hit
  (let [w      (reduce entity/add-entity (world/initial-world {:width 30 :height 30})
                       [{:id 1 :kind :pawn :name "A" :pos [2 2]}
                        {:id 2 :kind :tree :pos [3 2]}
                        {:id 3 :kind :building :pos [4 2] :size [1 2]}
                        {:id 4 :kind :item :material :wood :pos nil :carried-by 1}
                        {:id 5 :kind :tree :pos [25 25]}])
        shapes (hitboxes/shapes w [0 0 8 8] 32 30)
        rect   (into {} (map (juxt :id :rect)) shapes)]
    (is (= #{1 2 3} (set (keys rect))) "neither what is carried nor what is out of sight")
    (is (= 1 (:id (last shapes))) "people on top")
    (is (= (body/rect w (entity/entity w 1) 32 30) (rect 1)))
    (is (= [96.0 864.0 32.0 32.0] (rect 2)))
    (is (= [128.0 832.0 32.0 64.0] (rect 3)))))

(deftest areas-that-set-something-off-are-shapes-too
  (let [w      (assoc (world/initial-world {:width 30 :height 30})
                      :triggers [{:script :roof-gives-way :place [4 4 6 6] :area [4 4 6 6]}
                                 {:script :vault-breached :place [20 20 8 8] :area [20 20 8 8]}
                                 {:script :roof-creaks :place [4 4 6 6] :area [-2 -2 18 18]}])
        shapes (hitboxes/shapes w [0 0 8 8] 32 30)]
    (is (= [["roof-creaks" :entered] ["vault-breached" :seen] ["roof-gives-way" :entered]]
           (map (juxt :label :kind) shapes))
        "the widest first, so that the ones inside it are drawn on top")
    (is (= [-64.0 448.0 576.0 576.0] (:rect (first shapes))))))
