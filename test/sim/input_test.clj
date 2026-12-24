(ns sim.input-test
  "The input proxy, driven through the real InputProcessor with the camera math stubbed
   out (it needs a live window)."
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [sim.entity   :as entity]
   [sim.input    :as input]
   [sim.tile     :as tile]
   [sim.ui-state :as ui]
   [sim.world    :as world])
  (:import
   (com.badlogic.gdx Input$Buttons InputProcessor)))

(use-fixtures :each
  (fn [run]
    (let [w @world/world u @ui/ui-state]
      (try (run)
           (finally (reset! world/world w)
                    (reset! ui/ui-state u))))))

(defn- with-mouse-at
  "Call `f` with an InputProcessor whose mouse is at `point` of the map, in tiles."
  [point on-ui? f]
  (with-redefs-fn {#'input/screen->point (fn [& _] point)}
    #(f (input/make-processor {:camera-fn   (constantly nil)
                               :tile-size   32
                               :world-fn    (fn [] @world/world)
                               :on-ui-click (constantly on-ui?)}))))

(defn- right-press! []
  (with-mouse-at [1.5 1.5] true
    (fn [^InputProcessor p] (.touchDown p 0 0 0 Input$Buttons/RIGHT))))

(deftest a-point-lies-in-one-tile
  (is (= [[2 3] [2 3] [2 2]] (map #'input/point->tile [[2.0 3.01] [2.99 4.0] [2.5 3.0]]))))

(deftest a-left-press-and-the-hover-go-by-the-exact-point
  (reset! world/world (entity/reindex-kinds
                       {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                        :entities {1 {:id 1 :kind :pawn :pos [3 3]}}}))
  (swap! ui/ui-state assoc :open-letter nil :mode :select :selected nil :camera {:x 0.0 :y 0.0 :zoom 1.0})
  (let [press! (fn [point]
                 (ui/select! nil)
                 (with-mouse-at point false
                   (fn [^InputProcessor p]
                     (.mouseMoved p 0 0)
                     (.touchDown p 0 0 0 Input$Buttons/LEFT)))
                 [(ui/selected) (ui/hover) (ui/hover-point)])]
    (is (= [1 [3 3] [3.5 3.5]] (press! [3.5 3.5])))
    (is (= [1 [3 2] [3.5 2.95]] (press! [3.5 2.95])) "the head, in the tile above")
    (is (= [1 [3 3] [3.06 3.5]] (press! [3.06 3.5])) "three pixels beside them")
    (is (nil? (first (press! [3.01 3.5]))) "five")
    (swap! ui/ui-state assoc-in [:camera :zoom] 4.0)
    (is (= 1 (first (press! [2.7 3.5]))) "from far away a tile is small and the mouse is not")))

(deftest right-press-closes-the-research-tab-before-ordering-anybody
  (reset! world/world {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                       :entities {1 {:id 1 :kind :pawn :pos [3 3]}}})
  (swap! ui/ui-state assoc :open-letter nil :mode :select :selected 1 :research-tab-open? true)
  (right-press!)
  (is (not (ui/research-tab-open?)))
  (is (nil? (get-in @world/world [:entities 1 :job])) "no order leaked through the pane"))

(deftest right-press-closes-the-letter-then-disarms-the-tool-then-deselects
  (reset! world/world {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                       :entities {1 {:id 1 :kind :tree :pos [3 3]}}})
  (swap! ui/ui-state assoc :open-letter 9 :mode :chop :selected 1)
  (right-press!)
  (is (= [nil :chop 1] [(ui/open-letter) (ui/mode) (ui/selected)]) "the modal letter goes first")
  (right-press!)
  (is (= [:select 1] [(ui/mode) (ui/selected)]))
  (right-press!)
  (is (nil? (ui/selected))))
