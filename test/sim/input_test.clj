(ns sim.input-test
  "The input proxy's right button, driven through the real InputProcessor with the
   camera math stubbed out (it needs a live window)."
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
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

(defn- right-press! []
  (with-redefs-fn {#'input/screen->tile (fn [& _] [1 1])}
    (fn []
      (let [^InputProcessor p (input/make-processor {:camera-fn   (constantly nil)
                                                     :tile-size   32
                                                     :world-fn    (fn [] @world/world)
                                                     :on-ui-click (constantly true)})]
        (.touchDown p 0 0 0 Input$Buttons/RIGHT)))))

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
