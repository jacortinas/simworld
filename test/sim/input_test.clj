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
   (com.badlogic.gdx Input$Buttons Input$Keys InputProcessor)))

(use-fixtures :each
  (fn [run]
    (let [w @world/world u @ui/ui-state]
      (try (run)
           (finally (reset! world/world w)
                    (reset! ui/ui-state u))))))

(defn- with-mouse-at
  "Call `f` with an InputProcessor whose mouse is at `point` of the map, in tiles; `more` is what
   else to inject."
  ([point f] (with-mouse-at point {} f))
  ([point more f]
   (with-redefs-fn {#'input/screen->point (fn [& _] point)}
     #(f (input/make-processor (merge {:camera-fn (constantly nil)
                                       :tile-size 32
                                       :world-fn  (fn [] @world/world)}
                                      more))))))

(defn- on-a-pane
  "All that is asked of the panes, noted in `calls`, the mouse being on one."
  [calls]
  (let [note (fn [what] (fn [& args] (swap! calls conj (into [what] args)) true))]
    {:on-pane? (constantly true) :on-pane-click (fn [_ side] ((note :click) side)) :on-pane-drag (fn [_] ((note :drag)))
     :on-release (note :release) :on-pane-wheel (fn [_ n] ((note :wheel) n))}))

(deftest a-point-lies-in-one-tile
  (is (= [[2 3] [2 3] [2 2]] (map #'input/point->tile [[2.0 3.01] [2.99 4.0] [2.5 3.0]]))))

(deftest a-left-press-and-the-hover-go-by-the-exact-point
  (reset! world/world (entity/reindex-kinds
                       {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                        :entities {1 {:id 1 :kind :pawn :pos [3 3]}}}))
  (swap! ui/ui-state assoc :open-letter nil :mode :select :chosen [] :camera {:x 0.0 :y 0.0 :zoom 1.0})
  (let [press! (fn [point]
                 (ui/select! nil)
                 (with-mouse-at point
                   (fn [^InputProcessor p]
                     (.mouseMoved p 0 0)
                     (.touchDown p 0 0 0 Input$Buttons/LEFT)
                     (is (nil? (ui/selected)) "the press alone chooses nothing")
                     (.touchUp p 0 0 0 Input$Buttons/LEFT)))
                 [(ui/selected) (ui/hover) (ui/hover-point)])]
    (is (= [1 [3 3] [3.5 3.5]] (press! [3.5 3.5])))
    (is (= [1 [3 2] [3.5 2.95]] (press! [3.5 2.95])) "the head, in the tile above")
    (is (= [1 [3 3] [3.06 3.5]] (press! [3.06 3.5])) "three pixels beside them")
    (is (nil? (first (press! [3.01 3.5]))) "five")
    (swap! ui/ui-state assoc-in [:camera :zoom] 4.0)
    (is (= 1 (first (press! [2.7 3.5]))) "from far away a tile is small and the mouse is not")))

(deftest what-the-mouse-does-over-a-pane-stays-there
  (reset! world/world {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                       :entities {1 {:id 1 :kind :pawn :pos [3 3]}}})
  (reset! ui/ui-state {:mode :select :chosen [1] :hover [1 1] :camera {:x 0.0 :y 0.0 :zoom 1.0}})
  (let [calls (atom [])]
    (with-mouse-at [1.5 1.5] (on-a-pane calls)
      (fn [^InputProcessor p]
        (.mouseMoved p 0 0)
        (.scrolled p 0.0 1.0)
        (.touchDown p 0 0 0 Input$Buttons/LEFT)
        (.touchDragged p 5 5 0)
        (.touchUp p 5 5 0 Input$Buttons/LEFT)
        (.touchDown p 0 0 0 Input$Buttons/RIGHT)))
    (is (= [[:wheel 1.0] [:click :left] [:drag] [:release] [:click :right]] @calls)))
  (is (= [nil 1 1.0] [(ui/hover) (ui/selected) (:zoom (ui/camera))]))
  (is (nil? (get-in @world/world [:entities 1 :job])) "no order leaked through the pane"))

(deftest the-wheel-zooms-where-there-is-no-pane
  (swap! ui/ui-state assoc :camera {:x 0.0 :y 0.0 :zoom 1.0})
  (with-mouse-at [1.5 1.5] {:on-pane-wheel (constantly nil)} (fn [^InputProcessor p] (.scrolled p 0.0 1.0)))
  (is (< 1.0 (:zoom (ui/camera)))))

(defn- press-key! [k opts]
  (with-mouse-at [1.5 1.5] opts (fn [^InputProcessor p] (.keyDown p k))))

(deftest escape-goes-back-one-step-at-a-time
  (let [asked (atom 0) esc! #(press-key! Input$Keys/ESCAPE {:on-open-pause-menu (fn [] (swap! asked inc))})
        state #((juxt :open-letter :mode :open :chosen) @ui/ui-state)]
    (reset! ui/ui-state {:open-letter 9 :mode :chop :open :build :chosen [1]})
    (is (= [[9 :chop :build [1]] [nil :chop :build [1]] [nil :select :build [1]] [nil :select nil [1]] [nil :select nil []]]
           (into [(state)] (repeatedly 4 #(do (esc!) (state))))))
    (is (= 0 @asked))
    (esc!)
    (is (= 1 @asked) "and only then opens the menu")))

(deftest n-asks-for-the-next-need
  (let [asked (atom 0)]
    (press-key! Input$Keys/N {:on-next-need #(swap! asked inc)})
    (is (= 1 @asked))))

(deftest a-right-press-disarms-the-tool-then-deselects
  (reset! world/world {:clock 0 :grid (tile/make-grid 5 5 :grass) :log []
                       :entities {1 {:id 1 :kind :tree :pos [3 3]}}})
  (reset! ui/ui-state {:mode :chop :chosen [1]})
  (let [press! #(with-mouse-at [1.5 1.5] (fn [^InputProcessor p] (.touchDown p 0 0 0 Input$Buttons/RIGHT)))]
    (press!)
    (is (= [:select 1] [(ui/mode) (ui/selected)]))
    (press!)
    (is (nil? (ui/selected)))))
