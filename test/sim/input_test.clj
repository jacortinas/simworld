(ns sim.input-test
  "The input proxy, driven through the real InputProcessor with the camera math stubbed
   out (it needs a live window)."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.entity   :as entity]
   [sim.input    :as input]
   [sim.keys     :as keys]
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

(defn- with-mouse
  "Call `f` with an InputProcessor over a map of which a tile has 32 pixels, y down."
  [more f]
  (with-redefs-fn {#'input/screen->point (fn [_ _ _ sx sy] [(/ (double sx) 32.0) (/ (double sy) 32.0)])}
    #(f (input/make-processor (merge {:camera-fn (constantly nil) :tile-size 32 :world-fn (fn [] @world/world)} more)))))

(defn- meadow! []
  (reset! world/world (entity/reindex-kinds
                       {:clock 0 :grid (tile/make-grid 20 20 :grass) :log []
                        :entities {1 {:id 1 :kind :pawn :move-ticks 6.5 :pos [3 3]} 2 {:id 2 :kind :pawn :move-ticks 6.5 :pos [6 3]}
                                   3 {:id 3 :kind :tree :def :tree :pos [3 9]} 4 {:id 4 :kind :tree :def :tree :pos [9 9]}}}))
  (ui/start-over! 0 0)
  (swap! ui/ui-state assoc-in [:camera :zoom] 1.0))

(defn- drag! [^InputProcessor p button & spots]
  (let [[[x y] & more] (map (fn [[tx ty]] [(int (* 32 tx)) (int (* 32 ty))]) spots)]
    (.touchDown p x y 0 button)
    (doseq [[x y] more] (.touchDragged p x y 0))
    (let [[x y] (or (last more) [x y])] (.touchUp p x y 0 button))))

(deftest how-far-is-far-enough
  (let [far? input/far-enough?]
    (is (= [false true] [(far? 7 0 128 1.0) (far? 0 8 128 1.0)]) "8 units close up")
    (is (= [false true] [(far? 5 0 12 1.0) (far? 6 0 12 1.0)]) "half a cell farther out")
    (is (= [false true] [(far? 3 0 4 1.0) (far? 4 0 4 1.0)]) "but a hand may tremble")
    (is (= [false true] [(far? 15 0 128 2.0) (far? 16 0 128 2.0)]) "at twice the size")))

(deftest a-left-drag-chooses-what-is-in-the-box
  (meadow!)
  (with-mouse {}
    (fn [^InputProcessor p]
      (drag! p Input$Buttons/LEFT [2 2] [5 5] [8 5])
      (is (= [1 2] (ui/chosen)))
      (is (nil? (ui/box)))
      (drag! p Input$Buttons/LEFT [2 8] [10 11])
      (is (= [3 4] (ui/chosen)) "no Shift: these instead")
      (drag! p Input$Buttons/LEFT [12 12] [14 14])
      (is (= [] (ui/chosen)) "and an empty box clears")
      (drag! p Input$Buttons/LEFT [3.5 3.5] [3.55 3.5])
      (is (= [1] (ui/chosen)) "hardly moved is a click")
      (with-redefs [keys/shift? (constantly true)]
        (drag! p Input$Buttons/LEFT [5 2] [8 5])
        (is (= [1 2] (ui/chosen)))
        (drag! p Input$Buttons/LEFT [6.5 3.5])
        (is (= [1] (ui/chosen)) "a click with Shift takes them out")))))

(deftest a-box-can-be-called-off
  (meadow!)
  (ui/choose! [3])
  (with-mouse {}
    (fn [^InputProcessor p]
      (doseq [call-off! [#(.keyDown p Input$Keys/ESCAPE) #(.touchDown p 64 64 0 Input$Buttons/RIGHT)]]
        (.touchDown p 64 64 0 Input$Buttons/LEFT)
        (.touchDragged p 256 160 0)
        (is (= {:from [2.0 2.0] :to [8.0 5.0]} (ui/box)))
        (call-off!)
        (is (nil? (ui/box)))
        (.touchDragged p 300 200 0)
        (.touchUp p 300 200 0 Input$Buttons/LEFT)
        (is (= [3] (ui/chosen)) "nothing has changed")))))

(deftest a-right-drag-lines-them-up
  (meadow!)
  (ui/choose! [1 2])
  (let [targets #(mapv (fn [id] (:target (get-in @world/world [:entities id :job]))) [1 2])]
    (with-mouse {}
      (fn [^InputProcessor p]
        (testing "called off, nobody goes"
          (doseq [call-off! [#(.keyDown p Input$Keys/ESCAPE) #(.touchDown p 64 64 0 Input$Buttons/LEFT)]]
            (.touchDown p 80 400 0 Input$Buttons/RIGHT)
            (.touchDragged p 400 400 0)
            (is (= {:from [2.5 12.5] :to [12.5 12.5]} (ui/line)))
            (is (nil? (ui/box)))
            (call-off!)
            (is (nil? (ui/line)))
            (.touchUp p 400 400 0 Input$Buttons/RIGHT)
            (is (= [[nil nil] [1 2]] [(targets) (ui/chosen)]))))
        (drag! p Input$Buttons/RIGHT [2.5 12.5] [12.5 12.5])
        (is (= [[2 12] [12 12]] (targets)))
        (is (nil? (ui/line)))
        (drag! p Input$Buttons/RIGHT [5.5 6.5] [5.55 6.5])
        (is (= #{[5 6] [5 5]} (set (targets))) "hardly moved is a click, and they gather")
        (is (= [1 2] (ui/chosen)))))))

(deftest letters-are-for-the-buttons
  (let [got (atom [])]
    (with-mouse {:on-letter #(do (swap! got conj %) (= "R" %))}
      (fn [^InputProcessor p]
        (is (= [true false] [(.keyDown p Input$Keys/R) (.keyDown p Input$Keys/Q)]))
        (is (not (.keyDown p Input$Keys/F9)))
        (is (= ["R" "Q"] @got))))))

(deftest f8-loads-the-mods-again
  (let [times (atom 0)]
    (with-mouse {:on-reload #(swap! times inc)}
      (fn [^InputProcessor p]
        (is (.keyDown p Input$Keys/F8))
        (is (= 1 @times))))))

(deftest a-second-click-takes-all-alike
  (meadow!)
  (let [now (atom 1000)]
    (with-mouse {:now-ms #(deref now)}
      (fn [^InputProcessor p]
        (let [click! (fn [ms] (swap! now + ms) (drag! p Input$Buttons/LEFT [3.5 9.5]))]
          (click! 0)
          (is (= [3] (ui/chosen)))
          (click! 300)
          (is (= [3 4] (ui/chosen)))
          (click! 100)
          (is (= [3] (ui/chosen)) "a third one is a click again")
          (click! 500)
          (is (= [3] (ui/chosen)) "and this one came too late"))))))

(deftest a-click-is-for-whoever-was-there-when-it-began
  (meadow!)
  (with-mouse {:now-ms (let [now (atom 0)] #(swap! now + 5000))}
    (fn [^InputProcessor p]
      (doseq [[shift? before after] [[false [] [1]] [true [2] [2 1]]]]
        (with-redefs [keys/shift? (constantly shift?)]
          (swap! world/world assoc-in [:entities 1 :pos] [3 3])
          (ui/choose! before)
          (.touchDown p 112 112 0 Input$Buttons/LEFT)
          (swap! world/world assoc-in [:entities 1 :pos] [12 12])       ; they walk on while the button is down
          (.touchUp p 112 112 0 Input$Buttons/LEFT)
          (is (= after (ui/chosen)))))
      (testing "unless they are gone altogether"
        (swap! world/world assoc-in [:entities 1 :pos] [3 3])
        (.touchDown p 112 112 0 Input$Buttons/LEFT)
        (swap! world/world entity/remove-entity 1)
        (.touchUp p 112 112 0 Input$Buttons/LEFT)
        (is (= [] (ui/chosen)))))))

(deftest a-second-click-is-for-the-one-that-was-chosen-there
  (meadow!)
  (swap! world/world assoc-in [:entities 1 :pos] [3 9])      ; under the first tree
  (let [now (atom 1000)]
    (with-mouse {:now-ms #(deref now)}
      (fn [^InputProcessor p]
        (doseq [[before all] [[[1] [1 2]] [[3] [3 4]] [[] [1 2]]]]
          (swap! now + 5000)
          (ui/choose! before)
          (dotimes [_ 2] (swap! now + 100) (drag! p Input$Buttons/LEFT [3.5 9.5]))
          (is (= all (ui/chosen)) (str "chosen before: " before)))
        (testing "in a zone too"
          (swap! world/world assoc :zones [{:id 1 :kind :stockpile :cells #{[6 3]}}])
          (swap! now + 5000)
          (ui/choose! [2])
          (dotimes [_ 2] (swap! now + 100) (drag! p Input$Buttons/LEFT [6.5 3.5]))
          (is (= [2 1] (ui/chosen))))))))

(deftest a-line-for-people-who-are-not-chosen-any-more
  (doseq [[what meanwhile!] {"a tree instead" #(ui/choose! [3])
                             "dead"           #(do (swap! world/world entity/remove-entity 1) (ui/forget-gone! (:entities @world/world)))}
          spots [[[2.5 12.5] [12.5 12.5]] [[2.5 12.5]]]]
    (meadow!)
    (ui/choose! [1])
    (with-mouse {}
      (fn [^InputProcessor p]
        (let [[[x y] & more] (map (fn [[tx ty]] [(int (* 32 tx)) (int (* 32 ty))]) spots)]
          (.touchDown p x y 0 Input$Buttons/RIGHT)
          (doseq [[x y] more] (.touchDragged p x y 0))
          (meanwhile!)
          (let [w @world/world chosen (ui/chosen)]
            (.touchUp p x y 0 Input$Buttons/RIGHT)
            (is (identical? w @world/world) what)
            (is (= [chosen nil nil] [(ui/chosen) (ui/line) (ui/word)]) what)))))))

(deftest a-button-let-go-over-the-menu-is-forgotten
  (meadow!)
  (with-mouse {:on-open-pause-menu (fn [])}
    (fn [^InputProcessor p]
      (.touchDown p 400 400 0 Input$Buttons/LEFT)
      (.keyDown p Input$Keys/ESCAPE)                         ; the menu has the release
      (ui/choose! [1])
      (drag! p Input$Buttons/RIGHT [5.5 6.5])
      (is (= [5 6] (:target (get-in @world/world [:entities 1 :job]))) "the next press counts"))))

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
