(ns sim.detail-pane-test
  "The detail pane's PURE geometry: layout produces a tab per registry entry and a
   rect per row, and hit-tab maps a screen click to the tab under it (the Y-flip
   trick from sim.ui.work-tab). The GL draw/click! edges are untested."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.detail :as detail]
   [sim.ui.detail-pane :as dp]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private pawn {:kind :pawn :name "Mira" :needs {:food 0.2 :rest 0.8 :recreation 0.5}})

(deftest layout-has-a-tab-per-registry-entry
  (let [rows (detail/rows nil pawn :needs)
        lay  (dp/layout rows :needs)]
    (is (= (mapv :id detail/tabs) (mapv :id (:tabs lay))) "one tab button per tab")
    (is (= (count rows) (count (:rows lay)))               "one rect per content row")
    (testing "the active tab is flagged for highlight"
      (is (true? (:active? (first (filter #(= :needs (:id %)) (:tabs lay))))))
      (is (false? (:active? (first (filter #(= :bio (:id %)) (:tabs lay)))))))))

(deftest pane-grows-with-row-count
  (let [short-h (last (:pane (dp/layout (detail/rows nil pawn :health) :health)))   ; 1-row stub
        tall-h  (last (:pane (dp/layout (detail/rows nil pawn :needs)  :needs)))]    ; many rows
    (is (< (long short-h) (long tall-h)) "more rows -> a taller pane")))

(deftest hit-tab-maps-a-click-to-its-tab
  (let [vh   600
        rows (detail/rows nil pawn :bio)
        lay  (dp/layout rows :bio)
        needs-rect (:rect (first (filter #(= :needs (:id %)) (:tabs lay))))
        [x y w h] needs-rect
        ;; centre of the Needs tab, flipped to screen (Y-down) space
        sx   (+ (double x) (/ (double w) 2.0))
        sy   (- vh (+ (double y) (/ (double h) 2.0)))]
    (is (= :needs (dp/hit-tab vh rows :bio sx sy)) "click on the Needs tab returns it")
    (is (nil? (dp/hit-tab vh rows :bio 9999 9999)) "a click far outside hits no tab")))
