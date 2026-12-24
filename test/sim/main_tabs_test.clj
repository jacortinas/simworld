(ns sim.main-tabs-test
  "The main-tab bar's pure half: the registry shape and the row geometry. The
   GL draw and the verb dispatch stay the untested edge, as everywhere."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.layout    :as layout]
   [sim.ui.main-tabs :as tabs]))

(deftest registry-entries-are-complete
  (doseq [t tabs/tabs]
    (is (keyword? (:id t)))
    (is (string? (:label t)))
    (is (fn? (:open? t)) (str (:id t) " has an open? predicate"))
    (is (fn? (:on-click t)) (str (:id t) " has a click verb")))
  (is (= (count tabs/tabs) (count (set (map :id tabs/tabs)))) "ids unique")
  (is (= [:architect :work :research :menu] (mapv :id tabs/tabs))
      "order is the display order and Architect leads, RimWorld-style"))

(deftest row-sits-centered-on-the-hud-bar
  (let [rects (tabs/tab-rects)]
    (is (= (count tabs/tabs) (count rects)))
    (testing "vertically centered in the bar strip"
      (doseq [{:keys [rect]} rects]
        (let [[_ y _ h] rect]
          (is (= (quot (- layout/hud-bar-h h) 2) y)))))
    (testing "left to right with the standard gap, starting at pad"
      (let [xs (mapv #(long (first (:rect %))) rects)]
        (is (= layout/pad (first xs)))
        (is (apply < xs))))))

(deftest row-width-covers-the-last-tab
  (let [[x _ w _] (:rect (last (tabs/tab-rects)))]
    (is (>= (tabs/row-width) (+ (long x) (long w)))
        "the HUD status text starts clear of every tab")))
