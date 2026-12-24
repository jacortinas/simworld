(ns sim.detail-pane-test
  "The detail pane's PURE geometry: layout produces a tab per registry entry and a
   rect per row, and hit-tab maps a screen click to the tab under it (the Y-flip
   trick from sim.ui.work-tab). The GL draw/click! edges are untested."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.detail :as detail]
   [sim.pawngen :as pawngen]
   [sim.ui.detail-pane :as dp]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private pawn {:kind :pawn :name "Mira" :needs {:food 0.2 :rest 0.8 :recreation 0.5}})
(def ^:private tabs (detail/tabs nil pawn))

(deftest layout-has-a-tab-per-registry-entry
  (let [rows (detail/rows nil pawn :needs)
        lay  (dp/layout tabs rows :needs)]
    (is (= (mapv :id tabs) (mapv :id (:tabs lay))) "one tab button per tab")
    (is (= (count rows) (count (:rows lay)))               "one rect per content row")
    (testing "the active tab is flagged for highlight"
      (is (true? (:active? (first (filter #(= :needs (:id %)) (:tabs lay))))))
      (is (false? (:active? (first (filter #(= :bio (:id %)) (:tabs lay)))))))))

(deftest nothing-moves-when-the-tab-changes
  (let [place (fn [id]
                (let [lay (dp/layout tabs (detail/rows nil pawn id) id)]
                  [(:pane lay) (map :rect (:tabs lay))]))]
    (is (< (count (detail/rows nil pawn :gear)) (count (detail/rows nil pawn :needs))))
    (is (apply = (map (comp place :id) tabs)))))

(deftest a-whole-bio-fits
  (let [longest (apply max (for [seed (range 300)]
                             (count (detail/rows nil (first (pawngen/pawn seed [0 0])) :bio))))]
    (is (= dp/max-rows longest) "room for the longest, and no more than that")))

(deftest too-many-rows-end-in-a-count
  (let [rows  (mapv #(hash-map :type :note :s (str %)) (range (+ dp/max-rows 5)))
        shown (:rows (dp/layout tabs rows :health))
        [_ y _ _] (:pane (dp/layout tabs rows :health))]
    (is (= dp/max-rows (count shown)))
    (is (= "+6 more" (:s (:row (last shown)))) "the count takes a line too")
    (is (<= (long y) (long (second (:rect (last shown))))) "and stays inside the pane")
    (is (= dp/max-rows (count (:rows (dp/layout tabs (take dp/max-rows rows) :health)))))
    (is (= "18" (:s (:row (last (:rows (dp/layout tabs (take dp/max-rows rows) :health))))))
        "an exact fit loses nothing")))

(deftest hit-tab-maps-a-click-to-its-tab
  (let [vh   600
        lay  (dp/layout tabs (detail/rows nil pawn :bio) :bio)
        needs-rect (:rect (first (filter #(= :needs (:id %)) (:tabs lay))))
        [x y w h] needs-rect
        ;; centre of the Needs tab, flipped to screen (Y-down) space
        sx   (+ (double x) (/ (double w) 2.0))
        sy   (- vh (+ (double y) (/ (double h) 2.0)))]
    (is (= :needs (dp/hit-tab tabs vh sx sy)) "click on the Needs tab returns it")
    (testing "and somebody without that tab has the next one there"
      (let [theirs (detail/tabs nil (assoc pawn :faction :elsewhere))
            shown  (:tabs (dp/layout theirs [] :bio))]
        (is (not-any? #{:needs} (map :id shown)))
        (is (= (:id (second shown)) (dp/hit-tab theirs vh (+ (double (first (:rect (second shown)))) 5) sy)))))
    (is (nil? (dp/hit-tab tabs vh 9999 9999)) "a click far outside hits no tab")))
