(ns sim.ui.build-menu-test
  "Pure-core tests for the bottom-left build menu: the button geometry and the
   hit-test. The GL draw + the ui-state dispatch in click! are the untested edge
   (same split as time-controls)."
  (:require
   [clojure.set  :as set]
   [clojure.test :refer [deftest is testing]]
   [sim.defs     :as defs]
   [sim.research :as research]
   [sim.tools    :as tools]
   [sim.ui.build-menu :as bm]
   [sim.world    :as world]))

(deftest category-row-has-one-button-per-category
  (let [row (bm/category-row-rects)]
    (is (= [:structure :furniture :zone :orders] (map :id row)))
    (is (every? #(= :category (:kind %)) row))
    (testing "buttons march left to right, all on the bottom row (same y)"
      (let [xs (map (comp first :rect) row)
            ys (map (comp second :rect) row)]
        (is (apply < xs) "x strictly increases")
        (is (apply = ys) "shared bottom y")))))

(deftest item-column-shows-the-open-category-only
  (is (= [] (bm/item-column-rects nil)) "collapsed -> no items")
  (let [items (bm/item-column-rects :structure)]
    (is (= [:wall :wood-wall :door :campfire] (map :id items)))
    (is (= [:build :build-wood-wall :build-door :build-campfire] (map :mode items))
        "each item carries the mode it arms")
    (testing "items stack upward above the category row"
      (let [ys (map (comp second :rect) items)]
        (is (apply < ys) "y strictly increases upward")
        (is (every? #(> % 22) ys) "all above the row height")))))

(deftest hit-finds-categories-and-open-items
  (let [vh 600
        click-center (fn [{:keys [rect]}]
                       (let [[x y w h] rect] [(+ x (/ w 2.0)) (- vh (+ y (/ h 2.0)))]))]
    (testing "a click on a category button hits that category"
      (let [[sx sy] (click-center (first (bm/category-row-rects)))]
        (is (= :structure (:id (bm/hit nil vh sx sy))))))
    (testing "with :structure open, a click on Wall hits the item with its mode"
      (let [[sx sy] (click-center (first (bm/item-column-rects :structure)))
            spec    (bm/hit :structure vh sx sy)]
        (is (= :item (:kind spec)))
        (is (= :wall (:id spec)))
        (is (= :build (:mode spec)))))
    (testing "an item is NOT hittable unless its category is open"
      (let [[sx sy] (click-center (first (bm/item-column-rects :structure)))]
        (is (nil? (bm/hit nil vh sx sy)) "column not shown -> no hit there")))
    (testing "a click in empty space misses"
      (is (nil? (bm/hit :structure vh 5000 5000))))))

;; --- Phase C: icon-ready buttons + tooltips --------------------------------

(deftest every-buildable-names-an-icon-and-a-tooltip
  (testing "icons are :graphic ids under :icon/*, so shipping art is a data edit"
    (let [items (mapcat :items bm/categories)]
      (is (every? :icon items) "every buildable names an icon id")
      (is (every? #(= "icon" (namespace (:icon %))) items))
      (is (= (count items) (count (distinct (map :icon items)))) "no two share one")))
  (testing "the rect specs carry the tooltip the hover caption reads"
    (is (every? :tooltip (bm/category-row-rects)))
    (is (= ["Stone Wall" "Wood Wall" "Door" "Campfire"]
           (map :tooltip (bm/item-column-rects :structure))))
    (is (= (map :label (bm/item-column-rects :structure))
           (map :tooltip (bm/item-column-rects :structure)))
        "the tooltip IS the label, so an icon-only button still says what it is")))

(deftest button-state-marks-the-open-category-and-the-armed-item
  (let [cat  (first (bm/category-row-rects))
        item (first (bm/item-column-rects :structure))]
    (is (= :open   (bm/button-state cat :structure nil)) "the expanded category")
    (is (= :idle   (bm/button-state cat :zone nil))      "a closed category")
    (is (= :active (bm/button-state item :structure :build)) "its mode is live")
    (is (= :idle   (bm/button-state item :structure :mine)) "a different mode is live")))

(deftest growing-waits-for-planting-though-it-is-no-building
  (let [w     (world/initial-world {:width 8 :height 8})
        field (fn [w] (first (filter #(= :growing-zone (:id %))
                                     (bm/with-locks w (bm/item-column-rects :zone)))))]
    (is (:locked (field w)))
    (is (re-find #"Planting" (:tooltip (field w))))
    (is (not (:locked (field (assoc-in w [:research :done] #{:planting})))))
    (is (not-any? :locked (remove #(= :growing-zone (:id %)) (bm/with-locks w (bm/item-column-rects :zone)))))))

(deftest a-pane-beside-the-open-menu-covers-none-of-it
  (let [[px py] (bm/pane-corner true)]
    (doseq [{[x y w h] :rect} (concat (bm/category-row-rects)
                                      (mapcat #(bm/item-column-rects (:id %)) bm/categories))]
      (is (or (<= (+ x w) px) (<= (+ y h) py))))))

(deftest a-locked-building-is-greyed-out-and-says-what-to-research
  (let [w     (world/initial-world {:width 8 :height 8})
        specs (fn [w cat] (into {} (map (juxt :id identity)) (bm/with-locks w (bm/item-column-rects cat))))
        wall  (:wall (specs w :structure))]
    (is (= :stonework (:locked wall)))
    (is (= "Stone Wall: research Stonework first" (:tooltip wall)))
    (is (= :disabled (bm/button-state wall :structure :build)) "even if its tool is armed")
    (is (= #{:wall} (set (keep #(when (:locked %) (:id %)) (vals (specs w :structure))))))
    (is (= #{:bed} (set (keep #(when (:locked %) (:id %)) (vals (specs w :furniture))))))
    (is (not-any? :locked (vals (specs w :orders))))
    (testing "and opens up once it is learned"
      (let [wall (:wall (specs (research/finish w :stonework) :structure))]
        (is (= "Stone Wall" (:tooltip wall)))
        (is (= :active (bm/button-state wall :structure :build)))))))

(deftest every-building-is-on-the-menu-under-its-own-id
  (let [buildable (set (filter #(let [t (defs/thing %)] (and (= :building (:kind t)) (:cost t) (not (:found-only? t))))
                               (defs/ids :thing)))
        on-menu   (set (map :id (mapcat :items bm/categories)))]
    (is (empty? (set/difference buildable on-menu)))
    (doseq [{:keys [id mode]} (mapcat :items bm/categories)]
      (is (some? (tools/tool mode)) (str id " arms a real tool"))
      (when (buildable id)
        (is (= id (:builds (tools/tool mode))) "and the tool builds what the button says")))))

(deftest the-hud-status-offset-still-tracks-the-category-row
  (testing "sim.ui.hud offsets its status text past this width; it stays derived,
            so a geometry change (icon squares, when the art lands) carries over"
    (is (= (+ 8 (* (count bm/categories) (+ 92 4))) (bm/category-row-width)))
    (let [[x _ w _] (:rect (last (bm/category-row-rects)))]
      (is (<= (+ (long x) (long w)) (bm/category-row-width))
          "the row never extends past the width the HUD is told about"))))
