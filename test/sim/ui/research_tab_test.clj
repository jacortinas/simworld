(ns sim.ui.research-tab-test
  "The Research tab's pure half: what each card says, and where it sits."
  (:require
   [clojure.string      :as str]
   [clojure.test        :refer [deftest is testing]]
   [sim.defs            :as defs]
   [sim.entity          :as entity]
   [sim.research        :as research]
   [sim.text            :as text]
   [sim.ui.layout       :as layout]
   [sim.ui.old-panel        :as panel]
   [sim.ui.research-tab :as tab]
   [sim.world           :as world]))

(defn- base [] (world/initial-world {:width 8 :height 8}))
(defn- text [card] (str/join "\n" (map #(or (:s %) (:label %)) (:rows card))))
(defn- says? [card s] (str/includes? (text card) s))

(deftest a-card-tells-the-player-what-to-expect
  (let [w (base) c (tab/card w :stonework)]
    (is (= :ready (:status c)))
    (is (says? c "Stonework"))
    (is (says? c "Click to research"))
    (is (says? c "Opens: Stone wall"))
    (is (says? c "Dig out 20 rock (0 so far): 30% less work"))
    (is (says? c "0 / 12,000")))
  (testing "progress, an idea in hand, and the cheaper cost"
    (let [w (-> (base)
                (entity/add-entity (entity/make-pawn "Mira" [1 1]))
                (research/choose :stonework)
                (assoc-in [:research :points :stonework] 2100.0)
                (assoc-in [:research :ideas :stonework] {:by "Mira" :pawn 1}))
          c (tab/card w :stonework)]
      (is (= :active (:status c)))
      (is (says? c "Click to stop"))
      (is (says? c "Mira had an idea: 30% less work"))
      (is (says? c "2,100 / 8,400"))
      (is (= 0.25 (:frac (last (:rows c)))))))
  (testing "more points than an idea leaves to do still reads as full, not over"
    (let [c (tab/card (-> (base) (assoc-in [:research :points :stonework] 9000.0)
                          (assoc-in [:research :ideas :stonework] {:by "Mira" :pawn 1}))
                      :stonework)]
      (is (says? c "8,400 / 8,400"))
      (is (= 1.0 (:frac (last (:rows c)))))))
  (testing "done"
    (let [c (tab/card (research/finish (base) :stonework) :stonework)]
      (is (= :done (:status c)))
      (is (says? c "Done"))
      (is (not-any? #(= :progress (:type %)) (:rows c))))))

(deftest a-node-out-of-reach-names-what-it-needs
  (with-redefs [defs/research {:a {:label "Alpha" :points 10 :unlocks [:wall]}
                               :b {:label "Beta" :points 10 :unlocks [:bed] :requires [:a]}}]
    (let [c (tab/card (base) :b)]
      (is (= :locked (:status c)))
      (is (says? c "Needs Alpha first")))))

(deftest every-node-has-a-card-under-its-tier
  (let [ts (tab/tiers (base))]
    (is (= "Camp: Do we live through the week?" (:title (first ts))))
    (is (= (set (defs/ids :research)) (set (map :node (mapcat :cards ts)))))))

(deftest a-missing-bench-is-pointed-out
  (is (str/includes? (tab/footnote (base)) "no research bench"))
  (is (some? (tab/footnote (entity/add-entity (base) (entity/make-blueprint :research-bench [2 2]))))
      "a plan is not a bench")
  (is (nil? (tab/footnote (entity/add-entity (base) (entity/make-built :research-bench [2 2]))))))

(defn- overlap? [[ax ay aw ah] [bx by bw bh]]
  (and (< ax (+ bx bw)) (< bx (+ ax aw)) (< ay (+ by bh)) (< by (+ ay ah))))

(deftest the-pane-holds-everything-without-overlap
  (doseq [sizes [[2] [1] [5 3] [6 6 1]]]
    (let [node-lists (map-indexed (fn [t n] (mapv #(keyword (str "n" t "-" %)) (range n))) sizes)
          {:keys [pane titles cards foot]} (tab/layout 1600 1000 node-lists)
          rects (concat titles (map :rect cards) [foot])
          [ix iy iw ih] (panel/content-rect pane true)]
      (is (= (apply + sizes) (count cards)))
      (is (= (count sizes) (count titles)))
      (is (>= (second pane) layout/hud-bar-h) "clear of the bar")
      (doseq [[x y w h] rects]
        (is (and (<= ix x) (<= iy y) (<= (+ x w) (+ ix iw)) (<= (+ y h) (+ iy ih)))
            (str sizes " inside the pane")))
      (is (empty? (for [[i a] (map-indexed vector rects) [j b] (map-indexed vector rects)
                        :when (and (< i j) (overlap? a b))]
                    [a b]))
          (str sizes)))))

(deftest no-card-says-more-than-it-has-room-for
  (let [ideas (into {} (map (fn [n] [n {:by "Hassan Greaves" :pawn 1}])) (research/nodes))
        [_ _ w h] (panel/content-rect (:rect (first (:cards (tab/layout 800 600 [[:a]])))) false)]
    (doseq [world [(base) (assoc-in (base) [:research :ideas] ideas)]
            card  (mapcat :cards (tab/tiers world))
            :let  [rows (tab/lines (:rows card))]]
      (is (<= (* 18 (count rows)) h) (str (:node card) " is not too high"))
      (is (every? #(<= (text/width %) (- w 4)) (keep :s rows)) (str (:node card) " is not too wide")))))
