(ns sim.ui.scene-test
  "Which panes are made again in a frame, and which wait for the next."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.scene :as scene]))

(deftest a-new-look-at-the-world-is-spread-over-frames
  (let [made    (atom [])
        entry   (fn [id] {:id id :pane (fn [{:keys [world]}] (swap! made conj id) {:id id :saw (:n world)})})
        entries (mapv entry [:a :b :c])
        step    (fn [kept frame time?]
                  (reset! made [])
                  (let [now (scene/caught-up kept entries frame time?)]
                    [(:kept now) (:behind? now) @made]))
        saw     (fn [kept] (mapv #(:saw (first (second (kept %)))) [:a :b :c]))
        w1 {:n 1} w2 {:n 2}
        never (constantly false) always (constantly true)
        [kept behind? ids] (step {} {:world w1 :ui 1} never)]
    (testing "what was never made cannot wait"
      (is (= [false [:a :b :c]] [behind? ids])))
    (testing "nothing new, nothing made"
      (is (= [false []] (rest (step kept {:world w1 :ui 1} always)))))
    (testing "a newer world: one a frame at least, the others show what they did"
      (let [[k behind? ids] (step kept {:world w2 :ui 1} never)]
        (is (= [true [:a] [2 1 1]] [behind? ids (saw k)]))
        (let [[k behind? ids] (step k {:world w2 :ui 1} never)]
          (is (= [true [:b] [2 2 1]] [behind? ids (saw k)]))
          (is (= [false [:c]] (rest (step k {:world w2 :ui 1} never)))))))
    (testing "all of them if there is time"
      (is (= [false [:a :b :c]] (rest (step kept {:world w2 :ui 1} always)))))
    (testing "what the player did is seen at once"
      (is (= [false [:a :b :c]] (rest (step kept {:world w2 :ui 2} never)))))))

(deftest what-takes-long-is-asked-before-a-world-is-shown
  (let [ask     @#'scene/asked-ahead
        go      (promise) asked (atom [])
        entries [{:id :a} {:id :b :ahead (fn [world] (swap! asked conj world) @go)}]
        old {:n 1} new {:n 2} newer {:n 3}
        s       {:seen {:world old :ms 0} :behind? false}]
    (testing "too soon for another look, or the panes are not through with the last one"
      (is (= [s old] (ask s entries new 50 false)))
      (is (= old (second (ask (assoc s :behind? true) entries new 150 false)))))
    (testing "asked for, and the old one shown until the answer is there"
      (let [[s shown] (ask s entries new 150 false)]
        (is (= [new old] [(:world (:coming s)) shown]))
        (is (= old (second (ask s entries newer 160 false))) "not yet")
        (is (= new (second (ask s entries newer 900 false))) "but nobody waits for ever")
        (deliver go true)
        (is (true? (deref (:done (:coming s)) 5000 :never)))
        (is (= [new] @asked))
        (let [[s shown] (ask s entries newer 170 false)]
          (is (= [nil new] [(:coming s) shown]) "that one, and not one nobody has asked about"))))
    (testing "at once when paused or clicked"
      (is (= [s new] (ask s entries new 50 true))))))
