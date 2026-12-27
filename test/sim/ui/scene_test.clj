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
