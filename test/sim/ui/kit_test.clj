(ns sim.ui.kit-test
  "The parts of the interface: where they lie, and what lies where the mouse is."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.art.signs   :as signs]
   [sim.ui.kit      :as kit]
   [sim.ui.measure  :as measure]
   [sim.ui.scene    :as scene])
  (:import (java.awt.image BufferedImage)))

(defn- texts [parts] (mapv :s (filter #(= :text (:part %)) parts)))

(deftest nothing-ends-between-two-pixels
  (is (= [100 100 100] (kit/split 300 3)))
  (is (= 208 (reduce + (kit/split 208 5))))
  (is (every? #(zero? (rem % 4)) (kit/split 208 5)))
  (is (= [4 4 8] (mapv kit/grid [1 4 5]))))

(deftest a-button-says-why-it-cannot-be-pressed
  (let [hit  (fn [parts] (first (filter #(= :press (:part %)) parts)))
        done (atom 0)
        f    #(swap! done inc)]
    ((:do (hit (kit/button [0 0 100 28] "Build" {:do f}))))
    (is (= 1 @done))
    (is (nil? (hit (kit/button [0 0 100 28] "Build" {:do f :cannot? true}))))
    (let [p (hit (kit/button [0 0 100 28] "Build" {:do f :cannot? true :tip "No wood"}))]
      (is (= ["No wood" nil] ((juxt :tip :do) p)) "it can be asked, and does nothing"))))

(deftest running-text-breaks-between-words
  (let [{:keys [h parts]} (kit/flow [0 0 100] ["It costs " {:s "a lot" :bold? true} " of wood and stone, every day.\nYes."])]
    (is (= 0 (rem h 20)))
    (is (< 60 h))
    (is (= "Yes." (last (texts parts))))
    (is (every? (fn [{[x _ w _] :rect}] (<= (+ x w) 101)) parts))
    (testing "what stands together is one piece"
      (is (= ["one two three"] (texts (:parts (kit/flow [0 0 300] ["one two three"]))))))))

(deftest a-word-explains-itself
  (let [{:keys [parts]} (kit/flow [0 0 300] ["Get " {:s "a bed" :say "To sleep in."} "."])
        e (first (filter #(= :explain (:part %)) parts))]
    (is (= "To sleep in." (:say e)))
    (is (:under? (first (filter #(= "a bed" (:s %)) parts))))))

(deftest what-does-not-fit-is-scrolled
  (let [parts (kit/row [0 0 100 24] "a" 1)]
    (is (= parts (kit/scroll :x [0 0 100 24] 24 parts)) "and what fits is not")
    (is (= [:scroll] (map :part (kit/scroll :x [0 0 100 20] 24 parts))))))

(deftest every-part-is-in-its-place
  (let [pane (fn [parts] [(kit/pane :p [0 0 400 228] parts)])
        ok   [(kit/tabs [0 0 400] [{:label "Skills" :on? true} {:label "Mood"}] {:fold {:open? true}})
              (kit/button [12 40 100 28] "Build" {:sign :build})
              (kit/choice [120 40 200 28] [{:label "One" :on? true} {:label "Two"} {:label "Three" :cannot? true}])
              (kit/tick [12 72 120 24] "Sow" true identity)
              (kit/row [12 100 200 20] "Slept outside" "-4" {:say "x"})
              (kit/meter [220 100 160] "Mood" 0.4 :calm {:mark 0.35 :value "40"})
              (kit/tile [12 128 88 88] :item/wood "Wall" [{:graphic :item/wood :s "5"}] {})
              (kit/tile [104 128 88 88] :item/wood "Bed" nil {:locked? true})
              (kit/cell [200 128 40 28] 1 12 identity)
              (kit/notice [200 160 180 28] :warn :alert "Low food")
              (kit/key-cap [200 192] "N")]]
    (is (= [] (measure/faults [1000 600] (pane (apply concat ok)))))
    (testing "and the test would see it if not"
      (doseq [[fault parts] {"outside"         (kit/button [350 40 100 28] "Build" {})
                             "no whole pixels" (kit/button [13 40 100 28] "Build" {})
                             "text on text"    (concat (kit/row [12 40 100 20] "one" "") (kit/row [12 52 100 20] "two" ""))
                             "press on press"  (concat (kit/button [12 40 100 28] "" {}) (kit/button [100 40 100 28] "" {}))
                             "cut"             [(kit/text [12 40 40 20] "far too long for this")]}]
        (is (some #(re-find (re-pattern fault) %) (measure/faults [1000 600] (pane parts))) fault))
      (is (seq (measure/faults [300 600] (pane nil))) "a pane that leaves the room")
      (is (seq (measure/faults [1000 600] [(kit/pane :a [0 0 40 40] nil) (kit/pane :b [36 0 40 40] nil)]))
          "a pane on a pane"))))

(deftest an-explanation-never-covers-what-it-explains
  (doseq [[room _] measure/rooms
          by [[8 300 480 228] [8 8 176 200] [(- (first room) 216) 212 208 200] [200 (- (second room) 40) 400 40]]
          over? [true false]]
    (let [anchor [(+ (first by) 20) (+ (second by) 8) 80 20]
          {:keys [rect] :as p} (kit/tip :t room {:title "Free bed" :lines [["Two beds, three people. " {:s "Build one" :do identity}]]}
                                        anchor by [by] over?)]
      (is (= [] (measure/faults room [p])))
      (is (not (kit/meet? rect anchor)) [room by]))))

;; --- what is under the mouse -------------------------------------------------

(deftest the-topmost-is-hit
  (let [a (kit/pane :a [0 0 100 100] nil) b (kit/pane :b [50 50 100 100] nil)]
    (is (= [:a :b :b nil] (map #(:id (scene/under [a b] %)) [[10 10] [60 60] [120 120] [200 10]])))
    (testing "beside a question there is nothing else"
      (is (nil? (scene/under [a (assoc b :modal? true)] [10 10])))
      (is (= :b (:id (scene/under [a (assoc b :modal? true)] [60 60])))))))

(deftest what-is-scrolled-is-hit-where-it-is-seen
  (let [rows   (mapcat (fn [i] [(kit/press [0 (* 24 i) 80 24] nil {:tip i})]) (range 10))
        parts  (kit/scroll :s [0 0 100 48] 240 rows)
        at     (fn [y off] (scene/hit parts [10 y] {:s off} #(= :press (:part %))))]
    (is (= [0 1 nil] [(:tip (at 10 0)) (:tip (at 30 0)) (:tip (at 60 0))]))
    (is (= 3 (:tip (at 10 72))))
    (is (= [0.0 0.0 80 24] (:rect (at 10 72))) "where it is on the screen")
    (is (= 8 (:tip (at 10 9999))) "never further than there is")))

(deftest an-explanation-waits-and-stays-while-one-goes-over-to-it
  (let [pane  (kit/pane :p [0 300 200 100]
                        (kit/row [12 312 160 20] "Hungry" "-6" {:say {:lines [["See " {:s "food" :say "Meals."}]]}}))
        room  [1000 600]
        want  (fn [open point] (scene/wanted-tips [pane] open (scene/tip-panes room open) point {}))
        over  (want [] [20 320])
        s0    {:open [] :want [] :since 0}
        s1    (scene/next-tips s0 over 100)
        s2    (scene/next-tips s1 over 200)
        s3    (scene/next-tips s2 over 500)]
    (is (= [0 0 1] (map (comp count :open) [s1 s2 s3])) "after a moment at rest")
    (let [[tip]  (scene/tip-panes room (:open s3))
          word   (:rect (first (filter #(= :explain (:part %)) (:parts tip))))
          onto   (want (:open s3) [(+ 2 (first word)) (+ 2 (second word))])
          away   (want (:open s3) [900 20])]
      (is (= 2 (count onto)) "a word in it explains itself")
      (is (= [] away))
      (is (= 1 (count (:open (scene/next-tips (scene/next-tips s3 away 600) away 800)))) "it is not gone at once")
      (is (= 0 (count (:open (scene/next-tips (scene/next-tips s3 away 600) away 1200)))))
      (let [[a b] (scene/tip-panes room onto)]
        (is (not (kit/meet? (:rect a) (:rect b))))))))

(deftest every-sign-can-be-drawn
  (doseq [id signs/all, px [12 16 20 24 48]]
    (let [^BufferedImage i (signs/image id px)]
      (is (= px (.getWidth i)))
      (is (pos? (count (filter #(not (zero? (bit-shift-right (bit-and (long %) 0xffffffff) 24)))
                               (.getRGB i 0 0 px px nil 0 px)))) id))))
