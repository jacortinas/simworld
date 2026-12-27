(ns sim.body-test
  "Where a person's drawn body is, and who is under the mouse (sim.render.body)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.art.person  :as person]
   [sim.entity      :as entity]
   [sim.look        :as look]
   [sim.pawngen     :as pawngen]
   [sim.render.body :as body]
   [sim.rng         :as rng]
   [sim.world       :as world])
  (:import (java.awt.image BufferedImage)))

(defn- drawn-pixels
  "[x y] of every pixel of `im`, one to a unit, that is really there."
  [^BufferedImage im]
  (for [y (range (.getHeight im)) x (range (.getWidth im))
        :when (< 100 (bit-and 255 (unsigned-bit-shift-right (.getRGB im x y) 24)))]
    [x y]))

(deftest the-body-box-fits-whoever-is-drawn
  (let [[bx by bw bh] person/body-box
        sides   [bx by (+ bx bw) (+ by bh)]
        outside (fn [[x y]] (not (and (<= bx x (+ bx bw -1)) (<= by y (+ by bh -1)))))]
    (doseq [i      (range 40)
            facing [:south :east :north :asleep]
            :let   [look (look/of (first (pawngen/pawn (rng/derive-seed 4242 i) [0 0])))
                    im   (person/image look facing 1.0)
                    px   (drawn-pixels im)
                    xs   (map first px)
                    ys   (map second px)
                    own  [(reduce min xs) (reduce min ys) (inc (reduce max xs)) (inc (reduce max ys))]]]
      (is (= [person/width person/height] [(.getWidth ^BufferedImage im) (.getHeight ^BufferedImage im)]))
      (is (< (/ (count (filter outside px)) (count px)) 0.08) (str "too much sticks out of it: " look))
      (is (every? #(<= (abs %) 16) (map - own sides))
          (str "a side is more than a seventh of a tile off: " own " " look)))))

(defn- colony
  "A 10x10 world with `pawns` (maps with :id and :pos) in it."
  [& pawns]
  (reduce entity/add-entity (world/initial-world {:width 10 :height 10})
          (map #(merge {:kind :pawn :name "P"} %) pawns)))

(defn- near? [a b] (< (abs (- (double a) (double b))) 0.02))

(defn- at
  "[left right top bottom] of the body of pawn 1, in tiles, y down."
  [w]
  (let [[x y bw bh] (body/rect w (entity/entity w 1) 1.0 10)]
    [x (+ x bw) (- 10.0 (+ y bh)) (- 10.0 y)]))

(deftest a-body-is-slimmer-and-taller-than-its-cell
  (let [[left right top bottom] (at (colony {:id 1 :pos [4 5]}))]
    (is (near? 4.155 left))
    (is (near? 4.845 right) "in the middle of the cell")
    (is (near? 4.86 top) "the head reaches into the cell above")
    (is (near? 5.97 bottom) "and the feet stand near the bottom")))

(deftest a-walker-is-hit-where-they-are-drawn
  (let [w     (colony {:id 1 :pos [5 5] :move {:from [4 5] :to [5 5] :elapsed 1 :cost 10}})
        ids   (fn [point] (map :id (body/under w point 0.0)))]
    (is (= [1] (ids [4.6 5.5])) "they have hardly left the last cell")
    (is (empty? (ids [5.6 5.5])) "although the map has them in the next one")))

(deftest a-near-miss-counts-within-the-slack
  (let [w (colony {:id 1 :pos [4 5]})]
    (is (empty? (body/under w [4.95 5.5] 0.0)))
    (is (= [1] (map :id (body/under w [4.95 5.5] 0.125))))
    (is (empty? (body/under w [4.99 4.76] 0.125)) "round the corner it is measured straight")))

(deftest where-people-overlap-the-nearer-one-is-first
  (let [w (colony {:id 1 :pos [4 5]} {:id 2 :pos [4 4]})]
    (is (= [2 1] (map :id (body/under w [4.5 4.90] 0.0))) "feet of the one behind, hair of the one in front")
    (is (= [1] (map :id (body/under w [4.5 5.4] 0.0))))
    (testing "who is under the mouse comes before who is only close to it"
      (is (= [2 1] (map :id (body/under w [4.5 4.80] 0.1)))))))

(deftest the-lying-are-hit-across-their-cell
  (let [w (colony {:id 1 :pos [4 5] :job {:type :sleep :phase :asleep}})
        [left right top bottom] (at w)]
    (is (= :lying (body/pose w (entity/entity w 1))))
    (is (near? 1.11 (- right left)) "as long as they are tall")
    (is (near? 0.69 (- bottom top)))
    (is (near? 4.05 left) "the head to the left, the feet to the right")
    (is (< 5.0 top bottom 6.0))))

(deftest a-sleeper-is-hit-on-the-pillow
  (let [w (-> (colony {:id 1 :pos [4 5] :job {:type :sleep :phase :asleep :bed-id 7}})
              (entity/add-entity {:id 7 :kind :building :def :bed :state :built :pos [4 5] :size [1 2]}))
        [_ _ top bottom] (at w)]
    (is (= :tucked-in (body/pose w (entity/entity w 1))))
    (is (< 5.0 top 5.2) "the head at the top of the bed")
    (is (< 6.0 bottom 6.3) "and nobody at its foot, where the bed itself can be clicked on")))

(deftest somebody-carried-is-hit-in-the-arms-of-their-carrier
  (let [w (colony {:id 1 :pos [1 1] :carried-by 2} {:id 2 :pos [7 7] :carrying 1})]
    (is (= :lying (body/pose w (entity/entity w 1))))
    (is (= #{1 2} (set (map :id (body/under w [7.5 7.5] 0.0)))))
    (is (empty? (body/under w [1.5 1.5] 0.0)))))
