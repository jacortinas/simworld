(ns sim.render.contact-test
  "Where the ground is darker beside what stands on it."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.render.contact :as contact]
   [sim.simulation]
   [sim.tile           :as tile]
   [sim.world          :as world]))

(defn- field [& entities]
  (reduce entity/add-entity (world/initial-world {:width 12 :height 10}) entities))

(defn- at [w k x y] (bit-and 255 (aget ^bytes (k (contact/cover w)) (+ (long x) (* 12 (long y))))))

(deftest walls-and-doors-darken-the-ground-beside-them
  (let [w (field (entity/make-built :wall [3 3]) (entity/make-built :door [4 3]) (entity/make-built :wood-wall [5 3])
                 (entity/make-built :bed [8 3]) (assoc (entity/make-built :wall [3 6]) :state :blueprint))]
    (is (= [255 255] [(at w :solid 3 3) (at w :solid 5 3)]))
    (is (< 0 (at w :solid 4 3) 255) "a door less than a wall")
    (is (= [0 0 0] [(at w :solid 8 3) (at w :solid 3 6) (at w :solid 1 1)]) "a bed is no wall, nor is a plan of one")
    (is (= 255 (at w :takes 1 1)))))

(deftest rock-has-its-own-edge
  (let [w (update (field) :grid tile/set-tile 9 1 :stone)]
    (is (= [0 255] [(at w :solid 9 1) (at w :takes 9 1)]) "it darkens nothing, but a wall does darken it")))

(deftest a-vault-that-nobody-has-seen-does-not-show
  (let [rock  (for [x (range 7 12) y (range 0 6)] [x y :stone])
        vault [[9 2 :vault-wall] [9 3 :vault-wall]]
        w     (reduce (fn [w [x y t]] (update w :grid tile/set-tile x y t)) (field) (concat rock vault))
        found (update w :grid tile/set-tile 8 2 :rough-stone)
        found (update found :grid tile/set-tile 7 2 :rough-stone)]
    (is (= [0 0] [(at w :solid 9 2) (at w :takes 9 2)]))
    (is (= 255 (at found :solid 9 2)) "and does once somebody has dug up to it")))

(deftest only-furniture-gets-a-box
  (is (every? #(contact/box? (entity/make-built % [2 2])) [:bed :research-bench :old-crate :casket]))
  (is (not-any? #(contact/box? (entity/make-built % [2 2])) [:wall :old-wall :door :campfire :torch]))
  (is (not (contact/box? (entity/make-pawn "Ana" [2 2]))))
  (testing "whatever can be built and is no wall, door or fire, without a word in its def"
    (is (every? (fn [id]
                  (let [b (entity/make-built id [2 2])]
                    (or (contact/box? b) (:portal? b) (:blocks-path? b) (:flame? (:light (defs/thing id))))))
                (filter #(= :building (:kind (defs/thing %))) (defs/ids :thing))))))

(deftest the-shadow-of-furniture-fits-it
  (let [ts      32
        bed     (entity/make-built :bed [4 3])
        patches (contact/patches bed nil ts 10)
        x0      (apply min (map first patches))
        x1      (apply max (map (fn [[x _ w]] (+ (double x) (double w))) patches))
        y0      (apply min (map second patches))
        y1      (apply max (map (fn [[_ y _ h]] (+ (double y) (double h))) patches))]
    (is (= 9 (count patches)))
    (is (every? (fn [[_ _ w h]] (and (pos? (double w)) (pos? (double h)))) patches))
    (testing "round the cells it stands on and one reach further: column 4, rows 3 and 4 of 10"
      (let [r (* ts (double contact/box-reach))]
        (is (every? (fn [[want is]] (< (Math/abs (- (double want) (double is))) 1e-6))
                    [[(- (* 4 ts) r) x0] [(+ (* 5 ts) r) x1] [(- (* 5 ts) r) y0] [(+ (* 7 ts) r) y1]]))))
    (testing "no bigger than what is drawn"
      (let [[[x y]] (contact/patches bed [0.25 0.0 0.75 0.5] ts 10)]
        (is (= [(+ (* 4.25 ts) (* -1 ts (double contact/box-reach))) (- (* 6.0 ts) (* ts (double contact/box-reach)))] [x y])
            "a picture that leaves its lower half empty")))
    (testing "and no gap between the nine"
      (is (< (Math/abs (- (* (- x1 x0) (- y1 y0)) (double (reduce + (map (fn [[_ _ w h]] (* (double w) (double h))) patches))))) 1e-6)))))

(deftest soft-at-the-rim
  (is (= 0.0 (contact/softness 0.0 1.0) (contact/softness 1.0 0.0)))
  (is (= 1.0 (contact/softness 0.5 1.0) (contact/softness 1.0 1.0)) "as dark at the edge as anywhere")
  (is (= 0.5 (contact/softness 0.5 0.5)) "a corner that sticks out is lighter")
  (is (<= contact/wall-reach 0.5) "the shader asks no further than the next cell"))

(deftest the-drawn-part-of-a-picture
  (is (= [0.25 0.5 0.75 1.0] (contact/drawn 4 4 (fn [x y] (if (and (<= 1 x 2) (<= 2 y)) 255 40)))))
  (is (nil? (contact/drawn 4 4 (constantly 0)))))
