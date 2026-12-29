(ns sim.gloom-test
  "How dark it is inside a mountain, and what is known of what lies there."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.command    :as command]
   [sim.entity     :as entity]
   [sim.gloom      :as gloom]
   [sim.roof       :as roof]
   [sim.simulation]
   [sim.tile       :as tile]
   [sim.world      :as world]
   [sim.zone       :as zone]))

(defn- hill
  "A map of rock from column 10 on, under a mountain, with a tunnel along row 10 up to column 20.
   The colony is on the left."
  [& entities]
  (let [w    (world/initial-world {:width 24 :height 20})
        cave (fn [w x] (update w :grid tile/set-tile x 10 :rough-stone))
        rock (reduce (fn [w [x y]] (-> w (update :grid tile/set-tile x y :stone) (update :roof-grid roof/set-roof x y :thick)))
                     w (for [x (range 10 24) y (range 20)] [x y]))]
    (reduce entity/add-entity (reduce cave rock (range 10 21)) entities)))

(deftest daylight-reaches-a-few-steps-in
  (let [w (hill)]
    (is (= [0 1 2 3 4 4] (map #(gloom/level w % 10) [9 10 11 12 13 20])))
    (is (= [4 4] [(gloom/level w 16 9) (gloom/level w 21 10)]) "the walls of the tunnel are as dark as it is")
    (is (= 0 (gloom/level w 10 5)) "and the face of the mountain is not"))
  (testing "a house is no cave"
    (let [room (reduce #(update %1 :roof-grid roof/set-roof (first %2) (second %2) :thin)
                       (world/initial-world {:width 24 :height 20}) (for [x (range 3 9) y (range 3 9)] [x y]))]
      (is (= 0 (gloom/level room 6 6))))))

(defn- known-in-the-tunnel
  "The columns of the tunnel from 13 on that are known after one look about."
  [w]
  (let [w (gloom/look-about w nil)] (remove #(gloom/hidden? w [% 10]) (range 13 21))))

(deftest it-takes-one-of-ours-to-find-out
  (let [ana   (entity/make-pawn "Ana" [13 10])
        fire  (entity/make-built :campfire [18 10])
        torch {:lit? true :held? true :lit-until 0}
        mo    (assoc (entity/make-pawn "Mo" [18 10]) :faction :someone :torch torch)]
    (is (= [] (known-in-the-tunnel (hill fire))) "a light that nobody sees tells nobody anything")
    (is (= [] (known-in-the-tunnel (hill mo))) "nor does a stranger with a torch")
    (is (= [13 14 15 16] (known-in-the-tunnel (hill ana))) "without a light it is three cells")
    (is (= (range 13 21) (known-in-the-tunnel (hill ana fire)) (known-in-the-tunnel (hill ana mo)))
        "with one it is all that this shows, whoever's it is")
    (is (= [] (known-in-the-tunnel (hill (assoc ana :job {:type :sleep :phase :asleep}) fire))) "nobody sees in their sleep")
    (is (= [13] (filter #{13} (known-in-the-tunnel (hill (assoc ana :pos [9 10]) (assoc fire :pos [14 10])))))
        "they can stand outside and look in")
    (testing "a wall in between hides it"
      (let [shut (fn [w] (update w :grid tile/set-tile 16 10 :stone))]
        (is (= [13 14 15 16] (known-in-the-tunnel (shut (hill ana fire)))))))
    (testing "the walls are known with the floor, corners and all"
      (let [w (gloom/look-about (hill ana fire) nil)]
        (is (not-any? #(gloom/hidden? w %) [[13 9] [15 11] [21 10] [21 9] [21 11]]))))))

(deftest a-stranger-is-seen-by-light-or-from-close-by
  (let [mo  (assoc (entity/make-pawn "Mo" [16 10]) :faction :someone)
        out (fn [& entities]
              (let [w (assoc-in (apply hill mo entities) [:gloom :seen] (set (range (* 24 20))))]
                (gloom/out-of-sight? w (first (filter #(= "Mo" (:name %)) (entity/pawns w))))))]
    (is (out))
    (is (out (entity/make-pawn "Ana" [12 10])))
    (is (not (out (entity/make-pawn "Ana" [13 10]))) "near enough to make them out")
    (is (not (out (entity/make-built :campfire [18 10]))))
    (testing "but not in a place that nobody knows, whatever light they carry"
      (let [w (hill (assoc mo :torch {:lit? true :held? true}))]
        (is (gloom/out-of-sight? w (first (entity/pawns w))))))))

(deftest what-was-lit-is-remembered
  (let [w     (hill (entity/make-pawn "Ana" [9 10]) (entity/make-built :campfire [13 10]) (entity/make-item :wood [15 10]) (entity/make-item :wood [20 10]))
        after (gloom/look-about w nil)
        fire  (first (entity/buildings after))
        out   (entity/remove-entity after (:id fire))]
    (is (gloom/hidden? w [15 10]))
    (is (not (gloom/hidden? w [11 10])) "where the daylight reaches there is nothing to find out")
    (is (not (gloom/hidden? after [15 10])))
    (is (gloom/hidden? after [20 10]) "a light shows no more than two thirds of what it reaches")
    (is (identical? (get-in after [:gloom :seen])
                    (get-in (gloom/look-about after nil) [:gloom :seen]))
        "when a light shows nothing new the set stays the same object, or the dim map is drawn again")
    (testing "also when the fire is out: goods stay known, strangers do not"
      (is (not (gloom/hidden? out [15 10])))
      (let [stranger (assoc (entity/make-pawn "Mo" [15 10]) :faction :someone)]
        (is (gloom/out-of-sight? out stranger))
        (is (not (gloom/out-of-sight? after stranger)))
        (is (not (gloom/out-of-sight? out (dissoc stranger :faction))) "one's own are never lost")))))

(deftest no-tool-gives-away-what-is-in-the-dark
  (let [w     (reduce (fn [w [x y]] (roof/set-roof-in w x y :thick)) (world/initial-world {:width 15 :height 15})
                      (for [x (range 15) y (range 15)] [x y]))
        w     (reduce entity/add-entity w
                      [(assoc (entity/make-built :old-crate [7 7]) :holds {:goods {:wood 5}}) (entity/make-flora :tree [8 8] 1.0)])
        seen  (assoc-in w [:gloom :seen] (set (range (* 15 15))))
        drag  (fn [w] (-> w
                          (command/mark-containers [0 0] [14 14] true)
                          (command/mark-plants :chop [0 0] [14 14] true)))
        marks (fn [w] (count (filter #(or (:open? %) (:chop? %)) (vals (:entities w)))))]
    (is (= 0 (marks (drag w))))
    (is (= 2 (marks (drag seen))))
    (is (= [225 0] (map #(count (:mine-cells (command/mark-mine % [0 0] [14 14] true))) [w seen]))
        "an order to dig has no hole where the cave is")
    (is (= [false true] (map #(command/can-build? % [3 3]) [w seen])))
    (is (= [0 1] (map #(count (:zones (first (zone/paint % :stockpile [0 0] [4 4])))) [w seen])))
    (is (= [0 1] (map #(marks (command/take-down-span % [0 7] [14 7])) [w seen]))
        "nor does an order to take down what stands there")
    (testing "a right-click on the crate in the dark is an order to go there, not to open it"
      (let [pawn    (entity/make-pawn "Ana" [6 7])
            order   (fn [w] (let [w (entity/add-entity w pawn)
                                  id (:id (first (entity/pawns w)))]
                              (#'command/order-all w [id] [7 7])))
            ordered (fn [w] [(marks w) (get-in (first (entity/pawns w)) [:job :type])])]
        (is (= [0 :go-to] (ordered (order w))))
        (is (= [1 :open] (ordered (order seen))))))))
