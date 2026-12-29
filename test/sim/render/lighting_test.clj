(ns sim.render.lighting-test
  "What the graphics card is told about the dim, the lights and the bodies."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity          :as entity]
   [sim.gloom           :as gloom]
   [sim.render.crowd      :as crowd]
   [sim.render.lighting :as lighting]
   [sim.roof            :as roof]
   [sim.simulation]
   [sim.tile            :as tile]
   [sim.world           :as world]))

(defn- hill
  "Rock under a mountain from column 10 on, with a tunnel along row 10 up to column 20."
  [& entities]
  (let [w    (world/initial-world {:width 24 :height 20})
        rock (reduce (fn [w [x y]] (-> w (update :grid tile/set-tile x y :stone) (update :roof-grid roof/set-roof x y :thick)))
                     w (for [x (range 10 24) y (range 20)] [x y]))]
    (reduce entity/add-entity
            (reduce (fn [w x] (update w :grid tile/set-tile x 10 :rough-stone)) rock (range 10 21))
            entities)))

(defn- inside-at
  "[unknown known] of cell (x, y)."
  [w x y]
  (let [{:keys [unknown known]} (lighting/inside-of-cells w)
        i (+ (* 24 (long y)) (long x))]
    [(double (aget ^floats unknown i)) (double (aget ^floats known i))]))

(deftest a-cave-is-black-until-somebody-has-been-there
  (let [w     (hill)
        after (assoc-in w [:gloom :seen] #{(+ (* 24 10) 16)})]
    (is (= [0.0 0.0] (inside-at w 5 5)))
    (is (apply < 0.0 (map #(first (inside-at w % 10)) [10 11 16])))
    (is (= [1.0 0.0] (inside-at w 16 10) (inside-at w 23 2))
        "nothing at all to be seen, no more than of the solid rock, or it would show in that")
    (is (= [0.0 1.0] (inside-at after 16 10)) "and then it is painted as what is known")
    (testing "and the picture of it is made anew when more was seen"
      (is (not-every? true? (map identical? (lighting/made-from w) (lighting/made-from after)))))
    (testing "sampled at every half cell"
      (let [{:keys [width height unknown known]} (lighting/dim-map w)
            at (fn [samples x y] (bit-and 255 (aget ^bytes samples (+ (* 49 (long y)) (long x)))))]
        (is (= [49 41] [width height]))
        (is (= [255 0] [(at unknown 33 21) (at known 33 21)]))
        (is (= [0 0] [(at unknown 5 21) (at known 5 21)]))))
    (testing "what is open, known and unknown is never more than all there is"
      (let [{:keys [unknown known]} (lighting/dim-map after)]
        (is (every? #(<= (long %) 255)
                    (map #(+ (bit-and 255 (long %1)) (bit-and 255 (long %2))) unknown known)))))
    (testing "the little map has it as black"
      (let [veil (fn [w] (double (aget ^floats (:veil (lighting/dim-map w)) (+ (* 24 10) 16))))]
        (is (= 1.0 (veil w)))
        (is (< 0.0 (veil after) 0.6))))))

(deftest a-carried-light-goes-with-its-carrier-and-they-throw-no-shadow-in-it
  (let [w       (reduce entity/add-entity (assoc (world/initial-world {:width 24 :height 20}) :clock 22500)
                        [(assoc (entity/make-pawn "Ana" [6 5]) :torch {:lit? true}
                                :move {:from [5 5] :to [6 5] :elapsed 1 :cost 2})
                         (entity/make-pawn "Bo" [8 5])])
        [torch] (lighting/lights w [0 0 23 19] 0 10)
        bodies  (lighting/bodies (crowd/all (crowd/of w)))]
    (is (= [6.0 5.5] (:at torch)) "half way between two cells")
    (is (= 2 (count bodies)))
    (is (= [8.5] (map first (lighting/near bodies torch))))
    (is (= 2 (count (lighting/near bodies (dissoc torch :carrier)))) "in the light of a fire both do")
    (testing "whoever lies down throws none"
      (is (= [] (lighting/bodies (crowd/all (crowd/of (entity/add-entity (world/initial-world {:width 24 :height 20})
                                                                          (assoc (entity/make-pawn "Cy" [3 3]) :job {:type :sleep :phase :asleep}))))))))))

(deftest no-more-lights-than-there-is-room-for
  (let [w (reduce entity/add-entity (world/initial-world {:width 24 :height 20})
                  (for [x (range 2 20 2)] (entity/make-built :campfire [x 10])))]
    (is (= [[10 10] [12 10] [14 10]]
           (sort (map (fn [{[x y] :at}] [(long x) (long y)]) (lighting/lights w [2 0 23 19] 0 3))))
        "those nearest to the middle of the picture")
    (is (= (lighting/lights w [0 0 23 19] 500 20) (lighting/lights w [0 0 23 19] 500 20))
        "and they burn by the world's own time")))

(deftest who-makes-something-out-in-the-dark
  (let [w    (hill (entity/make-pawn "Ana" [16 10]) (entity/make-pawn "Bo" [3 3])
                   (assoc (entity/make-pawn "Mo" [17 10]) :faction :someone)
                   (assoc (entity/make-pawn "Cy" [18 10]) :job {:type :sleep :phase :asleep}))
        lit  (hill (assoc (entity/make-pawn "Di" [19 10]) :torch {:lit? true :held? true}))
        eyes (lighting/eyes w (crowd/all (crowd/of w)) 10)]
    (is (= [[16.5 10.5]] (map :at eyes))
        "not who is in the open, not a stranger, not who is asleep")
    (is (= [] (lighting/eyes lit (crowd/all (crowd/of lit)) 10)) "with a torch one sees by that")
    (is (< (gloom/eyesight (first (entity/pawns w))) (:radius (first eyes))) "fading out past what they see")
    (is (= [] (lighting/eyes w (crowd/all (crowd/of w)) 0)))
    (is (= ["Mo"] (map :name (filter #(gloom/out-of-sight? w %) (entity/pawns w)))) "ours are never lost")))
