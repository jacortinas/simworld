(ns sim.torches-test
  "Who lights a torch, when, and what the dark does to those who cannot."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.command    :as command]
   [sim.curve      :as curve]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.fog        :as fog]
   [sim.light      :as light]
   [sim.mood       :as mood]
   [sim.plug       :as plug]
   [sim.roof       :as roof]
   [sim.stats      :as stats]
   [sim.tile       :as tile]
   [sim.torches    :as torches]
   [sim.world      :as world]))

(def ^:private midnight 22500)

(defn- night [& entities]
  (reduce entity/add-entity (assoc (world/initial-world {:width 30 :height 30}) :clock midnight) entities))

(defn- pass
  "`n` ticks go by, in which nobody does anything but see to their torch."
  [w n]
  (nth (iterate #(torches/torch-system (update % :clock inc) nil) w) n))

(defn- ana [w] (first (filter #(= "Ana" (:name %)) (entity/pawns w))))

(deftest a-torch-is-lit-in-the-dark-and-put-out-in-the-light
  (let [w (pass (night (entity/make-pawn "Ana" [5 5])) 20)]
    (is (torches/holds-torch? (ana w)))
    (is (not (light/dark? w [7 5])) "it lights those round about too")
    (is (not (torches/holds-torch? (ana (pass (assoc w :clock 7500) 20)))) "nobody needs one by day"))
  (testing "not beside a fire, nor does one flicker on and off at the edge of its light"
    (let [w (pass (night (entity/make-pawn "Ana" [5 5]) (entity/make-built :campfire [6 5])) 20)]
      (is (not (torches/holds-torch? (ana w)))))))

(deftest it-takes-a-hand
  (let [free (pass (night (entity/make-pawn "Ana" [5 5])) 20)
        full (entity/update-entity free (:id (ana free)) assoc :carrying 99)]
    (is (not (torches/holds-torch? (ana full))) "whoever carries something has none left")
    (is (light/dark? full [5 5]))
    (testing "so they go slower, and whoever works with a torch is slower than by a lamp"
      (is (< (stats/stat-now full (ana full) :move-speed) (stats/stat-now free (ana free) :move-speed)))
      (is (= 0.9 (/ (double (stats/stat-now free (ana free) :work-speed-global))
                    (double (stats/stat (ana free) :work-speed-global))))))))

(deftest who-goes-down-drops-the-torch-they-held
  (let [fell (fn [torch more]
               (let [w (entity/add-entity (night (entity/make-built :bed [14 8])) (merge (entity/make-pawn "Bo" [5 5]) {:torch torch} more))]
                 (some #(some (comp #{:torch-fell} :type) (:events %))
                       (reductions (fn [w _] (torches/torch-system (update w :clock inc) nil)) w (range 40)))))
        down {:health [{:def :cut :part :left-leg :severity 28.0 :age 0 :tended? true} {:def :cut :part :right-leg :severity 28.0 :age 0 :tended? true}]}]
    (is (fell {:lit? true :held? true :lit-until 0} down))
    (is (not (fell {:lit? true :held? false :lit-until 0} down)) "one who slept, or had their hands full, held none")
    (is (not (fell {:lit? true :held? true :lit-until 0} {})))))

(defn- by-the-light
  "What the dark leaves of the speed of somebody at `pos`, going by all the lights there are."
  [w pos]
  (curve/at [[0.0 0.8] [light/dark-below 1.0]] (light/glow-at w pos)))

(deftest the-lights-are-not-asked-where-they-cannot-matter
  (let [factor  (:factor (plug/entry :stat :darkness))
        burning {:lit? true :lit-until 0}
        cells   (for [x (range 1 30 4) y [5 6 15]] [x y])
        people  (for [[x y :as c] cells]
                  (cond-> (entity/make-pawn "Ana" c)
                    (even? (quot x 4)) (assoc :torch burning)
                    (= 15 y)           (assoc :carrying 99)))      ; no hand for it
        w       (reduce entity/add-entity (night (entity/make-built :campfire [14 8])) people)
        w       (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (for [x (range 10 30) y (range 30)] [x y]))]
    (doseq [clock (range 0 30000 500)
            :let  [w (assoc w :clock clock)]
            pawn  (entity/pawns w)]
      (is (= (by-the-light w (:pos pawn)) (factor w pawn)) [clock (:pos pawn)])
      (when (torches/holds-torch? pawn)
        (is (<= light/dark-below (light/glow-at w (:pos pawn))))))
    (testing "by day under the open sky, and with a torch, nobody looks at a lamp"
      (let [asked (atom 0) glow-at light/glow-at]
        (with-redefs [light/glow-at (fn ^double [w c] (swap! asked inc) (glow-at w c))]
          (doseq [p (entity/pawns w) :when (torches/holds-torch? p)] (factor w p))
          (doseq [p (entity/pawns w) :when (< (first (:pos p)) 10)] (factor (assoc w :clock 7500) p))
          (is (zero? @asked))
          (doseq [p (entity/pawns w) :when (not (torches/holds-torch? p))] (factor w p))
          (is (pos? @asked)))))
    (testing "somebody shut in where nobody has seen the land is in the dark, torch or no torch"
      (let [w    (update w :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y (if (= [1 5] [x y]) :gravel :stone)))
                                                 g (for [x (range 4) y (range 3 8)] [x y]))))
            pawn (first (filter #(= [1 5] (:pos %)) (entity/pawns w)))]
        (is (torches/holds-torch? pawn))
        (is (fog/fogged? (:grid w) 1 5))
        (is (= 0.8 (by-the-light w [1 5]) (factor w pawn)))))))

(deftest nobody-likes-the-dark
  (let [w     (pass (night (assoc (entity/make-pawn "Ana" [5 5]) :carrying 99)) 200)
        minds? (fn [w] (some #(= :darkness (:id %)) (mood/active-thoughts w (ana w))))]
    (is (minds? w))
    (is (not (minds? (pass (night (assoc (entity/make-pawn "Ana" [5 5]) :carrying 99)) 60))) "not at once")
    (is (not (minds? (pass (night (entity/make-pawn "Ana" [5 5])) 200))) "nor with a torch")
    (is (not (minds? (pass (assoc w :clock 7500) 20))) "nor in daylight")))

(deftest the-torches-are-worked-out-again-only-for-who-changed
  (let [held   (fn [w] (set (keep #(when (torches/holds-torch? %) [(:id %) (:pos %)]) (entity/pawns w))))
        shown  (fn [w] (set (map (juxt :carrier :pos) (filter :carrier (light/lights w)))))
        w      (pass (night (entity/make-pawn "Ana" [5 5]) (entity/make-pawn "Bea" [20 20])) 20)
        bea    (first (remove #(= "Ana" (:name %)) (entity/pawns w)))
        moved  (entity/update-entity w (:id (ana w)) assoc :pos [6 5])
        full   (entity/update-entity moved (:id bea) assoc :carrying 99)
        gone   (entity/remove-entity full (:id (ana w)))
        joined (entity/add-entity gone (entity/make-pawn "Cid" [10 10]))]
    (is (= 2 (count (held w))))
    (doseq [w [w moved full gone joined moved w]]
      (is (= (held w) (shown w))))
    (testing "and a world in which no light changed has the very same lights"
      (is (identical? (light/lights w) (light/lights (assoc w :clock (inc midnight))))))))

(deftest a-torch-that-stands-can-be-built-from-the-start
  (is (command/can-place? (night) :torch [5 5]))
  (is (= 20 (:wood (:cost (defs/thing :torch))))))
