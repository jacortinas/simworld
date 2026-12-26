(ns sim.torches-test
  "Who lights a torch, when, and what the dark does to those who cannot."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.command    :as command]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.light      :as light]
   [sim.mood       :as mood]
   [sim.stats      :as stats]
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
