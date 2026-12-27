(ns sim.render.dirt-test
  "Where the marks on a dirty floor go."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.defs        :as defs]
   [sim.render.dirt :as marks]
   [sim.systems]
   [sim.world       :as world]))

(defn- of [graphic marks] (filter #(= graphic (:graphic %)) marks))
(defn- on [ways] (marks/marks 7 [5 5] ways 0.0))
(defn- turned "Degrees between two ways to face." [a b] (abs (- (mod (+ 180.0 (- (double a) (double b))) 360.0) 180.0)))

(deftest prints-point-the-way-people-walked
  ;; a picture's top is ahead, and it is turned to the left
  (doseq [[way deg] {[0 -1] 0, [-1 0] 90, [0 1] 180, [1 0] 270, [1 -1] 315}
          {:keys [turn]} (of :dirt/print (on {way 2.0}))]
    (is (< (turned turn deg) 40.0) way)))

(deftest the-more-dirt-the-more-marks-and-none-of-them-moves
  (let [at    (fn [units] (on {[0 -1] units}))
        place (juxt :graphic :x :y :turn :which)]
    (is (empty? (at 0.0)))
    (is (<= 3 (count (of :dirt/print (at 0.2)))))
    (doseq [[less more] (partition 2 1 [0.05 0.2 0.5 1.0 2.5 5.0])
            :let [a (at less) b (at more) strong (into {} (map (juxt place :alpha)) b)]]
      (is (<= (count a) (count b)))
      (is (every? (fn [m] (<= (:alpha m) (strong (place m) 0.0))) a) "each is still there, and no weaker"))
    (is (every? #(<= 0.0 (:alpha %) 1.0) (at 5.0)))
    (is (= (at 3.0) (at 3.0)))))

(deftest a-track-runs-on-from-cell-to-cell
  (let [end   (last (of :dirt/print (marks/marks 7 [5 5] {[1 0] 0.2} 0.0)))
        start (first (of :dirt/print (marks/marks 7 [6 5] {[1 0] 0.2} 0.0)))]
    (is (< (Math/hypot (- (:x end) (:x start)) (- (:y end) (:y start))) 0.6))))

(deftest only-what-changed-is-made-anew
  (let [w      (assoc (world/initial-world {:width 20 :height 20}) :clock 1000
                      :dirt {[5 5] {:at 1000 :by {[1 0] 1.0}} [15 15] {:at 1000 :by {[0 1] 1.0}}})
        before (marks/floor w 0 nil)
        after  (marks/floor (assoc-in w [:dirt [5 5] :by [1 0]] 2.0) 0 before)
        same?  (fn [cell] (identical? (get-in before [:made cell]) (get-in after [:made cell])))]
    (is (= #{[5 5] [15 15]} (set (keys (:made before)))) "out here nothing blows into the cells beside")
    (is (same? [15 15]))
    (is (not (same? [5 5])))
    (is (not (identical? (get-in before [:made [15 15]]) (get-in (marks/floor w 1 before) [:made [15 15]])))
        "but all of it fades")
    (is (= (marks/floor (update w :dirt dissoc [5 5]) 0 nil) (marks/floor (update w :dirt dissoc [5 5]) 0 before))
        "and what is gone leaves nothing behind")
    (is (= (:made (marks/floor (assoc-in w [:dirt [5 5] :by [1 0]] 2.0) 0 nil)) (:made after)) "the same as all at once")))

(deftest every-mark-has-a-picture
  (is (= (set marks/passes) (set (map :graphic (on {[0 -1] 5.0})))))
  (is (every? defs/graphic marks/passes)))
