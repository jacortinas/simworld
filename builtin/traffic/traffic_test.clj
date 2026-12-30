(ns traffic.traffic-test
  "What is counted of the steps people take, how it fades, and what can be asked of it: each
   answer against one that is worked out the plain and slow way."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.calendar    :as calendar]
   [sim.distance    :as distance]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.job         :as job]
   [sim.pathgrid    :as pathgrid]
   [sim.regions     :as regions]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.tile        :as tile]
   [traffic.traffic     :as traffic]
   [sim.world       :as world]))

(def ^:private day (long calendar/ticks-per-day))
(def ^:private satisfied {:food 1.0 :rest 1.0 :recreation 1.0})

(defn- meadow [] (assoc (world/initial-world {:width 40 :height 30}) :storyteller {:def :nobody}))

(defn- walker [cell & kvs]
  (merge {:kind :pawn :pos cell :move {:from cell :to cell :elapsed 0.2 :cost 9}} (apply hash-map kvs)))

(defn- tread
  "`w` after `n` people have begun a step on to `cell` in one and the same tick."
  [w cell n & kvs]
  (traffic/count-steps w (repeat n (apply walker cell kvs))))

(defn- on [w cell kind] (nth (get-in w [:traffic kind :today]) (tile/idx 40 (first cell) (second cell))))

(defn- quiet
  "`w` after `ticks` ticks in which nobody walks."
  [w ticks]
  (nth (iterate #(traffic/count-steps (update % :clock inc) []) w) ticks))

(defn- about? [a b] (<= (abs (- (double a) (double b))) (* 0.03 (max 1.0 (abs (double b))))))

(defn- slow-visits
  "Every step within 8 cells of [x y], added up one cell at a time."
  [w [x y]]
  (reduce + 0.0 (for [cy (range (- (long y) 8) (+ (long y) 9)), cx (range (- (long x) 8) (+ (long x) 9))]
                  (traffic/steps w [cx cy]))))

;; --- the count -------------------------------------------------------------

(deftest a-walk-counts-once-on-every-cell
  (let [w     (entity/add-entity (assoc (meadow) :clock 1000) (assoc (entity/make-pawn "Ana" [2 5]) :needs satisfied))
        id    (:id (first (entity/pawns w)))
        there (first (filter #(= [9 5] (:pos (entity/entity % id)))
                             (iterate simulation/tick (job/assign w id (assoc (job/go-to [9 5]) :priority :forced :source :player)))))]
    (is (= (for [x (range 3 10)] [x 5])
           (for [y (range 30) x (range 40) :when (pos? (long (on there [x y] :work)))] [x y])))
    (is (= 7 (reduce + (get-in there [:traffic :work :today]))))))

(deftest strolls-are-counted-apart-and-strangers-not-at-all
  (let [w (-> (assoc (meadow) :clock 1000)
              (tread [5 5] 3)
              (tread [5 5] 2 :job (job/stroll [9 9]))
              (tread [5 5] 4 :faction :pilgrims))]
    (is (= [3 2] (map #(on w [5 5] %) [:work :strolls])))
    (is (= [3.0 2.0 5.0] [(traffic/steps w [5 5] :work) (traffic/steps w [5 5] :strolls) (traffic/steps w [5 5])]))))

(deftest a-row-is-folded-once-a-day
  (let [w    (tread (assoc (meadow) :clock 20) [5 7] 8)
        at   (fn [w kind] (nth (get-in w [:traffic :work kind]) (tile/idx 40 5 7)))
        eve  (quiet w (+ day (- 7 21)))
        next (quiet eve 1)
        days (iterate #(quiet % day) next)]
    (is (= [8 0] [(at eve :today) (at eve :past)]))
    (is (= [0 128] [(at next :today) (at next :past)]) "in sixteenths of a step")
    (is (<= 58 (long (at (nth days 5) :past)) 64) "half of it is left after five days")
    (is (zero? (long (at (nth days 40) :past))) "and in the end nothing")
    (is (every? integer? (get-in next [:traffic :work :past])))))

(deftest it-says-how-many-there-are-a-day
  (testing "for as long as people walk there as they do, whatever the hour"
    (let [often (fn [w _] (-> (quiet w 1000) (tread [5 7] 2) (tread [30 20] 1 :job (job/stroll [1 1]))))
          w     (reductions often (assoc (meadow) :clock 500) (range (* 30 9)))]
      (doseq [w (take-nth 7 (drop 31 w))]
        (is (< 55 (traffic/steps w [5 7]) 65) (:clock w))
        (is (< 26 (traffic/steps w [30 20]) 34) (:clock w)))))
  (testing "on the first day it is what there was so far, not a guess from a moment"
    (is (= 2.0 (traffic/steps (tread (assoc (meadow) :clock 40) [5 7] 2) [5 7])))))

(deftest another-map-is-another-count
  (let [w (tread (assoc (meadow) :clock 100) [5 7] 8)
        w (tread (assoc w :grid (tile/make-grid 10 10) :clock 200) [5 7] 1)]
    (is (= 100 (count (get-in w [:traffic :work :past]))))
    (is (= 1.0 (traffic/steps w [5 7])))
    (is (= 0.0 (traffic/steps w [50 7]) (traffic/steps w [-1 7])))
    (is (= 0.0 (traffic/steps (meadow) [5 7])) "nobody has walked yet")))

;; --- the same story --------------------------------------------------------

(defn- colony []
  (reduce entity/add-entity
          (assoc (meadow) :clock (- day 300) :rng-seed 9 :storyteller {:def :clerk :last-joined 0 :fired {} :recent []})
          (concat (for [i (range 6)] (assoc (entity/make-pawn (str "P" i) [(+ 10 i) 12]) :needs satisfied))
                  (for [i (range 12)] (assoc (entity/make-tree [(+ 4 (* 2 i)) 20]) :chop? true)))))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- bare [w] (dissoc w :schedule :kinds :item-cells))

(deftest saved-and-loaded-it-goes-on-as-if-nothing-had-been
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-traffic-test-" (System/nanoTime))]
    (let [w      (run (colony) 1500)
          _      (save/save! w "t")
          loaded (save/load! "t")]
      (is (pos? (long (reduce + (get-in w [:traffic :work :today])))))
      (is (= (:traffic w) (:traffic loaded)))
      (is (= (bare (run w 800)) (bare (run loaded 800))))
      (testing "and a save from before anybody counted begins to"
        (save/save! (dissoc w :traffic) "old")
        (is (= (+ 1 (long (:clock w))) (get-in (run (save/load! "old") 1) [:traffic :since])))))))

(deftest the-same-seed-tells-the-same-story-whoever-looks
  (let [drop-now #(events/handle % {:type :incident :incident :resource-drop})
        plain    (drop-now (run (colony) 2000))
        ;; somebody has the overlay on, and asks all kinds of things all the time
        nosy     (drop-now (nth (iterate (fn [w] (traffic/heat w) (traffic/far (update w :clock + 9)) (run w 100)) (colony)) 20))]
    (is (= (bare plain) (bare nosy)))))

;; --- the questions, against the plain and slow way --------------------------

(defn- lived
  "A map with rock, water, trees, a few walls and a bed, on which people have walked for days."
  [seed]
  (let [r     (java.util.Random. seed)
        some-cells (fn [n] (vec (distinct (repeatedly n #(vector (.nextInt r 40) (.nextInt r 30))))))
        w     (update (assoc (meadow) :clock 4000) :grid
                      #(reduce (fn [g [i [x y]]] (tile/set-tile g x y (if (even? (long i)) :stone :water)))
                               % (map-indexed vector (some-cells 200))))
        free  (filterv (fn [[x y]] (= :grass (tile/tile-at (:grid w) x y))) (some-cells 300))
        [trees walls [bed ana bo & paths]] [(subvec free 0 30) (subvec free 30 60) (subvec free 60)]
        w     (reduce entity/add-entity w
                      (concat (map entity/make-tree trees)
                              (map #(entity/make-built :wall %) walls)
                              [(entity/make-built :bed bed) (entity/make-pawn "Ana" ana) (entity/make-pawn "Bo" bo)]))]
    (reduce (fn [w i]
              (tread (quiet w 700) (nth paths (min (rem (long i) 40) (.nextInt r 40))) (* 5 (.nextInt r 6))
                     :job (when (zero? (.nextInt r 3)) (job/stroll [1 1]))))
            w (range 160))))

(def ^:private all-cells (for [y (range 30) x (range 40)] [x y]))
(defn- at [^doubles a [x y]] (aget a (tile/idx 40 x y)))

(deftest the-whole-map-says-what-each-cell-says
  (let [w (lived 1)
        {:keys [all work]} (traffic/heat w)]
    (is (< 25 (count (filter pos? all))))
    (doseq [c all-cells]
      (is (about? (at all c) (traffic/steps w c)) c)
      (is (about? (at work c) (traffic/steps w c :work)) c)
      (is (about? (traffic/visits w c) (slow-visits w c)) c))))

(deftest it-is-far-from-where-people-are-sleep-and-go-by
  (let [w    (lived 2)
        ours (map :pos (entity/colonists w))
        busy (filter #(and (pathgrid/standable? w %) (<= 1.0 (traffic/steps w %)) (<= 100.0 (slow-visits w %))) all-cells)
        beds (map :pos (filter #(= :bed (:def %)) (entity/buildings w)))
        far  (traffic/far w)]
    (is (< 10 (count busy) 600))
    (is (= (set (filter (fn [c] (some #(regions/reachable? w % c) ours)) (concat busy beds ours)))
           (set (traffic/haunts w))))
    (is (every? #(zero? (double (at far %))) (traffic/haunts w)))
    (is (some #(< 0.0 (double (at far %)) 1e9) all-cells))))

(deftest spots-are-those-in-both-ranges
  (doseq [seed [3 4], [walk visits] [[[60 200] nil] [nil [30 100]] [[20 nil] [nil 150]] [nil [100 nil]] [nil nil]]]
    (let [w   (lived seed)
          far (traffic/far w)
          in? (fn [[least most] n] (<= (double (or least 0)) (double n) (double (or most 1e12))))]
      (is (= (filter #(and (pathgrid/standable? w %) (< (double (at far %)) 1e12)
                           (in? walk (at far %)) (in? visits (slow-visits w %)))
                     all-cells)
             (traffic/spots w {:walk walk :visits visits}))
          [seed walk visits]))))

(deftest a-present-lies-where-people-come-by-and-a-danger-leaves-time
  (let [w    (lived 5)
        seen (traffic/within-sight w)
        far  (traffic/far w)]
    (is (seq seen))
    (is (every? #(<= 100.0 (slow-visits w %)) seen))
    (doseq [least [50 100 150]
            :let  [cells (traffic/out-of-reach w least)]]
      (is (seq cells))
      (is (every? #(<= (double least) (double (at far %)) 1e9) cells))
      (is (not-any? (set (map :pos (entity/colonists w))) cells)))
    (is (empty? (traffic/out-of-reach w 1e6)) "no map is as large as that")
    (is (empty? (traffic/within-sight (meadow))) "and nobody can say where nobody has walked")))

;; "Near" is counted in a square that knows nothing of walls. What is on the other side of one
;; may be near and yet out of reach, or a long way round.

(defn- beside-a-path
  "A meadow on which Ana walks up and down row 8 all day, with rock on `cells`."
  [cells]
  (-> (update (assoc (meadow) :clock 4000) :grid #(reduce (fn [g [x y]] (tile/set-tile g x y :stone)) % cells))
      (entity/add-entity (entity/make-pawn "Ana" [10 8]))
      (as-> w (reduce #(tread %1 %2 30) w (for [x (range 3 25)] [x 8])))))

(defn- walk
  "Ticks on foot from Ana's row to every cell, worked out from the row alone."
  [w]
  (distance/from w (for [x (range 3 25)] [x 8])))

(deftest a-closed-ridge-beside-a-path-is-the-end-of-it
  (let [w      (beside-a-path (for [x (range 40) y [11 12]] [x y]))
        near?  (fn [[_ y]] (< (long y) 11))]
    (is (<= 100.0 (traffic/visits w [10 14])) "there are many steps near by")
    (doseq [[what cells] {:present (traffic/within-sight w), :danger (traffic/out-of-reach w 100)
                          :any (traffic/spots w {}), :haunts (traffic/haunts w)}]
      (is (seq cells) what)
      (is (every? near? cells) what))
    (is (infinite? (double (at (traffic/far w) [10 14]))))))

(deftest a-ridge-with-a-gap-far-away-is-a-long-way-round
  (let [w   (beside-a-path (for [x (range 39) y [11 12]] [x y]))
        far (traffic/far w)
        c   [10 14]]
    (is (< 200.0 (double (at (walk w) c))))
    (is (= (at (walk w) c) (at far c)) "no shorter than it is on foot")
    (is (not-any? #{c} (traffic/within-sight w)) "too far for a present")
    (is (some #{[10 10]} (traffic/within-sight w)) "but not on this side")
    (is (some #{c} (traffic/out-of-reach w 200)) "and far enough for a danger")))

(deftest one-stroll-to-the-other-side-does-not-make-it-near
  (let [w (-> (beside-a-path (for [x (range 39) y [11 12]] [x y]))
              (tread [10 14] 1 :job (job/stroll [1 1]))
              (quiet (* 2 day))
              (as-> w (reduce #(tread %1 %2 30) w (for [x (range 3 25)] [x 8]))))]
    (is (< 0.0 (traffic/steps w [10 14]) 1.0))
    (is (< 200.0 (double (at (traffic/far w) [10 14]))))))

(deftest somebody-walled-in-finds-only-what-is-in-there-with-them
  (let [walls (for [x (range 5 16) y (range 4 13) :when (or (#{5 15} x) (#{4 12} y))] [x y])
        ;; there was a way out when she walked in and out, and a bed is out there still
        w     (reduce entity/add-entity (entity/add-entity (beside-a-path []) (entity/make-built :bed [30 20]))
                      (map #(entity/make-built :wall %) walls))
        in?   (fn [[x y]] (and (< 5 (long x) 15) (< 4 (long y) 12)))]
    (is (<= 100.0 (traffic/visits w [20 8])))
    (doseq [cells [(traffic/within-sight w) (traffic/haunts w) (traffic/spots w {})]]
      (is (seq cells))
      (is (every? in? cells)))
    (testing "and with a door in the wall it is all one again"
      (let [w (-> (entity/remove-entity w (:id (first (filter #(= [15 8] (:pos %)) (entity/buildings w)))))
                  (entity/add-entity (entity/make-built :door [15 8])))]
        (is (some in? (traffic/within-sight w)))
        (is (some (complement in?) (traffic/within-sight w)))
        (is (some #{[30 20]} (traffic/haunts w)))))))

(deftest the-busiest-cells-a-little-apart-from-each-other
  (let [w      (lived 6)
        apart  3
        ok?    (fn [[x _]] (even? (long x)))
        slowly (loop [left (sort-by (fn [[x y :as c]] [(- (traffic/steps w c :work)) y x]) (filter ok? all-cells)), out []]
                 (if (= 5 (count out))
                   out
                   (let [[x y :as c] (first left)]
                     (recur (remove (fn [[a b]] (<= (max (abs (- a x)) (abs (- b y))) apart)) left) (conj out c)))))
        found  (traffic/crossings w 5 apart ok?)]
    (is (= slowly (map :cell found)))
    (is (every? (fn [{:keys [cell steps]}] (about? steps (traffic/steps w cell :work))) found))
    (testing "a stroll is no way"
      (let [w (tread w [1 1] 5000 :job (job/stroll [2 2]))]
        (is (not-any? #{[1 1]} (map :cell (traffic/crossings w 50 0 (constantly true)))))))))

(deftest a-way-is-busy-and-far-from-the-house
  (let [w (-> (assoc (meadow) :clock 4000)
              (entity/add-entity (entity/make-built :bed [5 5]))
              (tread [6 6] 50)                                    ; in front of the bed
              (tread [30 20] 30)                                  ; on the way to the mine
              (tread [20 8] 10)
              (tread [35 25] 9 :job (job/stroll [1 1])))]         ; where they like to be
    (is (= [[6 6] [30 20] [20 8]] (map :cell (traffic/crossings w 9 2 (constantly true)))))
    (is (= [[20 8]] (map :cell (traffic/ways w 9 80 (constantly true)))))))
