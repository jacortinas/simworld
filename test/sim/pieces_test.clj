(ns sim.pieces-test
  "The sharp ground near the camera, without a window: which pieces, in what order, in which
   place, and that after any change every cell shows what it should (sim.render.pieces)."
  (:require
   [clojure.test             :refer [deftest is testing]]
   [sim.fog                  :as fog]
   [sim.render.detail        :as detail]
   [sim.render.ground        :as ground]
   [sim.render.pieces        :as pieces]
   [sim.render.rock          :as rock]
   [sim.render.terrain-cache :as cache]
   [sim.tile                 :as tile]))

(def ^:private camera {:x 1600.0 :y 1600.0 :zoom 0.25})

(deftest the-view-is-in-cells
  (is (= [45.0 47.5 55.0 52.5] (pieces/view camera 1280 640 32 100)))
  (is (= [45.0 17.5 55.0 22.5] (pieces/view (assoc camera :y 2560.0) 1280 640 32 100)) "up on the screen is a smaller y"))

(deftest what-is-in-sight-comes-first-from-the-middle-out
  (let [view [44.0 46.0 56.0 54.0]
        {:keys [seen soon]} (pieces/wanted 128 view [0 0] [100 100])
        cell (fn [cx cy] (some (fn [name] (pieces/both (pieces/cells name) [cx cy cx cy])) seen))]
    (is (= [128 12 12] (first seen)) "the one in the middle, by the name that comes first")
    (is (every? true? (for [x (range 44 56) y (range 46 54)] (some? (cell x y)))) "every cell in sight")
    (is (empty? (filter (set seen) soon)))
    (is (= [12 18] [(count seen) (count soon)]) "4 by 3, and one row more all round"))
  (testing "where the camera is going comes before where it was"
    (let [{:keys [soon]} (pieces/wanted 128 [44.0 46.0 56.0 54.0] [8 0] [100 100])
          xs (map second soon)]
      (is (= 15 (first xs)) "the first one beyond the edge, 14, that it goes to")
      (is (every? #(<= 11 (long %) 16) xs))))
  (testing "never past the end of the map"
    (let [{:keys [seen soon]} (pieces/wanted 64 [-5.0 -5.0 12.0 12.0] [0 0] [20 20])]
      (is (= #{0 1 2} (into #{} (mapcat rest) (concat seen soon)))))))

(deftest a-place-goes-to-whoever-needs-it-most
  (let [p (fn [name seen] {:name name :seen seen})]
    (is (= [[1 :b]] (pieces/give-places [(p :a 5) nil] {:seen [:a :b] :soon []} [])))
    (is (= [[2 :c] [1 :d]] (pieces/give-places [(p :a 9) (p :x 4) (p :y 3)] {:seen [:a :c] :soon [:d]} []))
        "the one not looked at for longest goes first")
    (is (= [[0 :c]] (pieces/give-places [(p :x 4) (p :y 3)] {:seen [:c] :soon [:d]} [:y]))
        "what lies ahead does not take what is still shown")
    (is (= [[0 :c]] (pieces/give-places [(p :y 3)] {:seen [:c] :soon []} [:y])) "but what is in sight does")
    (is (= [] (pieces/give-places [(p :a 1)] {:seen [:a :b] :soon []} [])) "and nobody in sight is thrown out")))

(deftest there-is-room-for-all-a-screen-can-show
  (doseq [[pw ph] [[5120 1380] [1280 800] [5120 2880]]
          [density smallest] detail/ground-sizes
          [dx dy] [[0 0] [0.4 0.9] [3.9 3.1]]
          :let [w (/ pw (double smallest)) h (/ ph (double smallest))
                view [(+ 100 dx) (+ 100 dy) (+ 100 dx w) (+ 100 dy h)]]]
    (is (<= (count (:seen (pieces/wanted density view [0 0] [600 600]))) (pieces/room-for detail/ground-sizes pw ph)))))

;; ---------------------------------------------------------------------------
;; What must be painted again. A canvas holds, for each piece, the picture of each of its cells
;; as it was when it was painted; random digging, jobs begun and done in any order; and at the
;; end every canvas has to be what painting it anew would give.
;; ---------------------------------------------------------------------------

(def ^:private size 40)

(defn- picture
  "Everything the painters read for one cell."
  [grid x y]
  [(tile/tile-at grid x y) (ground/blend-edges grid x y) (ground/clutter-at 7 grid x y) (fog/fogged? grid x y)
   (when (rock/shows? grid x y) (vec (rock/cell-pixels grid 7 x y 3)))])

(defn- land [^java.util.Random r]
  (reduce (fn [g [x y]] (tile/set-tile g x y :stone))
          (tile/make-grid size size)
          (let [holes (into #{} (repeatedly 12 #(vector (+ 5 (.nextInt r 28)) (+ 5 (.nextInt r 28)))))]
            (for [x (range 4 36) y (range 4 36) :when (not (holes [(* 2 (quot x 2)) (* 2 (quot y 2))]))] [x y]))))

(defn- each-cell [[x0 y0 x1 y1]] (for [x (range x0 (inc x1)) y (range y0 (inc y1))] [x y]))

(defn- play
  "Dig, begin and finish `steps` times by the dice of `seed`; then finish all. The cells whose
   picture is not the right one at the end, as [name x y]."
  [seed steps]
  (let [r     (java.util.Random. seed)
        names (for [px (range 5) py (range 5)] [64 px py])
        names (into (vec names) (for [px (range 4 7) py (range 4 7)] [128 px py]))
        paint (fn [canvas {{:keys [cells grid]} :job}]
                (reduce (fn [c [x y]] (assoc c [x y] (picture grid x y))) canvas (each-cell cells)))
        start (fn [s i] (cond-> s (and (:due (nth (:pieces s) i)) (not (:job (nth (:pieces s) i))))
                          (update-in [:pieces i] pieces/begin 1 (:grid s))))
        end   (fn [s i] (let [p (nth (:pieces s) i)]
                          (if (:job p) (-> s (update-in [:canvas i] paint p) (update-in [:pieces i] pieces/done)) s)))
        dig   (fn [s]
                (let [x (.nextInt r size) y (.nextInt r size)
                      g (tile/set-tile (:grid s) x y (if (.nextBoolean r) :rough-stone :gravel))]
                  (-> s (assoc :grid g)
                      (update :pieces (partial mapv #(pieces/soil % (cache/dirty-rects (:grid s) g)))))))
        n     (count names)
        s     {:grid (land r) :pieces (mapv #(pieces/fresh % [size size]) names) :canvas (vec (repeat n {}))}
        s     (reduce (fn [s _] (case (.nextInt r 4) 0 (dig s) (1 2) (start s (.nextInt r n)) 3 (end s (.nextInt r n)))) s (range steps))
        s     (reduce (fn [s _] (reduce (fn [s i] (-> s (end i) (start i) (end i))) s (range n))) s (range 2))]
    (for [[name canvas] (map vector names (:canvas s))
          [x y] (each-cell (pieces/both (pieces/cells name) [0 0 (dec size) (dec size)]))
          :when (not= (picture (:grid s) x y) (get canvas [x y]))]
      [name x y])))

(deftest whatever-changes-every-piece-ends-up-right
  (doseq [seed (range 4)]
    (is (empty? (play seed 160)) (str "seed " seed))))

(deftest and-this-test-would-find-a-fault
  (testing "a change that nobody passes on"
    (with-redefs [pieces/soil (fn [piece _] piece)]
      (is (seq (play 0 160)))))
  (testing "a cell too few round each change"
    (let [soil pieces/soil]
      (with-redefs [pieces/soil (fn [piece rects] (soil piece (for [[x0 y0 x1 y1] rects :when (= 4 (- x1 x0) (- y1 y0))] [(inc x0) (inc y0) (dec x1) (dec y1)])))]
        (is (seq (mapcat #(play % 160) (range 4)))))))
  (testing "a change forgotten because its piece was being painted"
    (let [done pieces/done]
      (with-redefs [pieces/done (fn [piece] (assoc (done piece) :due nil))]
        (is (seq (play 0 160)))))))
