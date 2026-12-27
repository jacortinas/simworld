(ns sim.render.particles-test
  "Ambient-particle math: the anchor rule (butterflies live on flowers), the
   motion fns, the pool step, and the derived smoke column.

   Pure and headless: no GL, no window, no world. Motion is a function of a
   time stamp, so every test pins the timestamp rather than sampling time,
   which is also the reason the plan skips snapshot parity for this phase: fixed
   timestamps pin the math harder than a dot in a PNG."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs :as defs]
   [sim.render.ground :as ground]
   [sim.render.particles :as particles]
   [sim.tile :as tile]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private seed 12345)

(defn- grass-grid [] (tile/make-grid 40 40 :grass))
(defn- stone-grid [] (tile/make-grid 40 40 :stone))

(def ^:private all-bounds [0 0 39 39])

;; ---------------------------------------------------------------------------
;; Anchors
;; ---------------------------------------------------------------------------

(deftest anchor-points-are-flowers-only
  (let [grid (grass-grid)
        pts  (particles/anchor-points seed grid all-bounds)
        ;; the same scan done the long way: every decal, flowered or not
        all  (for [y (range 40) x (range 40)
                   c (ground/clutter-at seed grid x y)]
               c)]
    (testing "a flowery grass map yields anchors"
      (is (pos? (count pts))))
    (testing "only nectar-bearing decals become anchors"
      (is (= (count (filter #(ground/flower? (:graphic %)) all))
             (count pts)))
      (is (< (count pts) (count all))
          "tufts and pebbles are decals too, and they are not flowers"))
    (testing "points sit inside the map, in tile units with the render y-flip"
      (is (every? (fn [[x y]] (and (<= 0.0 (double x) 40.0)
                                   (<= 0.0 (double y) 40.0)))
                  pts)))
    (testing "derived, so the same seed and grid give the same meadow"
      (is (= pts (particles/anchor-points seed grid all-bounds))))))

(deftest anchor-points-empty-without-clutter
  (testing "stone has no :clutter table, so a mountain map is quiet for free"
    (is (= [] (particles/anchor-points seed (stone-grid) all-bounds))))
  (testing "bounds actually bound the scan"
    (let [grid (grass-grid)]
      (is (< (count (particles/anchor-points seed grid [0 0 5 5]))
             (count (particles/anchor-points seed grid all-bounds)))))))

(deftest target-count-scales-and-caps
  (is (= 0 (particles/target-count 0)) "no flowers, no butterflies")
  (is (= 0 (particles/target-count 7)) "a stray bloom is not a meadow")
  (is (= 1 (particles/target-count 8)))
  (is (= 5 (particles/target-count 44)))
  (is (= 12 (particles/target-count 10000)) "capped: charm, not infestation"))

;; ---------------------------------------------------------------------------
;; Motion
;; ---------------------------------------------------------------------------

(deftest hover-offset-is-bounded-periodic-and-desynchronized
  (testing "bounded by the stated amplitudes at every sampled time"
    (is (every? (fn [t]
                  (let [[dx dy] (particles/hover-offset seed 3 t)]
                    (and (<= (Math/abs (double dx)) 0.2000001)
                         (<= (Math/abs (double dy)) 0.1400001))))
                (range 0 20000 137))))
  (testing "periodic: 0.7 Hz and 1.1 Hz share a 10 s joint period"
    (let [[ax ay] (particles/hover-offset seed 3 1234567)
          [bx by] (particles/hover-offset seed 3 (+ 1234567 10000))]
      (is (< (Math/abs (- (double ax) (double bx))) 1e-6))
      (is (< (Math/abs (- (double ay) (double by))) 1e-6))))
  (testing "different particles bob differently at one instant"
    (is (not= (particles/hover-offset seed 0 500000)
              (particles/hover-offset seed 1 500000))))
  (testing "and it moves: a bob that stood still would be a very quiet bug"
    (is (not= (particles/hover-offset seed 0 500000)
              (particles/hover-offset seed 0 500180)))))

(deftest flit-pos-hits-its-endpoints-and-arcs-between
  (let [from [2.0 2.0] to [6.0 2.0]]
    (testing "exact endpoints, so a hop lands ON the flower"
      (is (= [2.0 2.0] (particles/flit-pos from to 0.0)))
      (is (= [6.0 2.0] (particles/flit-pos from to 1.0))))
    (testing "the arc lifts the midpoint above the chord"
      (let [[mx my] (particles/flit-pos from to 0.5)]
        (is (< (Math/abs (- 4.0 (double mx))) 1e-9) "eased lerp is symmetric")
        (is (> (double my) 2.4) "and the flight is a flutter, not a slide")))
    (testing "progress clamps, so a long-backgrounded window just completes the hop"
      (is (= (particles/flit-pos from to 1.0) (particles/flit-pos from to 4.2)))
      (is (= (particles/flit-pos from to 0.0) (particles/flit-pos from to -3.0))))))

(deftest pick-anchor-prefers-the-neighbourhood
  (let [near-set [[10.0 10.0] [11.0 11.0] [12.0 10.5] [13.0 9.0]]
        far      [30.0 30.0]
        anchors  (conj near-set far)
        from     [10.0 10.0]]
    (testing "deterministic"
      (is (= (particles/pick-anchor seed 0 1 anchors from)
             (particles/pick-anchor seed 0 1 anchors from))))
    (testing "never picks the flower it is already on"
      (is (every? #(not= from (particles/pick-anchor seed 0 % anchors from))
                  (range 40))))
    (testing "stays inside the patch when the patch has other flowers"
      (is (every? #(not= far (particles/pick-anchor seed 0 % anchors from))
                  (range 40))))
    (testing "falls back to the whole set when nothing is near"
      (is (= far (particles/pick-anchor seed 0 1 [from far] from))))
    (testing "one lonely flower means staying put, not crashing"
      (is (= from (particles/pick-anchor seed 0 1 [from] from))))
    (testing "no flowers at all yields nil"
      (is (nil? (particles/pick-anchor seed 0 1 [] from))))))

(deftest particle-pos-rests-then-flies
  (let [anchors [[5.0 5.0] [7.0 5.0]]
        p       {:i 0 :seed 99 :anchor [5.0 5.0] :from nil
                 :hop-start 1000 :hop-dur 0 :hop-at 4000 :hop-n 0}
        [rx ry] (particles/particle-pos p 2000)]
    (testing "resting: within a bob of its flower"
      (is (< (Math/abs (- 5.0 (double rx))) 0.21))
      (is (< (Math/abs (- 5.0 (double ry))) 0.15)))
    (testing "mid-hop: between the two flowers, and lifted by the arc"
      (let [q       (assoc p :from [5.0 5.0] :anchor [7.0 5.0]
                           :hop-start 2000 :hop-dur 800)
            [hx hy] (particles/particle-pos q 2400)]
        (is (< 5.5 (double hx) 6.5))
        (is (> (double hy) 5.3))))
    (testing "past the hop it settles on the destination"
      (let [q (assoc p :from [5.0 5.0] :anchor [7.0 5.0]
                     :hop-start 2000 :hop-dur 800)]
        (is (= (particles/particle-pos q 9999)
               (particles/particle-pos (assoc q :from nil :hop-dur 0) 9999)))))
    (is (some? anchors))))

(deftest flap-frame-alternates-and-is-desynchronized
  (let [a {:i 0 :flap 0} b {:i 1 :flap 300}]
    (is (= 0 (particles/flap-frame a 0 8)))
    (is (= 1 (particles/flap-frame a 125 8)) "8 fps: a frame every 125 ms")
    (is (= 0 (particles/flap-frame a 250 8)))
    (is (not= (particles/flap-frame a 100 8) (particles/flap-frame b 100 8))
        "wings out of phase, or a dozen butterflies read as one organism")))

;; ---------------------------------------------------------------------------
;; The pool
;; ---------------------------------------------------------------------------

(defn- run-pool
  "Step an empty pool up to `now`, in 100 ms frames, against fixed anchors."
  ([anchors now] (run-pool anchors now seed))
  ([anchors now s]
   (reduce (fn [pool t] (particles/step pool t anchors s))
           []
           (range 0 (inc (long now)) 100))))

(def ^:private patch
  "24 flowers in a loose patch: three butterflies' worth."
  (vec (for [x (range 6) y (range 4)] [(+ 8.0 x) (+ 8.0 y)])))

(deftest step-converges-to-the-flower-supported-count
  (let [pool (run-pool patch 3000)]
    (is (= (particles/target-count (count patch)) (count pool)))
    (is (= (range (count pool)) (map :i pool)) "slot-ordered, so draws are stable")
    (is (every? #(contains? (set patch) (:anchor %)) pool)
        "every butterfly is on a flower, never in open air")))

(deftest step-never-exceeds-the-cap
  (let [many (vec (for [x (range 30) y (range 30)] [(double x) (double y)]))
        pool (run-pool many 5000)]
    (is (= 12 (count pool)))))

(deftest step-retires-particles-whose-flower-left-the-view
  (let [pool  (run-pool patch 3000)
        gone  (particles/step pool 3100 [] seed)
        other (vec (for [x (range 6) y (range 4)] [(+ 40.0 x) (+ 40.0 y)]))
        moved (particles/step pool 3100 other seed)]
    (is (= [] gone) "pan onto bare rock and the sky empties")
    (is (every? #(contains? (set other) (:anchor %)) moved)
        "pan to a different patch and the old anchors are dropped, not followed")))

(deftest step-hops-and-stays-on-flowers
  (let [pool  (run-pool patch 1000)
        later (reduce (fn [p t] (particles/step p t patch seed))
                      pool
                      (range 1100 20000 100))]
    (is (every? #(pos? (long (:hop-n %))) later)
        "20 s in, everyone has flown at least one hop")
    (is (every? #(contains? (set patch) (:anchor %)) later))
    (is (every? (fn [p]
                  (let [[x y] (particles/particle-pos p 20000)]
                    (and (< 6.5 (double x) 15.0) (< 6.5 (double y) 14.0))))
                later)
        "and nobody has drifted off into empty airspace")))

(deftest step-starts-afresh-when-an-earlier-game-is-loaded
  (let [late  (particles/step [] 9000000 patch seed)
        early (particles/step late 2000 patch seed)]
    (is (seq late))
    (is (= (count late) (count early)) "as many as the flowers support, all the same")
    (is (every? #(<= 2000 (long (:hop-at %)) 8000) early)
        "and none that waits for the clock of the other game")))

(deftest a-smoke-column-stands-over-a-fire-from-the-first-tick
  (is (<= 3 (count (particles/smoke-puffs [10.0 10.0] 0 seed [0.0 0.0])) 5)))

(deftest step-is-pure
  (let [pool (run-pool patch 3000)]
    (is (= (particles/step pool 3500 patch seed)
           (particles/step pool 3500 patch seed)))
    (is (not= (mapv :anchor pool)
              (mapv :anchor (run-pool patch 3000 (inc seed))))
        "a different stream seed picks different flowers")))

;; ---------------------------------------------------------------------------
;; Smoke
;; ---------------------------------------------------------------------------

(deftest puff-alpha-ramps-in-and-fades-out
  (is (zero? (particles/puff-alpha -0.1)))
  (is (zero? (particles/puff-alpha 1.0)) "expired")
  (is (zero? (particles/puff-alpha 2.0)))
  (is (pos? (particles/puff-alpha 0.05)) "visible immediately at the fire")
  (is (< (particles/puff-alpha 0.02) (particles/puff-alpha 0.12)) "ramp in")
  (is (> (particles/puff-alpha 0.3) (particles/puff-alpha 0.9)) "then fade")
  (is (<= (particles/puff-alpha 0.12) 0.42) "never opaque: smoke, not a wall"))

(deftest puff-grows-and-rises
  (is (< (particles/puff-scale 0.0) (particles/puff-scale 0.5) (particles/puff-scale 1.0)))
  (let [origin [10.0 10.0]
        ys     (map #(second (particles/puff-pos origin % 0.25 [0.0 0.0])) [0.0 0.25 0.5 0.75 1.0])]
    (is (= ys (sort ys)) "monotonic climb")
    (is (= [10.0 10.0] (particles/puff-pos origin 0.0 0.25 [0.0 0.0])) "born at the fire")
    (is (> (double (second (particles/puff-pos origin 1.0 0.25 [0.0 0.0]))) 11.5)))
  (testing "the sideways wander widens with height and stays inside the drift"
    (is (every? (fn [f]
                  (let [[x _] (particles/puff-pos [10.0 10.0] f 0.7 [0.0 0.0])]
                    (<= (Math/abs (- (double x) 10.0)) 0.5000001)))
                (map #(/ (double %) 20.0) (range 21))))))

(deftest smoke-puffs-form-a-bounded-rising-column
  (let [origin [10.0 10.0]
        puffs  (particles/smoke-puffs origin 1000000 seed [0.0 0.0])]
    (is (<= 3 (count puffs) 5) "a handful alive at once, by interval / lifetime")
    (is (every? #(pos? (double (:alpha %))) puffs))
    (testing "oldest first, so the column reads bottom-to-top in draw order"
      (let [ys (map #(second (:pos %)) puffs)]
        (is (= ys (reverse (sort ys))))))
    (testing "pure, and the column advances with time"
      (is (= puffs (particles/smoke-puffs origin 1000000 seed [0.0 0.0])))
      (is (not= puffs (particles/smoke-puffs origin 1000350 seed [0.0 0.0]))))
    (testing "two fires do not puff in lockstep"
      (is (not= (map :pos puffs)
                (map :pos (particles/smoke-puffs origin 1000000 (inc seed) [0.0 0.0])))))))
