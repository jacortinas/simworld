(ns sim.door-test
  "Timed doors. Unit tests pin the open/close swing and the movement gate; the
   integration test is the payoff: a pawn crossing a corridor with a door takes
   ~the door's :open-ticks longer than the same corridor with an open gap, the
   wait happening at movement time (the door is always passable for planning)."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.tile       :as tile]
   [sim.entity     :as entity]
   [sim.world      :as world]
   [sim.job        :as job]
   [sim.simulation :as simulation]
   [sim.door       :as door]))

(defn- bare-world []
  {:grid (tile/make-grid 5 3) :entities {} :kinds (entity/empty-kinds)})

(defn- tick-doors-n [world n]
  (reduce (fn [w _] (door/tick-doors-system w nil)) world (range n)))

(defn- door-id [world] (:id (first (door/doors world))))

;; ---------------------------------------------------------------------------
;; State + the open/close swing.
;; ---------------------------------------------------------------------------

(deftest a-door-starts-closed
  (let [d (entity/make-door [2 1])]
    (is (= 0 (:open d)) "make-door builds it closed")
    (is (not (door/open? d)) "and not passable without waiting")
    (is (= 19 (:open-ticks d)) "carrying the def's open time")))

(deftest open-fraction-spans-closed-to-fully-open
  (let [d (assoc (entity/make-door [2 1]) :open-ticks 20)]
    (is (= 0.0 (door/open-fraction d)) "closed -> 0.0")
    (is (= 0.5 (door/open-fraction (assoc d :open 10))) "halfway -> 0.5")
    (is (= 1.0 (door/open-fraction (assoc d :open 20))) "fully open -> 1.0")
    (is (= 1.0 (door/open-fraction (assoc d :open 25))) "clamps at 1.0")))

(deftest orientation-of-a-1x1-door-follows-the-flanking-walls
  (testing "walls E+W of the door -> horizontal (drawn face-on)"
    (let [g (-> (tile/make-grid 5 3) (tile/set-tile 1 1 :wall) (tile/set-tile 3 1 :wall))
          w (-> {:grid g :entities {} :kinds (entity/empty-kinds)}
                (entity/add-entity (entity/make-door [2 1])))]
      (is (= :horizontal (door/orientation w (first (door/doors w)))))))
  (testing "walls N+S of the door -> vertical (drawn as a strip)"
    (let [g (-> (tile/make-grid 5 3) (tile/set-tile 2 0 :wall) (tile/set-tile 2 2 :wall))
          w (-> {:grid g :entities {} :kinds (entity/empty-kinds)}
                (entity/add-entity (entity/make-door [2 1])))]
      (is (= :vertical (door/orientation w (first (door/doors w)))))))
  (testing "a free-standing 1x1 door defaults to horizontal"
    (let [w (-> {:grid (tile/make-grid 5 3) :entities {} :kinds (entity/empty-kinds)}
                (entity/add-entity (entity/make-door [2 1])))]
      (is (= :horizontal (door/orientation w (first (door/doors w))))))))

(deftest orientation-of-a-multicell-door-follows-its-size
  (testing "a multi-cell door reads its :size, no wall check needed"
    (let [w {:grid (tile/make-grid 6 6) :entities {} :kinds (entity/empty-kinds)}]
      (is (= :horizontal (door/orientation w {:kind :building :portal? true :pos [1 1] :size [3 1]})))
      (is (= :vertical   (door/orientation w {:kind :building :portal? true :pos [1 1] :size [1 3]}))))))

(deftest door-system-opens-a-wanted-door-one-tick-at-a-time
  (testing "a pawn settled one cell away with the door as its next path cell
            (i.e. waiting to enter) makes the door swing open over :open-ticks"
    (let [pawn (-> (entity/make-pawn "p" [1 1])
                   (assoc :job {:path [[1 1] [2 1] [3 1]] :path-index 0}))
          w    (-> (bare-world)
                   (entity/add-entity (entity/make-door [2 1]))
                   (entity/add-entity pawn))
          did  (door-id w)]
      (is (= 5 (:open (entity/entity (tick-doors-n w 5) did))) "opens one per tick")
      (is (not (door/open? (entity/entity (tick-doors-n w 5) did))) "partway at tick 5")
      (let [d (entity/entity (tick-doors-n w 19) did)]
        (is (= 19 (:open d)) "reaches :open-ticks")
        (is (door/open? d) "and is fully open"))
      (is (= 19 (:open (entity/entity (tick-doors-n w 30) did)))
          "then clamps at :open-ticks, never past"))))

(deftest door-system-drifts-an-unwanted-door-closed
  (testing "with no pawn wanting it, an open door closes one tick at a time"
    (let [w   (-> (bare-world)
                  (entity/add-entity (assoc (entity/make-door [2 1]) :open 5)))
          did (door-id w)]
      (is (= 3 (:open (entity/entity (tick-doors-n w 2) did))) "5 -> 3 after 2 ticks")
      (is (= 0 (:open (entity/entity (tick-doors-n w 5) did))) "fully closed after 5")
      (is (= 0 (:open (entity/entity (tick-doors-n w 9) did))) "clamped at 0"))))

(deftest door-system-opens-a-multicell-gate-from-any-footprint-cell
  (testing "a 2-wide gate opens as a UNIT when a pawn waits to enter EITHER cell"
    (let [open-from
          (fn [pawn-pos next-cell]
            (let [pawn (-> (entity/make-pawn "p" pawn-pos)
                           (assoc :job {:path [pawn-pos next-cell] :path-index 0}))
                  w    (-> (bare-world)
                           (entity/add-entity (assoc (entity/make-door [2 1]) :size [2 1]))
                           (entity/add-entity pawn))]
              (:open (entity/entity (tick-doors-n w 20) (door-id w)))))]
      (is (= 19 (open-from [1 1] [2 1])) "pawn entering the LEFT gate cell opens it")
      (is (= 19 (open-from [4 1] [3 1])) "pawn entering the RIGHT gate cell opens the same gate"))))

(deftest a-door-stands-open-a-while-after-the-last-person
  (let [[w pawn] (entity/spawn (entity/add-entity (bare-world) (entity/make-door [2 1]))
                               (entity/make-pawn "p" [2 1]))
        did   (door-id w)
        w     (tick-doors-n w 19)
        gone  (entity/update-entity w (:id pawn) assoc :pos [0 0])
        open? #(door/open? (entity/entity % did))]
    (is (open? (tick-doors-n gone 55)))
    (is (not (open? (tick-doors-n gone 56))) "about two seconds")
    (is (zero? (:open (entity/entity (tick-doors-n gone 80) did))))
    (testing "not while they are still on their way out of it"
      (is (open? (tick-doors-n (entity/update-entity gone (:id pawn) assoc
                                                     :move {:from [2 1] :to [3 1] :elapsed 1 :cost 8})
                               200))))
    (testing "nor with something lying in it, which does not open a closed one"
      (is (open? (tick-doors-n (entity/add-entity gone (entity/make-item :wood [2 1])) 200)))
      (is (not (open? (tick-doors-n (entity/add-entity (tick-doors-n gone 80) (entity/make-item :wood [2 1]))
                                    200)))))))

(deftest door-system-is-a-noop-without-doors
  (let [w (-> (bare-world) (entity/add-entity (entity/make-pawn "p" [1 1])))]
    (is (identical? w (door/tick-doors-system w nil)) "no doors -> world untouched")))

;; ---------------------------------------------------------------------------
;; The movement gate.
;; ---------------------------------------------------------------------------

(deftest blocking?-is-true-only-for-a-not-yet-open-door
  (let [w   (-> (bare-world) (entity/add-entity (entity/make-door [2 1])))
        did (door-id w)]
    (is (door/blocking? w [2 1]) "a closed door blocks the step")
    (is (not (door/blocking? w [0 0])) "an empty cell never blocks")
    (let [w-open (entity/update-entity w did assoc :open 19)]
      (is (not (door/blocking? w-open [2 1])) "a fully open door does not block"))))

;; ---------------------------------------------------------------------------
;; Integration: the wait shows up end-to-end as extra crossing time.
;; ---------------------------------------------------------------------------

(defn- corridor-world
  "A 5x3 world walled top and bottom (a 1-wide corridor at y=1). Cell [2 1] is
   built with `mid-fn` ([pos] -> entity), or left open floor when nil. A pawn at
   [0 1]. Returns [world pawn-id]."
  [mid-fn]
  (let [w0   (world/initial-world {:width 5 :height 3})
        grid (reduce (fn [g x] (-> g (tile/set-tile x 0 :wall) (tile/set-tile x 2 :wall)))
                     (:grid w0) (range 5))
        base (assoc w0 :grid grid)
        w1   (if mid-fn (entity/add-entity base (mid-fn [2 1])) base)
        [w2 pawn] (entity/spawn w1 (entity/make-pawn "p" [0 1]))]
    [w2 (:id pawn)]))

(defn- ticks-to-reach [world pid target cap]
  (loop [w world, n 0]
    (cond
      (= target (:pos (entity/entity w pid))) n
      (>= n cap)                              nil
      :else (recur (simulation/tick w) (inc n)))))

(deftest pawn-waits-at-a-closed-door-then-crosses
  (testing "crossing a corridor with a door takes ~:open-ticks longer than with
            an open gap; the door never permanently blocks the route"
    (let [[dw dpid] (corridor-world entity/make-door)
          [ow opid] (corridor-world nil)
          dw (job/assign dw dpid (job/go-to [4 1]) job/forced-by-player)
          ow (job/assign ow opid (job/go-to [4 1]) job/forced-by-player)
          dt (ticks-to-reach dw dpid [4 1] 300)
          ot (ticks-to-reach ow opid [4 1] 300)]
      (is (some? dt) "the pawn crosses the door and reaches the far side")
      (is (some? ot) "the control pawn crosses the open gap")
      (is (<= 18 (- dt ot) 24)
          (str "the door added its 19-tick open time (doored " dt " vs open " ot ")")))))

(deftest pawn-crosses-a-multicell-gate
  (testing "a pawn waits for a 2-wide gate to open, then walks through both cells"
    (let [w0   (world/initial-world {:width 6 :height 3})
          grid (reduce (fn [g x] (-> g (tile/set-tile x 0 :wall) (tile/set-tile x 2 :wall)))
                       (:grid w0) (range 6))
          base (assoc w0 :grid grid)
          door (assoc (entity/make-door [2 1]) :size [2 1])      ; gate over [2 1]+[3 1]
          [w pawn] (entity/spawn (entity/add-entity base door)
                                 (entity/make-pawn "p" [0 1]))
          pid  (:id pawn)
          w    (job/assign w pid (job/go-to [5 1]) job/forced-by-player)]
      (is (some? (ticks-to-reach w pid [5 1] 300))
          "the pawn opens and crosses the multi-cell gate to the far side"))))

(deftest somebody-close-behind-does-not-wait-at-the-door
  (let [cross (fn [w pid] (ticks-to-reach (job/assign w pid (job/go-to [4 1]) job/forced-by-player)
                                          pid [4 1] 300))
        [w a] (corridor-world entity/make-door)
        w     (job/assign w a (job/go-to [4 1]) job/forced-by-player)
        ;; the second sets out as the first is through
        [w b] (entity/spawn (nth (iterate simulation/tick w) 45) (entity/make-pawn "q" [0 1]))]
    (is (= (apply cross (corridor-world nil)) (cross w (:id b))))))

(deftest a-door-on-the-path-is-still-reachable-and-passable
  (testing "the door is passable for planning; only the wait is at move time"
    (let [[dw dpid] (corridor-world entity/make-door)
          dw (job/assign dw dpid (job/go-to [4 1]) job/forced-by-player)
          arrived (ticks-to-reach dw dpid [4 1] 300)]
      (is (some? arrived) "a path exists through the door and the pawn completes it"))))
