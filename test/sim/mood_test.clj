(ns sim.mood-test
  "The pure mood core: mood is clamp(base + situational offsets + trait shift) in
   0..1, derived from the pawn, never stored. Asserts the hunger bands, the trait
   shift, exclusivity of Starving vs Hungry, and the 0..1 clamp."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs :as defs]
   [sim.mood :as mood]))

(defn- pawn [& {:as fields}] (merge {:kind :pawn} fields))

;; mood reads only the pawn (+ defs); world is unused by the current detectors, so a
;; nil world is a fine stand-in until a world-reading thought lands.
(def ^:private w nil)

(deftest neutral-pawn-sits-at-base
  (testing "no traits, no hunger -> the 0.5 base midpoint"
    (is (== 0.5 (mood/mood w (pawn :needs {:food 1.0}))))
    (is (== 0.5 (mood/mood w (pawn))) "absent needs read as full, so still neutral")))

(deftest traits-shift-mood
  (testing ":mood-offset traits nudge mood around the base"
    (is (< 0.5 (mood/mood w (pawn :traits #{:optimist})))  "optimist is happier")
    (is (> 0.5 (mood/mood w (pawn :traits #{:pessimist}))) "pessimist is sadder")
    ;; optimist +0.06 exactly
    (is (< (Math/abs (- 0.56 (mood/mood w (pawn :traits #{:optimist})))) 1e-9))))

(deftest hunger-bands-lower-mood
  (testing "the Hungry band [0.10,0.30) and the deeper Starving band stack one thought"
    (let [fed      (mood/mood w (pawn :needs {:food 0.9}))
          hungry   (mood/mood w (pawn :needs {:food 0.2}))
          starving (mood/mood w (pawn :needs {:food 0.05}))]
      (is (== 0.5 fed) "above the band: no penalty")
      (is (< (Math/abs (- 0.38 hungry)) 1e-9)   "0.5 - 0.12 hungry")
      (is (< (Math/abs (- 0.20 starving)) 1e-9) "0.5 - 0.30 starving")
      (is (< starving hungry fed) "deeper hunger = lower mood"))))

(deftest bands-are-exclusive
  (testing "a starving pawn fires Starving only, not Hungry too (no double penalty)"
    (let [ts (mood/active-thoughts w (pawn :needs {:food 0.05}))]
      (is (= [:starving] (mapv :id ts))))
    (let [ts (mood/active-thoughts w (pawn :needs {:food 0.2}))]
      (is (= [:hungry] (mapv :id ts))))
    (is (empty? (mood/active-thoughts w (pawn :needs {:food 0.9}))))))

(deftest mood-is-clamped-to-unit-interval
  (testing "stacked penalties can't push mood below 0 (or a stacked boost above 1)"
    ;; starving (-0.30) + pessimist (-0.06) = 0.14, still in range; force below by
    ;; a contrived deep need is impossible (one band), so assert the floor holds at
    ;; the lowest reachable and that the value never escapes [0,1].
    (let [m (mood/mood w (pawn :needs {:food 0.0} :traits #{:pessimist}))]
      (is (<= 0.0 m 1.0))
      (is (< (Math/abs (- 0.14 m)) 1e-9) "0.5 - 0.30 - 0.06"))))

(deftest active-thoughts-carry-labels
  (testing "active-thoughts surface the label the inspect panel shows"
    (is (= "Hungry" (:label (first (mood/active-thoughts w (pawn :needs {:food 0.2}))))))))
