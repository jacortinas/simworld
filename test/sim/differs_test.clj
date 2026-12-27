(ns sim.differs-test
  "What walks only the parts two maps do not share finds what a look at everything finds."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.differs  :as differs])
  (:import
   (java.util Random)))

(deftype Same [n]                         ; keys of one hash, for the nodes where they collide
  Object
  (hashCode [_] (int (rem (long n) 3)))
  (equals [_ o] (and (instance? Same o) (= n (.-n ^Same o)))))

(defn- found [old new]
  (let [out (volatile! [])]
    (differs/each old new (fn [k a b] (vswap! out conj [k a b])))
    @out))

(defn- by-looking [old new]
  (set (for [k (into (set (keys old)) (keys new))
             :let [a (get old k) b (get new k)]
             :when (not (identical? a b))]
         [k a b])))

(deftest finds-what-differs
  (doseq [make-key [identity #(->Same %)]
          size     [0 5 9 40 300 9000]
          seed     (range 6)]
    (let [rnd  (Random. (+ seed (* 31 (long size))))
          full (* 2 (max 4 (long size)))
          old  (into (hash-map) (repeatedly size (fn [] [(make-key (.nextInt rnd full)) (Object.)])))
          new  (reduce (fn [m _]
                         (let [k (make-key (.nextInt rnd full))]
                           (case (.nextInt rnd 3) 0 (dissoc m k) (assoc m k (Object.)))))
                       old (range (.nextInt rnd (min 60 (inc full)))))
          got  (found old new)]
      (is (= (by-looking old new) (set got)) [size seed])
      (is (= (count got) (count (set got))) "each of them once")
      (is (= (by-looking new old) (set (found new old))) "and the other way round"))))

(deftest looks-only-at-what-is-not-shared
  (let [old (into {} (map (fn [i] [i (Object.)])) (range 10000))
        new (assoc old 77 (Object.))
        t0  (System/nanoTime)]
    (dotimes [_ 1000] (differs/each old new (fn [_ _ _])))
    (is (> 100.0 (/ (- (System/nanoTime) t0) 1e6)) "a thousand times in a tenth of a second")
    (testing "the same map" (is (= [] (found old old))))))
