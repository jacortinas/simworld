(ns sim.derived-test
  "The comparing under all derived maps. It reads the fields of Clojure's own vectors, so if
   another Clojure lays them out in another way, it is this that has to say so."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.derived  :as derived])
  (:import
   (java.util BitSet Random)))

(defn- cells [^BitSet b] (some-> b .stream .toArray vec))

(deftest vectors-are-compared-by-what-they-do-not-share
  (let [r (Random. 1)]
    ;; round the sizes at which a vector gets another level, or its tail moves into the tree
    (doseq [n    [1 31 32 33 64 65 1023 1024 1025 1056 1057 1088 1089 32800 33000 62500]
            how  [:assoc :transient :built-anew]
            :let [a     (vec (repeat n :grass))
                  at    (into (sorted-set 0 (dec n)) (repeatedly 40 #(.nextInt r (int n))))
                  other (fn [i] (if (even? i) :stone nil))
                  b     (case how
                          :assoc      (reduce #(assoc %1 %2 (other %2)) a at)
                          :transient  (persistent! (reduce #(assoc! %1 %2 (other %2)) (transient a) at))
                          :built-anew (into [] (map-indexed (fn [i t] (if (at i) (other i) t))) a))]]
      (testing (str n " cells, " how)
        (is (= (vec at) (cells (derived/changed [a] [b]))))
        (is (= (vec at) (cells (derived/changed [b] [a]))) "the other way round")
        (is (= [] (cells (derived/changed [b] [b])))))))
  (testing "a vector that grew and shrank again is laid out like any other"
    (let [a (vec (range 33))
          b (pop (pop (into a (range 1100))))
          c (loop [b b] (if (< 33 (count b)) (recur (pop b)) b))]
      (is (= [] (cells (derived/changed [a] [c])))))))

(deftest boolean-arrays-are-compared-cell-by-cell
  (let [a (boolean-array 5000) b (aclone a)]
    (doseq [i [0 1 2 77 4999]] (aset b i true))
    (is (= [0 1 2 77 4999] (cells (derived/changed [a] [b]))))
    (is (identical? a (derived/or-same a (aclone a))))
    (is (identical? b (derived/or-same a b)))
    (is (identical? b (derived/or-same nil b)))))

(deftest what-cannot-be-compared-is-made-in-full
  (let [a (vec (range 1000))]
    (is (nil? (derived/changed [a] [(vec (range 1001))])) "another size of map")
    (is (nil? (derived/changed [a 20] [(assoc a 3 0) 50])) "as many cells, but another width")
    (is (nil? (derived/changed [a {:defs 1}] [a {:defs 2}])) "other content")
    (is (nil? (derived/changed [a] [(mapv inc a)])) "too many cells")
    (is (nil? (derived/changed [a] [nil])))
    (is (nil? (derived/changed [a] [a 1])))
    (is (= [3 7] (cells (derived/changed [a 2000 a] [(assoc a 7 0) (Long. 2000) (assoc a 3 0)])))
        "a number is compared as one, and the cells of all inputs come together")))

(defn- world-with
  "A 10 x 10 map with these entities on it."
  [kind & es]
  {:grid     {:width 10 :height 10}
   :entities (into {} (map (juxt :id identity)) es)
   :kinds    {kind (into (sorted-set) (map :id) es)}})

(deftest what-stands-is-compared-by-what-matters-to-a-map
  (let [wall    (fn [id pos & more] (merge {:id id :kind :building :def :wall :state :built :pos pos} (apply hash-map more)))
        before  (derived/standing (world-with :building (wall 1 [1 0]) (wall 3 [3 0]) (wall 5 [8 0] :size [3 2])) :building)
        after   (fn [& es] (derived/standing (apply world-with :building es) :building))
        differ  (fn [now] (cells (derived/changed [before] [now])))]
    (is (identical? before (after (wall 1 [1 0]) (wall 3 [3 0] :hp 5) (wall 5 [8 0] :size [3 2])))
        "nothing that a map asks about")
    (is (= [1] (differ (after (wall 3 [3 0]) (wall 5 [8 0] :size [3 2])))) "one is gone")
    (is (= [8 9 18 19 22] (differ (after (wall 1 [1 0]) (wall 3 [3 0]) (wall 4 [2 2]))))
        "one came, and one that covers more than a cell, and hangs over the edge, is gone")
    (is (= [3] (differ (after (wall 1 [1 0]) (wall 3 [3 0] :state :blueprint) (wall 5 [8 0] :size [3 2])))) "the same id, built")
    (is (= [3 45] (differ (after (wall 1 [1 0]) (wall 3 [5 4]) (wall 5 [8 0] :size [3 2])))) "another game, where 3 is elsewhere"))
  (let [tree   (fn [growth] (world-with :tree {:id 1 :kind :tree :def :tree :pos [4 4] :growth growth}))]
    (is (identical? (derived/standing (tree 0.1) :tree) (derived/standing (tree 0.2) :tree)) "it grew, and that is all")))

(deftest a-map-is-kept-for-the-last-few-worlds
  (let [cache (atom nil)
        made  (atom [])
        a     (vec (range 100))
        ask   (fn [v] (derived/kept cache [v]
                                    (fn [_] (swap! made conj :full) v)
                                    (fn [_ cells _] (swap! made conj (.cardinality ^BitSet cells)) v)))
        b     (assoc a 5 :b)
        c     (assoc b 6 :c)]
    (is (= [a b c a b c] (mapv ask [a b c a b c])))
    (is (= [:full 1 1] @made) "each once, and all but the first by mending")
    (testing "what comes out no different is the object that was there"
      (is (identical? c (ask (assoc c 5 :b))) "=, but another vector")
      (is (= [:full 1 1] @made)))
    (testing "threads that make the same map at the same time get the same object"
      (doseq [i (range 50)]
        (let [v    (assoc a 9 i)
              gate (promise)
              all  (doall (repeatedly 4 #(future @gate (derived/kept cache [v] (fn [_] (Object.)) (fn [_ _ _] (Object.))))))]
          (deliver gate true)
          (is (apply identical? (take 2 (map deref all))))
          (is (= 1 (count (distinct (map deref all))))))))))

(deftest maps-that-take-turns-are-each-mended-from-their-own
  (let [cache (atom nil)
        made  (atom [])
        ask   (fn [v] (derived/kept cache [v]
                                    (fn [_] (swap! made conj :full) v)
                                    (fn [old cells was]
                                      (swap! made conj (.cardinality ^BitSet cells))
                                      (is (identical? old (first was)))
                                      v)))
        here  (vec (repeat 2000 :grass))
        there (vec (repeat 2000 :stone))
        quiet (vec (repeat 2000 :water))]
    (ask quiet)
    (reduce (fn [[a b] i]
              (let [a (assoc a i :dug) b (assoc b i :dug)]
                (is (= [a b] [(ask a) (ask b)]))
                [a b]))
            [here there] (range 40))
    (is (= (concat [:full :full :full] (repeat 78 1)) @made) "each in full once, and then only what was dug")
    (testing "one where nothing happens is not driven out by those where much does"
      (is (identical? quiet (ask quiet)))
      (is (= 81 (count @made)))))
  (testing "of one map no more are kept than when there was only one"
    (let [cache (atom nil)
          ask   (fn [v] (derived/kept cache [v] (fn [_] v) (fn [_ _ _] v)))]
      (reduce (fn [v i] (ask (assoc v i :dug))) (vec (repeat 2000 :grass)) (range 40))
      (is (= 4 (count @cache))))))

(deftest what-is-remembered-is-remembered-for-each-map
  (let [cache (atom nil)]
    (is (nil? (derived/latest cache {:map-id 1})))
    (is (= :a (derived/remember! cache {:map-id 1} :a)))
    (derived/remember! cache {:map-id 2} :b)
    (derived/remember! cache {} :of-none)
    (is (= [:a :b :of-none] (map #(derived/latest cache %) [{:map-id 1} {:map-id 2} {}])))
    (doseq [i (range 100)] (derived/remember! cache {:map-id i} i))
    (is (>= 12 (count @cache)) "but not for all there ever were")
    (is (= 99 (derived/latest cache {:map-id 99})))))
