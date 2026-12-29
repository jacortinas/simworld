(ns sim.names-test
  "Which names are shown: none on another, nobody's coming and going while people stand still, and
   fast enough for a thousand."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.names :as names]
   [sim.rng :as rng])
  (:import
   (sim.render.names Plate)))

(def ^:private first-names ["Ada" "Bartholomew" "Cy" "Wilhelmina" "Jo" "Hassan" "Mira" "Leon"])

(defn- roll [seed i n] (first (rng/next-int (rng/derive-seed seed i) n)))

(defn- crowd
  "`n` people somewhere on 12 by 9 cells, seen at `zoom`: plates, some of them chosen or in trouble."
  [seed n zoom moved]
  (vec (for [i (range n)]
         (let [at (fn [salt cells] (/ (* 32.0 (+ (/ (roll seed (+ (* 7 i) salt) (* cells 32)) 32.0) (double moved))) (double zoom)))]
           (names/plate i i (nth first-names (rem i (count first-names))) (at 1 12) (at 2 9)
                        (case (long (roll seed (+ 5000 i) 12)) 0 :chosen 1 :pointed (2 3) :troubled nil))))))

(defn- ids [plates] (mapv #(.-id ^Plate %) plates))

(def ^:private zooms [0.4 0.8 1.5 2.2 3.0])

(deftest no-name-lies-on-another
  (doseq [seed (range 500)
          zoom zooms]
    (let [n     (+ 2 (long (roll seed 9999 40)))
          then  (names/choose (crowd seed n zoom 0) #{})
          named (names/choose (crowd (inc (* 1000 seed)) n zoom 0) (set (ids then)))   ; and they have all walked elsewhere
          plain (remove names/always? named)]
      (when-not (and (every? (fn [[i a]] (not-any? #(names/touch? a % 0) (concat (drop (inc (long i)) plain) (filter names/always? named))))
                             (map-indexed vector plain)))
        (is false (str "seed " seed " zoom " zoom))))))

(deftest nobody-comes-or-goes-while-people-stand-still
  (doseq [seed (range 500)
          zoom zooms]
    (let [people (crowd seed 30 zoom 0)
          named  (names/choose people #{})]
      (when-not (= (set (ids named)) (set (ids (names/choose people (set (ids named))))))
        (is false (str "seed " seed " zoom " zoom))))))

(deftest it-does-not-matter-who-is-looked-at-first
  (doseq [seed (range 50)]
    (let [people (crowd seed 40 2.0 0)]
      (is (= (ids (names/choose people #{3 7 9})) (ids (names/choose (rseq people) #{3 7 9})))))))

(defn- at [id x why] (names/plate id id "Ada" x 100 why))
(def ^:private wide (.-w ^Plate (at 1 0 nil)))

(deftest who-is-named-first
  (testing "the lower id, unless the other is named already"
    (is (= [1] (ids (names/choose [(at 2 5 nil) (at 1 0 nil)] #{}))))
    (is (= [2] (ids (names/choose [(at 2 5 nil) (at 1 0 nil)] #{2})))))
  (testing "but trouble comes before that"
    (is (= [3] (ids (names/choose [(at 2 5 nil) (at 3 0 :troubled)] #{2})))))
  (testing "the chosen and the one under the mouse are named whatever happens, the chosen first"
    (is (= [9 8 7] (ids (names/choose [(at 1 0 :troubled) (at 7 0 :pointed) (at 8 1 :chosen) (at 9 2 :chosen)] #{1 9}))))))

(deftest one-who-was-left-out-waits-for-room-to-spare
  (let [both (fn [gap named?] (ids (names/choose [(at 1 0 nil) (at 2 (+ wide gap) nil)] named?)))]
    (is (= [1 2] (both 1 #{1 2})) "side by side they stay")
    (is (= [1] (both -1 #{1 2})) "until they touch")
    (is (= [1] (both 7 #{1})) "a little room is not enough to come back")
    (is (= [1 2] (both 8.1 #{1})))))

(deftest names-come-and-go-slowly
  (is (= {1 0.5} (names/faded {} #{1} 100)))
  (is (= {1 1.0} (names/faded {1 0.75} #{1} 100)))
  (is (= {1 0.25} (names/faded {1 0.75} #{} 100)))
  (is (= {} (names/faded {1 0.75} #{} 1000))))

(deftest one-who-was-covered-waits-a-moment
  (let [at    (fn [id x why] (names/plate nil id "Ada" x 0 why))
        look  (fn [[waits was] plates ms] (names/patient waits was plates (names/choose plates was) ms))
        both  [(at 1 0 nil) (at 2 10 nil)]
        apart [(at 1 0 nil) (at 2 200 nil)]
        first-look (look [{} #{}] both 16)]
    (is (= #{1} (second first-look)))
    (is (= #{1 2} (second (look [{} #{}] apart 16))) "whoever comes into sight is named at once")
    (let [soon (look first-look apart 200)]
      (is (= #{1} (second soon)))
      (is (= [{} #{1 2}] (look soon apart 200)))
      (is (= #{1} (second (look (look soon both 16) apart 200))) "covered again, it begins anew"))
    (is (= #{1 2} (second (look first-look [(at 1 0 nil) (at 2 200 :chosen)] 16))) "the chosen do not wait")))

(deftest what-people-are-called
  (let [ada {:id 1 :name "Ada Reyes"} other {:id 2 :name "Ada de la Cruz"} jo {:id 3 :name "Jo"}]
    (is (= {1 "Ada" 3 "Jo"} (names/called [ada jo])))
    (is (= {1 "Ada R." 2 "Ada C." 3 "Jo"} (names/called [ada other jo])))
    (is (= {1 "Ada" 2 "Ada"} (names/called [ada (assoc other :faction :kilners)]))
        "a stranger takes nobody's name away")))

(deftest a-thousand-people-are-no-trouble
  (let [people (crowd 1 1000 1.0 0)
        named  (set (ids (names/choose people #{})))
        once   (fn [] (let [t (System/nanoTime)] (names/choose people named) (/ (- (System/nanoTime) t) 1e6)))]
    (dotimes [_ 200] (once))
    (is (< (nth (sort (repeatedly 101 once)) 50) 2.0) "0.5 ms on a quiet machine")))
