(ns sim.social.opinion-test
  "What is remembered of somebody, for how long, and what it makes of the opinion of them."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.calendar       :as calendar]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.mood           :as mood]
   [sim.social.opinion :as opinion]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day calendar/ticks-per-day)

(defn- pawn [name x & {:as more}]
  (merge (dissoc (entity/make-pawn name [x 5]) :traits :skills) {:age 30} more))

(defn- camp [& people]
  (reduce entity/add-entity (assoc (world/initial-world {:width 20 :height 20 :seed 3}) :clock 1000) people))

(defn- people [w] (entity/colonists w))

(defn- feel
  "`w` after the first pawn felt `kind` about the second, `n` times, now."
  [w kind n]
  (let [[a b] (people w)]
    (nth (iterate #(entity/update-entity % (:id a) opinion/remember (:clock w) b kind 1.0) w) n)))

(defn- points
  "What the memories of the first about the second are worth, `days` later, without nature."
  [w label days]
  (let [w     (update w :clock + (long (* days day)))
        [a b] (people w)]
    (or (some #(when (= label (:label %)) (:points %)) (opinion/reasons w a b)) 0)))

(defn- opinions [w] (let [[a b] (people w)] [(opinion/opinion w a b) (opinion/opinion w b a)]))

(deftest an-insult-is-held-against-one-of-them-only
  (let [w0 (camp (pawn "Ana" 5) (pawn "Bo" 6))
        w  (feel w0 :insulted 1)]
    (is (= [-15 0] (mapv - (opinions w) (opinions w0))))))

(deftest a-memory-counts-in-full-and-then-fades
  (let [w (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) :insulted 1)]
    (is (= [-15 -15 -7 0] (mapv #(points w "insults" %) [0 13.9 17 20.1])))))

(deftest each-older-one-of-a-kind-counts-for-less
  (let [w (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) :slighted 3)]
    (is (= (Math/round (* -5 (+ 1 0.9 0.81))) (points w "slights" 0)))))

(deftest only-so-many-of-a-kind-are-kept
  (let [w     (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) :rescued-me 9)
        [a b] (people w)]
    (is (= 3 (count (get-in a [:social :about (:id b) :felt :rescued-me]))))))

(deftest small-talk-adds-up-to-ten-and-is-lost-by-the-day
  (let [w     (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) :small-talk 40)
        [a b] (people w)]
    (is (= [10 7 0] (mapv #(points w "small talk" %) [0 3 11])))
    (is (= 1 (count (get-in a [:social :about (:id b) :felt :small-talk]))) "it is one number, however often")))

(deftest what-is-over-is-forgotten-and-so-is-whoever-nothing-is-left-about
  (let [w     (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) :insulted 2)
        [a _] (people w)]
    (is (seq (get-in (opinion/forget a (+ 1000 (* 19 day))) [:social :about])))
    (is (= {} (get-in (opinion/forget a (+ 1000 (* 21 day))) [:social :about])))))

(deftest an-opinion-stays-within-a-hundred
  (let [w (camp (pawn "Ana" 5) (pawn "Bo" 6))]
    (is (= -100 (first (opinions (feel (feel w :insulted 10) :slighted 10)))))
    (is (= 100 (first (opinions (feel (feel w :deep-talk 10) :kind-words 10)))))))

(deftest what-speaks-for-an-opinion-is-told-first
  (let [w     (-> (camp (pawn "Ana" 5) (pawn "Bo" 6 :traits #{:grating-voice})) (feel :rescued-me 1) (feel :slighted 1))
        [a b] (people w)]
    (is (= ["that voice" "slights" "carried me to bed"]
           (filter #{"that voice" "slights" "carried me to bed"} (map :label (opinion/reasons w a b)))))))

(deftest friend-and-rival-begin-beyond-twenty
  (is (= [:rival :acquaintance :acquaintance :friend] (mapv opinion/standing [-21 -20 20 21]))))

(deftest two-people-fit-the-same-from-both-sides
  (let [w (camp (pawn "Ana" 5) (pawn "Bo" 6 :age 33) (pawn "Cy" 7 :age 70))
        [a b c] (people w)]
    (is (= (opinion/fit w a b) (opinion/fit w b a)))
    (testing "and in another world others do"
      (is (not= (opinion/fit w a b) (opinion/fit (assoc w :rng-seed 4) a b))))
    (testing "the years between them count"
      (is (< 0.8 (- (opinion/fit w a (assoc b :age 30)) (opinion/fit w a (assoc b :age 60))))))
    (is (some? c))))

(deftest traits-are-held-against-people
  (let [plain (camp (pawn "Ana" 5) (pawn "Bo" 6))
        voice (camp (pawn "Ana" 5) (pawn "Bo" 6 :traits #{:grating-voice}))
        idle  (fn [mine] (camp (pawn "Ana" 5 :traits mine) (pawn "Bo" 6 :traits #{:lazy})))]
    (is (= 0 (points plain "that voice" 0)))
    (is (= -25 (points voice "that voice" 0)))
    (testing "laziness only by those who work hard"
      (is (= 0 (points (idle #{}) "lazy" 0)))
      (is (= -20 (points (idle #{:hard-worker}) "lazy" 0))))))

(deftest those-who-began-together-have-that
  (let [w  (camp (pawn "Ana" 5) (pawn "Bo" 6) (pawn "Cy" 7))
        [a b c] (people w)
        w  (assoc-in w [:social :founders] #{(:id a) (:id b)})
        together (fn [p q days] (some #(when (= "the first days" (:label %)) (:points %))
                                      (opinion/reasons (assoc w :clock (* days day)) p q)))]
    (is (= 15 (together a b 1)))
    (is (nil? (together a c 1)))
    (is (nil? (together a b 21)))))

(deftest an-insult-hurts-for-two-days
  (let [w     (feel (camp (pawn "Ana" 5) (pawn "Bo Vance" 6)) :insulted 1)
        later (fn [days] (let [w (update w :clock + (long (* days day)))]
                           (filter #(= :social/insulted (:id %)) (mood/active-thoughts w (first (people w))))))]
    (is (= [{:label "Insulted by Bo Vance" :offset -0.05}] (map #(select-keys % [:label :offset]) (later 1))))
    (is (empty? (later 2.1)))))

(deftest many-insults-are-one-thought
  (let [w       (camp (pawn "Ana" 5) (pawn "Bo" 6) (pawn "Cy" 7))
        [a b c] (people w)
        w       (-> w (entity/update-entity (:id a) opinion/remember 900 b :insulted 1.0)
                    (entity/update-entity (:id a) opinion/remember 950 c :insulted 1.0))
        [t & more] (opinion/thoughts w (entity/entity w (:id a)))]
    (is (nil? more))
    (is (= "Insulted by Cy and others" (:label t)))
    (is (< (Math/abs (- -0.095 (double (:offset t)))) 1e-9))))
