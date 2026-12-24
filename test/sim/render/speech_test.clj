(ns sim.render.speech-test
  "Which speech bubbles there are, and where; the drawing itself is not tested."
  (:require
   [clojure.test              :refer [deftest is testing use-fixtures]]
   [sim.defs                  :as defs]
   [sim.entity                :as entity]
   [sim.render.layers.speech  :as speech]
   [sim.social.opinion        :as opinion]
   [sim.social.talk           :as talk]
   [sim.world                 :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- camp []
  (reduce entity/add-entity (assoc (world/initial-world {:width 20 :height 20 :seed 3}) :clock 1000)
          [(entity/make-pawn "Ana" [5 5]) (entity/make-pawn "Bo" [7 5])]))

(defn- person [w i] (nth (entity/colonists w) i))

(deftest a-bubble-over-the-one-who-spoke-for-a-moment
  (let [w    (talk/talk (camp) :insult (person (camp) 0) (person (camp) 1) 1)
        said (fn [later i] (:kind (speech/said-now (update w :clock + later) (person w i))))]
    (is (= :insult (said 0 0) (said 74 0)))
    (is (nil? (said 75 0)))
    (is (nil? (said 0 1)) "none over whom it was said to")
    (testing "an answer does not hide what was said before"
      (let [w (talk/talk (update w :clock + 20) :small-talk (person w 1) (person w 0) 2)]
        (is (= [:insult :small-talk] (map #(:kind (speech/said-now w (person w %))) [0 1])))))))

(deftest every-kind-of-talk-has-a-picture
  (doseq [id (defs/ids :talk)]
    (is (defs/graphic (:picture (defs/entry :talk id))) (name id))))

(deftest a-bubble-sits-on-the-head-and-leans-to-the-other
  (let [body [100.0 50.0 20.0 40.0]
        [rx ry s] (speech/bubble-rect body 32.0 false)
        [lx ly _] (speech/bubble-rect body 32.0 true)]
    (is (= 32.0 s))
    (is (= ry ly))
    (is (< 80.0 ry 90.0) "just below the crown, where its tail ends")
    (is (< 100.0 rx 110.0))
    (is (< 110.0 (+ lx s) 120.0))))

(deftest bubbles-are-readable-from-afar
  (let [on-screen (fn [zoom] (/ (* 32.0 (speech/bubble-size zoom)) zoom))]
    (is (< 28 (on-screen 1.0)))
    (is (< 28 (on-screen 2.0)))
    (is (= (speech/bubble-size 9.0) (speech/bubble-size 5.0)) "up to a point")))

(deftest dust-only-where-they-are-at-each-other
  (is (nil? (speech/dust-rect [0.0 0.0] [64.0 0.0] 32)))
  (let [[x _ size] (speech/dust-rect [0.0 0.0] [32.0 0.0] 32)]
    (is (= 16.0 (+ x (/ size 2))))))

(deftest lines-go-to-friends-and-rivals-only
  (let [w0   (entity/add-entity (camp) (entity/make-pawn "Cy" [9 9]))
        [a b c] (entity/colonists w0)
        feel (fn [w q kind n] (nth (iterate #(entity/update-entity % (:id a) opinion/remember 1000 q kind 1.0) w) n))
        ties #(map (fn [[p word _]] [(:name p) word]) (speech/ties % (:id a)))]
    (is (empty? (ties w0)))
    (is (= [["Bo" :friend] ["Cy" :rival]] (ties (-> w0 (feel b :deep-talk 3) (feel c :insulted 3)))))
    (is (nil? (speech/ties w0 999)))))
