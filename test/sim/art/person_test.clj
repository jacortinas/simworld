(ns sim.art.person-test
  "Every colonist part, drawn: well formed, inside the canvas, and distinct."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.art.forge  :as forge]
   [sim.art.person :as person]
   [sim.defs       :as defs]
   [sim.look       :as look]))

(def ^:private plain
  {:body :body/average :head :head/round :face :face/plain :hair :hair/bald :beard :beard/none
   :hat :hat/none :shirt :shirt/plain :coat :coat/none :skin :skin/tan :hair-color :hair-color/brown
   :shirt-color :cloth/blue :pants-color :trouser/ash :coat-color :leather/tan :hat-color :leather/tan})

(defn- parts [layer] (sort (keep (fn [[id e]] (when (= layer (:layer e)) id)) (defs/all :look))))

(deftest every-part-draws-from-every-side
  (doseq [layer [:body :head :face :hair :beard :hat :shirt :coat]
          id    (parts layer)
          face  [:south :east :north]]
    (is (= [] (forge/cell-problems (person/image (assoc plain layer id) face) {}))
        (str id " facing " face))))

(deftest every-part-is-its-own
  (testing "no two entries of a layer look alike from the front"
    (doseq [layer [:body :head :face :hair :beard :hat :shirt :coat]
            :let  [ids  (vec (parts layer))
                   imgs (mapv #(person/image (assoc plain layer %) :south) ids)]
            i (range (count ids)) j (range i)]
      (is (< 0.12 (forge/difference (imgs i) (imgs j))) (str (ids i) " looks like " (ids j))))))

(deftest west-mirrors-east
  (let [e (person/image plain :east) w (person/image plain :west) n (.getWidth e)
        back (java.awt.image.BufferedImage. n (.getHeight e) java.awt.image.BufferedImage/TYPE_INT_ARGB)]
    (doseq [x (range n) y (range (.getHeight e))] (.setRGB back (- n 1 (int x)) (int y) (.getRGB w (int x) (int y))))
    (is (< (forge/difference e back) 1.0 (forge/difference e w)))))

(deftest sleepers-close-their-eyes-and-take-their-hat-off
  (let [bare (person/image plain :asleep)]
    (is (< 0.0 (forge/difference bare (person/image plain :south))))
    (is (zero? (forge/difference bare (person/image (assoc plain :face :face/stern) :asleep))) "whoever they are")
    (doseq [hat (remove #{:hat/none} (parts :hat))]
      (is (zero? (forge/difference bare (person/image (assoc plain :hat hat) :asleep))) (str hat)))))

(deftest a-dangling-part-is-skipped
  (is (some? (person/image (assoc plain :hair :hair/no-such :coat nil :shirt :shirt/gone) :south))))

(deftest anyone-can-be-drawn
  (doseq [i (range 200)
          :let [l (look/roll {:name (str "P" i) :gender (if (even? i) :male :female) :age (+ 18 (rem i 60))})]]
    (is (= [] (forge/cell-problems (person/image l :south) {})) (pr-str l))))
