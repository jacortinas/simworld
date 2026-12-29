(ns sim.render.dark-test
  "How the inside of a mountain looks: always to be read, and people always to be found."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.render.dark :as dark]))

(def ^:private paints
  "Every kind of paint, from as dark as floors are to white."
  (for [r [0.08 0.2 0.45 0.7 1.0] g [0.08 0.2 0.45 0.7 1.0] b [0.08 0.2 0.45 0.7 1.0]] [r g b]))

(def ^:private lights
  "None, faint, mushrooms, a torch and full light."
  [[0.0 0.0 0.0] [0.05 0.04 0.02] [0.05 0.2 0.15] [0.5 0.3 0.12] [1.0 1.0 1.0]])

(def ^:private ways
  (for [light lights sight [0.0 0.3 0.6 1.0]] {:light light :sight sight}))

(deftest what-is-known-is-never-black
  (doseq [paint paints way ways body? [false true]]
    (is (< 0.09 (dark/lightness (dark/look paint (assoc way :body? body?)))))))

(deftest people-are-lighter-than-the-floor
  (testing "of the same paint, in any light and in none"
    (doseq [paint paints way ways
            :when (< (apply max paint) 1.0)]
      (is (< (dark/lightness (dark/look paint way)) (+ 1e-9 (dark/lightness (dark/look paint (assoc way :body? true))))))))
  (testing "and clearly, where nobody brings a light"
    (doseq [sight [0.0 0.6] paint [[0.3 0.3 0.3] [0.3 0.2 0.15] [0.2 0.2 0.35]]]
      (is (< (* 1.2 (dark/lightness (dark/look paint {:sight sight})))
             (dark/lightness (dark/look paint {:sight sight :body? true})))))))

(deftest nothing-gets-darker-for-a-light-or-for-somebody-near
  (doseq [paint paints body? [false true]]
    (let [as (fn [light sight] (dark/lightness (dark/look paint {:light light :sight sight :body? body?})))]
      (doseq [light lights]
        (is (<= (- (as [0.0 0.0 0.0] 0.0) 1e-9) (as light 0.0)) (pr-str paint light)))
      (is (< (as [0.0 0.0 0.0] 0.0) (as [0.0 0.0 0.0] 0.6)) "whoever comes near makes it lighter"))))

(deftest color-comes-from-light-alone
  (let [spread (fn [c] (- (apply max c) (apply min c)))
        red    [0.7 0.2 0.15]]
    (is (< (spread (dark/look red {})) 0.06) "a memory is grey")
    (is (< (* 4 (spread (dark/look red {}))) (spread (dark/look red {:light [0.9 0.7 0.5]}))))))
