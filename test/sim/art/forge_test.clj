(ns sim.art.forge-test
  "The automatic art review, run on everything that ships."
  (:require
   [clojure.java.io :as io]
   [clojure.test    :refer [deftest is testing]]
   [sim.art.forge   :as forge]
   [sim.art.ink     :as ink])
  (:import (java.awt.image BufferedImage) (javax.imageio ImageIO)))

(deftest shipped-art-passes-review
  (is (= [] (forge/problems))))

(deftest review-catches-bad-art
  (let [probs (fn [f] (forge/cell-problems (ink/render 128 128 f) {}))]
    (is (= ["nearly empty"] (probs (fn [_]))))
    (is (= ["cut off at the edge of its cell"] (probs #(ink/part! % (ink/oval 120 64 30 30) [60 40 120]))))
    (is (= ["blends into grass"] (probs #(ink/fill! % (ink/oval 64 64 30 30) [102 133 77]))))
    (is (= [] (probs #(ink/part! % (ink/oval 64 64 30 30) [60 40 120]))))))

(deftest committed-images-are-what-the-code-draws
  (testing "edit the drawing code, then (forge/build!). A little slack: antialiasing
            may round differently on another JDK."
    (doseq [[k spec] (forge/images)]
      (let [^BufferedImage want (forge/image spec)
            ^BufferedImage have (ImageIO/read (io/file (forge/path k)))]
        (is (= [(.getWidth want) (.getHeight want)] [(.getWidth have) (.getHeight have)]) (name k))
        (is (< (forge/difference want have) 1.0) (str (name k) " is stale: run (sim.art.forge/build!)"))))))

(deftest paths-fail-loudly
  (is (some? (ink/path "M0 0 L10 0 Q10 10 0 10 Z")))
  (doseq [bad ["M0 0 l10 0" "M0 0 L10" "M0 0 C1 2 3 4" "hello"]]
    (is (thrown? clojure.lang.ExceptionInfo (ink/path bad)) bad)))
