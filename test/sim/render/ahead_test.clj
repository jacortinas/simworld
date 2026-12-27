(ns sim.render.ahead-test
  "A running game shows the last world that was looked at, and is never far behind; a paused one shows
   what there is."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.ahead :as ahead]))

(def ^:private a {:clock 1}) (def ^:private b {:clock 2}) (def ^:private c {:clock 3})

(defn- frame [state newest at-once? ms] (ahead/next-state state newest at-once? (* ms 1000000)))
(defn- done! [state] (reset! (:done? (:coming state)) true) state)

(deftest one-after-the-other
  (let [s (frame nil a false 0)]
    (is (= [a nil] [(:drawn s) (:start s)]) "the first is drawn as it is")
    (let [s (frame s b false 16)]
      (is (= [a b] [(:drawn s) (:start s)]) "b is looked at, and a drawn until then")
      (let [t (frame s c false 32)]
        (is (= [a nil] [(:drawn t) (:start t)]) "one at a time"))
      (let [t (frame (done! s) c false 32)]
        (is (= [b c] [(:drawn t) (:start t)]) "and then on to the newest"))
      (is (nil? (:start (frame (frame (done! s) b false 32) b false 48))) "nothing to do when nothing is new"))))

(deftest never-far-behind
  (let [s (frame (frame nil a false 0) b false 16)]
    (is (= a (:drawn (frame s b false 100))))
    (is (= b (:drawn (frame s b false 200))) "whatever takes so long is not waited for")))

(deftest a-pause-shows-what-there-is
  (let [s (frame (frame (frame nil a false 0) b false 16) c true 32)]
    (is (= [c nil nil] ((juxt :drawn :start :coming) s)))))
