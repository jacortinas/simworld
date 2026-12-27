(ns sim.ui.crash-notice-test
  (:require
   [clojure.string      :as str]
   [clojure.test        :refer [deftest is]]
   [sim.ui.crash-notice :as notice]
   [sim.ui.old-panel        :as panel]))

(deftest it-says-what-happened-and-where-the-colony-is
  (let [s (notice/text {:tick 42 :error "boom" :file "saves/crash-42.npy"})]
    (is (every? #(str/includes? s %) ["42" "boom" "saves/crash-42.npy"])))
  (is (str/includes? (notice/text {:tick 42 :error "boom" :file nil}) "could not be saved"))
  (is (< (count (notice/text {:tick 1 :error (apply str (repeat 5000 "x")) :file nil})) 400)
      "an endless message is cut"))

(deftest it-fits-the-window
  (is (panel/fits? (notice/rect 1280 800) 1280 800)))
