(ns sim.ui.size-test
  "The size of the interface: which ones a window has room for, what a unit is, and that nobody
   is ever stuck with one they cannot read."
  (:require
   [clojure.java.io :as io]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.settings    :as settings]
   [sim.ui.size     :as size]))

(use-fixtures :each
  (fn [run]
    (let [now @size/now
          file (java.io.File/createTempFile "settings" ".edn")]
      (binding [settings/*path* (str file)]
        (try (run)
             (finally (reset! size/now now) (reset! size/trial nil) (.delete file)
                      (binding [settings/*path* "there/is/no/such.edn"] (settings/load!))))))))

(def ^:private windows [[800 600] [1280 720] [1280 800] [1440 900] [1920 1080] [2560 1440] [3840 2160] [1366 768] [1001 701]])

(deftest a-size-is-offered-when-there-is-room-for-it
  (is (= [[75] [75 100] [75 100 125] [75 100 125 150 175] size/sizes]
         (map #(apply size/offered %) [[800 600] [1280 720] [1280 800] [1920 1080] [2560 1440]])))
  (doseq [[w h] windows p (rest (size/offered w h))]
    (let [[uw uh] (:room (size/measure w h 1.0 p))]
      (is (and (<= 960 (long uw)) (<= 600 (long uh))) [w h p]))))

(deftest auto-is-large-only-when-there-is-plenty-of-room
  (is (= [75 100 100 100 150 200] (map #(apply size/automatic %) [[800 600] [1280 800] [1366 768] [1920 1080] [2560 1440] [3840 2160]]))))

(deftest what-does-not-fit-any-more-gives-way
  (is (= 200 (size/in-force 200 2560 1440)))
  (is (= 125 (size/in-force 200 1280 800)) "a smaller window")
  (is (= 75 (size/in-force 200 640 480)))
  (is (= 200 (:wanted (size/measure 1280 800 1.0 200))) "but it is not forgotten"))

(deftest everything-comes-to-whole-pixels
  (doseq [[w h] windows density [1.0 2.0] percent size/sizes]
    (let [{:keys [fine room hairline]} (size/measure w h density percent)
          whole? (fn [units] (< (Math/abs (- (* (double units) (double fine)) (Math/rint (* (double units) (double fine))))) 1e-6))]
      (is (whole? 4) [percent density])
      (is (every? #(zero? (rem (long %) 4)) room))
      (is (whole? hairline))
      (is (<= 1.0 (+ 1e-9 (* (double hairline) (double fine)))) "a line is never thinner than a pixel"))))

(deftest the-mouse-is-measured-in-units-too
  (doseq [percent [75 125]]
    (size/window! 1280 800 2.0)
    (reset! size/now (size/measure 1280 800 2.0 percent))
    (let [[_ rh] (size/room)
          s      (/ percent 100.0)]
      (is (= [0.0 (double rh)] (size/at-px 0 800)) "the bottom left corner is that of the room")
      (is (= [(/ 100 s) (- (double rh) (/ 60 s))] (size/at-px 100 740)))
      (is (= [(/ 100 s) (/ 60 s)] (size/over-map [100 60]))))))

(deftest a-new-size-goes-back-by-itself
  (size/window! 1280 800 1.0)
  (size/try! 125 1000)
  (is (= 125 (:percent @size/now)))
  (is (= 12 (size/seconds-left 1000)))
  (size/tick! 12999)
  (is (= 125 (:percent @size/now)) "not yet")
  (size/tick! 13000)
  (is (= 100 (:percent @size/now)))
  (is (nil? (size/seconds-left 13000)))
  (testing "one after the other, it goes back to the last one that was kept"
    (size/try! 125 1000)
    (size/try! 75 5000)
    (size/tick! 13000)
    (is (= 75 (:percent @size/now)))
    (size/tick! 17000)
    (is (= 100 (:percent @size/now)))))

(deftest a-size-that-is-kept-is-there-in-the-next-run
  (size/window! 1280 800 1.0)
  (size/try! 125 1000)
  (is (not (re-find #"125" (slurp settings/*path*))) "nothing is written while it is on trial")
  (size/keep!)
  (size/tick! 99999)
  (is (= 125 (:percent @size/now)))
  (reset! size/now (size/measure 1280 800 1.0 :auto))
  (settings/load!)
  (size/start!)
  (is (= 125 (:percent @size/now)))
  (testing "and the key puts it back"
    (size/try! 75 1000)
    (size/reset-size!)
    (is (= [100 nil] [(:percent @size/now) @size/trial]))
    (is (= :auto (:size (read-string (slurp settings/*path*)))))))

(deftest what-changes-nothing-is-not-on-trial
  (size/window! 1280 800 1.0)
  (size/try! 100 1000)
  (is (= [100 nil 100] [(:percent @size/now) @size/trial (settings/chosen-of :size)]))
  (size/try! 125 1000)
  (size/try! 100 2000)
  (is (nil? @size/trial) "back to where it came from"))

(deftest a-broken-file-counts-for-nothing
  (doseq [text ["" "{:size" "[1 2]" "{:size \"large\"}" "{:size -3}" "{:size :huge}"]]
    (spit (io/file settings/*path*) text)
    (settings/load!)
    (is (= :auto (settings/chosen-of :size)) text)))
