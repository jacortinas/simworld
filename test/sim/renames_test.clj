(ns sim.renames-test
  "What has another name now is found under it, in whatever data there is."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.renames  :as renames]))

(def ^:private table
  (renames/table [{:name "Big Drum" :prefix "big-drum" :was [["Drum" "drum"] ["Tom" "tom"]]
                   :renamed {:drum/skin :big-drum/leather, :big-drum/leather :big-drum/hide, :big-drum/old-wall :wall}}
                  {:name "Reed" :prefix "reed" :was [] :renamed {:reed/a :reed/b, :reed/b :reed/a}}]))

(defrecord Thing [def n])

(deftest every-name-is-followed-to-the-end
  (is (= [:big-drum/hide :big-drum/hide :big-drum/hide :big-drum/play :big-drum/play :wall :drum :skin nil]
         (map #(renames/name-now table %) [:drum/skin :big-drum/leather :tom/leather :drum/play :tom/play :drum/old-wall :drum :skin :reed/a])))
  (is (= ["Big Drum" "Big Drum" "Reed"] (map #(renames/mod-now table %) ["Tom" "Big Drum" "Reed"]))))

(deftest names-are-found-wherever-they-are
  (let [now #(renames/now table %)]
    (is (= {:big-drum/hide 1, :b [:big-drum/play #{:big-drum/hide 2} (list 'x :big-drum/play)], [:thing :big-drum/hide] (->Thing :big-drum/hide 3)}
           (now {:drum/skin 1, :b [:drum/play #{:drum/skin 2} (list 'x :drum/play)], [:thing :drum/skin] (->Thing :drum/skin 3)})))
    (is (= [:reed/a "drum" 'drum/play nil 1.5] (now [:reed/a "drum" 'drum/play nil 1.5])) "a ring leads nowhere, and only keywords are names")
    (testing "and all stays what it was"
      (is (= [Thing clojure.lang.PersistentTreeMap clojure.lang.PersistentTreeSet clojure.core.Vec]
             (map class (now [(->Thing :drum/skin 1) (sorted-map 1 :drum/skin) (sorted-set :drum/skin :drum/play) (vector-of :long 1 2)]))))
      (is (= {:from :here} (meta (now (with-meta {:drum/skin 1} {:from :here})))))
      (is (= (into {:x :big-drum/hide} (map (juxt identity identity)) (range 40)) (now (into {:x :drum/skin} (map (juxt identity identity)) (range 40)))))
      (let [grid (vec (repeat 100 :grass)), world {:grid grid :other :drum/skin}]
        (is (identical? grid (:grid (now world))) "what has no old name in it is the same object")))
    (is (= [clojure.lang.PersistentQueue [1 :big-drum/hide]] ((juxt class vec) (now (into clojure.lang.PersistentQueue/EMPTY [1 :drum/skin])))) "as the log of a game is")
    (testing "twice is as once"
      (let [x {:drum/skin [:drum/play :tom/leather]}] (is (= (now x) (now (now x))))))
    (testing "two that are one now"
      (is (= {:big-drum/hide 1} (now {:big-drum/hide 1 :drum/skin 2 :tom/leather 3})))
      (is (= {:big-drum/hide 2} (now {:tom/leather 3 :drum/skin 2})) "the first of the old names"))
    (is (= {:a :drum/skin} (renames/now renames/none {:a :drum/skin})))))
