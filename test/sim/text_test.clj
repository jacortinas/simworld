(ns sim.text-test
  (:require
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.text       :as text]))

(use-fixtures :each (fn [run] (let [before (text/made-of)] (try (text/go-by!) (run) (finally (text/go-by!) (is (some? before)))))))

(deftest a-line-is-as-wide-as-its-letters
  (is (zero? (text/width "")))
  (is (< (text/width "ill") (text/width "www")))
  (is (< (Math/abs (- (* 2 (text/width "Uma")) (text/width "UmaUma"))) 1e-6))
  (is (< (text/width "Uma Cole" 14 false) (text/width "Uma Cole" 16 false) (text/width "Uma Cole" 20 false)))
  (is (< (text/width "12345") (text/width "12345" 16 true)) "bold is wider")
  (is (= (text/width "0" 16 false) (text/width "\u4e2d" 16 false)) "what we have no letter for counts as a digit"))

(deftest lines-are-broken-between-words
  (let [story "The colony has worked out how to split a stone.\n\nNew to the colony: a wall."
        lines (text/wrap story 120)]
    (is (every? #(<= (text/width %) 120) lines))
    (is (= (str/replace story #"\s+" " ") (str/join " " (remove empty? lines))))
    (is (= 1 (count (filter empty? lines))) "an empty line stays one"))
  (is (= ["a" "incomprehensibilities" "b"] (text/wrap "a incomprehensibilities b" 40)) "a long word is not lost"))

(deftest what-does-not-fit-is-cut
  (is (= "Uma Cole" (text/cut "Uma Cole" 200)))
  (doseq [w [20 40 60]]
    (let [s (text/cut "Hauling a great deal of wood" w)]
      (is (str/ends-with? s "…"))
      (is (<= (text/width s) w))))
  (is (= "…" (text/cut "Uma" 2)) "never nothing at all"))

(deftest it-goes-by-the-letters-that-were-made
  (let [before (text/made-of)]
    (text/go-by! {[16 false] (constantly 10.0)})
    (is (= 30.0 (text/width "abc")))
    (is (not (identical? before (text/made-of))) "whoever keeps a layout can tell")
    (is (not= 30.0 (text/width "abc" 14 false)) "the others as in the table")))

(deftest numbers-and-lists-in-words
  (is (= ["" "Ana" "Ana and Bo" "Ana, Bo and Cy"]
         (map text/in-words [[] ["Ana"] ["Ana" "Bo"] ["Ana" "Bo" "Cy"]])))
  (is (= ["1 day" "0 days" "3 days"] (map #(text/many % "day" "days") [1 0 3])))
  (is (= ["+4" "−4" "0"] (map text/signed [4 -4 0])))
  (is (= ["+999" "+1k" "−1.3k" "+15k"] (map text/about [999 1000 -1331 15300]))))
