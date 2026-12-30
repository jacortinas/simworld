(ns sim.temperature-test
  "Temperatures as the player reads them: in their own scale, everywhere, and true."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [exposure.exposure    :as exposure]
   [fire.fire        :as fire]
   [sim.letters     :as letters]
   [sim.settings    :as settings]
   [sim.systems]
   [sim.temperature :as temperature]
   [sim.ui.says     :as says]
   [sim.world       :as world]))

(use-fixtures :each
  (fn [run]
    (let [file (java.io.File/createTempFile "settings" ".edn")]
      (binding [settings/*path* (str file)]
        (try (run)
             (finally (.delete file)
                      (binding [settings/*path* "there/is/no/such.edn"] (settings/load!))))))))

(deftest a-temperature-is-written-in-the-scale-of-the-player
  (is (= ["32°F" "212°F" "57°F" "-3°F" "-40°F"] (map temperature/text [0 100 14 -19.4 -40])))
  (settings/choose! :scale :celsius)
  (is (= ["0°C" "100°C" "14°C" "-19°C" "-40°C"] (map temperature/text [0 100 14 -19.4 -40]))))

(deftest the-choice-is-kept
  (settings/choose! :scale :celsius)
  (settings/choose! :size 125)
  (settings/load!)
  (is (= [:celsius 125] (map settings/chosen-of [:scale :size])))
  (testing "and what makes no sense counts for nothing, but only that"
    (spit (io/file settings/*path*) "{:size 125 :scale :kelvins}")
    (settings/load!)
    (is (= [:fahrenheit 125] (map settings/chosen-of [:scale :size])))))

(deftest texts-hold-temperatures-too
  (is (= "From 29°F to 79°F, {beds}." (temperature/filled "From {-1.6°} to {26°}, {beds}.")))
  (let [said #(str/join (map (fn [i] (if (map? i) (:s i) i))
                             (first (:lines (says/topic (world/initial-world {:width 4 :height 4}) %)))))]
    (is (str/includes? (said :burning-room) "From 349°F the air burns people, from 464°F"))
    (settings/choose! :scale :celsius)
    (is (str/includes? (said :burning-room) "From 176°C the air burns people, from 240°C")))
  (testing "no text is left with one that nobody filled in, or with a bare number of degrees"
    (doseq [text (concat (map :says (vals (defs/all :topic))) (map #(letters/body {:def %}) (keys (defs/all :letter))))]
      (is (not (re-find #"\d degrees|\d°[^FC}]" (str text))) text)
      (is (not (re-find #"\{[^}]*°\}" (temperature/filled (str text)))) text))))

(deftest what-is-said-of-warmth-is-what-the-rules-say
  (let [{:keys [comfortable safe]} (exposure/rules)
        [least most] (map double comfortable)
        named (fn [id] (set (map (comp parse-double second) (re-seq #"\{(-?[\d.]+)°\}" (:says (defs/entry :topic id))))))]
    (is (every? (named :warmth) [least most]))
    (is (every? (fn [t] (some #(< (abs (- t %)) 0.01) (named :warmth))) [(- least safe) (+ most safe)]))
    (is (contains? (named :burning-room) (double (defs/rule :air-burns-from))))
    (is (zero? (fire/heat-lights {:catches 1.0} 240)))
    (is (pos? (fire/heat-lights {:catches 1.0} 241)))))
