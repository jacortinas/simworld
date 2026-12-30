(ns sim.ui.mods-pane-test
  "The page of mods says what they disagree about, whose word holds, and lets one change it."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing]]
   [sim.systems]
   [sim.ui.measure     :as measure]
   [sim.ui.mods-notice :as notice]
   [sim.ui.mods-pane   :as mods-pane]))

(def ^:private wall {:at [:thing :wall :holds-out] :was 645 :wants [{:by "Mason" :does :set :with 600 :gives 900} {:by "Straw" :does :set :with 90 :gives 90}]})
(def ^:private torch {:at [:thing :torch] :was {:label "Torch"} :wants [{:by "Hedges" :does :change} {:by "Mason" :does :remove}]})
(def ^:private eating {:at [:plug :think/reflex :eat] :label "eat" :wants [{:by "Feast" :does :instead :with "Everybody eats twice"} {:by "Monks" :does :instead :with "Nobody eats on a fast day"}]})
(def ^:private there {:names ["Hedges" "Mason" "Straw"] :trusted #{} :out [] :clashes [torch wall]})

(defn- parts [pane] (mapcat #(tree-seq (fn [x] (= :scroll (:part x))) :parts %) (:parts pane)))
(defn- all-said [pane] (str/join "\n" (keep :s (parts pane))))
(defn- page [there & [calls]] (mods-pane/page [1280 800] there (merge {:decide! vector :trust! vector} calls)))

(defn- press
  "What a click on the words `s` gives."
  [pane s]
  (let [all (parts pane), [x y w h] (:rect (last (filter #(= s (:s %)) all)))
        at? (fn [[px py pw ph]] (and (<= px (+ x (/ w 2)) (+ px pw)) (<= py (+ y (/ h 2)) (+ py ph))))]
    ((:do (last (filter #(and (= :press (:part %)) (at? (:rect %))) all))))))

(defn- chosen "The labels of the buttons that are light." [pane] (map :s (filter #(= :onpick (:color %)) (filter :s (parts pane)))))

(deftest everything-they-disagree-about-is-there
  (let [pane (page there)]
    (is (str/includes? (all-said pane) "Where they disagree, 2 not settled"))
    (doseq [s ["Stone wall, holds out" "Mason: 900" "Straw: 90" "The game: 645" "Hedges: there, and changed" "Mason: gone"]]
      (is (str/includes? (all-said pane) s)))
    (is (= [] (chosen pane)))
    (is (some #(= "Mason wants it to be 600, which with what others add is 900." (:tip %)) (parts pane)))
    (is (not (str/includes? (all-said pane) "its own")) "it is gone, or it is there and changed")
    (is (= [wall "Straw"] (press pane "Straw: 90")))
    (is (= [wall :nobody] (press pane "The game: 645")))
    (is (= ["Mason" true] (press (page (assoc there :clashes [] :names ["Mason"])) "Always trust")))))

(deftest a-mod-that-says-which-version-it-is-has-that-beside-its-name
  (is (str/includes? (all-said (page (assoc there :versions {"Mason" "1.2"}))) "Mason 1.2")))

(deftest what-something-does-can-be-chosen-too
  (let [pane (page (assoc there :clashes [eating]))]
    (doseq [s ["How this works: eat" "Monks: Nobody eats on a fast day" "Feast: Everybody eats twice" "The game: as usual"]]
      (is (str/includes? (all-said pane) s)))
    (is (= [eating "Monks"] (press pane "Monks: Nobody eats on a fast day"))))
  (let [asked (all-said (notice/question [1280 800] [eating] vector vector))]
    (is (str/includes? asked "Nobody eats on a fast day"))
    (is (not (str/includes? asked "Now it is")))))

(deftest whose-word-holds-is-marked-and-can-be-changed
  (let [pane (page (assoc there :trusted #{"Mason"} :clashes [(assoc torch :holds "Mason" :trusted? true) (assoc wall :holds "Straw")]))]
    (is (= ["Mason: gone" "Straw: 90"] (chosen pane)))
    (is (str/includes? (all-said pane) "By trust"))
    (is (str/includes? (all-said pane) "You picked"))
    (is (not (str/includes? (all-said pane) "not settled")))
    (is (= [(assoc wall :holds "Straw") "Mason"] (press pane "Mason: 900")))
    (is (= ["Mason" false] (press (page (assoc there :names ["Mason"] :trusted #{"Mason"})) "Always trust")) "and trust can end"))
  (is (= ["The game: 645"] (chosen (page (assoc there :clashes [(assoc wall :holds :nobody)]))))))

(deftest who-was-left-out-stays-to-be-read
  (is (str/includes? (all-said (page (assoc there :out [{:name "Flute" :why "there is no file flute.clj"}]))) "there is no file flute.clj"))
  (is (str/includes? (all-said (page {:names [] :trusted #{} :out [] :clashes []})) "There are no mods.")))

(deftest it-fits-into-every-window
  (let [long-name "A mod with a rather long name "
        many {:names   (for [i (range 40)] (str long-name i))
              :trusted #{(str long-name 3)}
              :out     (repeat 6 {:name "Kitchen" :why (str/join " " (repeat 60 "too bad"))})
              :clashes (concat [torch wall eating (assoc wall :holds "Straw") (assoc torch :holds :nobody)
                                {:at [:thing :wall] :was {:label "Stone wall"} :holds "B" :trusted? true :wants [{:by "A" :does :alone} {:by "B" :does :alone}]}]
                               (for [i (range 12)] {:at [:research :planting :unlocks] :was [:rice-plant :torch :wall :door :bed]
                                                    :wants (for [j (range (+ 2 (mod i 6)))] {:by (str long-name j) :does :set :with [:rice-plant :torch] :gives [:rice-plant :torch :door :wall]})}))}]
    (doseq [[room percent] measure/rooms, there [there many {:names [] :trusted #{} :out [] :clashes []}]]
      (is (= [] (measure/at-real-pixels percent #(measure/faults room [(mods-pane/page room there {:decide! vector :trust! vector})]))) (str room percent)))))

(deftest the-question-leads-to-the-page
  (let [pane (notice/question [1280 800] [wall torch] vector #(do :all))]
    (is (= :all (press pane "See all 2")))
    (is (= [wall nil] (press pane "Ask me later")))
    (is (= [wall :nobody] (press pane "As it is now"))))
  (is (not (str/includes? (all-said (notice/question [1280 800] [wall] vector vector)) "See all"))))
