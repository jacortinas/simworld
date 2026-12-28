(ns sim.record.words-test
  "What is said of the facts: the lines of the Life tab."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing]]
   [sim.defs           :as defs]
   [sim.detail         :as detail]
   [sim.entity         :as entity]
   [sim.record         :as record]
   [sim.record.words   :as words]
   [sim.text           :as text]
   [sim.world          :as world]))

(defn- colony [& names]
  (reduce #(entity/add-entity %1 (entity/make-pawn %2 [1 1])) (world/initial-world {}) names))

(def ^:private of-each-kind
  "What a fact of each kind that has a line can have besides its people, the longest there is."
  {:opened  [{:thing :old-crate} {:thing :casket}]
   :found   (for [{:keys [fact]} (vals (defs/all :script)) :when (= :found (:kind fact))] (dissoc fact :kind))
   :laid-low [{:of :hypothermia :until 22500} {:of :heatstroke :until 22500}]
   :learned (for [node (defs/ids :research)] {:node node})})

(defn- facts-of-each-kind
  "Every fact that there can be of `kind`, about as long as it gets."
  [kind]
  (for [more (of-each-kind kind [{}]), times [nil 23]]
    (cond-> (merge {:kind kind :who 1 :to 2 :at 0} more) times (assoc :times times))))

(def ^:private room
  "What the Life tab has for a line when it is scrolled, with the day at its right."
  (- 296 12 8 (text/width "Day 100" 16 true)))

(def ^:private longest
  (let [names (mapcat :names (map #(defs/entry :name-pool %) [:male :female]))]
    (take 2 (sort-by (comp - text/width) names))))

(deftest every-kind-has-a-line-that-fits
  (let [w (record/noted (apply colony longest) {:kind :tended :who 1 :to 2})]
    (doseq [[kind {:keys [line goes-on?]}] (defs/all :fact)
            fact  (facts-of-each-kind kind)
            :let  [people (if (:to line) [1 2] [1])]
            about (when line people)
            :let  [said (words/line w about fact)]]
      (is (some? said) (str kind " says nothing to " (if (= 1 about) :who :to)))
      (is (not (re-find #"[{}]|nil|somebody" said)) said)
      (is (re-find #"^[A-Z].*\.$" said) said)
      (is (<= (text/width said) room) (str "too long: " said)))))

(deftest people-go-by-their-first-names
  (let [w (record/noted (colony "Ann Holt" "Bo Reyes" "Ann Pike") {:kind :tended :who 1 :to 2})]
    (is (= "Bandaged Bo." (words/line w 1 (record/by-id w 1))))
    (is (= "Bandaged by Ann." (words/line w 2 (record/by-id w 1))))
    (testing "unless two in the record share one"
      (let [w (record/noted w {:kind :carried :who 3 :to 2})]
        (is (= "Bandaged by Ann Holt." (words/line w 2 (record/by-id w 1))))
        (is (= "Bandaged Bo." (words/line w 1 (record/by-id w 1))))))
    (testing "and they keep them when they are gone"
      (is (= "Bandaged by Ann." (words/line (entity/remove-entity w 1) 2 (record/by-id w 1)))))))

(deftest a-life-is-told-from-its-end
  (let [on   (fn [w day fact] (record/noted (assoc w :clock (* 30000 day)) fact))
        w    (-> (colony "Ann" "Bo")
                 (on 0 {:kind :founded :who 1}) (on 0 {:kind :founded :who 2})
                 (on 1 {:kind :tended :who 1 :to 2})
                 (on 1 {:kind :opened :who 1 :thing :old-crate})
                 (on 2 {:kind :tended :who 1 :to 2}))
        told (fn [id] (map (juxt :label :value) (words/life w id)))]
    (is (= [["Bandaged Bo, 2 times." "Day 3"] ["Opened an old crate." "Day 2"] ["Began the colony." "Day 1"]] (told 1))
        "what was counted stands where it was last")
    (is (= [["Bandaged by Ann, 2 times." "Day 3"] ["Began the colony." "Day 1"]] (told 2)))
    (is (= [{:title "Bandaged Bo, 2 times." :lines ["2 times, the first on day 2."]}] (keep :explain (words/life w 1))))
    (testing "with how long it went on, and what it came from as far as four steps back"
      (let [w (-> w (assoc :clock 90000) (record/begin {:kind :cold-snap}))
            w (-> w (assoc :clock 120000)
                  (record/begin {:kind :laid-low :who 2 :of :hypothermia :because [(record/now w [:cold-snap])]}))
            low #(:explain (first (words/life % 2)))]
        (is (= {:title "Too cold to stand." :lines ["The cold snap had begun on day 4."]} (low w)))
        (is (= ["It lasted 3 hours." "The cold snap had begun on day 4."]
               (:lines (low (record/over (assoc w :clock 123750) [:laid-low 2 :hypothermia])))))))
    (testing "in a tab of its own, which strangers do not have"
      (let [ann (entity/entity w 1)]
        (is (= (words/life w 1) (detail/rows w ann :life)))
        (is (= [:health :life :social] (->> (detail/tabs w ann) (map :id) (drop-while #(not= :health %)) (take 3))))
        (is (not-any? #{:life} (map :id (detail/tabs w (assoc ann :faction :kilners)))))
        (is (= [:note] (map :type (detail/rows (dissoc w :record) ann :life))))))))
