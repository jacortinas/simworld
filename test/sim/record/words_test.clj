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
   :lost-part (for [part (keys (:parts (defs/body :humanlike)))] {:part part})
   :words   [{:says "Ana called Bo ballast."}]
   :hurt    [{:of :cut} {:of :cut :by 2} {:of :bruise :because [2]}]
   :breakdown [{:reasons []} {:reasons ["Slept on the ground" "Misses Ana"]}]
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
  (let [names (mapcat :names (map #(defs/entry :name-pool %) [:male :female :male-more :female-more]))]
    (take 2 (sort-by (comp - text/width) names))))

(deftest every-kind-has-a-line-that-fits
  (let [w (-> (apply colony longest)
              (record/noted {:kind :tended :who 1 :to 2})
              (record/noted {:kind :brawl :who 1 :to 2}))]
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

(deftest what-a-wound-is-from
  (let [w     (colony "Ann" "Bo")
        [w s] (record/note w {:kind :words :who 1 :to 2 :says "Ann called Bo ballast."})
        [w b] (record/note w {:kind :brawl :who 2 :to 1 :because [s]})
        [w h] (record/note w {:kind :hurt :who 1 :of :bruise :by 2 :because [b]})
        w     (record/noted w {:kind :lost-part :who 1 :part :left-leg :because [h]})
        [leg hurt fight said] (words/life w 1)
        began "It had begun with this: Ann called Bo ballast."
        brawl "The wounds were from a brawl: Bo had attacked Ann on day 1."]
    (is (= ["Lost their left leg." "Hurt in the brawl with Bo." "Attacked by Bo." "Said too much to Bo."]
           (map :label [leg hurt fight said])))
    (is (= [[brawl began] [brawl began] [began] ["Ann called Bo ballast."]]
           (map (comp :lines :explain) [leg hurt fight said])))
    (testing "when nobody knows more than whose hand it was, or not even that"
      (is (= ["Hurt by Bo." "Hurt."]
             (for [by [2 nil]] (:label (first (words/life (record/noted w {:kind :hurt :who 1 :of :cut :by by}) 1)))))))
    (testing "that fire hurts goes without saying"
      (let [[w c] (record/note (colony "Ann") {:kind :caught-fire :who 1})]
        (is (= ["Caught fire."] (map :label (words/life (record/noted w {:kind :hurt :who 1 :of :burn :because [c]}) 1))))))))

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

(deftest two-roofs-on-one-day-are-two-roofs
  (let [note   (fn [[w ids] fact] (let [[w id] (record/note w (fact ids))] [w (conj ids id)]))
        [w ids] (reduce note [(colony "Ann" "Bo" "Cy") []]
                        [(constantly {:kind :walked-in :who 1})
                         (fn [[walked]] {:kind :cave-in :roof #{:thin} :because [walked]})
                         (fn [[_ fall]] {:kind :hurt :who 1 :of :crush :because [fall]})
                         (constantly {:kind :dug-away :who 2})
                         (fn [[_ _ _ dug]] {:kind :cave-in :roof #{:thin} :because [dug]})
                         (fn [[_ _ _ _ fall]] {:kind :hurt :who 1 :of :crush :because [fall]})
                         (fn [[_ _ early _ fall late]] {:kind :death :who 1 :of :crush :because [early fall late]})])]
    (is (= ["A roof had come down on day 1." "Bo had taken away what held it up."
            "Also: A roof had come down on day 1." "Ann had walked into a house that was about to fall in."]
           (words/came-of w 1 (peek ids))))))

(deftest of-many-people-only-some-are-named
  (let [names ["Ann" "Bo" "Cy" "Dee" "Eve" "Flo"]
        said  (fn [n]
                (let [[w f] (record/note (apply colony names) {:kind :death :who 6 :of :bled :near {1 :awake} :liked (range 1 (inc n))})]
                  (words/said w {:def :colonist-died :fact f})))]
    (is (str/ends-with? (said 1) "\n\nAnn was a friend of Flo."))
    (is (str/ends-with? (said 4) "\n\nAnn, Bo, Cy and Dee were friends of Flo."))
    (is (str/ends-with? (said 5) "\n\nAnn, Bo, Cy and 2 more were friends of Flo."))))

(deftest a-letter-without-a-fact-says-what-its-def-says
  (is (= "A colonist has died." (words/said (colony "Ann") {:def :colonist-died}) (words/said (colony "Ann") {:def :colonist-died :fact 99})) "one that is forgotten, too"))
