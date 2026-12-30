(ns sim.changes-test
  "Changes to one and the same content give one and the same result, whoever comes first."
  (:require
   [clojure.edn  :as edn]
   [clojure.test :refer [are deftest is testing]]
   [sim.changes  :as changes]))

(def ^:private content
  {:thing    {:wall {:holds-out 300 :cost {:wood 5} :light nil :worth 1.5} :torch {:label "Torch" :light {:radius 5}}}
   :research {:planting {:unlocks [:rice :potato] :tags #{:a}}}})

(defn- laid
  "What comes of `says`, {name change as it is written}, checked to be the same in every order."
  [says & {:keys [needs chosen trusted wrong] :or {needs {} chosen {} trusted #{} wrong (constantly nil)}}]
  (let [needed (changes/all-needed needs)
        all    (for [[by change] says] {:by by :needs (needed by #{}) :says (edn/read-string {:readers changes/readers} change)})
        said   {:picks chosen :trusted trusted}
        one    (changes/laid content all said wrong)]
    (doseq [i (range 12)]
      (is (= one (changes/laid content (shuffle all) said wrong)) (str says i)))
    one))

(defn- of-wall [says & more] (select-keys (get-in (:content (apply laid says more)) [:thing :wall]) [:holds-out]))
(defn- wall [x] (str "{:thing {:wall {:holds-out " x "}}}"))
(defn- places [{:keys [clashes]}] (map (juxt :at #(map (juxt :by :does) (:wants %))) clashes))

(deftest numbers-that-are-turned-all-count
  (are [says n] (= {:holds-out n} (of-wall says))
    {"A" (wall "#add 10") "B" (wall "#times 1.5")}                       465
    {"A" (wall "#times 1.5") "B" (wall "#add 10")}                       465
    {"A" (wall "#times 1.5") "B" (wall "#times 2") "C" (wall "#add -50")} 750
    {"A" (wall "400") "B" (wall "#add 10") "C" (wall "#times 0.5")}      205
    {"A" (wall "#times 0.333")}                                          100)
  (is (= 3.0 (get-in (laid {"A" "{:thing {:wall {:worth #times 2}}}"}) [:content :thing :wall :worth]))))

(deftest lists-that-are-added-to-have-it-all
  (let [unlocks (fn [says] (get-in (:content (laid (update-vals says #(str "{:research {:planting {:unlocks " % "}}}")))) [:research :planting :unlocks]))]
    (is (= [:rice :potato :a/reed :b/hemp] (unlocks {"A" "#add [:a/reed]" "B" "#add [:b/hemp :rice]"})) "and nothing twice")
    (is (= [:potato :a/reed] (unlocks {"A" "#add [:a/reed]" "B" "#without [:rice]"}))))
  (let [{:keys [content]} (laid {"A" "{:research {:planting {:tags #add [:b]}} :thing {:wall {:seen #add [:x] :gone #without [:y]}}}"})]
    (is (= #{:a :b} (get-in content [:research :planting :tags])) "a set stays one")
    (is (= [:x] (get-in content [:thing :wall :seen])) "and one can begin a list")
    (is (not (contains? (get-in content [:thing :wall]) :gone)))))

(deftest there-is-nothing-to-add-to-a-word
  (is (= {:holds-out :lots} (of-wall {"A" (wall ":lots") "B" (wall "#times 2") "C" (wall "#add 1")}))))

(deftest what-does-not-touch-is-no-clash
  (let [{:keys [content clashes]} (laid {"A" "{:thing {:wall {:holds-out 1 :light {:radius 3}} :torch {:light {:radius 9}}}}"
                                         "B" "{:thing {:wall {:cost {:stone 2} :light {:color :red}} :torch {:light {:color :red}}}}"
                                         "C" (wall 1)})]
    (is (= [] clashes))
    (is (= {:holds-out 1 :cost {:wood 5 :stone 2} :light {:radius 3 :color :red} :worth 1.5} (get-in content [:thing :wall])))
    (is (= {:radius 9 :color :red} (get-in content [:thing :torch :light])))))

(deftest who-really-disagrees-is-told-of-and-it-stays-as-it-was
  (let [says {"A" (wall 1) "B" (wall 2) "C" (wall "#add 5")} at [:thing :wall :holds-out]]
    (is (= {:holds-out 305} (of-wall says)) "what C wants goes with either")
    (is (= [[at [["A" :set] ["B" :set]]]] (places (laid says))))
    (testing "the player chooses"
      (doseq [[who n] {"A" 6 "B" 7 :nobody 305}]
        (is (= {:holds-out n} (of-wall says :chosen {at who})))
        (is (= [] (:clashes (laid says :chosen {at who})))))
      (is (= 1 (count (:clashes (laid says :chosen {at "Z"})))) "but not for one who is not there"))
    (testing "or one builds on the other"
      (is (= {:holds-out 7} (of-wall says :needs {"B" ["A"]})))
      (is (= {:holds-out 7} (of-wall says :needs {"B" ["X"] "X" ["A"]})) "by way of a third as well")
      (is (= [] (:clashes (laid says :needs {"B" ["A"]}))))
      (is (= {:holds-out 7} (of-wall says :needs {"B" ["A"]} :chosen {at "B"}))))
    (testing "three of them"
      (is (= {:holds-out 300} (of-wall {"A" (wall 1) "B" (wall 2) "C" (wall 3)} :needs {"C" ["A"] "B" ["A"]})) "two who both build on the first")
      (is (= {:holds-out 3} (of-wall {"A" (wall 1) "B" (wall 2) "C" (wall 3)} :needs {"C" ["A" "B"]})))
      (is (= {:holds-out 1} (of-wall {"A" (wall 1) "B" (wall 1)}))))))

(deftest taking-away-what-another-changes
  (let [says {"A" "{:thing {:torch :remove}}" "B" "{:thing {:torch {:light {:radius 9}}}}"}
        torch #(get-in (:content %) [:thing :torch])]
    (is (= {:label "Torch" :light {:radius 9}} (torch (laid says))) "it is there, and changed")
    (is (= [[[:thing :torch] [["A" :remove] ["B" :change]]]] (places (laid says))))
    (is (nil? (torch (laid says :chosen {[:thing :torch] "A"}))))
    (is (= 9 (get-in (torch (laid says :chosen {[:thing :torch] "B"})) [:light :radius])))
    (is (nil? (torch (laid says :needs {"A" ["B"]}))))
    (is (= [] (:clashes (laid says :needs {"B" ["A"]}))))
    (is (some? (torch (laid says :needs {"B" ["A"]}))))
    (is (nil? (torch (laid {"A" "{:thing {:torch :remove}}" "B" "{:thing {:torch :remove}}"}))) "both want it gone"))
  (is (= [[[:thing :wall :holds-out] [["A" :remove] ["B" :change]]]]
         (places (laid {"A" (wall :remove) "B" (wall "#add 1")})))))

(deftest what-goes-with-each-but-not-with-all
  (let [wrong (fn [_ _ {:keys [holds-out]}] (when (and holds-out (< 500 holds-out)) "too much"))
        says  {"A" (wall "#add 150") "B" (wall "#add 100") "C" (wall "#add 0")}
        at    [:thing :wall]]
    (is (= {:holds-out 300} (of-wall says :wrong wrong)))
    (is (= [[at [["A" :alone] ["B" :alone] ["C" :alone]]]] (places (laid says :wrong wrong))))
    (is (= {:holds-out 450} (of-wall says :wrong wrong :chosen {at "A"})))
    (let [{:keys [content clashes]} (laid says :wrong wrong :chosen {at :nobody})]
      (is (= [300 []] [(get-in content [:thing :wall :holds-out]) clashes]) "and the player can leave it as it is"))
    (is (= {:holds-out 550} (of-wall says)))
    (is (= [{:by "B"} "too much"]
           (try (laid (assoc says "B" (wall 900)) :wrong wrong) (catch Exception e [(ex-data e) (ex-message e)])))
        "and one that is wrong by itself is at fault")))

(defn- decided [says & more] (map (juxt :at :holds (comp boolean :trusted?) :was) (:decided (apply laid says more))))

(deftest what-the-player-has-settled-is-still-told-of
  (let [says {"A" (wall 1) "B" (wall 2) "C" (wall "#add 5")} at [:thing :wall :holds-out]]
    (is (= [[at "A" false 305]] (decided says :chosen {at "A"})) "and what it would be without A and B, but with C")
    (is (= [6 7] (map :gives (:wants (first (:clashes (laid says)))))))
    (is (= "Torch" (:label (first (:clashes (laid {"A" "{:thing {:torch {:light 1}}}" "B" "{:thing {:torch {:light 2}}}" "C" "{:thing {:torch {:label \"Lamp\"}}}"}))))))
    (is (= [[at :nobody false 305]] (decided says :chosen {at :nobody})))
    (is (= [["A" :set 1] ["B" :set 2]] (map (juxt :by :does :with) (:wants (first (:decided (laid says :chosen {at "A"})))))) "as if it were open")
    (is (= [] (decided says)))
    (testing "but not where one builds on the other, and there an old pick does not count"
      (is (= [] (decided says :needs {"B" ["A"]} :chosen {at "A"})))
      (is (= {:holds-out 7} (of-wall says :needs {"B" ["A"]} :chosen {at "A"}))))))

(deftest whom-the-player-trusts-has-their-way
  (let [says {"A" (wall 1) "B" (wall 2) "C" (wall "#add 5")} at [:thing :wall :holds-out]]
    (is (= {:holds-out 7} (of-wall says :trusted #{"B"})))
    (is (= [[at "B" true 305]] (decided says :trusted #{"B" "C" "Z"})) "C is not one of those who disagree")
    (is (= {:holds-out 6} (of-wall says :trusted #{"B"} :chosen {at "A"})) "what was picked for this place comes first")
    (is (= [[at "A" false 305]] (decided says :trusted #{"B"} :chosen {at "A"})))
    (is (= [{:holds-out 305} 1] [(of-wall says :trusted #{"A" "B"}) (count (:clashes (laid says :trusted #{"A" "B"})))]) "two of them, and it is open"))
  (let [says {"A" "{:thing {:torch :remove}}" "B" "{:thing {:torch {:light {:radius 9}}}}"}]
    (is (nil? (get-in (laid says :trusted #{"A"}) [:content :thing :torch])))
    (is (= 9 (get-in (laid says :trusted #{"B"}) [:content :thing :torch :light :radius]))))
  (let [wrong (fn [_ _ {:keys [holds-out]}] (when (and holds-out (< 500 holds-out)) "too much"))
        says  {"A" (wall "#add 150") "B" (wall "#add 100")}]
    (is (= {:holds-out 400} (of-wall says :wrong wrong :trusted #{"B"})))
    (is (= [[[:thing :wall] "B" true (get-in content [:thing :wall])]] (decided says :wrong wrong :trusted #{"B"})))))

(deftest what-cannot-be-done-is-the-fault-of-who-says-it
  (are [change words]
       (= ["A" words] (try (laid {"A" change}) nil (catch Exception e [(:by (ex-data e)) (ex-message e)])))
    "{:thing {:wall {:cost #add 5}}}"        "it says #add 5 at :thing :wall :cost, where {:wood 5} is, and not a number"
    "{:thing {:wall {:hight #times 5}}}"     "it says #times 5 at :thing :wall :hight, where there is nothing, and not a number"
    "{:thing {:wall {:holds-out #add [1]}}}" "it says #add [1] at :thing :wall :holds-out, where 300 is, and not a list"
    "{:thing {:wall {:holds-out #add :x}}}"  "it says #add :x at :thing :wall :holds-out, and that takes a number or a list"
    "{:research {:planting {:unlocks [#add 3]}}}" "it sets :research :planting :unlocks to something with an #add, #times or #without in it"))

(deftest what-is-not-there-is-told
  (is (= [{:by "A" :category :spell :id :frost} {:by "A" :category :thing :id :oak}]
         (sort-by :id (:unmet (laid {"A" "{:thing {:oak {:x 1} :wall {:holds-out 2}} :spell {:frost :remove}}"}))))))
