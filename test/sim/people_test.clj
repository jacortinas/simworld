(ns sim.people-test
  "The table of people: who is in it, in what order, and what it says of them."
  (:require
   [clojure.test  :refer [deftest is testing]]
   [sim.entity    :as entity]
   [sim.people    :as people]
   [sim.ui.colony :as colony]))

(defn- table [w opts] (map :name (people/table w (merge {:tab :everyone :sort :name} opts))))

(def ^:private village
  (delay (-> (colony/quiet)
             (colony/person "Cy Ash" [3 3] #(assoc % :mood 0.7 :needs {:food 0.9 :rest 0.2}))
             (colony/person "Ana Bow" [4 3] #(assoc % :mood 0.2 :needs {:food 0.5 :rest 0.9}))
             (colony/person "Bo Cole" [5 3] #(assoc % :mood 0.5 :needs {:food 0.1 :rest 0.5} :health [{:def :cut :part :torso :severity 4.0 :age 1}]))
             (entity/add-entity (assoc (entity/make-pawn "Odo" [9 9]) :faction :kilners :mind :traveler)))))

(deftest one-can-sort-by-any-column
  (is (= ["Ana Bow" "Bo Cole" "Cy Ash"] (table @village {})))
  (is (= ["Cy Ash" "Bo Cole" "Ana Bow"] (table @village {:up? true})) "and turn it round")
  (is (= ["Ana Bow" "Bo Cole" "Cy Ash"] (table @village {:sort :mood})) "who feels worst comes first")
  (is (= ["Bo Cole" "Ana Bow" "Cy Ash"] (table @village {:sort :food})))
  (is (= ["Cy Ash" "Bo Cole" "Ana Bow"] (table @village {:sort :rest})))
  (is (= "Bo Cole" (first (table @village {:sort :health}))) "and who is hurt"))

(deftest a-tab-shows-some-of-them
  (is (= ["Bo Cole"] (filter #{"Bo Cole" "Cy Ash"} (table @village {:tab :unwell}))))
  (is (= ["Odo"] (table @village {:tab :travelers})))
  (is (= {:everyone 3 :travelers 1} (select-keys (into {} (map (juxt :id :count)) (people/tabs-of @village)) [:everyone :travelers]))))

(deftest a-row-says-how-somebody-is
  (let [rows (into {} (map (juxt :name identity)) (people/table @village {:tab :everyone :sort :name}))]
    (is (= {:n 70 :tone nil} (:mood (rows "Cy Ash"))))
    (is (some? (:tone (:food (rows "Bo Cole")))) "hunger has a color")
    (is (= ["Hurt" :warn] ((juxt :s :tone) (:health (rows "Bo Cole"))))))
  (testing "how strangers feel is not ours to know"
    (is (= [nil nil nil] ((juxt :mood :food :rest) (first (people/table @village {:tab :travelers :sort :name}))))))
  (testing "a leg long gone is no reason to be on the list of the unwell"
    (let [w (colony/person (colony/quiet) "Ulf" [3 3] #(assoc % :needs {:food 0.9 :rest 0.9} :health [{:def :missing :part :left-leg :tended? true :severity 30.0 :age 1}]))]
      (is (= ["Lasting injury"] (map (comp :s :health) (people/table w {:tab :everyone :sort :name}))))
      (is (empty? (people/table w {:tab :unwell :sort :name}))))))
