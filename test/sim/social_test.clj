(ns sim.social-test
  "What the rest of the game does to relationships, and what one sees of them: gratitude, grief,
   the founders, forgetting, saves, and the Social tab."
  (:require
   [clojure.string            :as str]
   [clojure.test              :refer [deftest is testing use-fixtures]]
   [sim.calendar              :as calendar]
   [sim.defs                  :as defs]
   [sim.detail                :as detail]
   [sim.entity                :as entity]
   [sim.events                :as events]
   [sim.health                :as health]
   [sim.mood                  :as mood]
   [sim.save                  :as save]
   [sim.simulation            :as simulation]
   [sim.social.brawl          :as brawl]
   [sim.social.opinion        :as opinion]
   [sim.social.tab            :as tab]
   [sim.text                  :as text]
   [sim.social.talk           :as talk]
   [sim.ui.detail-pane        :as detail-pane]
   [sim.world                 :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day calendar/ticks-per-day)

(defn- pawn [name x & {:as more}]
  (merge (dissoc (entity/make-pawn name [x 5]) :traits) {:age 30} more))

(defn- camp [& people]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 20 :seed 3}) :clock 1000 :storyteller {:def :nobody})
          people))

(defn- person [w i] (nth (entity/colonists w) i))
(defn- feel [w i j kind n]
  (nth (iterate #(entity/update-entity % (:id (person w i)) opinion/remember (:clock w) (person w j) kind 1.0) w) n))
(defn- hear [w type extras] (events/handle w (events/event type extras)))
(defn- felt [w i j] (keys (get-in (person w i) [:social :about (:id (person w j)) :felt])))

;; --- what others do ---------------------------------------------------------

(deftest whoever-is-helped-is-grateful
  (let [w   (camp (pawn "Ana" 5) (pawn "Bo" 6))
        who {:pawn (:id (person w 0)) :patient (:id (person w 1))}]
    (is (= [:tended-me] (felt (hear w :tended who) 1 0)))
    (is (= [:rescued-me] (felt (hear w :rescued who) 1 0)))
    (is (nil? (felt (hear w :tended who) 0 1)) "the doctor is not")
    (is (= w (hear w :tended {:pawn (:id (person w 0)) :patient (:id (person w 0))})) "nor whoever helps themselves")
    (testing "many wounds dressed are one good deed"
      (let [w' (nth (iterate #(hear % :tended who) w) 6)]
        (is (= 1 (count (get-in (person w' 1) [:social :about (:id (person w 0)) :felt :tended-me]))))))))

(defn- after-death
  "The thoughts of the first about the death of the second, whom they had `n` times felt `kind`
   about."
  [kind n]
  (let [w  (feel (camp (pawn "Ana" 5) (pawn "Bo Vance" 30)) 0 1 kind n)
        w  (nth (iterate simulation/tick (health/kill w (person w 1))) 2)]
    (->> (concat (mood/active-thoughts w (person w 0)) (mood/memory-thoughts (person w 0)))
         (map #(assoc % :id (or (:id %) (:def %))))
         (filter #(#{:social/mourned :social/good-riddance :colonist-died} (:id %))))))

(deftest a-death-weighs-by-what-one-thought-of-them
  (let [by   (fn [kind n] (into {} (map (juxt :id identity)) (after-death kind n)))
]
    (testing "everybody mourns a colonist, as before"
      (is (contains? (by :slighted 1) :colonist-died))
      (is (contains? (by :deep-talk 9) :colonist-died)))
    (testing "nobody else in particular is missed"
      (is (= [:colonist-died] (keys (by :slighted 1)))))
    (testing "a friend is, the more the better they were"
      (let [one (:social/mourned (by :deep-talk 2)) all (:social/mourned (by :deep-talk 9))]
        (is (= "Misses Bo Vance" (:label one)))
        (is (< -0.11 (:offset all) (:offset one) 0.0))))
    (testing "and a rival is a guilty relief"
      (let [t (:social/good-riddance (by :insulted 9))]
        (is (= "Rid of Bo Vance, at last" (:label t)))
        (is (< 0.05 (:offset t) 0.11))))))

(deftest a-stranger-who-dies-is-nobody's-friend
  (let [w (feel (camp (pawn "Ana" 5) (pawn "Bo" 6)) 0 1 :deep-talk 9)
        w (hear w :pawn-died {:pawn-id 77 :name "Grub" :at [1 1] :faction :raiders})]
    (is (nil? (:lost (:social w))))))

(deftest the-dead-are-remembered-by-name-and-then-forgotten
  (let [w   (feel (camp (pawn "Ana" 5) (pawn "Bo Vance" 30)) 0 1 :deep-talk 3)
        bo  (:id (person w 1))
        w   (nth (iterate simulation/tick (health/kill w (person w 1))) 2)]
    (is (= "Bo Vance" (get-in (person w 0) [:social :about bo :name])))
    (is (= {} (get-in (opinion/forget (person w 0) (+ 1000 (* 30 day))) [:social :about])))))

;; --- the beginning -----------------------------------------------------------

(deftest those-of-the-first-day-came-together
  (let [w (simulation/tick (camp (pawn "Ana" 5) (pawn "Bo" 30)))]
    (is (= (set (map :id (entity/colonists w))) (:founders (:social w))))
    (testing "whoever comes later did not"
      (let [w (simulation/tick (entity/add-entity w (pawn "Cy" 9)))]
        (is (= 2 (count (:founders (:social w))))))))
  (testing "and in an old save nobody can say"
    (let [w (simulation/tick (-> (camp (pawn "Ana" 5) (pawn "Bo" 30)) (assoc :clock (* 9 day)) (assoc :social {:brawls []})))]
      (is (= #{} (:founders (:social w)))))))

;; --- saves -------------------------------------------------------------------

(defn- reloaded [w]
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-social-test-" (System/nanoTime))]
    (save/save! w "s")
    (save/load! "s")))

(deftest a-save-keeps-it-all
  (let [w  (camp (pawn "Ana" 5) (pawn "Bo" 7))
        w  (talk/talk w :deep-talk (person w 0) (person w 1) 1)
        w  (nth (iterate simulation/tick (brawl/start w (person w 0) (person w 1) "Because.")) 40)
        go #(map :social (entity/colonists (nth (iterate simulation/tick %) 300)))]
    (is (= (:social w) (:social (reloaded w))))
    (is (= (go w) (go (reloaded w))) "and it goes on as it would have")))

(deftest a-save-from-before-goes-on
  (let [w (reloaded (dissoc (camp (pawn "Ana" 5) (pawn "Bo" 7)) :social))
        w (nth (iterate simulation/tick w) 6000)]
    (is (every? (comp seq :log :social) (entity/colonists w)))))

;; --- the tab -----------------------------------------------------------------

(defn- crowd [n] (apply camp (for [i (range n)] (pawn (str "Person" i " Longish-Lastname") (+ 2 i)))))
(defn- shown [w] (map :s (tab/rows w (person w 0))))

(deftest the-tab-puts-the-strongest-feelings-first
  (let [w (-> (crowd 4) (feel 0 1 :small-talk 4) (feel 0 2 :insulted 3) (feel 0 3 :deep-talk 2))
        s (str/join "\n" (shown w))]
    (is (< (str/index-of s "Person2") (str/index-of s "Person3") (str/index-of s "Person1")))
    (is (re-find #"Person2 Longish-Lastname, rival" s))
    (is (re-find #"Person3 Longish-Lastname, friend" s))
    (is (re-find #"insults -41" s) "and says why")
    (is (= [:text :text :note] (map #(some (fn [r] (when (str/includes? (:s r) %) (:type r))) (tab/rows w (person w 0)))
                                    ["Person2" "Person3" "Person1"]))
        "those one feels little about are dim")))

(deftest the-tab-always-fits-and-shows-both-halves
  (doseq [n [1 2 5 12 40]]
    (let [w (reduce (fn [w j] (talk/talk w :small-talk (person w 0) (person w j) j)) (crowd n) (range 1 n))
          s (shown w)]
      (is (<= (count s) detail-pane/max-rows) (str n " people"))
      (is (some #{"Lately"} s))
      (when (< 1 n) (is (< (inc (.indexOf ^java.util.List (vec s) "Lately")) (count s)) "something said is shown"))
      (when (= 40 n) (is (some #(re-find #"^and \d+ others$" %) s))))))

(deftest no-row-is-wider-than-the-pane
  (is (every? #(<= (long (text/width %)) 248)
              (mapcat tab/wrap (for [id (defs/ids :talk) line (:lines (defs/entry :talk id)) about (:about (defs/entry :talk id))]
                                 (-> line (str/replace "{about}" about) (str/replace #"\{.\}" "Gideon"))))))
  (testing "nor is a line of the Needs tab, whoever it is about"
    (is (empty? (for [{:keys [mood-label]} (vals (defs/all :feeling))
                      who ["Hassan Greaves" "a few people"]
                      :when (and mood-label (< 248 (long (text/width (str (str/replace mood-label "{name}" who) "  -19%")))))]
                  [mood-label who]))))
  (is (= ["Ana and Bo talked about the weather," "   at some length."]
         (tab/wrap "Ana and Bo talked about the weather, at some length."))))

(deftest a-brawl-is-the-headline
  (let [w (camp (pawn "Ana" 5) (pawn "Bo Vance" 7))
        w (brawl/start w (person w 0) (person w 1) "Because.")]
    (is (= "! Brawling with Bo Vance" (first (shown w))))))

(deftest strangers-keep-to-their-own
  (let [w (camp (pawn "Ana" 5) (pawn "Grub" 7 :faction :raiders))
        grub (first (remove entity/ours? (entity/pawns w)))]
    (is (not-any? #{:social} (map :id (detail/tabs w grub))))
    (is (some #{:social} (map :id (detail/tabs w (person w 0)))) "ours have the tab")
    (is (not (str/includes? (str/join (shown w)) "Grub")))))
