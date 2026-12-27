(ns sim.social.talk-test
  "Who talks to whom, how often, and what comes of it."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.defs           :as defs]
   [sim.social]
   [sim.entity         :as entity]
   [sim.simulation     :as simulation]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]
   [sim.social.talk    :as talk]
   [sim.social.words   :as words]
   [sim.tile           :as tile]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- pawn [name pos & {:as more}]
  (merge (dissoc (entity/make-pawn name pos) :traits)
         {:age 30 :skills {:social {:level 3 :xp 0.0 :passion :none}}} more))

(defn- camp [& people]
  (reduce entity/add-entity (assoc (world/initial-world {:width 40 :height 20 :seed 3}) :clock 1000) people))

(defn- log-of [w i] (:log (:social (nth (entity/colonists w) i))))

(defn- rounds
  "`w` after `n` rounds of talking and nothing else, a minute of the day each."
  [w n]
  (nth (iterate #(talk/talk-system (update % :clock + talk/every) nil) (update w :clock #(- % (mod % talk/every)))) n))

(defn- talked?
  "Would they ever? Half a day of rounds."
  [w]
  (boolean (some #(seq (:log (:social %))) (entity/colonists (rounds w 500)))))

(deftest a-subject-of-the-moment-must-be-one-the-game-knows
  (is (s/valid? :sim.social/when {:cold ["the cold"] :death ["{lost}"]}))
  (is (not (s/valid? :sim.social/when {:rain ["the rain"]}))
      "a mistyped key fails when the content loads, not when somebody first talks"))

(deftest people-near-each-other-talk
  (let [w (rounds (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5])) 500)]
    (is (seq (log-of w 0)))
    (is (= (log-of w 0) (log-of w 1)) "both keep what was said")))

(deftest nobody-talks-to-those-far-off-or-behind-a-wall
  (let [ana (pawn "Ana" [6 5])]
    (is (talked? (camp ana (pawn "Bo" [12 5]))))
    (is (not (talked? (camp ana (pawn "Bo" [13 5])))))
    (is (not (talked? (reduce #(entity/add-entity %1 (entity/make-built :wall [8 %2]))
                              (camp ana (pawn "Bo" [11 5])) (range 20)))))
    (is (not (talked? (reduce #(update %1 :grid tile/set-tile 8 %2 :stone)
                              (camp ana (pawn "Bo" [11 5])) (range 20)))))))

(deftest nobody-talks-through-a-corner-where-two-walls-touch
  (let [walls #(reduce entity/add-entity % [(entity/make-built :wall [6 5]) (entity/make-built :wall [5 6])])
        one   (pawn "Ana" [5 5])
        other (pawn "Bo" [6 6])]
    (is (talked? (camp one other)))
    (is (not (talked? (walls (camp one other)))))
    (is (not (talked? (walls (camp other one)))) "and it is the same from both sides")))

(deftest the-sleeping-the-downed-and-strangers-are-left-alone
  (let [ana    (pawn "Ana" [5 5])
        with   (fn [& more] (camp ana (apply pawn "Bo" [7 5] more)))]
    (is (not (talked? (with :job {:type :sleep :phase :asleep}))))
    (is (not (talked? (with :health [{:def :bruise :part :left-leg :severity 29.0 :age 1}
                                      {:def :bruise :part :right-leg :severity 29.0 :age 1}]))))
    (is (not (talked? (with :faction :elsewhere))))
    (testing "but somebody who lies awake is good company, and so is somebody in a break"
      (is (talked? (with :job {:type :sleep :phase :asleep :patient? true :awake? true})))
      (is (talked? (with :mental-state {:id :sad-wander :age 0}))))))

(deftest whoever-finds-nobody-goes-on-looking
  (let [w (rounds (camp (pawn "Ana" [5 5]) (pawn "Bo" [30 5])) 500)]
    (is (:wants? (:social (first (entity/colonists w)))))
    (testing "and talks as soon as there is somebody"
      (let [bo (second (entity/colonists w))]
        (is (seq (log-of (rounds (entity/update-entity w (:id bo) assoc :pos [7 5]) 1) 0)))))))

(deftest a-talk-interrupts-nothing
  (let [job {:type :haul :phase :go-to-item}
        w   (camp (pawn "Ana" [5 5] :job job) (pawn "Bo" [8 5] :job job))
        w'  (rounds w 500)]
    (is (seq (log-of w' 0)))
    (is (= [job job] (map :job (entity/colonists w'))))))

(deftest a-talk-teaches-the-speaker-and-touches-both
  (let [w     (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5]))
        [a b] (entity/colonists w)
        xp    #(get-in % [:skills :social :xp])
        w'    (talk/talk w :deep-talk a b 1)
        [a' b'] (entity/colonists w')]
    (is (< (xp a) (xp a')))
    (is (= (xp b) (xp b')))
    (is (get-in a' [:social :about (:id b) :felt :deep-talk]))
    (is (get-in b' [:social :about (:id a) :felt :deep-talk]))
    (testing "an insult only whom it hits"
      (let [[a' b'] (entity/colonists (talk/talk w :insult a b 1))]
        (is (nil? (get-in a' [:social :about (:id b)])))
        (is (get-in b' [:social :about (:id a) :felt :insulted]))))))

(deftest the-words-of-the-well-spoken-weigh-more
  (let [level (fn [n] (talk/impact {:skills {:social {:level n}}}))]
    (is (= [0.82 1.37] (mapv #(/ (Math/round (* 100.0 (double %))) 100.0) [(level 0) (level 20)])))))

(deftest manner-decides-who-is-kind-and-who-is-not
  (let [weight (fn [kind & traits]
                 (let [w (camp (pawn "Ana" [5 5] :traits (set traits)) (pawn "Bo" [8 5]))
                       [a b] (entity/colonists w)]
                   (talk/weight w (defs/entry :talk kind) a b)))]
    (is (zero? (weight :kind-words)))
    (is (pos? (weight :kind-words :kind)))
    (is (zero? (weight :insult :kind)))
    (is (< (weight :insult) (weight :insult :abrasive)))))

(deftest whom-one-loathes-one-insults
  (let [w     (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5]))
        [a b] (entity/colonists w)
        angry (nth (iterate #(opinion/remember % 1000 b :insulted 1.0) a) 5)
        kind  (defs/entry :talk :insult)]
    (is (< (* 2 (talk/weight w kind a b)) (talk/weight w kind angry b)))))

(deftest every-sentence-can-be-told
  (testing "no gap is left open in any of them, whatever the moment"
    (let [w     (-> (camp (pawn "Ana Vance" [5 5] :needs {:food 0.1} :thoughts [{:def :slept-on-ground :age 1}])
                          (pawn "Bo Reyes" [8 5] :health [{:def :cut :part :left-leg :severity 3.0 :age 1}]))
                    (assoc-in [:social :lost] {:name "Cy Marsh" :at 900})
                    (assoc :active-incidents [{:def :cold-snap :since 0 :until 90000}]))
          [a b] (entity/colonists w)
          said  (for [id (defs/ids :talk) seed (range 400)] (words/sentence w (defs/entry :talk id) a b seed))]
      (is (empty? (filter #(re-find #"[{}]|  |null" %) said)))
      (is (every? #(str/ends-with? % ".") said))
      (is (some #(str/includes? % "Cy") said) "the dead are talked about"))))

(deftest nobody-says-the-same-thing-twice-in-a-row
  (let [w    (rounds (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5])) 4000)
        said (map :says (log-of w 0))]
    (is (= 12 (count said)) "and only the last dozen are kept")
    (is (apply distinct? said))))

(deftest what-was-just-talked-about-is-not-brought-up-again
  (let [w     (camp (pawn "Ana" [5 5] :social {:log [{:at 1 :says "Ana and Bo talked about soup."}]}) (pawn "Bo" [8 5]))
        [a b] (entity/colonists w)
        on    (fn [about] (set (map #(words/sentence w {:lines ["{about}"] :about about} a b %) (range 40))))]
    (is (= #{"mud" "socks"} (on ["soup" "mud" "socks"])))
    (is (= #{"soup"} (on ["soup"])) "unless there is nothing else to say")))

(deftest namesakes-are-told-apart
  (is (= ["Ana" "Bo"] (words/called {:name "Ana Vance"} {:name "Bo Vance"})))
  (is (= ["Bo Reyes" "Bo Vance"] (words/called {:name "Bo Reyes"} {:name "Bo Vance"}))))

(deftest the-same-colony-has-the-same-talks
  (let [run #(map :social (entity/colonists (nth (iterate simulation/tick %) 3000)))
        w   (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5]) (pawn "Cy" [7 7]))]
    (is (some :log (run w)))
    (is (= (run w) (run w)))))

(deftest nobody-talks-in-a-brawl
  (let [w     (camp (pawn "Ana" [5 5]) (pawn "Bo" [8 5]) (pawn "Cy" [7 7]))
        [a b] (entity/colonists w)
        w     (brawl/start w a b "Because.")]
    (is (empty? (log-of (rounds w 300) 2)) "and nobody talks to those two")
    (testing "not even in the round in which it began, when they were still counted among the sociable"
      (let [blocks (group-by (comp @#'talk/block :pos) (entity/colonists w))]
        (is (empty? (@#'talk/company w blocks (nth (entity/colonists w) 2))))))))
