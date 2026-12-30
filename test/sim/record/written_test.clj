(ns sim.record.written-test
  "Who writes what: each kind of fact out of the game itself, with its people and what it came
   from."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.defs           :as defs]
   [fire.blaze          :as blaze]
   [fire.burning        :as burning]
   [sim.entity         :as entity]
   [exposure.exposure       :as exposure]
   [fire.fire           :as fire]
   [sim.health         :as health]
   [sim.letters        :as letters]
   [breakdowns.breakdowns :as breakdowns]
   [sim.mood           :as mood]
   [sim.plug           :as plug]
   [sim.record         :as record]
   [sim.record.camp    :refer [camp everywhere hear pawn the ticks written]]
   [sim.record.words   :as words]
   [sim.research       :as research]
   [sim.schedule       :as schedule]
   [sim.simulation     :as simulation]
   [social.brawl   :as brawl]
   [social.opinion :as opinion]
   [sim.storyteller    :as storyteller]
   [sim.trigger        :as trigger]
   [sim.zone           :as zone]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- what happens once, or often -----------------------------------------------------------

(deftest whoever-begins-and-whoever-joins
  (let [w (ticks (camp (pawn "Ana" 5) (pawn "Bo" 6) (pawn "Cy" 30 :faction :kilners :mind :traveler)) 2)]
    (is (= [{:who 1} {:who 2}] (written w :founded)))
    (is (= [{:who 2}] (written (hear w :joined {:pawn 2}) :joined))))
  (is (= [] (written (ticks (assoc (camp (pawn "Ana" 5)) :clock 90000) 2) :founded)) "in an older game nobody can say"))

(deftest whoever-helps
  (let [w (camp (pawn "Ana" 5) (pawn "Bo" 6))]
    (is (= [{:who 1 :to 2 :times 2}] (written (-> w (hear :tended {:pawn 1 :patient 2}) (hear :tended {:pawn 1 :patient 2})) :tended)))
    (is (= [{:who 1 :to 2}] (written (hear w :rescued {:pawn 1 :patient 2}) :carried)))
    (is (= [] (written (hear w :tended {:pawn 1 :patient 1}) :tended)) "to dress one's own wounds is nothing to tell")))

(deftest whoever-opens-something
  (let [crate (assoc (entity/make-built :old-crate [8 5]) :holds {:goods {:wood 5}} :open? true)
        w     (ticks (camp (pawn "Ana" 5) crate) 1000)]
    (is (= [{:who 1 :thing :old-crate}] (written w :opened)))))

(deftest whoever-feeds-the-fire
  (let [low (assoc (entity/make-built :campfire [12 5]) :burns-until 2000)
        w   (ticks (camp (pawn "Ana" 5) low (entity/make-item :wood [8 5] 30)) 1000)]
    (is (= [{:who 1}] (written w :fed-fire)))))

(deftest whoever-drops-where-they-stand
  (let [w     (camp (pawn "Ana" 5 :needs {:food 1.0 :rest 0.0 :recreation 1.0} :spent-since -90000))
        looks (for [clock (range 40000) :when (schedule/due? clock (:rare schedule/bands) 1)]
                (simulation/collapse-system (assoc w :clock clock) nil))]
    (is (= #{[] [{:who 1}]} (set (map #(written % :fell-asleep) looks))) "some time or other")
    (is (every? #(= (seq (written % :fell-asleep)) (when (= :sleep (:type (:job (entity/entity % 1)))) [{:who 1}])) looks))))

(deftest whoever-worked-it-out
  (let [start (-> (camp (pawn "Ana" 5) (pawn "Bo" 9) (entity/make-built :research-bench [7 5]))
                  (research/choose :stonework))
        w     (ticks start 500)
        by    (get-in w [:research :by :stonework])]
    (is (= 1 (count by)) "one seat, one of them")
    (is (= (research/points w :stonework) (reduce + (vals by))) "every point is somebody's")
    (testing "the fact names whoever did most, and what each did is forgotten"
      (let [w (research/finish (assoc-in w [:research :by :stonework] {1 20.0 2 30.5}) :stonework)]
        (is (= [{:who 2 :node :stonework}] (written w :learned)))
        (is (= {} (get-in w [:research :by])))))
    (testing "and nobody if whoever that was is no more, or was never known"
      (is (= [] (written (research/finish (assoc-in w [:research :by :stonework] {1 20.0 9 30.5}) :stonework) :learned)))
      (is (= [] (written (research/finish start :stonework) :learned))))))

(deftest whoever-comes-upon-something
  (let [area (fn [script] {:script script :place [5 4 3 3] :area [4 3 5 5] :targets []})
        come (fn [script] (written (trigger/trigger-system (assoc (camp (pawn "Ana" 5)) :clock 0 :triggers [(area script)]) nil) :found))]
    (is (= [{:who 1 :what "an old storehouse"}] (come :storehouse-found)))
    (is (= [{:who 1 :what "a cave"}] (come :cave-found)))
    (is (= [] (come :cave-end)))))

(deftest what-comes-from-elsewhere
  (let [w (hear (camp (pawn "Ana" 5)) :incident {:incident :resource-drop})]
    (is (= 1 (count (written w :pods))))
    (is (= #{:thing :count :cell} (set (keys (first (written w :pods)))))))
  (let [w (hear (camp (pawn "Ana" 5)) :incident {:incident :travelers-pass})]
    (is (= [{:people (:faction (first (remove entity/ours? (entity/pawns w)))) :party 1}] (written w :guests)))))

;; --- what goes on --------------------------------------------------------------------------

(deftest what-comes-over-all-of-them
  (let [w     (hear (camp (pawn "Ana" 5)) :incident {:incident :cold-snap})
        until (long (:until (first (:active-incidents w))))
        look  (fn [w tick] (storyteller/storyteller-system (assoc w :clock tick) nil))
        next  (* 600 (inc (quot until 600)))]
    (is (= (:id (the w :cold-snap)) (record/now w [:cold-snap]) (record/now (look w (- next 1200)) [:cold-snap])))
    (is (= next (:until (the (look w next) :cold-snap))))
    (testing "one that comes while there is another lasts as long as either"
      (let [w (update w :active-incidents conj {:def :cold-snap :since 0 :until (+ next 6000) :hard 1.0})]
        (is (some? (record/now (look w next) [:cold-snap])))
        (is (nil? (record/now (look w (+ next 6000)) [:cold-snap])))))
    (testing "and what does not go on is not in it"
      (is (empty? (:now (:record (hear (camp (pawn "Ana" 5)) :incident {:incident :resource-drop}))))))))

(defn- turn "One look at everybody by the exposure system." [w]
  (reduce #(exposure/exposure-system (assoc %1 :clock (+ 2000 (long %2))) nil) w (range 125)))

(deftest who-cannot-stand-for-the-cold
  (let [ill   (fn [w id x] (assoc-in w [:entities 1 :conditions] {id x}))
        snap  (assoc-in (hear (camp (pawn "Ana" 5)) :incident {:incident :cold-snap}) [:active-incidents 0 :since] -90000)
        low   (turn (everywhere (ill snap :hypothermia 0.6199) -20))
        key   [:laid-low 1 :hypothermia]
        fact  (the low :laid-low)]
    (is (= {:who 1 :of :hypothermia :because [(record/now low [:cold-snap])]} (select-keys fact [:who :of :because])))
    (is (nil? (record/now (turn (everywhere (ill snap :hypothermia 0.5) -20)) key)) "still on their feet")
    (testing "until they are well over it, and not only on their feet again"
      (is (= (:id fact) (record/now (turn (everywhere (ill low :hypothermia 0.4) 20)) key)))
      (is (some? (:until (the (turn (everywhere (ill low :hypothermia 0.1) 20)) :laid-low)))))
    (testing "a second time in the same snap is a second fact, that came from the same"
      (let [up    (turn (everywhere (ill low :hypothermia 0.1) 20))
            again (turn (everywhere (ill up :hypothermia 0.7) -20))
            [a b] (written again :laid-low)]
        (is (= (:because a) (:because b)))
        (is (= #{key [:cold-snap]} (set (keys (:now (:record again))))))))
    (testing "the weather is not to blame for a burning room, nor for a frost that somebody made"
      (is (nil? (:because (the (turn (everywhere (ill snap :heatstroke 0.7) 300)) :laid-low))))
      (is (nil? (:because (the (turn (everywhere (ill snap :hypothermia 0.7) -90)) :laid-low))))
      (is (nil? (:because (the (turn (everywhere (ill (camp (pawn "Ana" 5)) :hypothermia 0.7) -20)) :laid-low)))))))

(deftest who-has-nothing-to-eat
  (let [go   (fn [w food wasted]
               (reduce #(health/health-system (assoc %1 :clock (+ 3000 (long %2))) nil)
                       (-> w (assoc-in [:entities 1 :needs :food] food) (assoc-in [:entities 1 :malnutrition] wasted))
                       (range 125)))
        w    (camp (pawn "Ana" 5))
        weak (go w 0.0 0.21)]
    (is (= [] (written (go w 0.0 0.1) :hungry)) "that they are hungry is nothing to tell yet")
    (is (= [{:who 1}] (written weak :hungry)))
    (is (= (:facts (:record weak)) (:facts (:record (go weak 0.0 0.3))) (:facts (:record (go weak 1.0 0.1)))) "it goes on")
    (is (some? (:until (the (go weak 1.0 0.0001) :hungry))) "until nothing is left of it")))

(deftest a-fire-near-what-is-ours
  (let [post (entity/make-built :wood-wall [12 5])
        w    (assoc (camp (pawn "Ana" 38) post) :fires {[12 5] 1.0})
        on   (first (drop-while #(nil? (:blaze %)) (take 100 (iterate simulation/tick w))))
        fact (the on :blaze)
        out  (first (drop-while :blaze (take 40 (iterate #(ticks (assoc % :fires {}) fire/every) on))))]
    (is (= [12 5] (:cell fact)))
    (is (= (:id fact) (record/now on [:blaze])))
    (is (= [nil (:clock out)] [(record/now out [:blaze]) (:until (the out :blaze))]))
    (testing "far from anything of ours it is only a fire"
      (is (= [] (written (ticks (assoc (camp (pawn "Ana" 38)) :fires {[12 5] 1.0}) 200) :blaze))))
    (testing "if somebody caught fire and it was out before anybody looked, it is over with the next look"
      (let [w (ticks (record/begin (camp (pawn "Ana" 5)) {:kind :blaze}) 80)]
        (is (some? (:until (the w :blaze))))))))

;; --- wounds, and what they are from --------------------------------------------------------

(deftest a-wound-knows-what-it-is-from
  (let [[w a] (record/note (camp (pawn "Ana" 5) (pawn "Bo" 6)) {:kind :pods})
        hit   (fn [w blow seed] (health/apply-damage w 1 blow seed #(= "Torso" (:label %))))
        w     (reduce #(hit %1 {:kind :cut :amount 1.0 :because [a]} %2) w (range 3))
        cut   (the w :hurt)]
    (is (= {:who 1 :of :cut :times 3 :because [a]} (select-keys cut [:who :of :times :because])))
    (is (= [(:id cut)] (distinct (map :from (:health (entity/entity w 1))))))
    (testing "another kind, another cause and another hand are each a fact of their own"
      (let [w (-> w (hit {:kind :bruise :amount 1.0 :because [a]} 4) (hit {:kind :cut :amount 1.0} 5)
                  (hit {:kind :cut :amount 1.0 :by 2} 6))]
        (is (= 4 (count (written w :hurt))))
        (is (= [2] (keep :by (written w :hurt))))
        (is (= (map :id (record/of w 1)) (distinct (map :from (:health (entity/entity w 1))))))))
    (testing "a stranger's is nothing to us, until they are one of us"
      (let [w (health/hurt-until-dying (camp (pawn "Cy" 5 :faction :kilners)) 1 7)]
        (is (= [] (written w :hurt)))
        (is (seq (:health (entity/entity w 1))))
        (is (not-any? :from (:health (entity/entity w 1))))))))

(deftest a-part-that-is-gone
  (let [w    (health/apply-damage (camp (pawn "Ana" 5)) 1 {:kind :cut :amount 90.0} 3 #(= "Left leg" (:label %)))
        fact (the w :lost-part)]
    (is (= {:who 1 :part :left-leg :because [(:id (the w :hurt))]} (select-keys fact [:who :part :because])))
    (is (= (:id (the w :hurt)) (:from (first (:health (entity/entity w 1))))))
    (is (= 1 (count (written (health/apply-damage w 1 {:kind :cut :amount 3.0} 3 #(= "Torso" (:label %))) :lost-part))) "once")))

(deftest a-brawl-and-what-it-left
  (let [w     (camp (pawn "Ana" 5) (pawn "Bo" 6))
        start (brawl/start w (entity/entity w 1) (entity/entity w 2) "Ana called Bo ballast.")
        after (ticks start 1500)
        [words fight] (map #(the after %) [:words :brawl])]
    (is (= {:who 1 :to 2 :says "Ana called Bo ballast."} (select-keys words [:who :to :says])))
    (is (= {:who 2 :to 1 :because [(:id words)]} (select-keys fight [:who :to :because])))
    (is (empty? (brawl/brawls after)))
    (let [hurt (written after :hurt)]
      (is (seq hurt))
      (is (every? #(= [(:id fight)] (:because %)) hurt))
      (is (every? #(not= (:who %) (:by %)) hurt)))))

(deftest whoever-catches-fire
  (let [fires  {[12 5] 1.0}
        home   (-> (camp (pawn "Ana" 12) (entity/make-built :wood-wall [14 5])) (assoc :fires fires))
        alight (fn [w] (burning/catch-fire w (entity/entity w 1) 0.5))
        burnt  (fn [w] (first (drop-while #(empty? (written % :hurt)) (take 200 (iterate simulation/tick w)))))
        w      (alight home)]
    (is (= [(record/now w [:blaze])] (:because (the w :caught-fire))))
    (is (= [(:id (the w :caught-fire))] (:because (the (burnt w) :hurt))))
    (is (some? (record/now w [:blaze])))
    (testing "far from home it is no fire of the colony"
      (let [w (burnt (alight (-> (camp (pawn "Ana" 12)) (assoc :fires fires))))]
        (is (= [] (written w :blaze)))
        (is (nil? (:because (the w :caught-fire))))
        (is (= [(:id (the w :caught-fire))] (:because (the w :hurt))))))
    (testing "and one who is alight already does not catch fire again"
      (let [w (entity/update-entity home 1 assoc :burning 0.5)]
        (is (= w (burning/catch-fire w (entity/entity w 1) 0.5)))))))

(deftest whoever-the-air-burns
  (let [hot  (fn [w] (first (drop-while #(empty? (written % :hurt)) (take 250 (iterate #(simulation/tick (everywhere % 300)) w)))))
        away (hot (camp (pawn "Ana" 5)))
        home (hot (-> (camp (pawn "Ana" 5) (entity/make-built :wood-wall [9 5]))
                      (zone/add-stockpile [5 5] [6 6]) (assoc :fires {[9 5] 1.0}) (record/begin {:kind :blaze})))]
    (is (= [nil [(:id (the away :hot-air))]] [(:because (the away :hot-air)) (:because (the away :hurt))]))
    (is (= [(:id (the home :blaze))] (:because (the home :hot-air))))))

;; --- what goes on in their heads ------------------------------------------------------------

(defn- broken "`w` after Ana, 1, has broken down." [w]
  (breakdowns/start-break w (entity/entity w 1) (first breakdowns/breaks)))

(deftest a-breakdown-has-its-reasons
  (let [[w fight] (record/note (camp (pawn "Ana" 5 :traits [:pessimist]) (pawn "Bo" 6)) {:kind :brawl :who 2 :to 1})
        w     (health/apply-damage w 1 {:kind :bruise :amount 20.0 :by 2 :because [fight]} 3 #(= "Torso" (:label %)))
        w     (entity/update-entity w 1 update :thoughts mood/add-thought :slept-on-ground)
        w     (broken w)
        fact  (the w :breakdown)
        [l]   (letters/letters w)]
    (is (= ["Serious pain" "Slept on the ground"] (:reasons fact)) "not that it is how they are")
    (is (= [(:id (the w :hurt))] (:because fact)))
    (is (= (str "Ana has broken down and takes no orders.\n\n"
                "What weighs on them most: serious pain and slept on the ground. The wounds were from a brawl: Bo had attacked Ana on day 1.\n\n"
                "It will pass by itself, in a day at most. Keep them out of trouble until then.")
           (words/said w l)))
    (is (= ["What weighed on them most: serious pain and slept on the ground." "The wounds were from a brawl: Bo had attacked Ana on day 1."]
           (:lines (:explain (first (words/life w 1))))))
    (testing "and none is made up"
      (let [w (broken (camp (pawn "Ana" 5)))]
        (is (= [] (:reasons (the w :breakdown))))
        (is (= 2 (count (str/split (words/said w (first (letters/letters w))) #"\n\n"))))
        (is (nil? (:explain (first (words/life w 1)))))))))

(deftest what-weighs-on-somebody-leads-to-where-it-came-from
  (let [because (fn [w] (map :kind (mapcat #(map (partial record/by-id w) (:because %)) [(the (broken w) :breakdown)])))
        ana     (camp (pawn "Ana" 5) (pawn "Bo" 6))]
    (is (= [:hungry] (because (-> ana (record/begin {:kind :hungry :who 1}) (entity/update-entity 1 assoc-in [:needs :food] 0.0)))))
    (is (= [:cold-snap] (because (-> (hear ana :incident {:incident :cold-snap}) (assoc-in [:active-incidents 0 :since] -90000) (everywhere -20)))))
    (is (= [] (because (-> (hear ana :incident {:incident :cold-snap}) (assoc-in [:active-incidents 0 :since] -90000) (everywhere -80))))
        "that cold it is not outside")
    (testing "what aches in the cold is not an old bruise"
      (let [[w pods] (record/note ana {:kind :pods})
            bruised  (health/apply-damage w 1 {:kind :bruise :amount 5.0 :because [pods]} 3 #(= "Torso" (:label %)))
            freezing (entity/update-entity bruised 1 assoc :conditions {:hypothermia 0.5})]
        (is (= [:hurt] (because bruised)))
        (is (= [] (because freezing)))))
    (testing "grief leads to the death, also that for a friend"
      (let [w (-> (entity/update-entity ana 1 opinion/remember 1000 (entity/entity ana 2) :rescued-me 9.0)
                  (health/kill (entity/entity ana 2)) (ticks 1))]
        (is (= [:death] (because w)))
        (is (= ["Misses Bo" "Saw a colonist die"] (:reasons (the (broken w) :breakdown))))))))

;; --- how they stand to each other -----------------------------------------------------------

(defn- plugged "`w` at `clock`, after those who note how people stand, and the record, have had their turn." [w clock]
  (reduce (fn [w id] ((:run (plug/entry :tick/normal id)) w nil)) (assoc w :clock clock) [:social/stood :record]))

(defn- think "What the one with the id `a` holds for or against `b` is `kind` and nothing else." [w a b kind worth]
  (-> (assoc-in w [:entities a :social :about b] nil)
      (entity/update-entity a opinion/remember (:clock w) (entity/entity w b) kind worth)))

(deftest friends-and-rivals-are-news-once
  (let [day     (fn [w] (reduce #(plugged %1 %2) w (range (inc (:clock w)) (+ (:clock w) 30001))))
        start   (assoc (camp (pawn "Ana" 5) (pawn "Bo" 6)) :founders #{})
        like    (fn [w worth] (-> w (think 1 2 :rescued-me worth) (think 2 1 :rescued-me worth)))
        told    (fn [w] (concat (written w :friends) (written w :rivals)))
        first-look (day (like start 9.0))
        cool    (day (like first-look 0.0))
        again   (day (like cool 9.0))]
    (is (= [] (told first-look)) "nobody knows since when it has been so")
    (is (= {:is :friends} (get-in first-look [:record :stood [1 2]])))
    (is (= [{:who 1 :to 2}] (told again)) "once for the two of them")
    (testing "it is no news again before a while has passed"
      (is (= [{:who 1 :to 2}] (told (day (like (day (like again 0.0)) 9.0)))))
      (is (= 2 (count (told (day (like (update (day (like again 0.0)) :clock + 450000) 9.0)))))))
    (testing "one is a rival all alone, and that is another news"
      (is (= [{:who 1 :to 2} {:who 2 :to 1}] (told (day (think again 2 1 :struck-me 9.0))))))
    (testing "and of the dead nothing is kept"
      (is (= {} (get-in (day (entity/remove-entity again 2)) [:record :stood]))))))

;; --- the game does not know of it -------------------------------------------------------------

(defn- without-record "`w` without anything that only the record has put there." [w]
  (let [unmarked (fn [e] (reduce (fn [e k] (cond-> e (k e) (update k (partial mapv #(dissoc % :from))))) e [:health :thoughts]))]
    (-> (dissoc w :record :log)
        (update :research dissoc :by)
        (update :events (partial mapv #(cond-> (dissoc % :fact) (:person %) (update :person unmarked))))
        (update :letters (partial mapv #(dissoc % :fact)))
        (update-in [:social :brawls] (partial mapv #(dissoc % :fact)))
        (update :entities update-vals unmarked))))

(deftest the-same-game-is-played-without-it
  (let [walls (for [x [12 13 14 15 16] y [3 7]] (entity/make-built :wood-wall [x y]))
        start (-> (apply camp (concat [(pawn "Ana" 5) (pawn "Bo" 6) (pawn "Cy" 13) (pawn "Dee" 14 :needs {:food 0.1 :rest 0.1})
                                       (entity/make-item :food [8 5] 9) (entity/make-item :wood [9 5] 60) (entity/make-built :campfire [20 5])] walls))
                  (assoc :fires {[12 4] 1.0})
                  (hear :incident {:incident :cold-snap}))
        start (brawl/start start (entity/entity start 1) (entity/entity start 2) "Ana called Bo ballast.")
        start (-> (health/apply-damage start 4 {:kind :cut :amount 12.0} 3) (entity/update-entity 4 assoc :blood 0.004)
                  (entity/update-entity 3 assoc :malnutrition 0.3 :needs {:food 0.0 :rest 1.0}))
        with  (ticks start 6000)
        plain (with-redefs [record/note (fn [w _] [w nil])] (ticks start 6000))]
    (is (= #{} (reduce disj #{:founded :cold-snap :blaze :words :brawl :hurt :death :hungry} (map :kind (vals (:facts (:record with))))))
        "there was something to write")
    (is (= (:facts (:record start)) (:facts (:record plain))))
    (is (= (without-record with) (without-record plain)))))

(deftest what-lit-the-fire
  (let [burns (fn [w] (blaze/blaze-system (assoc w :fires {[6 5] 1.0} :clock 0) nil))
        w     (camp (pawn "Ana" 5) (entity/make-built :wood-wall [6 5]))]
    (is (= "Lightning struck there." (:lit (the (burns (hear w :struck {:at [6 5]})) :blaze))))
    (is (not (contains? (the (burns w) :blaze) :lit)) "and nobody makes it up")
    (is (= "The fire had broken out on day 1. Lightning struck there."
           (let [w (burns (hear w :struck {:at [6 5]}))
                 [w id] (record/note w {:kind :caught-fire :who 1 :because [(:id (the w :blaze))]})]
             (first (words/came-of w 1 id)))))))
