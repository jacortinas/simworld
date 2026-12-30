(ns sim.rest-test
  "Sleep end to end: going to bed, what a bed is worth, running out of rest, waking."
  (:require
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [research.research :as research]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [breakdowns.breakdowns :as breakdowns]
   [sim.mood       :as mood]
   [sim.rest       :as rest]
   [sim.roof       :as roof]
   [sim.simulation :as simulation]
   [sim.tile       :as tile]
   [sim.weather    :as weather]
   [sim.world      :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- run-until
  "Tick until `(pred world)`, or nil after `limit` ticks."
  [w limit pred]
  (first (filter pred (take limit (iterate simulation/tick w)))))

(def ^:private noon (calendar/tick-of 0 12))
(def ^:private evening (calendar/tick-of 0 22))

(defn- colony
  "One colonist with `rest-level`, at tick `clock`, and a bed per position in `beds`. It stays dry."
  [rest-level clock & beds]
  (as-> (world/initial-world {:width 12 :height 12}) w
    (weather/put-on (assoc w :clock clock) :clear {:lasts 60000})
    (entity/add-entity w (assoc-in (entity/make-pawn "Mira" [2 2]) [:needs :rest] rest-level))
    (reduce #(entity/add-entity %1 (entity/make-built :bed %2)) w beds)))

(defn- mira [w] (first (entity/pawns w)))
(defn- memories [w] (set (map :def (:thoughts (mira w)))))

(deftest tired-by-day-and-sooner-after-dark
  (is (rest/tired? (colony 0.29 noon) (mira (colony 0.29 noon))))
  (is (not (rest/tired? (colony 0.5 noon) (mira (colony 0.5 noon)))))
  (is (rest/tired? (colony 0.5 evening) (mira (colony 0.5 evening))))
  (is (not (rest/tired? (colony 0.9 evening) (mira (colony 0.9 evening))))))

(defn- asleep-in-bed? [p] (and (rest/asleep? p) (some? (rest/bed-of p))))

(deftest a-tired-colonist-sleeps-in-a-bed
  (let [w (run (colony 0.32 evening [6 6]) 600)
        p (mira w)]
    (is (asleep-in-bed? p))
    (is (= [6 6] (:pos p)) "on the bed, head at the headboard")
    (testing "and wakes rested, in the morning"
      (let [up (run-until w 20000 #(not (rest/asleep? (mira %))))]
        (is (some? up))
        (is (= 1.0 (rest/level (mira up))))
        (is (= #{:slept-outside} (memories up)) "a bed under the open sky")
        (is (<= 4 (calendar/hour up) 6) (calendar/clock-label up))))))

(deftest a-bed-sleeps-one
  (let [w  (-> (colony 0.5 evening [6 6])
               (entity/add-entity (assoc-in (entity/make-pawn "Bo" [3 2]) [:needs :rest] 0.5)))
        in (fn [w] (count (filter asleep-in-bed? (entity/pawns w))))]
    (is (= 1 (in (run w 600))))
    (is (every? rest/asleep? (entity/pawns (run w 600))) "the other one takes the ground")
    (is (= 2 (in (run (entity/add-entity w (entity/make-built :bed [8 6])) 600))))))

(deftest an-unfinished-bed-is-not-a-bed
  (let [w (entity/add-entity (colony 0.5 evening) (entity/make-blueprint :bed [6 6]))]
    (is (not (asleep-in-bed? (mira (run w 600)))))))

(deftest with-no-bed-they-sleep-on-the-ground
  (let [w    (run (colony 0.5 evening) 200)
        up   (fn [w] (run-until w 20000 #(not (rest/asleep? (mira %)))))
        bed  (up (run (colony 0.5 evening [2 2]) 200))
        woke (up w)]
    (is (rest/asleep? (mira w)) "right where they are")
    (is (= [2 2] (:pos (mira w))))
    (is (= 1.0 (rest/level (mira woke))) "as rested as in a bed")
    (is (> (:clock woke) (+ 1000 (:clock bed))) "but it takes longer")
    (is (= #{:slept-on-ground :slept-outside} (memories woke)))
    (is (= 1 (research/deed-count woke :slept-on-ground)))
    (is (every? #(not (rest/asleep? (mira %))) (take 2000 (iterate simulation/tick woke)))
        "and they do not lie straight down again")))

(deftest a-stranger-asleep-on-the-ground-teaches-us-nothing
  (let [w    (colony 0.5 evening)
        w    (entity/update-entity w (:id (mira w)) assoc
                                   :faction :elsewhere :job (assoc (job/sleep nil) :state :in-progress))
        woke (run-until w 20000 #(not (rest/asleep? (mira %))))]
    (is (< 0.99 (rest/level (mira woke))))
    (is (zero? (research/deed-count woke :slept-on-ground)))))

(deftest a-nap-is-not-a-night
  (let [w (run-until (run (colony 0.95 evening [2 2]) 1) 2000 (comp nil? :job mira))
        w (entity/update-entity w (:id (mira w)) assoc :job (assoc (job/sleep nil) :state :in-progress))
        w (run-until w 2000 #(not (rest/asleep? (mira %))))]
    (is (= 1.0 (rest/level (mira w))))
    (is (= #{} (memories w)))))

(deftest one-night-replaces-the-memory-of-the-last
  (let [w (colony 0.32 evening [2 2])
        w (entity/update-entity w (:id (mira w)) assoc :thoughts [{:def :slept-on-ground :age 9000}])]
    (is (= #{:slept-outside} (memories (run w 6000))))))

(deftest the-room-decides-what-is-outside
  (let [ring  (fn [w lo hi]                        ; a square of rock, `lo` to `hi`
                (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :stone))
                        w (for [x (range lo (inc hi)) y (range lo (inc hi))
                                :when (or (#{lo hi} x) (#{lo hi} y))] [x y])))
        field (world/initial-world {:width 40 :height 40})
        roof  (fn [w] (roof/set-roof-in w 20 20 :thin))]
    (is (rest/outside? field [20 20]))
    (is (rest/outside? (roof field) [20 20]) "one roof in a field")
    (is (not (rest/outside? (ring field 17 23) [20 20])) "a small walled yard")
    (is (rest/outside? (ring field 1 38) [20 20]) "a big one")))

(deftest nobody-stays-awake-for-ever
  (let [w     (colony 0.0 noon [4 4])
        id    (:id (mira w))
        w     (entity/add-entity w (entity/make-item :wood [2 2]))
        it    (:id (first (entity/items w)))
        w     (-> w
                  (entity/update-entity it assoc :pos nil :carried-by id)
                  (entity/update-entity id assoc :carrying it))
        ;; sent back and forth without end
        order (fn [w]
                (if (or (= :player (:source (:job (mira w)))) (rest/asleep? (mira w)))
                  w
                  (entity/update-entity w id assoc :job
                                        (merge (job/go-to (if (= [8 8] (:pos (mira w))) [1 1] [8 8]))
                                               job/forced-by-player))))
        ws    (iterate (comp order simulation/tick) (order w))
        until (fn [pred cap] (first (filter pred (take cap ws))))
        spent (until (comp :spent-since mira) 200)
        down  (until #(rest/asleep? (mira %)) 30000)]
    (testing "orders keep them from their bed, until they drop where they are"
      (is (some? down))
      (is (> (- (:clock down) (:spent-since (mira spent))) 500) "but not at once")
      (is (nil? (rest/bed-of (mira down)))))
    (is (some? (:pos (entity/entity down it))) "what was in their hands is on the ground")
    (is (nil? (:spent-since (mira (run down 300)))))))

(deftest hunger-wakes-a-sleeper-who-can-do-something-about-it
  (let [w      (run (colony 0.32 evening [6 6]) 1500)
        hungry (entity/update-entity w (:id (mira w)) assoc-in [:needs :food] 0.13)
        food   (fn [w] (entity/add-entity w (entity/make-item :food [0 0])))
        walled (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :stone))
                       (food hungry) [[1 0] [1 1] [0 1]])
        sound? (fn [w] (every? #(asleep-in-bed? (mira %)) (take 5000 (iterate simulation/tick w))))]
    (is (sound? hungry) "nothing to eat: better asleep")
    (is (sound? walled) "nor for food out of reach")
    (let [ate (run-until (food hungry) 3000 #(empty? (entity/items %)))]
      (is (some? ate))
      (is (asleep-in-bed? (mira (run ate 1500))) "and then goes back to bed"))))

(deftest hungry-and-spent-eats-first
  (let [w (-> (world/initial-world {:width 60 :height 5})
              (assoc :clock noon)
              (entity/add-entity (assoc-in (entity/make-pawn "Mira" [2 2]) [:needs :rest] 0.0))
              (entity/add-entity (entity/make-item :food [40 2])))
        w (entity/update-entity w (:id (mira w)) assoc-in [:needs :food] 0.1)]
    (is (some? (run-until w 2000 #(empty? (entity/items %)))))))

(deftest a-bed-belongs-to-whoever-lay-in-it
  (let [w     (run (colony 0.32 evening [6 6]) 1500)
        bed   (:own-bed (mira w))
        bo    (fn [w] (first (filter #(= "Bo" (:name %)) (entity/pawns w))))
        ;; Bo is tired next to Mira's bed while she is up and about, and another is far off
        w     (-> w
                  (entity/update-entity (:id (mira w)) assoc :job nil :pos [0 0]
                                        :needs {:rest 1.0 :food 1.0})
                  (entity/add-entity (assoc-in (entity/make-pawn "Bo" [6 5]) [:needs :rest] 0.3)))
        other (entity/add-entity w (entity/make-built :bed [11 0]))]
    (is (some? bed))
    (is (nil? (rest/bed-of (bo (run w 600)))) "nobody else sleeps in it")
    (is (not (contains? #{nil bed} (rest/bed-of (bo (run other 600))))))
    (is (= bed (rest/bed-of (bo (run (entity/remove-entity w (:id (mira w))) 600))))
        "until its owner is gone")
    (testing "and they go back to it past a nearer one"
      (let [w (-> (entity/remove-entity other (:id (bo other)))
                  (entity/update-entity (:id (mira w)) assoc :pos [10 0] :needs {:rest 0.3 :food 1.0}))]
        (is (= bed (rest/bed-of (mira (run w 600)))))))))

(deftest footsteps-spoil-sleep
  (let [w    (run (colony 0.32 evening [6 6]) 1500)
        id   (:id (mira w))
        ;; Bo walks eleven cells past the bed, having walked `before` since his last noise
        past (fn [w before]
               (run (entity/add-entity w (assoc (entity/make-pawn "Bo" [0 9])
                                                :job (job/go-to [11 9]) :steps before))
                    85))
        disturbed? (fn [w] (contains? (memories w) :disturbed-sleep))
        wall (reduce (fn [w x] (update w :grid tile/set-tile x 8 :stone)) w (range 12))]
    (is (not (disturbed? (past w 0))) "most steps are quiet")
    (is (disturbed? (past w 5)))
    (is (rest/asleep? (entity/entity (past w 5) id)) "it does not wake them")
    (is (not (disturbed? (past wall 5))) "a wall keeps the noise out")))

(deftest a-rested-patient-lies-awake
  (let [w   (colony 1.0 noon [6 6])
        bed (:id (first (entity/buildings w)))
        w   (entity/update-entity w (:id (mira w)) assoc
                                  :pos [6 6]
                                  :health [{:def :cut :part :left-leg :severity 9.0 :age 0
                                            :tended? true :tend-quality 0.5}]
                                  :job (assoc (job/lie-up bed) :phase :asleep :state :in-progress))
        w'  (run w 3000)
        p   (mira w')]
    (is (= bed (rest/bed-of p)))
    (is (not (rest/asleep? p)))
    (is (< (rest/level p) 0.95) "being in bed is not rest")
    (testing "and dozes off once no longer fresh"
      (let [w (run (entity/update-entity w' (:id p) assoc-in [:needs :rest] 0.7) 300)]
        (is (rest/asleep? (mira w)))))))

(deftest taking-the-bed-apart-wakes-the-sleeper
  (let [w   (run (colony 0.5 evening [6 6]) 600)
        bed (:id (first (entity/buildings w)))
        w'  (run (entity/remove-entity w bed) 3)]
    (is (rest/asleep? (mira w)))
    (is (not (rest/asleep? (mira w'))))))

(deftest nobody-breaks-down-in-their-sleep
  (let [w (-> (run (colony 0.5 evening [6 6]) 600))
        w (entity/update-entity w (:id (mira w)) assoc :mood 0.01)]
    (is (= :extreme (breakdowns/break-risk w (mira w))) "miserable enough to break")
    (is (nil? (:mental-state (mira (run w 5000)))))))

(deftest tiredness-shows-in-the-mood
  (let [mood (fn [r] (mood/target nil {:needs {:rest r}}))]
    (is (> (mood 0.5) (mood 0.2) (mood 0.05) (mood 0.0)))))

(deftest a-colony-with-beds-sleeps-at-night
  (testing "three days in, the colonist is asleep at 23:00 and up at noon"
    (let [w     (reduce #(entity/add-entity %1 (entity/make-item :food [%2 11]))
                        (colony 1.0 0 [6 6]) (range 12))
          w     (reduce #(entity/add-entity %1 (entity/make-item :food [%2 10])) w (range 12))
          night (run w (calendar/tick-of 2 23))
          noon  (run night (- (calendar/tick-of 3 12) (calendar/tick-of 2 23)))]
      (is (rest/asleep? (mira night)) (calendar/clock-label night))
      (is (not (rest/asleep? (mira noon))) (calendar/clock-label noon)))))
