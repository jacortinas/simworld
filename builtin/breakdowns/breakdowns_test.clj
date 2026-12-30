(ns breakdowns.breakdowns-test
  "Mental breaks: how low and how long before one can happen, how often it does, the
   interrupt (drop + clear job + flag), the reflex that preempts eating, and how it ends."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.log      :as log]
   [breakdowns.breakdowns :as breakdowns]
   [sim.schedule :as schedule]
   [sim.rest     :as rest]
   [sim.simulation :as simulation]
   [sim.think    :as think]
   [sim.world    :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- with-pawn
  "A fresh world (seed 99) plus a pawn carrying `fields` (merged over the template);
   returns [world pawn-id]."
  [fields]
  (let [w (entity/add-entity (world/initial-world {:seed 99})
                             (merge (entity/make-pawn "P" [5 5]) fields))]
    [w (dec (long (:next-entity-id w)))]))

;; --- the trigger gate -----------------------------------------------------

(defn- due-ticks
  "Run the break system over `w` for `n` rare ticks of its pawn, nothing else moving.
   Returns the world after each."
  [w id n]
  (->> (iterate (fn [w] (breakdowns/mental-break-system (update w :clock + 125) nil))
                (assoc w :clock (- (long (first (filter #(schedule/due? % 125 id) (range 125 250)))) 125)))
       rest
       (take n)))

(defn- in-a-break? [id] (fn [w] (:mental-state (entity/entity w id))))

(deftest it-takes-an-hour-under-the-line
  (let [[w id] (with-pawn {:mood 0.01})
        low    (fn [w] (get-in (entity/entity w id) [:low-for :extreme]))
        ws     (due-ticks w id 9)]
    (is (= [125 250 375 500 625 750 875 1000 1125] (map low ws)))
    (is (not-any? (in-a-break? id) (butlast ws)))
    (testing "without a pause"
      (let [up (first (due-ticks (entity/update-entity (last ws) id assoc :mood 0.36) id 1))]
        (is (nil? (:low-for (entity/entity up id))))))))

(defn- share-broken-after
  "Of 400 colonists held at `mood`, the share that has broken down after `days`."
  [mood days]
  (let [n     400
        ticks (* 240 days)
        broke (count (for [seed (range n)
                           :let [[w id] (with-pawn {:mood mood})]
                           :when (some (in-a-break? id) (due-ticks (assoc w :rng-seed seed) id ticks))]
                       seed))]
    (/ broke (double n))))

(deftest the-deeper-the-sooner
  (testing "a mean of 4 days, 0.8 days and half a day: 1 - e^(-days/mean) of them by then"
    (is (< 0.17 (share-broken-after 0.34 1) 0.27) "22%")
    (is (< 0.65 (share-broken-after 0.19 1) 0.77) "71%")
    (is (< 0.82 (share-broken-after 0.04 1) 0.91) "87%"))
  (is (zero? (share-broken-after 0.35 2)) "never at the line itself"))

(deftest nerves-move-the-line
  (let [risk (fn [mood & traits] (breakdowns/break-risk nil {:mood mood :traits (set traits)}))]
    (is (= [nil :minor :minor :major :major :extreme] (map risk [0.35 0.34 0.21 0.19 0.06 0.04])))
    (is (= :minor (risk 0.42 :nervous)))
    (is (nil? (risk 0.27 :steadfast)))
    (is (= :minor (risk 0.25 :steadfast)))))

(deftest nobody-breaks-while-asleep-or-calm
  (let [[w id] (with-pawn {:mood 0.01 :low-for {:extreme 5000}})
        breaks (fn [fields n]
                 (some (in-a-break? id)
                       (due-ticks (entity/update-entity w id merge fields) id n)))]
    (is (breaks {} 2000))
    (is (not (breaks {:job {:type :sleep :phase :asleep}} 2000)))
    (is (not (breaks {:calm-left 7500} 60)) "six waking hours")
    (is (breaks {:calm-left 7500} 2000))))

;; --- starting a break -----------------------------------------------------

(deftest start-break-interrupts-and-flags
  (testing "a break clears the current job, flags :mental-state, and logs the start"
    (let [[w id] (with-pawn {:needs {:food 0.05} :job {:type :go-to :state :in-progress}})
          w'     (breakdowns/start-break w (entity/entity w id) (breakdowns/pick-break nil))
          p'     (entity/entity w' id)]
      (is (= :sad-wander (:id (:mental-state p'))))
      (is (nil? (:job p')) "the in-flight job is dropped")
      (is (seq (log/of-type w' :mental/break-start))))))

(deftest start-break-drops-a-carried-item
  (testing "breaking mid-haul drops the carried stack where the pawn stands (no orphan)"
    (let [w0   (entity/add-entity (world/initial-world {:seed 1}) (entity/make-item :wood [3 3]))
          iid  (dec (long (:next-entity-id w0)))
          w1   (entity/add-entity w0 (merge (entity/make-pawn "P" [5 5])
                                            {:needs {:food 0.05} :carrying iid :job {:type :haul}}))
          pid  (dec (long (:next-entity-id w1)))
          w2   (entity/update-entity w1 iid assoc :carried-by pid :pos nil)
          w'   (breakdowns/start-break w2 (entity/entity w2 pid) (breakdowns/pick-break nil))]
      (is (nil? (:carrying (entity/entity w' pid))) "pawn no longer carrying")
      (is (nil? (:carried-by (entity/entity w' iid))) "item released")
      (is (= [5 5] (:pos (entity/entity w' iid))) "dropped where the pawn stood"))))

(deftest break-label-reads-the-catalog
  (is (= "Sad wandering" (breakdowns/break-label {:mental-state {:id :sad-wander}})))
  (is (nil? (breakdowns/break-label {})) "not breaking -> nil"))

;; --- the reflex preempts eating ------------------------------------------

(deftest break-reflex-preempts-eating
  (testing "a breaking pawn wanders even when hungry, with food in reach; an identical
            non-breaking pawn eats it -- the in-mental-break? reflex sits above eat"
    (let [wf  (entity/add-entity (world/initial-world {:seed 5}) (entity/make-item :food [6 5]))
          add (fn [extra]
                (let [w (entity/add-entity wf (merge (entity/make-pawn "P" [5 5])
                                                     {:needs {:food 0.1}} extra))]
                  [w (dec (long (:next-entity-id w)))]))
          [we eid] (add {})
          [wb bid] (add {:mental-state {:id :sad-wander :age 0}})]
      (is (= :eat   (:type (think/deliberate we (entity/entity we eid))))
          "a hungry pawn eats reachable food")
      (is (= :go-to (:type (think/deliberate wb (entity/entity wb bid))))
          "a BREAKING hungry pawn wanders instead -- the break preempts eating"))))

;; --- how it ends ----------------------------------------------------------

(defn- lengths
  "How long, in hours, `n` breaks last, seed by seed."
  [n]
  (for [seed (range n)
        :let [[w id] (with-pawn {:mental-state {:id :sad-wander :age 0} :mood 0.5})]]
    (/ (count (take-while (in-a-break? id) (due-ticks (assoc w :rng-seed seed) id 300))) 10.0)))

(deftest a-breakdown-takes-most-of-a-day
  (let [hs (lengths 200)]
    (is (every? #(<= 15.9 % 24.0) hs))
    (is (< 18.5 (/ (reduce + hs) (count hs)) 20.5) "sixteen hours and then some")
    (is (< 1 (count (set hs))) "not always the same")))

(deftest afterwards-they-are-relieved-and-choose-anew
  (let [[w id] (with-pawn {:mood 0.1 :job {:type :go-to :state :in-progress :target [9 9]}
                           :mental-state {:id :sad-wander :age 29900}})
        w' (first (due-ticks w id 1))
        p  (entity/entity w' id)]
    (is (nil? (:mental-state p)))
    (is (nil? (:job p)) "the aimless walk stops")
    (is (= [:catharsis] (map :def (:thoughts p))))
    (is (= 7500 (:calm-left p)))
    (is (seq (log/of-type w' :mental/break-end)))))

;; Close to starving even a wanderer eats, so the end may find them with food in their hands.
(deftest what-they-hold-as-it-ends-is-put-down
  (doseq [job [{:type :eat :state :in-progress :phase :consume :ticks 10}
               {:type :haul :state :in-progress :phase :go-to-dest :destination [9 9]}]]
    (testing (:type job)
      (let [[w id] (with-pawn {:mental-state {:id :sad-wander :age 29900} :job job})
            w      (entity/add-entity w (entity/make-item :berries [4 4] 20))
            w      (entity/pick-up w id (:id (first (entity/items w))) 11)
            held   (:carrying (entity/entity w id))
            w'     (first (due-ticks w id 1))
            p      (entity/entity w' id)]
        (is (some? held))
        (is (nil? (:mental-state p)))
        (is (nil? (:job p)))
        (is (nil? (:carrying p)))
        (is (= {:pos [5 5] :count 11 :carried-by nil}
               (select-keys (entity/entity w' held) [:pos :count :carried-by]))
            "where they stand, for anybody to take")))))

;; Between two strolls there is nothing for them to do, and that is not a chance to eat.
(deftest a-wanderer-standing-about-does-not-eat-or-go-to-bed
  (let [[w id] (with-pawn {:mental-state {:id :sad-wander :age 0} :needs {:food 0.24 :rest 0.29}})
        w      (-> w
                   (entity/add-entity (entity/make-built :bed [6 6]))
                   (entity/add-entity (entity/make-item :food [4 4] 5)))
        jobs   (->> (iterate simulation/tick w)
                    (take 3000)
                    (keep #(:job (entity/entity % id))))]
    (is (< 1 (count (set (map :target jobs)))) "several strolls, with pauses")
    (is (= #{:go-to} (set (map :type jobs))))))

(deftest close-to-dropping-even-a-wanderer-eats-and-sleeps
  (let [does (fn [food rest]
               (let [[w id] (with-pawn {:mental-state {:id :sad-wander :age 0} :needs {:food food :rest rest}})
                     w      (entity/add-entity w (entity/make-item :food [4 4] 5))]
                 (:type (think/deliberate w (entity/entity w id)))))]
    (is (= :go-to (does 0.06 0.16)))
    (is (= :eat (does 0.05 0.16)))
    (is (= :sleep (does 0.06 0.15)))
    (is (= :eat (does 0.05 0.15)) "food first")))

(deftest a-wanderer-stays-where-their-feet-have-taken-them
  (let [far  [(entity/make-built :campfire [35 35])]
        goal (fn [extra]
               (let [w (reduce entity/add-entity (world/initial-world {:width 40 :height 40 :seed 5})
                               (conj far (merge (entity/make-pawn "P" [5 5]) extra)))
                     [x y] (:target (think/deliberate w (first (entity/pawns w))))]
                 (< (+ x y) 26)))]
    (is (goal {:mental-state {:id :sad-wander :age 0}}))
    (is (not (goal {})) "others stroll around the fire")))

(deftest a-wanderer-who-drops-asleep-is-over-it
  (let [[w id]  (with-pawn {:mood 0.1 :mental-state {:id :sad-wander :age 0}
                            :needs {:food 1.0 :rest 0.0} :spent-since -22500})
        pawn    #(entity/entity % id)
        ;; less than the 20000 ticks after which a break may end by itself
        asleep  (some #(when (rest/asleep? (pawn %)) %) (take 15000 (iterate simulation/tick w)))
        p       (some-> asleep (->> (iterate simulation/tick)) (nth 130) pawn)]
    (is (some? asleep) "worn out, they lie down in the end")
    (is (nil? (:mental-state p)))
    (is (rest/asleep? p) "and sleep on")
    (is (some #{:catharsis} (map :def (:thoughts p))))))

(deftest hunger-breaks-somebody-in-time-and-care-never-does
  (testing "in the whole simulation the mood of the starving sinks for hours first, and some
            break down before hunger has them off their feet"
    (let [[w id] (with-pawn {:mood 0.62 :needs {:food 0.0 :rest 1.0} :traits #{:depressive :nervous}})
          hours  (keep (fn [seed]
                         (some #(when ((in-a-break? id) %) (/ (:clock %) (double calendar/ticks-per-hour)))
                               (take-while #(not (health/downed? (entity/entity % id)))
                                           (iterate simulation/tick (assoc w :rng-seed seed)))))
                       (range 8))]
      (is (seq hours))
      (is (every? #(< 3.0 %) hours))
      (let [[w id] (with-pawn {:needs {:food 1.0 :rest 1.0}})
            fed    (fn [w] (entity/update-entity (simulation/tick w) id assoc :needs {:food 1.0 :rest 1.0}))]
        (is (not-any? (in-a-break? id) (take calendar/ticks-per-day (iterate fed w))))))))

(deftest mood-band-buckets-a-mood-for-display
  (let [band (fn [m & traits] (breakdowns/mood-band {:traits (set traits)} m))]
    (is (= [:breaking :breaking :low :low :content :content :happy :happy]
           (map band [0.0 0.34 0.35 0.44 0.46 0.74 0.75 1.0])))
    (testing "in trouble means under their OWN line"
      (is (= :breaking (band 0.40 :nervous)))
      (is (= :low (band 0.30 :steadfast))))))
