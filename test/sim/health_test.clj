(ns sim.health-test
  "Phase 2 health: body parts, hediffs, derived capacities (pain/bleed/downed/
   dead), damage entry + death, the healing/bleeding band system, and the
   integrations that make a wound MATTER: sim.stats (a shot leg is a slow
   pawn), sim.mood (In-pain thoughts), the downed interrupt (sim.ai/sim.think),
   and the tend job end to end. Pure derivations
   are asserted on hand-built pawn maps (no world needed, mirrors sim.mood-test);
   the rest drives real jobs/systems over a headless world, mirroring
   sim.job-test / sim.construction-test's step/drive helpers."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.ai            :as ai]
   [sim.calendar      :as calendar]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.health        :as health]
   [sim.job           :as job]
   [sim.log           :as log]
   [sim.mood          :as mood]
   [sim.pathgrid      :as pathgrid]
   [sim.reservation   :as reservation]
   [sim.roof-support  :as roof-support]
   [sim.schedule      :as schedule]
   [sim.simulation    :as simulation]
   [sim.stats         :as stats]
   [sim.think         :as think]
   [sim.tick-delta    :as td]
   [sim.world         :as world]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'pathgrid/cache nil)
    (reset! @#'roof-support/cache nil)
    (t)))

;; ---------------------------------------------------------------------------
;; 1. Pure derivations on hand-built pawn maps -- no world needed, the same
;;    discipline sim.mood-test/sim.stats-test use for pure derived numbers.
;; ---------------------------------------------------------------------------

(deftest impaired-checks
  (testing "the fast pristine guard: anything wrong at all?"
    (is (false? (health/impaired? {})))
    (is (true? (health/impaired? {:health [{:def :cut :part :torso :severity 1.0 :tended? false}]})))
    (is (true? (health/impaired? {:blood 0.5})))))

(deftest capacity-pristine-pawn-is-1-for-every-tag
  (testing "a pristine pawn short-circuits to 1.0 for any capacity tag"
    (doseq [tag [:moving :manipulation :consciousness :sight]]
      (is (== 1.0 (health/capacity {} tag))))))

(deftest capacity-leg-wound-lowers-moving-not-consciousness
  (let [p {:health [{:def :cut :part :left-leg :severity 15.0 :tended? false}]}]
    (is (< (health/capacity p :moving) 1.0) "a damaged left leg drags the moving average down")
    (is (== 0.69 (health/capacity p :moving))
        "a leg at half its health does 44% of its work, the other all of it, less the pain")
    (is (== 0.96 (health/capacity p :consciousness)) "the brain is untouched, but it hurts")))

(deftest capacity-brain-injury-gates-consciousness-and-moving
  (testing "a brain hit lowers consciousness directly, and moving THROUGH the
            consciousness gate even with no leg damage at all"
    (let [p {:health [{:def :cut :part :brain :severity 5.0 :tended? false}]}]
      (is (< (Math/abs (- 0.5 (health/capacity p :consciousness))) 1e-9) "brain hp 10, damage 5 -> 0.5")
      (is (< (Math/abs (- 0.5 (health/capacity p :moving))) 1e-9)
          "legs are pristine (1.0), gated by consciousness 0.5 -> moving 0.5"))))

(deftest capacity-blood-loss-lowers-consciousness
  (testing "in steps, and past 60% lost nobody stays awake"
    (doseq [[blood expected] [[0.90 1.0] [0.80 0.9] [0.65 0.8] [0.50 0.6] [0.35 0.1]]]
      (is (< (Math/abs (- expected (health/capacity {:blood blood} :consciousness))) 1e-9)
          (str "with " blood " of their blood left")))
    (is (not (health/downed? {:blood 0.45})))
    (is (health/downed? {:blood 0.39}))))

(defn- near? [expected actual] (< (Math/abs (- (double expected) (double actual))) 1e-9))

(defn- wound
  "One wound, as sim.health stores it."
  [kind part severity & {:as more}]
  (merge {:def kind :part part :severity (double severity) :age 0 :tended? false} more))

(defn- gone
  "What stands for a destroyed `part`."
  [part & {:as more}]
  (merge {:def :missing :part part :severity (double (get-in (defs/body :humanlike) [:parts part :hp]))
          :age 0 :tended? false}
         more))

(deftest pain-clouds-the-mind-and-too-much-of-it-knocks-out
  (let [bruised (fn [& points] {:health (mapv #(wound :bruise %1 %2) [:torso :left-arm :right-arm :left-leg] points)})]
    (is (== 1.0 (health/capacity (bruised 8) :consciousness)) "10% pain takes nothing")
    (is (== 0.87 (health/capacity (bruised 32) :consciousness)) "40% takes 13%")
    (is (not (health/downed? (bruised 21 21 21))) "79% pain, still up")
    (is (health/downed? (bruised 22 21 21)) "80% is shock")))

(deftest a-weak-heart-or-lungs-slow-everything
  (let [p {:health [(wound :bruise :heart 7.5)]}]
    (is (== 0.91 (health/capacity p :consciousness)) "heart at 8 of 15 points")
    (is (== 0.82 (health/capacity p :moving)) "and again on the legs"))
  (let [p {:health [(gone :left-lung)]}]
    (is (== 0.9 (health/capacity p :consciousness)))
    (is (== 0.0 (health/pain p)) "an organ leaves no stump to hurt")
    (is (not (health/dead? p)) "one lung is enough to live on")
    (is (health/dead? {:health [(gone :left-lung) (gone :right-lung)]}) "none is not")))

(deftest sight-is-mostly-the-better-eye
  (is (== 0.75 (health/capacity {:health [(gone :left-eye)]} :sight)))
  (is (== 0.0 (health/capacity {:health [(gone :left-eye) (gone :right-eye)]} :sight))))

(deftest pain-scales-by-severity-and-pain-per-sev
  (is (near? 0.125 (health/pain {:health [(wound :cut :torso 10)]})))
  (is (== 0.0 (health/pain {})) "a pristine pawn feels no pain"))

(deftest bleeding-is-a-share-of-all-blood-per-day
  (let [rate (fn [& wounds] (health/bleed-rate {:health (vec wounds)}))]
    (is (near? 0.6 (rate (wound :cut :torso 10))) "6% per point of a cut")
    (is (near? 0.1 (rate (wound :crush :torso 10))) "1% of a crush")
    (is (near? 0.0 (rate (wound :bruise :torso 10))) "a bruise never bleeds")
    (is (near? 3.0 (rate (wound :cut :heart 10))) "five times as fast from the heart")
    (is (near? 1.2 (rate (wound :cut :head 10))) "twice as fast from the head")
    (is (near? 0.7 (rate (wound :cut :torso 10) (wound :crush :left-leg 10))) "wounds add up")
    (is (near? 0.0 (rate (wound :cut :torso 10 :tended? true))) "a bandage stops it at once")
    (testing "and an old wound has stopped by itself: a day and a half for a scratch, three
              days for the worst"
      (let [days (fn [d] (long (* d calendar/ticks-per-day)))]
        (is (pos? (rate (wound :cut :torso 1 :age (days 1.4)))))
        (is (near? 0.0 (rate (wound :cut :torso 1 :age (days 1.5)))))
        (is (pos? (rate (wound :cut :torso 30 :age (days 2.9)))))
        (is (near? 0.0 (rate (wound :cut :torso 30 :age (days 3)))))))))

(deftest needs-tending-checks
  (is (health/needs-tending? {:health [(wound :cut :torso 5)]}))
  (is (health/needs-tending? {:health [(wound :bruise :torso 5)]}) "a bandaged bruise heals faster")
  (is (health/needs-tending? {:health [(wound :cut :torso 5 :tended? true) (wound :cut :torso 5)]}))
  (is (not (health/needs-tending? {:health [(wound :cut :torso 5 :tended? true)]})))
  (is (not (health/needs-tending? {}))))

(deftest tending-dresses-the-worst-wound-first
  (let [w [(wound :bruise :torso 12) (wound :cut :left-leg 4) (wound :cut :left-arm 6) (wound :cut :heart 2)]
        order (->> (iterate #(health/tend-worst % 0.3) w)
                   (take 5)
                   (map #(mapv (comp boolean :tended?) %)))]
    (is (= [[false false false false]
            [false false false true]      ; the heart, bleeding five times as fast
            [false false true  true]      ; then the deeper cut
            [false true  true  true]
            [true  true  true  true]]     ; a bruise can wait
           order))
    (is (= 0.3 (:tend-quality (last (health/tend-worst w 0.3)))))
    (is (= [] (health/tend-worst [] 0.3)))))

(deftest tend-quality-is-skill-hands-and-luck
  (let [q (fn [level roll] (health/tend-quality {} level roll))]
    (is (near? 0.06 (q 0 0.5)) "20% of a doctor, 30% as good without medicine")
    (is (near? 0.30 (q 8 0.5)))
    (is (near? 0.33 (q 10 0.5)) "above 100%, skill counts half")
    (is (near? 0.225 (q nil 0.5)) "no such skill at all")
    (is (near? 0.0 (q 0 0.0)) "never under nothing")
    (is (near? 0.55 (q 8 1.0)) "luck is worth a quarter")
    (is (near? 0.7 (q 20 1.0)) "bare hands never beat 70%")
    (is (< (health/tend-quality {:health [(wound :cut :right-arm 20)]} 8 0.5) (q 8 0.5))
        "a doctor with a bad arm does worse")))

(deftest downed-checks
  (is (false? (health/downed? {})))
  (let [p {:health [{:def :crush :part :left-leg :severity 30.0 :tended? false}
                     {:def :crush :part :right-leg :severity 30.0 :tended? false}]}]
    (is (== 0.0 (health/capacity p :moving)) "both legs destroyed -> zero moving")
    (is (true? (health/downed? p))))
  (testing "exactly 15% of moving is not enough"
    (let [p {:health [(wound :bruise :left-leg 22) (wound :bruise :right-leg 22)]}]
      (is (== 0.15 (health/capacity p :moving)))
      (is (health/downed? p))))
  (is (true? (health/downed? {:blood 0.1})) "too little blood to stay awake"))

(deftest dead-checks
  (is (false? (health/dead? {})))
  (is (true? (health/dead? {:blood 0.0})) "bled out")
  (is (true? (health/dead? {:health [{:def :crush :part :brain :severity 10.0 :tended? false}]}))
      "brain hp 10 destroyed -- a vital part")
  (is (true? (health/dead? {:health [{:def :crush :part :heart :severity 15.0 :tended? false}]}))
      "heart hp 15 destroyed -- a vital part")
  (is (not (health/dead? {:health [(wound :crush :torso 39)]})) "a torso hanging on by a point")
  (is (health/dead? {:health [(wound :crush :torso 40)]}) "none of it left")
  (is (health/dead? {:health [(wound :crush :head 25)]}))
  (testing "150 points of wounds are too many, wherever they are; what is gone does not count"
    (let [battered (fn [n] {:health (into [(gone :left-leg :tended? true) (gone :right-leg :tended? true)]
                                          (map (fn [[part points]] (wound :cut part points :tended? true)))
                                          [[:torso 39] [:left-arm 29] [:right-arm 29] [:head 24] [:heart 14] [:jaw n]])})]
      (is (not (health/dead? (battered 14))))
      (is (health/dead? (update (battered 14) :health conj (wound :cut :left-eye 1 :tended? true)))))))

;; ---------------------------------------------------------------------------
;; 2. apply-damage -- needs a world (an entity to write into).
;; ---------------------------------------------------------------------------

(defn- fresh-pawn-world
  "A world with one pristine pawn at `pos`. Returns [world pawn-id]."
  [pos]
  (let [w (entity/add-entity (world/initial-world {:seed 7}) (entity/make-pawn "V" pos))]
    [w (dec (long (:next-entity-id w)))]))

(deftest apply-damage-adds-a-hediff-and-logs
  (let [[w0 pid] (fresh-pawn-world [2 2])
        w1   (health/apply-damage w0 pid {:kind :bruise :amount 2.0} 42)
        pawn (entity/entity w1 pid)]
    (is (= 1 (count (:health pawn))) "one hediff added")
    (is (some? (:part (first (:health pawn)))) "a body part was picked")
    (is (seq (log/of-type w1 :health/injured)))))

(deftest apply-damage-is-deterministic-by-seed
  (testing "the same seed picks the same part on two independent pristine pawns"
    (let [[w0a pida] (fresh-pawn-world [2 2])
          [w0b pidb] (fresh-pawn-world [5 5])
          w1a (health/apply-damage w0a pida {:kind :bruise :amount 2.0} 42)
          w1b (health/apply-damage w0b pidb {:kind :bruise :amount 2.0} 42)]
      (is (= (:part (first (:health (entity/entity w1a pida))))
             (:part (first (:health (entity/entity w1b pidb)))))))))

(defn- hit
  "A colonist carrying `health`, struck for `amount` on the part labelled `label`."
  [health label kind amount seed]
  (let [[w id] (fresh-pawn-world [2 2])]
    (-> (entity/update-entity w id assoc :health health)
        (health/apply-damage id {:kind kind :amount amount} seed #(= label (:label %)))
        (entity/entity id))))

(deftest a-blow-that-just-takes-off-a-limb-mostly-does-not
  (let [legs-lost (fn [kind amount]
                    (count (filter #(some health/missing? (:health (hit [] "Left leg" kind amount %))) (range 200))))]
    (is (= 0 (legs-lost :bruise 42)) "a blunt blow has to go 40% past the end")
    (is (< 70 (legs-lost :bruise 51) 130) "half of them at 70%")
    (is (= 200 (legs-lost :bruise 60)) "all at twice what the leg can take")
    (is (= 200 (legs-lost :cut 33)) "a blade needs 10%")
    (is (= [29.0] (map :severity (:health (hit [] "Left leg" :bruise 42 1)))) "it hangs on by one point")))

(deftest what-hits-an-organ-goes-through-the-body
  (is (= {:heart 8.0 :torso 8.0}
         (into {} (map (juxt :part :severity)) (:health (hit [] "Heart" :cut 8 1)))))
  (is (= #{[:brain :crush] [:head :cut]}
         (set (map (juxt :part :def) (:health (hit [] "Brain" :crush 8 1)))))
      "what crushes tears the skin"))

(deftest every-hit-is-its-own-wound
  (testing "a second hit on the same part opens a second wound and leaves the bandage on
            the first"
    (let [[w0 pid] (fresh-pawn-world [2 2])
          w1  (health/apply-damage w0 pid {:kind :bruise :amount 2.0} 42)
          w1' (entity/update-entity w1 pid assoc-in [:health 0 :tended?] true)
          h   (:health (entity/entity (health/apply-damage w1' pid {:kind :bruise :amount 3.0} 42) pid))]
      (is (= [2.0 3.0] (map :severity h)))
      (is (= [true false] (map :tended? h)))
      (is (apply = (map :part h))))))

(deftest the-dead-lie-where-they-died
  (let [[w pid] (fresh-pawn-world [2 2])
        w       (entity/add-entity w (entity/make-item :wood [2 2] 40))
        w       (health/kill w (entity/entity w pid))
        at      (into {} (map (juxt :def :pos)) (entity/items w))]
    (is (= [2 2] (:corpse at)))
    (is (= 1 (apply max (map #(Math/abs (- 2 (long %))) (:wood at)))) "what lay there is right beside them")
    (is (= [40 1] (sort > (map :count (entity/items w)))))))

(deftest apply-damage-kills-on-a-vital-hit
  (testing "a large enough hit that lands on a vital part (brain/heart) kills on
            the spot: pawn removed, a corpse dropped, death logged and enqueued"
    (let [found (first (keep (fn [seed]
                                (let [[w0 pid] (fresh-pawn-world [2 2])
                                      w1 (health/apply-damage w0 pid {:kind :crush :amount 15.0} seed)]
                                  (when (nil? (entity/entity w1 pid)) [pid w1])))
                              (range 200)))]
      (is (some? found) "found a seed whose pick-part hits a vital organ within 200 tries")
      (when found
        (let [[pid w1] found
              corpse (first (filter #(and (= :corpse (:def %)) (= [2 2] (:pos %))) (entity/items w1)))]
          (is (nil? (entity/entity w1 pid)) "the pawn entity is gone")
          (is (some? corpse) "a corpse item exists at the pawn's position")
          (is (str/starts-with? (:name corpse) "Corpse of"))
          (is (= pid (:id (:who corpse))) "it knows whose it is")
          (is (seq (log/of-type w1 :health/died)))
          (is (= [pid] (map (comp :id :person) (filter #(= :pawn-died (:type %)) (:events w1))))
              "a :pawn-died event was enqueued, once, and says who they were"))))))

;; ---------------------------------------------------------------------------
;; 3. health-system: bleed, heal, regenerate, die -- on its rare-band due tick.
;; ---------------------------------------------------------------------------

(defn- due-clock
  "A clock at which pawn `id` is due on the rare band (each id is due at one residue)."
  [id]
  (let [interval (long (:rare schedule/bands))]
    (first (filter #(schedule/due? % interval id) (range interval)))))

(def ^:private dues-per-day (/ calendar/ticks-per-day (:rare schedule/bands)))

(defn- hurt
  "A world with one colonist carrying `fields`, plus any `entities`."
  [fields & entities]
  (reduce entity/add-entity
          (world/initial-world {:width 12 :height 12 :seed 7})
          (cons (merge (entity/make-pawn "W" [2 2]) fields) entities)))

(defn- patient [w] (first (entity/pawns w)))

(defn- after-days
  "`w` after `days` of nothing but health: no eating, no sleeping, no doctor. Stops at death."
  [w days]
  (let [step (long (:rare schedule/bands))
        id   (:id (patient w))]
    (nth (iterate #(if (entity/entity % id)
                     (health/health-system (update % :clock + step) nil)
                     %)
                  (assoc w :clock (due-clock id)))
         (long (* (double days) dues-per-day)))))

(defn- severity [w] (reduce + 0.0 (map :severity (:health (patient w)))))
(defn- healed-in-a-day [fields & entities]
  (let [w (apply hurt fields entities)]
    (- (severity w) (severity (after-days w 1)))))
(defn- about? [expected actual] (< (Math/abs (- (double expected) (double actual))) 0.01))

(deftest wounds-share-eight-points-a-day
  (is (about? 8 (healed-in-a-day {:health [(wound :bruise :torso 30)]})))
  (is (about? 8 (healed-in-a-day {:health (vec (repeat 5 (wound :bruise :torso 6)))}))
      "five wounds heal no faster than one")
  (is (< 1 (count (distinct (map :severity (:health (patient (after-days (hurt {:health (vec (repeat 5 (wound :bruise :torso 6)))}) 1)))))))
      "a random one each time, so they do not close in step"))

(deftest lying-down-and-a-bed-speed-healing
  (let [asleep {:job {:type :sleep :phase :asleep :state :in-progress}
                :health [(wound :bruise :torso 30)]}
        bed    (entity/make-built :bed [2 2])]
    (is (about? 12 (healed-in-a-day asleep)) "four more on the ground")
    (is (about? 16 (healed-in-a-day asleep bed)) "eight more in a bed")
    (is (about? 12 (healed-in-a-day asleep (entity/make-blueprint :bed [2 2]))) "not in the plan of one")
    (is (about? 8 (healed-in-a-day (dissoc asleep :job) bed)) "nor by standing on it")))

(deftest a-dressed-wound-heals-faster-the-better-it-was-dressed
  (let [day (fn [q] (healed-in-a-day {:health [(wound :cut :torso 30 :tended? true :tend-quality q)]}))]
    (is (about? 12 (day 0.0)) "four on top of the eight")
    (is (about? 16 (day 0.5)))
    (is (about? 20 (day 1.0)) "twelve on top")))

(deftest a-limb-that-is-gone-is-gone
  (let [p (hit [(wound :cut :left-leg 10 :tended? true) (wound :cut :torso 5)] "Left leg" :cut 40 1)]
    (is (= [[:torso :cut] [:left-leg :missing]] (map (juxt :part :def) (:health p)))
        "with the wounds it had")
    (is (near? 3.9 (health/bleed-rate p)) "the stump bleeds: 3.6 of all blood a day, and the cut 0.3")
    (is (= p (hit (:health p) "Left leg" :cut 40 1)) "there is nothing left to hit"))
  (testing "it asks for a bandage while it is fresh, and for nothing after that"
    (doseq [[what p] {"dressed" {:health [(gone :left-leg :tended? true)]}
                      "old"     {:health [(gone :left-leg :age 45000)]}}]
      (testing what
        (is (not (health/needs-tending? p)))
        (is (not (health/wounded? p)))
        (is (== 0.0 (health/pain p)))
        (is (== 0.0 (health/bleed-rate p)))
        (is (== 0.5 (health/capacity p :moving)))))
    (is (health/needs-tending? {:health [(gone :left-leg)]}))
    (is (near? 0.375 (health/pain {:health [(gone :left-leg)]}))))
  (testing "it never grows back, and other wounds heal as fast as they would without it"
    (let [w (after-days (hurt {:health [(gone :left-leg :tended? true) (wound :bruise :torso 30)]}) 5)]
      (is (= [(gone :left-leg :tended? true)] (map #(assoc % :age 0) (:health (patient w))))))))

(deftest a-starving-body-does-not-heal
  (is (about? 0 (healed-in-a-day {:needs {:food 0.0} :health [(wound :cut :torso 10 :tended? true)]}))))

;; --- hunger ---------------------------------------------------------------

(def ^:private empty-stomach {:needs {:food 0.0 :rest 1.0}})

(deftest hunger-wastes-people-each-at-their-own-pace
  (let [wasted (fn [w] (health/malnutrition (patient w)))
        days   (for [seed (range 20)]
                 (after-days (assoc (hurt empty-stomach) :rng-seed seed) 1))]
    (testing "0.453 a day, for some a fifth more and for some a fifth less"
      (is (every? #(<= 0.362 (wasted %) 0.544) days))
      (is (< 0.1 (- (apply max (map wasted days)) (apply min (map wasted days))))))
    (testing "and a day with food makes up for one without"
      (let [fed (after-days (entity/update-entity (first days) (:id (patient (first days)))
                                                  assoc-in [:needs :food] 1.0)
                            1.01)]
        (is (not (contains? (patient fed) :malnutrition)))
        (is (not (health/impaired? (patient fed))))))))

(deftest the-malnourished-grow-faint-and-then-fall
  (let [awake #(health/capacity % :consciousness)]
    (is (= [0.95 0.95 0.9 0.8 0.7 0.1]
           (map #(awake {:malnutrition %}) [0.01 0.19 0.2 0.4 0.6 0.8])))
    (is (= [false true] (map #(health/downed? {:malnutrition %}) [0.79 0.8])))
    (testing "with blood loss on top they are out cold, and no worse"
      (is (= [0.1 0.1 0.1] (map #(awake {:malnutrition % :blood 0.35}) [0.0 0.3 0.9])))
      (is (= 0.1 (awake {:malnutrition 0.9 :blood 0.5}))))
    (testing "but hunger can be the last straw"
      (let [hurt {:blood 0.5 :health [(wound :cut :brain 4)]}]
        (is (not (health/dead? hurt)))
        (is (health/dead? (assoc hurt :malnutrition 0.7)))))))

(deftest malnutrition-is-not-a-wound
  (let [p {:malnutrition 0.5}]
    (is (not (health/wounded? p)))
    (is (not (health/needs-tending? p))))
  (is (about? 8 (healed-in-a-day {:malnutrition 0.7 :health [(wound :bruise :torso 30)]}))
      "somebody who eats again heals, however thin they are"))

(deftest whatever-else-is-wrong-with-the-whole-body-is-content
  (let [fever {:label "Fever" :death-letter :died-of-fever
               :stages [{:from 0.1 :label "light" :consciousness -0.05}
                        {:from 0.5 :label "heavy" :consciousness -0.1 :moving -0.3 :manipulation -0.2 :pain 0.15}
                        {:from 0.8 :label "deadly" :at-most 0.1}]}
        known defs/hediff
        sick  #(health/with-condition {:needs {:food 1.0}} :fever %)]
    (with-redefs [defs/hediff #(if (= :fever %) fever (known %))]
      (is (= {:needs {:food 1.0}} (sick 0.0) (health/with-condition (sick 0.4) :fever 0.0)))
      (is (= [nil "light" "heavy" "deadly"] (map #(:label (first (health/ailments (sick %)))) [0.05 0.1 0.5 0.8])))
      (is (= [1.0 0.95] (map #(health/capacity (sick %) :consciousness) [0.05 0.1])))
      (is (near? 0.15 (health/pain (sick 0.5))))
      (let [awake (health/capacity (sick 0.5) :consciousness)]
        (is (near? (- awake 0.3) (health/capacity (sick 0.5) :moving)))
        (is (near? (- awake 0.2) (health/capacity (sick 0.5) :manipulation))))
      (is (= [false true] (map #(health/downed? (sick %)) [0.79 0.8])))
      (is (= [false true] (map #(health/dead? (sick %)) [0.99 1.0])))
      (is (not (health/needs-tending? (sick 0.5))) "no bandage helps")
      (is (= [:fever :malnutrition] (map :id (health/ailments (assoc (sick 0.5) :malnutrition 0.5))))
          "and one may have more than one")
      (testing "it says what they died of"
        (is (= [:fever] (keep :cause (:events (health/kill (hurt (sick 1.0)) (patient (hurt (sick 1.0))))))))))))

(deftest a-wasted-body-asks-for-more-food
  (let [eaten (fn [m] (- 1.0 (get-in (patient (nth (iterate simulation/tick
                                                            (hurt {:malnutrition m :needs {:food 1.0 :rest 1.0}}))
                                                   calendar/ticks-per-hour))
                                     [:needs :food])))]
    (is (near? 1.5 (/ (eaten 0.1) (eaten 0.0))))
    (is (near? 1.6 (/ (eaten 0.9) (eaten 0.0))))))

(deftest nobody-lives-three-days-on-an-empty-stomach
  (let [w0    (assoc (hurt empty-stomach) :storyteller {:def :nobody})
        until (fn [w done?] (first (filter done? (take (* 3 calendar/ticks-per-day) (iterate simulation/tick w)))))
        days  (fn [w] (/ (double (- (:clock w) (:clock w0))) calendar/ticks-per-day))
        down  (until w0 #(health/downed? (patient %)))
        dead  (until down #(nil? (patient %)))]
    (is (< 1.84 (days dead) 2.76))
    (is (about? 0.8 (/ (days down) (days dead))) "down for the last fifth of it")
    (is (= ["Corpse of W"] (keep :name (entity/items dead))))
    (is (some #{:colonist-starved} (map :def (:letters (simulation/tick dead)))))))

(deftest blood-comes-back-in-three-days-once-the-bleeding-is-slight
  (let [blood (fn [w] (health/blood (patient w)))]
    (is (about? 5/6 (blood (after-days (hurt {:blood 0.5}) 1))))
    (is (about? 5/6 (blood (after-days (hurt {:blood 0.5 :health [(wound :cut :torso 1)]}) 1)))
        "a scratch bleeds slower than blood is made")))

(defn- hours-to-live
  "Hours until a colonist nobody treats bleeds to death from `wounds`; nil if they live."
  [& wounds]
  (let [w (hurt {:health (vec wounds)})]
    (first (keep #(when (empty? (entity/pawns (after-days w (/ % 48.0)))) (/ % 2.0))
                 (range 0 144)))))

(deftest untreated-wounds-kill-when-rimworld-says-so
  (testing "RimWorld's own rules, run separately, gave 25.3, 19.2, 15.7 and 10.5 hours"
    (is (nil? (hours-to-live (wound :cut :torso 10))) "one cut of 10 is survivable")
    (is (<= 24 (hours-to-live (wound :cut :torso 20)) 27))
    (is (<= 18 (apply hours-to-live (repeat 3 (wound :cut :torso 8))) 20.5))
    (is (<= 15 (apply hours-to-live (repeat 4 (wound :cut :torso 7))) 16.5))
    (is (<= 10 (apply hours-to-live (for [part [:torso :torso :left-leg :right-leg]] (wound :cut part 10))) 11))))

(deftest health-system-drops-a-fully-healed-hediff
  (let [w' (after-days (hurt {:health [(wound :cut :torso 0.01) (wound :bruise :left-arm 30)]}) 1)]
    (is (= [:bruise] (map :def (:health (patient w')))))))

(deftest health-system-fully-recovered-pawn-returns-to-pristine-shape
  (testing "when the last hediff heals AND blood is full, both fields dissoc --
            back to the fast :impaired? false path"
    (let [p (patient (after-days (hurt {:blood 0.999 :health [(wound :cut :torso 0.3 :tended? true)]}) 0.1))]
      (is (not (contains? p :health)))
      (is (not (contains? p :blood)))
      (is (false? (health/impaired? p))))))

(deftest health-system-kills-a-pawn-whose-blood-hits-zero
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                       :blood 0.002
                                       :health [(wound :cut :torso 10)]))
        pid    (:id p)
        c      (due-clock pid)
        w2     (health/health-system (assoc w1 :clock c) nil)]
    (is (nil? (entity/entity w2 pid)) "the pawn died")
    (is (some #(= :corpse (:def %)) (entity/items w2)) "a corpse appears")
    (is (seq (log/of-type w2 :health/died)))))

(deftest pawn-died-event-gives-every-other-colonist-a-grief-thought
  (testing "the enqueued :pawn-died event, drained through sim.simulation's
            registered handler, leaves every OTHER pawn a memory of it"
    (let [w0         (world/initial-world {:width 12 :height 12})
          [w1 dying] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2]) :blood 0.0))
          [w2 other] (entity/spawn w1 (entity/make-pawn "O" [5 5]))
          did        (:id dying)
          oid        (:id other)
          w3         (health/kill w2 (entity/entity w2 did))
          w4         (simulation/process-events-system w3 nil)
          other'     (entity/entity w4 oid)]
      (is (nil? (entity/entity w4 did)) "the dead pawn stays gone")
      (is (= :witnessed-death (:def (first (:thoughts other')))) "the survivor saw it"))))

;; ---------------------------------------------------------------------------
;; 4. Stats integration: a shot leg/arm is a slow pawn, no new movement wiring.
;; ---------------------------------------------------------------------------

(deftest stats-move-speed-scales-with-moving-capacity
  (let [p {:health [{:def :cut :part :left-leg :severity 15.0 :tended? false}
                    {:def :cut :part :right-leg :severity 15.0 :tended? false}]}]
    (is (== 0.39 (stats/stat p :move-speed))
        "both legs at half their health, and the pain of it")))

(deftest stats-pristine-pawn-is-1-for-both
  (is (== 1.0 (stats/stat {} :move-speed)))
  (is (== 1.0 (stats/stat {} :work-speed-global))))

;; ---------------------------------------------------------------------------
;; 5. Mood integration: the pain bands, exclusive like Starving vs Hungry.
;; ---------------------------------------------------------------------------

(deftest mood-pain-bands-are-exclusive
  (let [hurt (fn [severity]
               (->> (mood/active-thoughts nil {:health [(wound :cut :torso severity)]})
                    (filter #(neg? (:offset %)))
                    (map (juxt :label :offset))))]
    (is (= [["Minor pain" -0.05]] (hurt 11)))              ; pain 0.1375
    (is (= [["Serious pain" -0.10]] (hurt 12)))            ; 0.15
    (is (= [["Intense pain" -0.15]] (hurt 32)))            ; 0.4
    (is (= [["Mind-shattering pain" -0.20]] (hurt 64)))))  ; 0.8

(deftest the-tough-take-half
  (let [hit (fn [traits]
              (let [[w p] (entity/spawn (world/initial-world {:width 12 :height 12})
                                        (assoc (entity/make-pawn "T" [2 2]) :traits traits))]
                (:health (entity/entity (health/apply-damage w (:id p) {:kind :cut :amount 6.0} 7) (:id p)))))]
    (is (= [6.0] (map :severity (hit #{}))))
    (is (= [3.0] (map :severity (hit #{:tough}))))
    (is (= (map :part (hit #{})) (map :part (hit #{:tough}))) "in the same place")))

;; ---------------------------------------------------------------------------
;; 6. Downed flow: the ai interrupt, the think-tree reflex, and recovery.
;; ---------------------------------------------------------------------------

(deftest advance-job-delta-on-a-downed-pawn-clears-the-job
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2])
                                       :blood 0.1
                                       :job {:type :go-to :state :in-progress :target [5 5]
                                             :path nil :path-index 0}))
        pid    (:id p)
        d      (ai/advance-job-delta w1 (entity/entity w1 pid))
        w2     (td/apply-delta w1 d)]
    (is (nil? (:job (entity/entity w2 pid))) "the in-flight job is cleared")))

(deftest advance-job-delta-on-a-downed-pawn-drops-a-carried-item
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 item] (entity/spawn w0 (entity/make-item :wood [2 2]))
        [w2 p]    (entity/spawn w1 (assoc (entity/make-pawn "D" [2 2])
                                          :blood 0.1
                                          :carrying (:id item)
                                          :job {:type :haul :state :in-progress}))
        pid       (:id p)
        iid       (:id item)
        w3        (entity/update-entity w2 iid assoc :carried-by pid :pos nil)
        d         (ai/advance-job-delta w3 (entity/entity w3 pid))
        w4        (td/apply-delta w3 d)
        item'     (entity/entity w4 iid)
        p'        (entity/entity w4 pid)]
    (is (nil? (:job p')))
    (is (nil? (:carrying p')))
    (is (= [2 2] (:pos item')) "the carried item drops at the pawn's cell")
    (is (nil? (:carried-by item')))))

(deftest think-deliberate-on-a-downed-idle-pawn-gives-the-downed-job
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2]) :blood 0.1))
        j      (think/deliberate w1 (entity/entity w1 (:id p)))]
    (is (= :downed (:type j)) "the downed reflex sits above every other behavior")))

(deftest downed-job-completes-once-the-pawn-recovers
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "R" [2 2])
                                       :job (assoc (job/be-downed nil) :state :in-progress)))
        d      (job/advance-delta w1 (entity/entity w1 (:id p)))
        w2     (td/apply-delta w1 d)]
    (is (job/complete? (:job (entity/entity w2 (:id p))))
        "a pristine (no longer downed) pawn's :downed job self-completes")))

;; ---------------------------------------------------------------------------
;; 7. Tend flow end to end: give-tend -> job/tend -> healed patient.
;; ---------------------------------------------------------------------------

(defn- tend-scene
  "A 10x8 grass world with doctor A at [2 2] and wounded pawn B lying at [4 2], two cuts
   and a bruise. Returns [world doctor-id patient-id]."
  []
  (let [w0     (world/initial-world {:width 10 :height 8})
        [w1 a] (entity/spawn w0 (entity/make-pawn "Doc" [2 2]))
        [w2 b] (entity/spawn w1 (assoc (entity/make-pawn "Pat" [4 2])
                                       :job (assoc (job/lie-up nil) :state :in-progress)
                                       :health [(wound :cut :torso 5) (wound :cut :left-leg 9)
                                                (wound :bruise :torso 5)]))]
    [w2 (:id a) (:id b)]))

(deftest give-tend-targets-the-wounded-pawn
  (let [[w aid bid] (tend-scene)
        j (think/deliberate w (entity/entity w aid))]
    (is (= :tend (:type j)) "Doctor is the first work type, so it wins over an idle wander")
    (is (= bid (:patient-id j)))))

(defn- step [w pid]
  (td/apply-delta w (job/advance-delta w (entity/entity w pid))))

(defn- drive-tend
  "Step the doctor's job until it completes, or max-steps is hit. Returns [world
   ticks-or-:never], mirroring sim.stats-test's ticks-to-walk/ticks-to-build."
  [world pid max-steps]
  (loop [w world n 0]
    (cond
      (job/complete? (:job (entity/entity w pid))) [w n]
      (>= n max-steps) [w :never]
      :else (recur (step w pid) (inc n)))))

(deftest tend-job-heals-the-patient-end-to-end
  (let [[w0 aid bid] (tend-scene)
        j            (think/deliberate w0 (entity/entity w0 aid))
        w1           (job/assign w0 aid j)
        [wf n]       (drive-tend w1 aid 5000)]
    (is (not= :never n) "the walk and three treatments finish well within 5000 ticks")
    (is (< (* 3 300) n 1000) "about 300 ticks a wound, one at a time")
    (is (= 3 (count (log/of-type wf :job/tended))))
    (is (every? :tended? (:health (entity/entity wf bid))) "every hediff on the patient is tended")
    (is (every? #(<= 0.0 (:tend-quality %) 0.7) (:health (entity/entity wf bid))))
    (is (job/complete? (:job (entity/entity wf aid))))))

(deftest tend-reservation-stops-a-second-doctor-double-booking-the-patient
  (let [[w0 aid bid] (tend-scene)
        j            (think/deliberate w0 (entity/entity w0 aid))
        w1           (job/assign w0 aid j)
        [w2 c]       (entity/spawn w1 (entity/make-pawn "Doc2" [6 6]))
        reserved     (reservation/reserved-targets (:job (entity/entity w2 aid)))
        j2           (think/deliberate w2 (entity/entity w2 (:id c)))]
    (is (contains? (set reserved) bid) "the tend job reserves its patient")
    (is (not= :tend (:type j2))
        "the only patient is claimed by the first doctor, so the second doesn't tend")))

(deftest a-treatment-teaches-the-doctor-something
  (testing "250 for each one without medicine, and three were done"
    (let [[w0 aid] (tend-scene)
          w1  (entity/update-entity w0 aid assoc-in [:skills :medicine] {:level 10 :passion :minor :xp 0.0})
          w1  (job/assign w1 aid (think/deliberate w1 (entity/entity w1 aid)))
          [wf] (drive-tend w1 aid 5000)]
      (is (== 750.0 (get-in (entity/entity wf aid) [:skills :medicine :xp]))))))

(defn- clinic
  "`n` colonists in a row with food to hand, the first `hurt` of them carrying two cuts,
   and a bed per position in `beds`."
  [n hurt & beds]
  (as-> (world/initial-world {:width 20 :height 14 :seed 7}) w
    (assoc w :clock (calendar/tick-of 0 8) :storyteller {:def :nobody})   ; no visitors
    (reduce (fn [w i]
              (entity/add-entity w (cond-> (entity/make-pawn (str "P" i) [(* 3 (inc i)) 4])
                                     (< i hurt) (assoc :health [(wound :cut :torso 8) (wound :cut :left-leg 5)]))))
            w (range n))
    (reduce #(entity/add-entity %1 (entity/make-item :food [%2 12])) w (range 20))
    (reduce #(entity/add-entity %1 (entity/make-built :bed %2)) w beds)))

(defn- hours [w n] (nth (iterate simulation/tick w) (long (* n calendar/ticks-per-hour))))

(deftest the-wounded-lie-down-for-the-doctor
  (testing "with no bed, right where they are, and only until they are bandaged"
    (let [w  (clinic 2 1)
          p  (fn [w] (first (entity/pawns w)))
          w1 (hours w 0.3)]
      (is (health/lying? (p w1)))
      (is (nil? (get-in (p w1) [:job :bed-id])))
      (let [w2 (hours w1 1.5)]
        (is (not (health/needs-tending? (p w2))))
        (is (not (health/lying? (p w2))) "up and about again")
        (is (not-any? #{:slept-on-ground} (map :def (:thoughts (p w2)))) "that was not a night's sleep"))))
  (testing "in a bed if there is one, and there they stay to heal"
    (let [w1 (hours (clinic 2 1 [10 8]) 3)
          p  (first (entity/pawns w1))]
      (is (not (health/needs-tending? p)))
      (is (seq (:health p)))
      (is (= [10 8] (:pos p)))
      (is (health/lying? p)))))

(deftest nobody-lies-down-for-a-doctor-who-is-not-there
  (is (not (health/lying? (first (entity/pawns (hours (clinic 1 1) 0.5))))) "alone")
  (let [w (clinic 2 1)
        w (entity/update-entity w (:id (second (entity/pawns w))) assoc :work-priorities {:doctor 0})]
    (is (not (health/lying? (first (entity/pawns (hours w 0.5))))) "nobody does Doctor work")))

(deftest the-wounded-treat-each-other
  (testing "everybody is hurt and there is a bed for each: they take turns, instead of all
            lying down to wait"
    (doseq [n [2 3]]
      (let [w (hours (clinic n n [4 8] [8 8] [12 8]) 6)]
        (is (= n (count (entity/pawns w))))
        (is (not-any? health/needs-tending? (entity/pawns w)) (str n " colonists"))))))

(deftest a-body-knows-whose-it-is
  (let [w     (assoc (world/initial-world {:width 5 :height 5}) :clock 700)
        dead  (fn [pawn] (let [[w p] (entity/spawn w pawn)] [(:id p) (:who (first (entity/items (health/kill w p))))]))
        [a ana]    (dead (assoc (entity/make-pawn "Ana Bow" [2 2]) :age 31))
        [o odo]    (dead (assoc (entity/make-pawn "Odo" [2 2]) :faction :kilners))]
    (is (= {:id a :name "Ana Bow" :age 31 :died 700} ana))
    (is (= [o "Odo" :kilners] ((juxt :id :name :side) odo)))
    (is (= {:name "Ulf"} (:who (health/corpse {:name "Ulf"} [1 1]))) "one who was never here alive, and died nobody knows when")))
