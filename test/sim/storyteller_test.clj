(ns sim.storyteller-test
  "The event director: WHEN a beat fires (one certain opener, then a seeded mean time
   between), WHAT fires (newcomers by the colony's size, the rest by weight, nothing too
   soon again), and the three incidents run through the real events/handle pipeline:
   somebody asking to join, cargo pods, and the cold with the mood it brings."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.letters     :as letters]
   [sim.log         :as log]
   [sim.mood        :as mood]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.roof        :as roof]
   [sim.storyteller :as storyteller]
   [sim.tile        :as tile]
   [sim.traffic     :as traffic]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day 30000)

(defn- colony
  "A 20x15 meadow with `n` colonists in the middle."
  [seed n]
  (reduce (fn [w i] (entity/add-entity w (entity/make-pawn (str "P" i) [(+ 6 (long i)) 7])))
          (world/initial-world {:width 20 :height 15 :seed seed})
          (range n)))

(defn- fill
  "`world` with every cell of `cells` turned to `terrain`."
  [world terrain cells]
  (update world :grid #(reduce (fn [g [x y]] (tile/set-tile g x y terrain)) % cells)))

(defn- happen [world incident]
  (events/handle world {:type :incident :incident incident}))

(defn- timeline
  "[[tick incident] ...] of `days` days in which only the storyteller is at work, with the
   colony standing still. Nobody answers the wanderers."
  [world days]
  (loop [w world, clock 0, out []]
    (if (> clock (* (long days) (long day)))
      out
      (let [[evs w] (events/drain (storyteller/storyteller-system (assoc w :clock clock) nil))]
        (recur (events/apply-events w evs)
               (+ clock (long storyteller/check-interval))
               (into out (map (fn [e] [clock (:incident e)])) evs))))))

(defn- drawn
  "What of a `timeline` came out of the common draw."
  [timeline]
  (remove (comp :own-rate defs/incident second) timeline))

;; --- when ------------------------------------------------------------------

(deftest the-first-days-are-quiet-and-then-one-incident-is-certain
  (doseq [seed (range 12)]
    (let [ticks (map first (drawn (timeline (colony seed 3) 15)))]
      (is (= 132000 (first ticks)) "day 4.4, whatever the seed")
      (is (every? #(<= 150000 %) (rest ticks)) "and no other before day 5"))))

(deftest incidents-come-about-every-five-days
  (let [runs (mapv #(timeline (colony % 3) 60) (range 60))]
    (is (< 11.0 (/ (count (mapcat drawn runs)) 60.0) 14.0)
        "one opener and 55 days at one per 4.8: 12.5 in 60 days")
    (is (= (first runs) (timeline (colony 0 3) 60)) "same seed, same story")))

(deftest the-system-only-looks-on-its-check-ticks
  (let [w (assoc (colony 1 3) :clock 601)]
    (is (identical? w (storyteller/storyteller-system w nil)))))

(deftest an-incident-with-a-rate-of-its-own-takes-nobodys-place
  (let [colonies (mapv #(colony % 3) (range 30))
        before   (mapv #(timeline % 60) colonies)
        comet?   (fn [[_ incident]] (= :pretend/comet incident))]
    (try
      (defs/add-content! "defs/comet.edn")
      (plug/add! :incident {:id :pretend/comet :happen identity})
      (let [after  (mapv #(timeline % 60) colonies)
            comets (mapv #(map first (filter comet? %)) after)
            apart  (mapcat #(map - (rest %) %) comets)]
        (is (= before (mapv #(remove comet? %) after)) "all the rest comes when it would have come")
        (is (< 13.0 (/ (count (mapcat identity comets)) 30.0) 16.0)
            "58 days, and 4 between two: 3 on average after the one in which none can come")
        (is (<= 60000 (apply min (mapcat identity comets))) "not before its day")
        (is (<= 30000 (apply min apart)) "nor again too soon")
        (is (empty? (filter comet? (timeline (assoc-in (colony 1 3) [:storyteller :def] :nobody) 30)))
            "and nothing without a storyteller"))
      (finally
        (plug/remove! :incident :pretend/comet)
        (defs/remove-content! "defs/comet.edn")))))

;; --- which -----------------------------------------------------------------

(deftest newcomers-get-rarer-the-more-people-there-are
  (let [settled (fn [n] (storyteller/newcomer-chance (assoc (colony 1 n) :clock (* 20 (long day)))))
        near?   (fn [a b] (< (abs (- (double a) (double b))) 1e-6))]
    (is (near? 0.325 (settled 3)))
    (is (near? 0.30 (settled 4)))
    (is (near? 0.09375 (settled 9)))
    (is (near? 0.05 (settled 11)))
    (is (near? 0.05 (settled 14)))
    (testing "and nobody much wants another just after somebody joined"
      (let [w (assoc (colony 1 3) :clock (* 20 (long day)))]
        (is (near? 0.05 (storyteller/newcomer-chance
                         (assoc-in w [:storyteller :last-joined] (:clock w)))))))))

(defn- picks
  "How often each incident is picked for `world` over 1000 different ticks."
  [world]
  (frequencies (map #(storyteller/pick-incident (assoc world :clock (+ (* 20 (long day)) (long %))))
                    (range 1000))))

(deftest a-cold-snap-does-not-come-back-within-thirty-days
  (let [w (assoc-in (colony 11 3) [:storyteller :fired :cold-snap] (* 5 (long day)))]
    (is (nil? (:cold-snap (picks w))) "day 20, and the last one began on day 5")
    (is (pos? (:cold-snap (picks (assoc-in w [:storyteller :fired :cold-snap] (* -11 (long day)))))))))

(deftest what-came-last-rarely-comes-again
  (let [fresh (picks (colony 3 3))
        after (picks (assoc-in (colony 3 3) [:storyteller :recent] [:resource-drop]))]
    (is (< 0.8 (/ (:resource-drop fresh) (:cold-snap fresh)) 1.25) "one is as likely as the other")
    (is (< (* 10 (:resource-drop after 0)) (:cold-snap after)))))

;; --- somebody asks to join -------------------------------------------------

(defn- asked
  "`world` with somebody asking to join, and their letter."
  [world]
  (let [w (happen world :wanderer-joins)]
    [w (last (letters/letters w))]))

(deftest a-wanderer-waits-in-the-letter-and-walks-in-when-accepted
  (let [w0          (colony 3 3)
        [w1 letter] (asked w0)
        who         (:joiner letter)
        text        (letters/body letter)
        w2          (storyteller/welcome (assoc w1 :clock 700) (:id letter))
        p           (last (entity/pawns w2))
        [x y]       (:pos p)]
    (is (= (entity/pawns w0) (entity/pawns w1)) "nobody has come yet")
    (is (str/includes? text (:name who)))
    (is (str/includes? text (str (:age who))))
    (is (not (str/includes? text "{")) "every blank is filled")
    (let [best (apply max (map :level (vals (:skills who))))]
      (is (str/includes? text (str "level " best))))
    (is (= 4 (count (entity/pawns w2))))
    (let [person #(select-keys % [:name :age :skills :traits :backstory :look])]
      (is (= (person who) (person p)) "the very person the letter told of"))
    (is (or (#{0 19} x) (#{0 14} y)) "at the edge of the map")
    (is (= 700 (get-in w2 [:storyteller :last-joined])))
    (is (nil? (letters/by-id w2 (:id letter))) "the letter is answered")
    (is (some #(= [:newcomer [(:id p)]] [(:def %) (:targets %)]) (letters/letters w2))
        "and another shows where they are")
    (is (= w2 (storyteller/welcome w2 (:id letter))) "a second click brings nobody else")))

(deftest turning-somebody-away-weighs-on-the-colony-but-silence-does-not
  (let [[w letter] (asked (colony 3 3))
        sorry?     (fn [w] (map #(boolean (some #{:turned-away} (map :def (:thoughts %))))
                                (entity/pawns w)))
        rejected   (storyteller/turn-away w (:id letter))
        at         (fn [tick] (storyteller/storyteller-system (assoc w :clock tick) nil))]
    (is (= [true true true] (sorry? rejected)))
    (is (empty? (letters/letters rejected)))
    (is (letters/by-id (at (- (long day) 600)) (:id letter)) "waits the whole day")
    (let [w (at day)]
      (is (empty? (letters/letters w)) "then moves on")
      (is (= [false false false] (sorry? w)))
      (is (= 3 (count (entity/pawns w)))))))

(deftest a-newcomer-can-always-walk-to-the-colony
  (testing "a rock wall cuts the west of the map off"
    (let [w (fill (colony 1 3) :stone (for [y (range 15)] [4 y]))]
      (doseq [tick (range 0 60000 2000)]
        (let [[w letter] (asked (assoc w :clock tick))
              p          (last (entity/pawns (storyteller/welcome w (:id letter))))]
          (is (regions/reachable? w (:pos p) [6 7]))))))
  (testing "nobody comes when no edge can be reached"
    (let [w (fill (colony 1 3) :stone (for [x (range 20) y (range 15)
                                            :when (or (#{0 19} x) (#{0 14} y))]
                                        [x y]))]
      (is (nil? (:wanderer-joins (picks w)))))))

;; --- cargo -----------------------------------------------------------------

(deftest cargo-comes-down-as-stacks-on-free-dry-ground
  (let [busy (-> (colony 1 3)
                 (fill :water (for [x (range 20) y (range 0 5)] [x y]))
                 (fill :stone (for [x (range 14 20) y (range 15)] [x y]))
                 (entity/add-entity (entity/make-building [2 9]))
                 (entity/add-entity (entity/make-item :stone [3 9] 4)))
        old  (set (map :id (entity/items busy)))]
    (doseq [seed (range 80)]
      (let [w      (happen (assoc busy :rng-seed seed) :resource-drop)
            stacks (remove (comp old :id) (entity/items w))
            total  (reduce + (map :count stacks))
            cells  (map :pos stacks)]
        (is (apply distinct? [3 9] [2 9] cells) "a cell each, and none where something lies")
        (is (every? #(= :grass (apply tile/tile-at (:grid w) %)) cells) "never on water or rock")
        (is (= 1 (count (distinct (map :def stacks)))) "all of one kind")
        (case (:def (first stacks))
          :wood (is (<= 125 total 273))
          :food (is (<= 6 total 25))
          :berries (is (<= 125 total 273)))
        (is (<= (count stacks) 7))
        (is (= (map :id stacks) (:targets (last (letters/letters w)))))))))

(deftest cargo-breaks-through-a-roof-only-when-it-must
  (let [roofed (fn [w cells] (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w cells))
        all    (for [x (range 20) y (range 15)] [x y])
        house  (filter (fn [[x _]] (< (long x) 12)) all)
        landed (fn [w seed] (map :pos (entity/items (happen (assoc w :rng-seed seed) :resource-drop))))]
    (doseq [seed (range 20)]
      (is (every? (fn [[x _]] (<= 12 (long x))) (landed (roofed (colony 1 3) house) seed))
          "the open part of the map"))
    (let [w (happen (roofed (colony 1 3) all) :resource-drop)]
      (is (seq (entity/items w)) "still comes when there is no open ground")
      (doseq [[x y] (map :pos (entity/items w))]
        (is (not (roof/roofed? w x y)) "and leaves a hole")))))

(deftest cargo-lands-where-people-will-find-it
  (let [meadow  (entity/add-entity (world/initial-world {:width 80 :height 60 :seed 1})
                                   (entity/make-pawn "Ana" [12 30]))
        step    (fn [cell] {:kind :pawn :pos cell :move {:from cell :to cell :elapsed 0.2 :cost 9}})
        walked  (traffic/count-steps meadow (for [_ (range 40), x (range 10 20)] (step [x 30])))
        pond    (fill walked :water (for [x (range 80) y (range 30 45)] [x y]))
        house   (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) walked
                        (for [x (range 18) y (range 60)] [x y]))
        lands   (fn [w] (for [seed (range 40)]
                          (:pos (first (entity/items (happen (assoc w :rng-seed seed) :resource-drop))))))
        ;; the spot is within 8 cells of the walkers, and the stacks lie a little way round it
        found?  (fn [[x y]] (and (<= (long x) 32) (<= 17 (long y) 43)))]
    (is (every? found? (lands walked)))
    (is (not-every? found? (lands meadow)) "nobody has walked anywhere yet: it comes down as it always did")
    (testing "and the old rules hold"
      (is (every? (fn [[_ y :as cell]] (and (found? cell) (< (long y) 30))) (lands pond)) "never in water")
      (is (every? (fn [[x _ :as cell]] (and (found? cell) (<= 18 (long x)))) (lands house)) "not on a roof"))
    (testing "and nothing lands behind a ridge that nobody gets over"
      (is (every? (fn [[_ y]] (< (long y) 32))
                  (lands (fill walked :stone (for [x (range 80) y [32 33]] [x y]))))))))

;; --- the cold --------------------------------------------------------------

(deftest a-cold-snap-lasts-for-days-and-says-when-it-is-over
  (let [lengths (for [seed (range 100)]
                  (:until (first (:active-incidents (happen (colony seed 1) :cold-snap)))))]
    (is (every? #(<= 45000 % 105000) lengths) "a day and a half to three and a half")
    (is (< 60000 (apply max lengths)))
    (is (> 90000 (apply min lengths))))
  (let [w     (happen (colony 1 1) :cold-snap)
        until (long (:until (first (:active-incidents w))))
        at    (fn [tick] (storyteller/storyteller-system (assoc w :clock tick) nil))
        check (long storyteller/check-interval)
        done  (* check (inc (quot until check)))]
    (is (storyteller/active? (at (- done (* 2 check))) :cold-snap))
    (is (empty? (:active-incidents (at done))))
    (is (some #{:cold-snap-over} (map :def (letters/letters (at done)))))))

(deftest the-cold-sets-in-and-eases-off-and-a-house-keeps-it-out
  (let [until 60000
        w     (assoc (colony 6 1) :active-incidents [{:def :cold-snap :since 0 :until until}])
        cold  (fn [w tick]
                (let [w (assoc w :clock tick)]
                  (map :id (filter #(#{:chilly :cold :freezing} (:id %))
                                   (mood/active-thoughts w (first (entity/pawns w)))))))
        [x y] (:pos (first (entity/pawns w)))
        roofed (roof/set-roof-in w x y :thin)]
    (is (= [[:chilly] [:cold] [:freezing] [:freezing] [:cold] [:chilly] []]
           (map #(cold w %) [100 2000 5000 30000 58000 59900 60000])))
    (is (= [] (cold (assoc w :active-incidents []) 30000)))
    (is (= [:freezing] (cold roofed 30000)) "a roof on its own does not")
    (is (= [] (cold (reduce entity/add-entity roofed
                            (for [dx [-1 0 1] dy [-1 0 1] :when (not= 0 dx dy)]
                              (entity/make-building [(+ x dx) (+ y dy)])))
                    30000)))))

;; --- a dangling reference --------------------------------------------------

(deftest an-unknown-storyteller-is-a-quiet-sandbox
  (is (empty? (timeline (assoc-in (colony 1 3) [:storyteller :def] :nobody) 30)))
  (is (seq (log/of-type (happen (colony 1 1) :no-such-thing) :incident/unknown))))
