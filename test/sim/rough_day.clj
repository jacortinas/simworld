(ns sim.rough-day
  "A day on which everything happens at once: fire, cold, brawls, breakdowns, visitors, a roof that
   comes down, wounds and orders, to people who are busy with all kinds of work. What the systems do
   to each other is found here and nowhere else; sim.rough-day-test says what has to hold meanwhile,
   and sim.person-test who writes what.

   Seeded and pure: the same seed is the same day."
  (:require
   [sim.actions      :as actions]
   [sim.command      :as command]
   [sim.damage       :as damage]
   [sim.defs         :as defs]
   [sim.elements     :as elements]
   [sim.entity       :as entity]
   [sim.events       :as events]
   [sim.health       :as health]
   [sim.job          :as job]
   [sim.letters      :as letters]
   [breakdowns.breakdowns :as breakdowns]
   [sim.pathgrid     :as pathgrid]
   [sim.plug         :as plug]
   [sim.rng          :as rng]
   [sim.roof         :as roof]
   [social.brawl :as brawl]
   [sim.storyteller  :as storyteller]
   [sim.systems]
   [sim.world        :as world]
   [sim.worldgen     :as worldgen]
   [sim.zone         :as zone]))

(def ^:private side 64)
(def ^:private middle (quot side 2))

(defn- stand-round
  "`n` cells to stand on, near the middle of `world`."
  [world n]
  (take n (filter #(pathgrid/standable? world %) (entity/outward world [middle middle]))))

(defn- house
  "`world` with a hut under a roof, its corner at [x y], and a bed for each of two in it."
  [world [x y]]
  (let [room (for [cy (range y (+ y 6)), cx (range x (+ x 6))] [cx cy])
        rim? (fn [[cx cy]] (or (= x cx) (= y cy) (= (+ x 5) cx) (= (+ y 5) cy)))
        door [(+ x 2) y]
        w    (reduce #(entity/remove-entity %1 (:id %2)) world (filter (comp (set room) :pos) (vals (:entities world))))
        w    (reduce (fn [w [cx cy]] (roof/set-roof-in w cx cy :thin)) w room)]
    (reduce entity/add-entity w
            (concat (for [cell (filter rim? room) :when (not= door cell)] (entity/make-built :wall cell))
                    [(entity/make-door door)
                     (entity/make-built :bed [(+ x 1) (+ y 2)])
                     (entity/make-built :bed [(+ x 3) (+ y 2)])]))))

(defn- each-to-their-own
  "Everybody would build and dig if they could choose: the first three carry, grow and look after others."
  [world]
  (reduce (fn [w [{:keys [id]} work]] (entity/update-entity w id assoc :work-priorities {work 1}))
          world (map vector (entity/colonists world) [:haul :grow :doctor])))

(defn camp
  "A small colony with everything to do: goods to haul, sites to build, a field, trees and rock."
  [seed]
  (let [w     (-> (world/initial-world {:width side :height side})
                  (worldgen/generate {:width side :height side :seed seed :clearing-radius 12})
                  (update-in [:research :done] (fnil conj #{}) :carpentry :planting :stonework)
                  (house [(- middle 9) (- middle 8)])
                  (house [(+ middle 2) (- middle 8)])
                  (zone/add-stockpile [(+ middle 3) (+ middle 3)] [(+ middle 8) (+ middle 7)]))
        [w _] (zone/paint w :growing [(- middle 9) (+ middle 3)] [(- middle 4) (+ middle 7)] :props {:crop :rice})
        near  (stand-round w 40)
        w     (reduce (fn [w [item cell]] (entity/place w item cell))
                      (entity/add-entity w (entity/make-built :campfire [middle middle]))
                      (map (fn [item cell] [item cell])
                           (concat (repeatedly 6 #(entity/make-item :wood nil 75)) (repeatedly 3 #(entity/make-item :stone nil 75))
                                   (repeatedly 3 #(entity/make-item :food nil 10)) [(entity/make-item :berries nil 60)])
                           (drop 10 near)))
        w     (command/mark-mine w [0 0] [(dec side) (dec side)] true)]
    (each-to-their-own
     (world/seed-colony (reduce entity/add-entity w (for [i (range 8)] (entity/make-blueprint :wall [(+ (- middle 8) (* 2 i)) (+ middle 10)])))
                        seed (take 8 near)))))

;; --- what happens -------------------------------------------------------------------

(defn- one [seed xs] (first (rng/pick seed xs)))
(defn- able? [p] (not (or (health/downed? p) (:mental-state p) (:carried-by p))))
(defn- incident [world id] (events/enqueue world (events/event :incident {:incident id :times 1.0})))

(defn- hurt [world p kind amount seed]
  (health/apply-damage world (:id p) {:kind kind :amount amount} seed))

(defn- order
  "The button `id` for `pawn`, if it can be pressed."
  [world id pawn]
  (let [{:keys [cannot on? off] act :do} (plug/entry :action id)]
    (cond (and cannot (cannot world pawn)) world
          (and on? (on? world pawn))       (off world [(:id pawn)])
          :else                            (act world [(:id pawn)]))))

(defn- pull-down
  "The walls of a hut with the most people in it are gone in one blow, and its roof has no hold."
  [world]
  (let [[x y] (first (sort-by (fn [[x y]] (- (count (filter (fn [p] (let [[px py] (:pos p)] (and px (<= x px (+ x 5)) (<= y py (+ y 5))))) (entity/pawns world)))))
                              [[(- middle 9) (- middle 8)] [(+ middle 2) (- middle 8)]]))]
    (reduce (fn [w {:keys [id pos]}]
              (let [[bx by] pos] (if (and (<= x bx (+ x 5)) (<= y by (+ y 5))) (damage/harm w id 1.0e6) w)))
            world (filter #(#{:wall :door} (:def %)) (entity/buildings world)))))

(def troubles
  "What can happen, [name (f world somebody somebody-else seed)], in the order in which it does: the
   first is somebody who is busy with something in their hands, if there is such a one."
  [[:goods      (fn [w _ _ _] (incident w :resource-drop))]
   [:visitors   (fn [w _ _ _] (incident w :visitors))]
   [:order      (fn [w p _ _] (order w :stop p))]
   [:brawl      (fn [w p q _] (if (and (able? p) q (able? q)) (brawl/start w p q "Nothing at all.") w))]
   [:draft      (fn [w p _ _] (order w :draft p))]
   [:fire       (fn [w p _ _] (elements/pour w [(:pos p)] {:flame 0.8}))]
   [:breakdown  (fn [w p _ _] (if (able? p) (breakdowns/start-break w p (breakdowns/pick-break p)) w))]
   [:somebody   (fn [w _ _ _] (incident w :wanderer-joins))]
   [:sent       (fn [w p q _] (if (and q (able? p) (not (actions/refuses w p))) (job/assign w (:id p) (job/go-to (:pos q)) {:priority :forced :source :player}) w))]
   [:blow       (fn [w p _ s] (hurt w p :bruise 24.0 s))]
   [:answer     (fn [w _ _ _] (reduce #(if (:joiner %2) (storyteller/welcome %1 (:id %2)) (letters/dismiss %1 (:id %2))) w (letters/letters w)))]
   [:cold       (fn [w _ _ _] (incident w :cold-snap))]
   [:cave-in    (fn [w _ _ _] (pull-down w))]
   [:cut        (fn [w p _ s] (hurt w p :cut 12.0 s))]
   [:burning    (fn [w p _ _] (elements/pour w (elements/round w (:pos p) 1.9) {:flame 1.0}))]
   [:hunger     (fn [w p _ _] (entity/update-entity w (:id p) assoc-in [:needs :food] 0.02))]
   [:passers-by (fn [w _ _ _] (incident w :travelers-pass))]
   [:no-sleep   (fn [w p _ _] (entity/update-entity w (:id p) assoc-in [:needs :rest] 0.0))]
   [:torch      (fn [w p _ _] (order w :torch p))]
   [:frost      (fn [w p _ _] (elements/pour w (elements/round w (:pos p) 2.0) {:warmth -400 :wet 300}))]])

(def ^:private every
  "Ticks from one trouble to the next."
  200)

(defn befall
  "`world` with what this tick brings, if it brings anything: every kind once, and then again."
  [world seed]
  (let [clock (long (:clock world 0))
        n     (quot clock every)
        ours  (entity/colonists world)]
    (if (or (zero? n) (pos? (rem clock every)) (empty? ours))
      world
      (let [seed  (rng/derive-seed seed clock)
            busy  (filter #(or (:carrying %) (:carried-by %)) ours)
            p     (one seed (or (seq busy) ours))
            q     (one (rng/derive-seed seed 1) (remove #{p} ours))
            [_ f] (nth troubles (rem (dec n) (count troubles)))
            ;; a camp of whom most are down has nothing more to show
            w     (if (< (count (filter able? ours)) 4)
                    (world/seed-colony world seed (stand-round world 2))
                    world)]
        (f w p q (rng/derive-seed seed 2))))))

(defn fresh-content! "The tests before this one may have had content of their own." [] (defs/load!) nil)
