(ns sim.finds-test
  "Opening what was here before: the order, the work, and what comes out."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.events :as events]
   [sim.tile :as tile]
   [sim.command     :as command]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.finds       :as finds]
   [sim.health      :as health]
   [sim.inspect     :as inspect]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.render.body :as body]
   [sim.render.graphic :as graphic]
   [sim.render.layers.chop-overlay :as chop-overlay]
   [sim.render.light :as light]
   [sim.render.zsort :as zsort]
   [sim.research    :as research]
   [sim.simulation  :as simulation]
   [sim.storyteller :as storyteller]
   [sim.think       :as think]
   [sim.tools       :as tools]
   [sim.ui-state    :as ui]
   [sim.world       :as world]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (let [w @world/world u @ui/ui-state]
      (try (t) (finally (reset! world/world w) (reset! ui/ui-state u))))))

(def ^:private crate
  (assoc (entity/make-built :old-crate [10 10]) :holds {:goods [[:food 25] [:wood 39] [:food 8]] :notes :study}))

(defn- casket [x sleeper seed]
  (assoc (entity/make-built :casket [x 10]) :group [1 1 9 9] :holds {:sleeper sleeper :seed seed}))

(defn- camp
  "A 20x20 meadow with Ana at [6 10], and `things`."
  [& things]
  (reduce entity/add-entity (world/initial-world {:width 20 :height 20})
          (cons (entity/make-pawn "Ana" [6 10]) things)))

(defn- marked [w] (command/mark-containers w [0 0] [19 19] true))
(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- opened [w] (first (filter #(every? (complement entity/sealed?) (entity/buildings %)) (take 2000 (iterate simulation/tick (marked w))))))
(defn- units [w] (reduce (fn [m i] (update m (:def i) (fnil + 0) (:count i))) {} (entity/items w)))

(deftest nobody-opens-anything-without-an-order
  (let [w (ticks (camp crate) 500)]
    (is (entity/sealed? (first (entity/buildings w))))
    (is (empty? (entity/items w)))))

(deftest a-crate-gives-what-it-holds
  (let [w (opened (camp crate))
        c (first (entity/buildings w))]
    (is (= {:food 33 :wood 39} (units w)))
    (is (= [true nil] ((juxt :opened? :holds) c)) "it stays, open and empty")
    (is (not-any? #{[10 10]} (map :pos (entity/items w))) "beside it")
    (is (= "Ana has got the lid off. Inside: packaged meal x33, wood x39 and a bundle of notes."
           (letters/body (first (letters/letters w)))))
    (testing "and the notes are worth an idea for something not known yet"
      (let [ideas (filter #(research/idea w %) (research/nodes))]
        (is (= 1 (count ideas)))
        (is (str/includes? (letters/body (second (letters/letters w))) (:label (defs/research (first ideas)))))))
    (testing "but not to a colony that knows everything"
      (let [w (opened (assoc-in (camp crate) [:research :done] (set (research/nodes))))]
        (is (= 1 (count (letters/letters w))))
        (is (= {:food 33 :wood 39} (units w)))))))

(deftest opening-takes-a-moment-and-a-hand
  (let [w     (marked (camp crate))
        pawn  (first (entity/pawns w))
        given (think/deliberate w pawn)]
    (is (= [:open 2] ((juxt :type :container-id) given)))
    (is (= [2] (sim.reservation/reserved-targets given)) "one at a time")
    (let [there (assoc-in w [:entities 1 :pos] (:stand given))
          n     (count (take-while #(entity/sealed? (first (entity/buildings %))) (iterate simulation/tick there)))]
      (is (<= 50 n 60) "50 ticks beside it, and a few to get going"))
    (testing "called off, it stays shut"
      (let [w (ticks (command/mark-containers (ticks w 40) [0 0] [19 19] false) 300)]
        (is (entity/sealed? (first (entity/buildings w))))))
    (testing "somebody without hands is not sent"
      (is (nil? (think/open-job (camp crate) (assoc pawn :health [{:def :missing :part :left-arm :severity 30.0 :age 0 :tended? true}
                                                                  {:def :missing :part :right-arm :severity 30.0 :age 0 :tended? true}])
                                (think/context w) (entity/entity w 2)))))))

(deftest the-caskets-of-a-vault-open-together
  (let [w     (command/mark-containers (camp (casket 10 :well 1) (casket 12 :empty 2) (casket 14 :dead 3) (casket 16 :hurt 4))
                                       [10 11] [10 11] true)
        w     (first (filter #(not-any? entity/sealed? (entity/buildings %)) (take 1000 (iterate simulation/tick w))))
        by    (into {} (map (juxt :def identity)) (letters/letters w))
        said  (letters/body (:caskets-opened by))]
    (is (= #{:caskets-opened :sleeper-asks :sleeper-hurt} (set (keys by))))
    (is (str/includes? said "has been dead for a very long time."))
    (is (str/includes? said "One is empty."))
    (is (= [:corpse] (map :def (entity/items w))) "still lying there")
    (is (= 1 (count (entity/pawns w))) "nobody has joined yet")
    (testing "somebody well gets up beside it when they are let in"
      (let [w' (storyteller/welcome w (:id (:sleeper-asks by)))
            p  (second (entity/pawns w'))]
        (is (= (:at (:sleeper-asks by)) (:pos p)))
        (is (not (health/downed? p)))
        (is (not-any? #{:newcomer} (map :def (letters/letters w'))) "the letter said it all")))
    (testing "somebody hurt lies there and bleeds"
      (let [w' (storyteller/welcome w (:id (:sleeper-hurt by)))
            p  (second (entity/pawns w'))]
        (is (health/downed? p))
        (is (health/needs-tending? p))))
    (testing "or dies there, refused or forgotten"
      (doseq [w' [(storyteller/turn-away w (:id (:sleeper-hurt by)))
                  (storyteller/storyteller-system (assoc w :clock 18000 :storyteller nil) nil)]]
        (is (= 2 (count (filter #(= :corpse (:def %)) (entity/items w')))))
        (is (some #(= (str "Corpse of " (:subject (:sleeper-hurt by))) (:name %)) (entity/items w')))))))

(deftest nobody-comes-out-of-a-casket-dead-by-a-blow-that-was-only-to-hurt-them
  (doseq [seed (range 60)]
    (let [p (entity/entity (health/hurt-until-dying (camp) 1 seed) 1)]
      (is (health/downed? p) (str "seed " seed))
      (is (health/bleeding-out? p) (str "and the letter says so, seed " seed)))))

(deftest goods-that-the-game-no-longer-knows-are-left-out
  (let [w (events/handle (camp (assoc-in crate [:holds :goods] [[:pemmican 5] [:food 7]])) (events/event :opened {:id 2 :pawn 1}))]
    (is (= {:food 7} (select-keys (units w) [:food :pemmican])))
    (is (not-any? entity/sealed? (entity/buildings w)))))

(deftest a-body-is-never-left-inside-the-rock
  (let [w   (letters/post (camp) {:def :sleeper-hurt :joiner {:name "Mira"} :at [5 5] :hurt? true})
        w   (update w :grid tile/set-tile 5 5 :collapsed-rocks)
        [c] (filter #(= :corpse (:def %)) (entity/items (storyteller/turn-away w (:id (first (letters/letters w))))))]
    (is (some? c))
    (is (tile/passable? (tile/tile-at (:grid w) (first (:pos c)) (second (:pos c)))))))

(deftest there-is-always-somebody-to-find
  (doseq [seed (range 200)]
    (let [[who] (finds/roll-sleepers seed 3 (:sleepers (defs/place :vault)))]
      (is (= 3 (count who)))
      (is (some #{:well :hurt} who)))))

(deftest a-sealed-thing-is-opened-before-it-is-taken-down
  (reset! world/world (camp crate))
  (command/deconstruct-building! 10 10)
  (let [c #(first (entity/buildings %))
        w (ticks @world/world 3000)]
    (is (= [true true] ((juxt :deconstruct? :open?) (c @world/world))))
    (is (nil? (c w)) "gone in the end")
    (is (= 33 (:food (units w))) "with nothing lost")
    (is (nil? (c (ticks (assoc-in @world/world [:entities 1 :work-priorities] {:build 3}) 3000)))
        "a builder does it alone, with nobody on basic work"))
  (command/cancel-deconstruct! 10 10)
  (is (= [nil nil] ((juxt :deconstruct? :open?) (first (entity/buildings @world/world))))))

(deftest the-open-tool-marks-and-clears
  (let [drag  (fn [erase?] ((:on-commit (tools/tool :open)) [9 9] [11 11] erase?))
        marks #((juxt :open? :deconstruct?) (first (entity/buildings @world/world)))]
    (reset! world/world (camp crate))
    (drag false)
    (is (= [true nil] (marks)))
    (is (= [[10 10]] (chop-overlay/to-open-cells @world/world)) "and it shows")
    (command/cancel-deconstruct! 10 10)
    (is (= [true nil] (marks)) "nobody wanted it taken down, so there is nothing to call off")
    (drag true)
    (is (= [nil nil] (marks)))
    (is (empty? (chop-overlay/to-open-cells @world/world)))
    (testing "what is not to be opened cannot be taken down"
      (command/deconstruct-building! 10 10)
      (is (= [true true] (marks)))
      (drag true)
      (is (= [nil nil] (marks))))))

(deftest what-was-opened-looks-it
  (let [sealed (casket 10 :empty 1)
        open   (-> sealed (dissoc :holds) (assoc :opened? true))
        cell   (fn [e] (graphic/cell-index (defs/graphic :casket) {:opened? (boolean (:opened? e))}))]
    (is (= [0 1] (map cell [sealed open])))
    (is (some? (light/light-of sealed)))
    (is (nil? (light/light-of open)) "the glow goes with the sleeper")))

(deftest whoever-waits-can-be-seen-and-asked
  (let [w      (command/mark-containers (camp (casket 10 :well 1) (casket 14 :hurt 4)) [10 11] [10 11] true)
        w      (first (filter #(= 2 (count (letters/waiting %))) (take 1000 (iterate simulation/tick w))))
        [a b]  (letters/waiting w)
        middle (fn [p] (let [[x y pw ph] (body/rect w p 1.0 20.0)] [(+ x (/ pw 2)) (- 20.0 (+ y (/ ph 2)))]))
        cell   (fn [[x y]] [(long x) (long y)])
        shown  (set (map :id (zsort/standing-entities w [0 0 19 19] 32 20)))]
    (is (= [:standing :lying] (map #(body/pose w %) [a b])) "one is up, one is on the ground")
    (is (every? shown [(:id a) (:id b)]))
    (is (= 1 (count (entity/pawns w))) "but they are not of the colony")
    (doseq [p [a b] :let [at (middle p)]]
      (is (= (:name p) (:subject (inspect/asker-at w at 0.0))))
      (is (some #{"  Waits for an answer"} (inspect/describe-tile w (cell at) at 0.0)))
      (reset! world/world w)
      (ui/set-mode! :select)
      (ui/set-open-letter! nil)
      (command/left-click! (first (cell at)) (second (cell at)) at 0.0)
      (is (= (- (:id p)) (ui/open-letter)) "a click on them opens their letter"))
    (is (empty? (letters/waiting (reduce storyteller/welcome w (map (comp - :id) [a b]))))))
  (is (empty? (letters/waiting (letters/post (camp) {:def :wanderer-joins :joiner {:name "Mira"}}))) "a wanderer is at the edge of the map, out of sight"))

(deftest a-right-click-on-a-crate-opens-it
  (reset! world/world (camp crate))
  (ui/set-mode! :select)
  (ui/select! 1)
  (command/right-click! 10 10)
  (is (= [:open :forced] ((juxt :type :priority) (:job (entity/entity @world/world 1)))))
  (is (= {:food 33 :wood 39} (units (ticks @world/world 400))))
  (testing "and once it is open, it is a place to walk to like any other"
    (reset! world/world (opened (camp crate)))
    (command/right-click! 10 10)
    (is (= :go-to (:type (:job (entity/entity @world/world 1)))))))

(deftest what-the-player-reads-about-it
  (let [w (camp crate (assoc (entity/make-built :gravestone [3 3]) :epitaph {:dead "Ida Holt" :line "Never once burned the stew."}))]
    (is (= ["Old crate" "  Sealed"] (drop 2 (inspect/describe-tile w [10 10]))))
    (is (= ["Old crate" "  Marked: open"] (drop 2 (inspect/describe-tile (marked w) [10 10]))))
    (is (= ["Old crate"] (drop 2 (inspect/describe-tile (update w :entities update 2 dissoc :holds) [10 10]))))
    (is (= "  Ida Holt" (nth (inspect/describe-tile w [3 3]) 3)))))

(deftest what-was-here-before-cannot-be-built
  (doseq [id [:old-wall :old-crate :casket :gravestone]]
    (is (not (command/can-place? (camp) id [3 3])))))
