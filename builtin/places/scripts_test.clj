(ns places.scripts-test
  "Areas that set something off: when they fire, when they go without firing, and what each
   action does to the world."
  (:require
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [research.research :as research]
   [sim.area       :as area]
   [sim.command    :as command]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job]
   [sim.letters    :as letters]
   [sim.plug       :as plug]
   [sim.roof       :as roof]
   [sim.simulation :as simulation]
   [sim.tile       :as tile]
   [sim.think      :as think]
   [sim.world      :as world]
   [triggers.triggers :as trigger]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- meadow
  "A 24x24 meadow with a trigger of `script` for a place at [10 10], 4 by 4, and an area one
   wider, and `entities`."
  [script & entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 24 :height 24})
                 :triggers [{:script script :place [10 10 4 4] :area [9 9 6 6]
                             :targets [[11 11]] :params {:dead "Ida Holt" :epitaph "Kept the light on."}}])
          entities))

(defn- looked [w] (trigger/trigger-system w nil))

(deftest an-area-fires-once-when-somebody-walks-in
  (let [far  (looked (meadow :grave-found (entity/make-pawn "Ana" [8 9])))
        near (looked (meadow :grave-found (entity/make-pawn "Bo" [2 2]) (entity/make-pawn "Ana" [9 9])))
        [bo ana] (entity/pawns near)
        letter   (first (letters/letters near))]
    (is (empty? (letters/letters far)) "a step away is not in it")
    (is (= 1 (count (:triggers far))))
    (is (= [] (:triggers near)) "once")
    (is (= [[11 11] (:id ana)] (:targets letter)))
    (is (str/starts-with? (letters/body letter) "Ana has stopped at a gravestone"))
    (is (str/includes? (letters/body letter) "Ida Holt\n\"Kept the light on.\""))
    (is (= [[:paid-respects] nil] (map #(some->> (:thoughts %) (mapv :def)) [ana bo])) "who it was, and nobody else")))

(deftest who-counts-as-walking-in
  (let [fired? #(empty? (:triggers (looked %)))]
    (is (fired? (meadow :grave-found (entity/make-pawn "Ana" [10 10]))))
    (is (not (fired? (meadow :grave-found (assoc (entity/make-pawn "Ana" [10 10]) :carried-by 7)))) "somebody carried does not walk")
    (is (not (fired? (meadow :grave-found (entity/make-item :wood [10 10] 5)))))
    (is (not (fired? (assoc (meadow :grave-found (entity/make-pawn "Ana" [10 10])) :clock 31))) "looked for once a second")
    (is (= (dissoc (meadow :grave-found) :triggers) (looked (dissoc (meadow :grave-found) :triggers))) "a save from before there were any")))

(defn- roofed
  "`w` with thin roof over the cells of `area`."
  [w area]
  (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (area/cells area)))

(deftest an-old-roof-comes-down-on-whoever-walks-in
  (let [house   #(roofed (meadow :roof-gives-way %) [10 10 4 4])
        inside  (looked (house (entity/make-pawn "Ana" [11 11])))
        beside  (looked (house (entity/make-pawn "Ana" [9 9])))
        at-work (looked (house (assoc (entity/make-pawn "Ana" [11 11]) :job {:type :remove-roof})))]
    (is (not-any? (fn [[x y]] (roof/roofed? inside x y)) (area/cells [10 10 4 4])) "all of it")
    (is (seq (:health (first (entity/pawns inside)))))
    (is (= [:old-roof-fell] (map :def (letters/letters inside))))
    (doseq [w [beside at-work]]
      (is (roof/roofed? w 11 11))
      (is (nil? (:health (first (entity/pawns w)))))
      (is (= 1 (count (:triggers w))) "still armed"))))

(deftest a-roof-taken-down-is-no-danger-any-more
  (doseq [script [:roof-creaks :roof-gives-way]]
    (is (= [[] []] ((juxt :triggers letters/letters) (looked (meadow script (entity/make-pawn "Ana" [11 11])))))
        "nothing to warn of, and nothing to fall")))

(defn- old-house
  "The meadow with a roofed house on [10 10] to [13 13], a doorway at [12 13], a crate in it
   and `n` people in front, at tick `clock`."
  [n clock]
  (let [walls (remove #{[12 13]} (filter (fn [[x y]] (or (#{10 13} x) (#{10 13} y))) (area/cells [10 10 4 4])))
        w     (reduce (fn [w c] (entity/add-entity w (entity/make-built :old-wall c)))
                      (roofed (apply meadow :roof-gives-way (for [i (range n)] (entity/make-pawn (str "P" i) [(+ 11 i) 16])))
                              [10 10 4 4])
                      walls)]
    (assoc (entity/add-entity w (assoc (entity/make-built :old-crate [11 11]) :holds {:goods [[:food 5]]})) :clock clock)))

(defn- no-roof [w [from to]] (#'command/mark-passable-cells w :no-roof-cells from to true))
(defn- unhurt? [w] (and (empty? (filter #(= :old-roof-fell (:def %)) (letters/letters w))) (not-any? :health (entity/pawns w))))

(deftest the-careful-way-is-safe-at-any-moment
  (testing "the roof over the whole house, or only over the inside of it, and the crate marked too"
    (doseq [area [[[10 10] [13 13]] [[11 11] [12 12]]], people [1 3], clock (range 0 30 3)]
      (let [w (-> (old-house people clock) (no-roof area) (command/mark-containers [10 10] [13 13] true))
            w (nth (iterate simulation/tick w) 2500)]
        (is (unhurt? w) (str area " " people " people from tick " clock))
        (is (= [] (:triggers w)))
        (is (not-any? entity/sealed? (entity/buildings w)) "and the crate gets opened, once the roof is off")))))

(deftest nobody-strolls-into-it
  (let [w     (assoc-in (old-house 1 0) [:entities 1 :pos] [12 14])
        goals (fn [w] (keep #(:target (think/deliberate (assoc w :clock %) (entity/entity w 1))) (range 0 3000 10)))
        in?   #(area/inside? [11 11 2 2] %)]
    (is (< 100 (count (goals w))))
    (is (not-any? in? (goals w)) "of their own accord")
    (is (some in? (goals (assoc w :triggers []))) "a house that has nothing the matter with it is as good as any spot")))

(deftest there-is-no-way-round-the-work
  (let [until-open (fn [w] (first (filter #(or (seq (letters/letters %)) (not-any? entity/sealed? (entity/buildings %)))
                                          (take 2500 (iterate simulation/tick w)))))
        fell?      #(= [:old-roof-fell] (map :def (letters/letters %)))]
    (testing "just opening it"
      (is (fell? (until-open (command/mark-containers (old-house 1 0) [11 11] [11 11] true)))))
    (testing "with the roof ordered off somewhere else in the house"
      (let [w (assoc (old-house 1 0) :no-roof-cells #{[12 11]})
            w (assoc-in w [:entities 1 :work-priorities] {:build 0})]
        (is (fell? (until-open (command/mark-containers w [11 11] [11 11] true))))))
    (testing "sent in by hand while the roof is still up"
      (let [w (assoc-in (no-roof (old-house 1 0) [[10 10] [13 13]]) [:entities 1 :work-priorities] {:build 0})
            w (sim.job/assign w 1 (sim.job/go-to [12 12]) sim.job/forced-by-player)]
        (is (fell? (until-open w)))))))

(deftest the-player-can-have-the-roof-taken-down-by-somebody-who-knows-how
  (testing "the No Roof order on a real house: nobody is hurt, and the trap is gone"
    (let [walls (remove #{[12 13]} (filter (fn [[x y]] (or (#{10 13} x) (#{10 13} y))) (area/cells [10 10 4 4])))
          w     (reduce (fn [w c] (entity/add-entity w (entity/make-built :old-wall c)))
                        (roofed (meadow :roof-gives-way (entity/make-pawn "Ana" [12 16])) [10 10 4 4])
                        walls)
          w     (#'command/mark-passable-cells w :no-roof-cells [10 10] [13 13] true)
          w     (nth (iterate simulation/tick w) 3000)]
      (is (not-any? (fn [[x y]] (roof/roofed? w x y)) (area/cells [10 10 4 4])))
      (is (nil? (:health (first (entity/pawns w)))))
      (is (= [[] []] ((juxt :triggers letters/letters) w))))))

(defn- vault
  "A mountain over the left half of a 24x24 map with a sealed room in it, `crate` waiting."
  [& entities]
  (let [w (apply meadow :vault-breached entities)]
    (-> w
        (update :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) g
                                      (for [y (range 24) x (range 9)] [x y]))))
        (update :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :vault-wall)) g (area/cells [3 3 6 6]))))
        (update :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :old-floor)) g (area/cells [4 4 4 4]))))
        (assoc :triggers [{:script :vault-near :place [3 3 6 6] :area [2 2 8 8] :targets [[6 6]]}
                          {:script :vault-breached :place [3 3 6 6] :area [3 3 6 6] :targets [[6 6]]
                           :params {:caskets "Two caskets"}
                           :bring [(entity/make-built :old-crate [5 5])]}]))))

(deftest a-vault-warns-while-it-is-shut-and-shows-what-it-holds-once-it-is-open
  (let [shut (vault (entity/make-pawn "Ana" [9 5]))
        near (looked shut)
        open (looked (update near :grid tile/set-tile 8 5 :old-floor))
        rash (looked (update shut :grid tile/set-tile 8 5 :old-floor))]
    (is (= [:vault-warning] (map :def (letters/letters near))))
    (is (= [:vault-breached] (map :script (:triggers near))))
    (is (empty? (entity/buildings near)) "nobody can know yet")
    (is (= [:vault-warning :vault-breached] (map :def (letters/letters open))))
    (is (= [[:old-crate [5 5]]] (map (juxt :def :pos) (entity/buildings open))))
    (is (= [:vault-breached] (map :def (letters/letters rash))) "too late for a warning")))

(deftest an-idea-from-what-somebody-left-behind
  (let [w    (looked (meadow :garden-found (entity/make-pawn "Ana" [11 11])))
        idea (second (letters/letters w))]
    (is (= {:by "Ana" :pawn 1} (research/idea w :planting)))
    (is (str/starts-with? (letters/body idea) "Ana has been looking at the old garden"))
    (is (= 1 (count (letters/letters (looked (assoc-in (meadow :garden-found (entity/make-pawn "Ana" [11 11]))
                                                       [:research :done] #{:planting})))))
        "nothing new to a colony that knows it all")))

(deftest an-unknown-script-or-action-breaks-nothing
  (is (= 1 (count (:triggers (looked (meadow :no-such-script (entity/make-pawn "Ana" [11 11])))))))
  (is (map? (trigger/act (meadow :grave-found) {:do :no-such-thing} {} nil))))

(deftest every-script-is-made-of-things-that-exist
  (doseq [id (defs/ids :script)
          {:keys [do letter thought node]} (:does (defs/entry :script id))]
    (is (plug/entry :scripted do) (str id " " do))
    (when letter  (is (defs/letter letter) (str id " " letter)))
    (when thought (is (defs/thought thought)))
    (when node    (is (research/node-of node)))))
