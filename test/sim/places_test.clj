(ns sim.places-test
  "Ruins and vaults: what they are made of, and that a new map is still whole with them."
  (:require
   [clojure.set    :as set]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.fog        :as fog]
   [sim.flora      :as flora]
   [sim.places     :as places]
   [sim.regions    :as regions]
   [sim.roof       :as roof]
   [sim.roof-support :as roof-support]
   [sim.think      :as think]
   [sim.tile       :as tile]
   [sim.trigger    :as trigger]
   [sim.world      :as world]
   [sim.worldgen   :as wg]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- ruin [id seed] (places/put-ruin (world/initial-world {:width 30 :height 30}) id [10 10 8 7] seed))
(defn- of-def [w id] (filter #(= id (:def %)) (entity/all-entities w)))
(def ^:private kinds [:storehouse :study :garden :grave :old-house])

(deftest a-ruin-can-always-be-walked-into
  (doseq [id kinds, seed (range 25)]
    (let [w      (ruin id seed)
          walls  (set (map :pos (of-def w :old-wall)))
          inside (remove walls (trigger/cells [11 11 6 5]))]
      (is (every? (fn [[x y]] (and (trigger/inside? [10 10 8 7] [x y])
                                   (or (#{10 17} x) (#{10 16} y)))) walls) "walls along its edge")
      (is (every? #(regions/reachable? w [2 2] %) inside) (str id " " seed)))))

(deftest what-each-ruin-is
  (let [share (fn [id] (/ (reduce + (map #(count (of-def (ruin id %) :old-wall)) (range 40))) (* 40 26.0)))]
    (is (< 0.55 (share :storehouse) 0.68))
    (is (< 0.35 (share :grave) 0.48))
    (is (= 25 (count (of-def (ruin :old-house 3) :old-wall))) "all but the doorway"))
  (testing "a crate, with goods worth having"
    (doseq [id [:storehouse :study :old-house], seed (range 10)]
      (let [[c & more] (of-def (ruin id seed) :old-crate)]
        (is (nil? more))
        (is (entity/sealed? c))
        (is (seq (:goods (:holds c))))
        (is (= (#{:study :old-house} id) (:notes (:holds c)))))))
  (testing "the garden is ripe, and in rows"
    (let [plants (filter #(= :tree (:kind %)) (entity/all-entities (ruin :garden 4)))]
      (is (< 15 (count plants) 30))
      (is (every? flora/ripe? plants))
      (is (every? #(= 1 (count (distinct (map :def %)))) (vals (group-by (comp second :pos) plants))))))
  (testing "the grave says who"
    (let [w (ruin :grave 5)
          {:keys [epitaph]} (first (of-def w :gravestone))]
      (is (string? (:dead epitaph)))
      (is (= {:dead (:dead epitaph) :epitaph (:line epitaph)} (:params (first (:triggers w)))))))
  (testing "the old house has its roof, and it holds until somebody walks in"
    (let [w (ruin :old-house 6)]
      (is (every? (fn [[x y]] (roof/roofed? w x y)) (trigger/cells [10 10 8 7])))
      (is (empty? (roof-support/unsupported-roof-cells w)))
      (is (= #{:roof-creaks :roof-gives-way} (set (map :script (:triggers w))))))))

(deftest idle-people-do-not-hang-about-in-ruins
  (is (= [] @(:walls (think/context (ruin :old-house 1))))))

(defn- of-places
  "The triggers of `world` that belong to a place: systems have some of their own."
  [world]
  (let [scripts (set (mapcat #(map :script (:scripts (defs/place %))) (defs/ids :place)))]
    (filterv (comp scripts :script) (:triggers world))))

(deftest a-new-map-with-all-its-places
  (doseq [{:keys [seed w bare]} (pmap (fn [seed]
                                        {:seed seed
                                         :w    (wg/generate (world/initial-world {}) {:seed seed})
                                         :bare (wg/generate (world/initial-world {}) {:seed seed :ruins [0 0] :vault-from Long/MAX_VALUE})})
                                      [11 222 3333 44444])]
    (testing (str "seed " seed)
      (let [grid    (:grid w)
            rects   (distinct (map :place (of-places w)))
            vault   (:place (first (filter #(= :vault-breached (:script %)) (:triggers w))))
            brought (:bring (first (filter :bring (:triggers w))))
            covered (into #{} (mapcat trigger/cells) rects)
            hidden? (fn [[x y]] (fog/fogged? grid x y))
            walkable (fn [w] (set (filter #(regions/reachable? w [80 80] %) (for [y (range 160) x (range 160)] [x y]))))
            pos     (fn [e] (when-not (= :pawn (:kind e)) (entity/footprint e)))]
        (is (<= 4 (count rects) 8) "three to seven ruins and a vault")
        ;; one map after the other: the region cache holds a single one
        (is (= #{} (set/difference (walkable bare) (walkable w) covered)) "nobody is cut off from anywhere")
        (testing "the vault is shut, dark and full"
          (is (hidden? (trigger/middle vault)))
          (is (every? (fn [[x y]] (= :vault-wall (tile/tile-at grid x y)))
                      (remove (set (trigger/cells (trigger/grow vault -1))) (trigger/cells vault))))
          (is (every? (fn [[x y]] (roof/roofed? w x y)) (trigger/cells vault)))
          (is (empty? (filter covered (map :pos (filter #(trigger/inside? vault (:pos %)) (entity/all-entities w))))))
          (is (some #(= :casket (:def %)) brought))
          (is (= 1 (count (filter #(= :old-crate (:def %)) brought))))
          (is (every? #(trigger/inside? (trigger/grow vault -1) %) (mapcat entity/footprint brought)))
          (is (apply distinct? (mapcat entity/footprint brought))))
        (testing "one thing to a cell, and none where nobody could see it"
          (is (apply distinct? (mapcat pos (entity/all-entities w))))
          (is (not-any? hidden? (mapcat pos (remove (comp :cave defs/thing :def) (entity/all-entities w))))))
        (is (empty? (roof-support/unsupported-roof-cells w)) "no roof falls on its own")))))

(deftest the-same-seed-has-the-same-past
  (let [gen #(wg/generate (world/initial-world {}) {:seed 99})]
    (is (= (:triggers (gen)) (:triggers (gen))))))

(deftest a-small-map-has-no-room-for-any-of-it
  (is (= [] (of-places (wg/generate (world/initial-world {:width 40 :height 30}) {:width 40 :height 30 :seed 3})))))

(deftest every-place-is-made-of-things-that-exist
  (doseq [id (defs/ids :place)
          :let [{:keys [scripts crate plants soil wall]} (defs/place id)]]
    (is (every? #(defs/script (:script %)) scripts) (str id))
    (is (every? defs/thing (concat plants (keys (:contents crate)))) (str id))
    (is (every? #(contains? (defs/ids :terrain) %) (remove nil? [soil wall])) (str id))))
