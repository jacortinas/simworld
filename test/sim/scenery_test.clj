(ns sim.scenery-test
  "The pictures of whole blocks that are used far away show what is there, whatever happened, and
   are not painted again when nothing in them looks different. And the index by blocks holds what
   a look at the whole world finds."
  (:require
   [clojure.test       :refer [deftest is testing]]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.gloom          :as gloom]
   [sim.render.blocks  :as blocks]
   [sim.render.scenery :as scenery]
   [sim.render.zsort   :as zsort]
   [sim.tile           :as tile]
   [sim.world          :as world]
   [sim.worldgen       :as worldgen])
  (:import
   (java.util Random)))

(def ^:private start
  "A small map, half of it under a mountain, with plants in the dark there."
  (delay (let [w (worldgen/generate (world/initial-world {}) {:seed 5 :width 60 :height 52})]
           (update-in w [:roof-grid :cells]
                      (fn [roofs] (reduce #(assoc %1 %2 :thick) roofs (range (* 60 26) (* 60 52))))))))

(defn- pick [^Random rnd xs] (nth xs (.nextInt rnd (count xs))))

(defn- change
  "`world` after one change of any kind that can be seen on the map."
  [world ^Random rnd]
  (let [w    (long (:width (:grid world))) h (long (:height (:grid world)))
        cell [(.nextInt rnd w) (.nextInt rnd h)]
        some-one (fn [kind] (let [ids (vec (get-in world [:kinds kind]))] (when (seq ids) (pick rnd ids))))]
    (case (.nextInt rnd 12)
      0 (entity/add-entity world (entity/make-item (pick rnd [:wood :stone :berries]) cell (inc (.nextInt rnd 75))))
      1 (if-let [id (some-one :item)] (entity/remove-entity world id) world)
      2 (if-let [id (some-one :item)] (entity/update-entity world id assoc :pos cell) world)
      3 (if-let [id (some-one :item)] (entity/update-entity world id assoc :pos nil) world)
      4 (entity/add-entity world (assoc (entity/make-tree cell) :growth (.nextDouble rnd)))
      5 (if-let [id (some-one :tree)] (entity/remove-entity world id) world)
      6 (if-let [id (some-one :tree)] (entity/update-entity world id assoc :growth (.nextDouble rnd)) world)
      ;; close together, so that walls join, and over the corner of four blocks
      7 (entity/add-entity world (entity/make-built (pick rnd [:wall :wall :wall :wood-wall :door :bed :campfire :old-crate :research-bench])
                                                    [(+ 30 (.nextInt rnd 4)) (+ 14 (.nextInt rnd 4))]))
      8 (if-let [id (some-one :building)] (entity/remove-entity world id) world)
      9 (if-let [id (some-one :building)] (entity/update-entity world id assoc :opened? (.nextBoolean rnd)) world)
      ;; rock dug, and a mountain put over some place: it goes dark there, or light
      10 (let [stone (filterv #(= :stone (nth (:tiles (:grid world)) %)) (range (* w h)))]
           (if (seq stone) (let [i (long (pick rnd stone))] (update world :grid tile/set-tile (rem i w) (quot i w) :rough-stone)) world))
      11 (let [[x y] (:pos (entity/entity world (some-one :tree)))]
           (update-in world [:gloom :seen] (fnil conj #{}) (+ (long x) (* w (long y))))))))

(defn- all-blocks [world] (range (count (:blocks (blocks/of world)))))

(defn- anew [world]
  (mapv #(scenery/picture world (blocks/of world) %) (all-blocks world)))

(defn- paint
  "`plan` and the `pictures` of all blocks, after up to `most` of those due were painted."
  [[plan pictures] world most]
  (reduce (fn [[plan pictures] n]
            (let [things (scenery/in-block world (:index plan) n)]
              [(scenery/painted plan world n things)
               (assoc pictures n (scenery/picture world (:index plan) n))]))
          [plan pictures]
          (take most (scenery/next-ones plan [0 0 20 20]))))

(defn- wrong-after
  "How many of the pictures are wrong after `rounds` of some changes and some painting each, and all
   that was still due at the end."
  [seed rounds]
  (let [rnd (Random. seed)]
    (loop [r 0 world @start kept [nil (vec (repeat 1000 []))]]
      (let [[plan pictures] (update kept 0 scenery/caught-up world :art)]
        (if (< r (long rounds))
          (recur (inc r)
                 (nth (iterate #(change % rnd) world) (.nextInt rnd 12))
                 (paint [plan pictures] world (.nextInt rnd 30)))
          (let [[_ pictures] (paint [plan pictures] world 1000)]
            (count (remove true? (map = (anew world) pictures)))))))))

(deftest the-pictures-hold-whatever-happens
  (doseq [seed (range 6)]
    (is (zero? (long (wrong-after seed 40))) (str "seed " seed))))

(defn- blind-to
  "scenery/caught-up, made to think that `k` of the plan is as it was: a planted fault."
  [k now]
  (let [caught-up scenery/caught-up]
    (fn [plan world art] (caught-up (some-> plan (assoc k (now world))) world art))))

(deftest a-fault-would-be-found
  (testing "a crown forgotten in the block above"
    (with-redefs [scenery/caught-up (let [caught-up scenery/caught-up]
                                      (fn [plan world art]
                                        (with-redefs [scenery/reaches (fn [index e] [(blocks/index-at index (:pos e))])]
                                          (caught-up plan world art))))]
      (is (some pos? (map #(wrong-after % 40) (range 3))))))
  (testing "what comes to light in the dark"
    (with-redefs [scenery/caught-up (blind-to :light (fn [w] [(gloom/levels w) (get-in w [:gloom :seen])]))]
      (is (some pos? (map #(wrong-after % 40) (range 3)))))))

(deftest nothing-is-painted-for-nothing
  (let [w       @start
        [plan]  (paint [(scenery/caught-up nil w :art) (vec (repeat 1000 []))] w 1000)
        due     #(:due (scenery/caught-up plan % :art))
        tree    (first (remove #(gloom/out-of-sight? w %) (entity/trees w)))
        grown   (entity/update-entity w (:id tree) update :growth #(+ (double (or % 0.5)) 1e-5))]
    (is (empty? (:due plan)))
    (is (empty? (due w)))
    (is (empty? (due grown)) "it grew, and by less than a pixel")
    (is (seq (due (entity/update-entity w (:id tree) assoc :growth 0.01))) "and that would show")
    (is (empty? (due (entity/add-entity w (entity/make-pawn "Ana" [20 20])))) "people are in no picture")
    (is (= 1 (count (due (entity/add-entity w (entity/make-item :wood [5 5] 3))))) "one stack, one block")
    (is (seq (due (assoc w :entities {} :kinds (entity/empty-kinds)))) "another world")
    (is (= (count (all-blocks w)) (count (:due (scenery/caught-up plan w :other-art)))) "new art, all anew")))

(deftest a-wall-is-painted-again-when-one-joins-it-from-the-next-block
  (let [w     (reduce entity/add-entity (world/initial-world {:width 40 :height 40}) [(entity/make-built :wall [15 5])])
        plan  (first (paint [(scenery/caught-up nil w :art) (vec (repeat 1000 []))] w 1000))
        after (entity/add-entity w (entity/make-built :wall [16 5]))
        other (entity/add-entity w (entity/make-built :wall [18 5]))]
    (is (= #{0 1} (:due (scenery/caught-up plan after :art))))
    (is (= #{1} (:due (scenery/caught-up plan other :art))) "but not for one that does not touch it")))

(deftest those-in-sight-come-first-and-only-they-have-to-be-ready
  (let [w    @start
        plan (scenery/caught-up nil w :art)
        view [20 20 30 30]
        [a]  (paint [plan (vec (repeat 1000 []))] w 0)
        in   (set (blocks/numbers (:index plan) view))]
    (is (= in (set (take (count in) (scenery/next-ones plan view)))))
    (is (not (scenery/ready? a view)))
    (is (scenery/ready? (reduce (fn [p n] (scenery/painted p w n (scenery/in-block w (:index p) n))) plan in) view))))

(deftest what-is-in-the-pictures-and-what-is-drawn-one-by-one-is-all-there-is
  (let [rnd  (Random. 3)
        w    (nth (iterate #(change % rnd) @start) 200)
        all  [0 0 59 51]
        ids  #(set (map :id %))]
    (is (= (ids (zsort/standing-entities w all))
           (into (ids (zsort/standing-entities w all scenery/still?)) (ids (zsort/standing-entities w all (complement scenery/still?))))))
    (is (empty? (filter (ids (zsort/standing-entities w all (complement scenery/still?))) (ids (zsort/standing-entities w all scenery/still?)))))
    (testing "the blocks hold the world"
      (is (= (ids (filter :pos (concat (entity/items w) (entity/trees w) (entity/buildings w))))
             (ids (mapcat #(blocks/everywhere (blocks/of w) % any?) [:goods :dead :upright :trees :buildings])))))))

(deftest goods-stay-in-their-cell
  (doseq [id (defs/ids :thing) :let [d (defs/thing id)] :when (and (= :item (:kind d)) (:graphic d) (not (:standing? d)))]
    (let [[w h] (:draw-size (defs/graphic (:graphic d)) [1 1]) [ox oy] (:draw-offset (defs/graphic (:graphic d)) [0 0])]
      (is (and (<= 0 ox (+ ox w) 1) (<= 0 oy (+ oy h) 1)) (str id " is only looked for in the block of its own cell")))))
