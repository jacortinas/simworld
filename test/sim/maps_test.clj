(ns sim.maps-test
  "One game with many maps: whose every key is, that it does not matter which map is in view, and
   that whoever goes from one to another stays who they are."
  (:require
   [clojure.set      :as set]
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing]]
   [sim.alerts       :as alerts]
   [sim.entity       :as entity]
   [sim.events       :as events]
   [sim.health       :as health]
   [sim.letters      :as letters]
   [sim.log          :as log]
   [sim.maps         :as maps]
   [sim.plug         :as plug]
   [sim.record       :as record]
   [sim.simulation   :as simulation]
   [sim.storyteller  :as storyteller]
   [sim.systems]
   [sim.world        :as world]
   [sim.worldgen     :as worldgen]))

(def ^:private small {:width 48 :height 48 :clearing-radius 6})

(defn- land
  "`world` as a small land of this seed, with three of ours in the middle of it."
  [world seed]
  (world/seed-colony (worldgen/generate world (assoc small :seed seed)) seed [[23 23] [24 23] [25 24]]))

(defn- one [seed] (land (world/initial-world small) seed))

(defn- with-another
  "`world` with one more map, a land of `seed`."
  [world seed]
  (let [game (maps/game-part world)]
    (maps/add world (merge (land (world/another-map world small) seed) (select-keys game [:rng-seed :research])))))

(def ^:private two (delay (with-another (one 5) 6)))

(defn- ticks [world n] (nth (iterate simulation/tick world) n))
(defn- people [world] (map :id (entity/colonists world)))
(defn- cut [part severity] {:def :cut :part part :severity severity :age 0 :tended? false})

;; --- whose is what ----------------------------------------------------------------

(deftest every-key-is-somebodys-and-nobody-elses
  (let [w    (ticks (-> @two
                        (events/enqueue (events/event :incident {:incident :cold-snap}))
                        (events/enqueue (events/event :incident {:incident :visitors})))
                    1300)
        keys-of (fn [w] (set/union (set (keys w)) (set (mapcat keys (vals (:elsewhere w))))))]
    (doseq [k (set/union (keys-of w) (set (map :id (plug/entries :state))) (reduce into #{} (vals maps/of-core)))]
      (is (= 1 (count (maps/owners k)))
          (str k " has to be the game's or a map's: a key of the core stands in sim.maps/of-core, one of a system is plugged in at :state")))
    (testing "and none is on both sides"
      (doseq [m (vals (:elsewhere w)), k (keys m)]
        (is (#{:map :derived} (first (maps/owners k))) (str k))))))

;; --- a tick -----------------------------------------------------------------------

(deftest it-does-not-matter-which-map-is-in-view
  (let [n    900
        shown (fn [w i] (if (zero? (mod (* 7 (long i)) 50)) (maps/view w (inc (rem (quot (long i) 50) 2))) w))
        a    (ticks @two n)
        b    (reduce (fn [w i] (simulation/tick (shown w i))) @two (range n))]
    (is (not= (:map-id b) (:map-id a)) "it was looked at the other one in the end")
    (is (= a (maps/view b (:map-id a))))
    (is (= (+ n (long (:clock @two))) (:clock a) (:clock b)) "the clock goes on by one for all of them")
    (is (every? #(some :steps (entity/colonists (maps/view a %))) [1 2]) "and on both they were about")))

(deftest a-map-without-anybody-stands-still-and-the-others-go-on-as-if-it-were-not-there
  (let [alone (one 5)
        empty (worldgen/generate (world/another-map alone small) (assoc small :seed 6))
        w     (maps/add alone (assoc empty :rng-seed (:rng-seed alone)))
        later (ticks w 700)
        still (get-in later [:elsewhere 2])]
    (is (= (dissoc still :still-since) (get-in w [:elsewhere 2])))
    (is (= (inc (long (:clock w))) (:still-since still)))
    (is (= (dissoc (ticks (assoc alone :next-entity-id (:next-entity-id w) :next-map-id 3) 700) :elsewhere)
           (dissoc later :elsewhere :home-map)))))

(deftest what-keeps-a-map-going
  (let [w     @two
        empty (reduce #(maps/on %1 2 entity/remove-entity %2) w (people (maps/view w 2)))
        live? #(maps/live? (assoc % :home-map 1) 2)]
    (is (live? w) "somebody of ours")
    (is (not (live? empty)))
    (is (live? (maps/on empty 2 assoc-in [:fires [3 3]] 0.5)) "a fire")
    (is (live? (maps/on empty 2 assoc-in [:travelers :parties 1] {:id 1})) "travelers")
    (is (live? (maps/on empty 2 letters/post {:def :sleeper-asks :expires 9000})) "a letter that waits")
    (is (not (live? (letters/post empty {:def :sleeper-asks :expires 9000}))) "but not one from another map")
    (is (maps/live? (assoc empty :home-map 2) 2) "and home always does")))

(deftest the-storyteller-looks-once-and-at-the-map-where-most-of-us-are
  (let [w     (assoc @two :clock 599)
        w'    (simulation/tick w)
        fewer (maps/on w 1 entity/remove-entity (first (people w)))]
    (is (= 1 (maps/home w)) "of equals the first")
    (is (= 2 (maps/home fewer)))
    (is (= 2 (:home-map (simulation/tick fewer))))
    (is (= 6 (count (maps/colonists w'))))
    (testing "and counts all of us, whatever is in view"
      (let [told (fn [w] (get-in (last (letters/letters (storyteller/change w {:storyteller :drunk}))) [:params :said]))]
        (is (= (told w) (told (maps/view w 2))))))))

;; --- going there ------------------------------------------------------------------

(deftest whoever-goes-to-another-map-stays-who-they-are
  (let [w     (ticks @two 400)
        [a b] (people w)
        w     (-> (reduce #(health/apply-damage %1 a {:kind :cut :amount 6.0} %2) w [1 2])
                  (entity/update-entity a assoc :drafted {:since 1})
                  (record/noted {:kind :rescued :who b :to a}))
        w     (let [[w' food] (entity/spawn w (entity/make-item :food (:pos (entity/entity w a)) 5))] (entity/pick-up w' a (:id food) 5))
        held  (:carrying (entity/entity w a))
        was   (entity/entity w a)
        w'    (maps/move w a 2 [20 20])
        is'   (entity/entity (maps/view w' 2) a)
        stays #(dissoc % :pos :job :carrying :move :idle-until :strolled? :drafted)]
    (is (some? held))
    (is (= 2 (maps/where w' a)))
    (is (nil? (entity/entity w' a)))
    (is (= [20 20] (:pos is')))
    (is (= (stays was) (stays is')) "wounds, memories, friends, skills")
    (is (= [nil nil nil] ((juxt :job :carrying :drafted) is')))
    (is (some? (:pos (entity/entity w' held))) "what they carried stays behind")
    (is (= (:record w) (:record w')))
    (is (= (count (maps/colonists w)) (count (maps/colonists w'))))
    (testing "and goes on living there"
      (let [later (ticks w' 300)]
        (is (= 2 (maps/where later a)))
        (is (not= (:needs is') (:needs (entity/entity (maps/view later 2) a))))))
    (testing "nobody goes nowhere"
      (is (= w (maps/move w a 9 [1 1]) (maps/move w a 1 [1 1]) (maps/move w 123456 2 [1 1]))))))

(deftest one-who-is-carried-is-put-down-first
  (let [[a b] (people @two)
        w     (-> @two (entity/update-entity a assoc :carrying b) (entity/update-entity b assoc :carried-by a))
        w'    (maps/move w b 2 [20 20])]
    (is (nil? (:carrying (entity/entity w' a))))
    (is (nil? (:carried-by (entity/entity (maps/view w' 2) b))))))

(deftest a-map-that-does-not-fit-is-not-taken
  (let [w (one 5)]
    (is (thrown-with-msg? Exception #"another game" (maps/add w (assoc (world/another-map w small) :map-id 7))))
    (is (thrown-with-msg? Exception #"given to others"
                          (maps/add (entity/add-entity w (entity/make-item :wood [1 1]))
                                    (entity/add-entity (world/another-map w small) (entity/make-item :wood [1 1])))))))

;; --- what the player hears ----------------------------------------------------------

(deftest a-letter-is-answered-where-it-came-from
  (let [w      (maps/on @two 2 events/handle (events/event :incident {:incident :wanderer-joins}))
        letter (last (letters/letters w))
        w'     (maps/on w (:map letter) storyteller/welcome (:id letter))]
    (is (= 2 (:map letter)))
    (is (= 1 (:map-id w')))
    (is (= [3 4] (map #(count (people (maps/view w' %))) [1 2])))
    (testing "nor does it lapse on another map"
      (let [late (assoc w :clock (:expires letter))]
        (is (letters/by-id (letters/lapse late) (:id letter)))
        (is (nil? (letters/by-id (letters/lapse (maps/view late 2)) (:id letter))))))))

(deftest trouble-elsewhere-says-where
  (let [hurt (fn [w id] (maps/on w (maps/where w id) entity/update-entity id assoc :health [(cut :torso 20.0)]))
        id   (first (people (maps/view @two 2)))
        w    (assoc (hurt @two id) :home-map 1)
        {:keys [label severity] on-map :map} (first (alerts/everywhere w))]
    (is (= [2 :critical] [on-map severity]))
    (is (str/starts-with? label (str (:colony-name (maps/view w 2)) ": ")))
    (is (empty? (filter :map (alerts/everywhere (maps/view w 2)))) "in view it is ours")
    (is (= (alerts/alerts (one 5)) (alerts/everywhere (one 5))))))

(deftest what-goes-on-here-does-not-end-with-what-goes-on-there
  (let [w (-> @two (record/begin {:kind :cold-snap}) (maps/on 2 record/begin {:kind :cold-snap}))
        [here there] [(record/now w [:cold-snap]) (record/now (maps/view w 2) [:cold-snap])]]
    (is (not= here there))
    (is (= 2 (:map (record/by-id w there))))
    (let [w (maps/on w 2 record/over [:cold-snap])]
      (is (= here (record/now w [:cold-snap])))
      (is (nil? (record/now (maps/view w 2) [:cold-snap]))))))
