(ns sim.terms-test
  "The terms of a game: who has the last word on them, that the usual ones change nothing, and that
   every one that can be set is really gone by somewhere."
  (:require
   [clojure.java.io :as io]
   [clojure.set     :as set]
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.job         :as job]
   [sim.mood        :as mood]
   [sim.simulation  :as simulation]
   [sim.terms       :as terms]
   [sim.tick-delta  :as td]
   [sim.tile        :as tile]
   [sim.world       :as world]
   [sim.worldgen    :as worldgen]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- played-by
  "`world` by other terms: a level of difficulty, and rules of the house."
  [world difficulty & [house]]
  (assoc world :terms {:difficulty difficulty :house (or house {})}))

(defn- meadow [] (world/initial-world {:width 20 :height 20 :seed 4}))

;; --- the content -----------------------------------------------------------------

(deftest what-is-set-is-a-term-there-is
  (let [known (defs/ids :term)]
    (doseq [{:keys [id sets]} (terms/levels)] (is (empty? (set/difference (set (keys sets)) known)) id))
    (doseq [{:keys [options]} (terms/rules), {:keys [id sets]} options] (is (empty? (set/difference (set (keys sets)) known)) id))
    (doseq [[id {:keys [bends]}] (defs/all :storyteller), [rule option] bends]
      (is (some #(= option (:id %)) (:options (defs/entry :house-rule rule))) [id rule]))))

(deftest rimworlds-numbers
  (let [row (fn [term] (map #(get (terms/settled {:difficulty (:id %)}) term) (terms/levels)))]
    (is (= [0.1 0.3 0.6 1.0 1.55 2.2]   (row :threats)))
    (is (= [0.1 0.1 0.05 0.0 -0.05 -0.1] (row :mood)))
    (is (= [1.2 1.2 1.0 1.0 0.95 0.8]   (row :harvest) (row :mining)))
    (is (= [1.2 1.2 1.0 1.0 0.95 0.9]   (row :research)))
    (is (= [1.0 1.0 1.0 0.9 0.7 0.4]    (row :mercy)))))

(deftest a-choice-from-a-file-is-made-sound
  (is (= (terms/usual) (terms/sound nil) (terms/sound 7) (terms/sound {:storyteller :nobody :difficulty "x" :house {:skills :gone}})))
  (let [mine (assoc (terms/usual) :difficulty :cruel :house {:skills :never-fade :torches :always})]
    (is (= mine (terms/sound mine) (terms/sound (assoc-in mine [:house :luck] :good))))))

;; --- who has the last word ------------------------------------------------------------

(deftest the-player-has-the-last-word
  (let [loses? (fn [teller option]
                 (let [w (-> (meadow) (assoc-in [:storyteller :def] teller) (played-by :fair (when option {:skills option})))]
                   (with-redefs [defs/storyteller {:soft {:bends {:skills :never-fade}}}]
                     (boolean (seq (:per-day (terms/value w :fading)))))))]
    (is (= [true false] (map #(loses? % nil) [:nobody :soft])) "a storyteller may bend a rule")
    (is (= [true false] (map #(loses? % :as-told) [:nobody :soft])))
    (is (= [true true] (map #(loses? % :fade) [:nobody :soft])) "and the player may bend it back")
    (is (= [false false] (map #(loses? % :never-fade) [:nobody :soft])))))

(deftest who-has-chosen-nothing-has-the-usual
  (is (= {:skills :as-told :torches :unknown} (:house (terms/usual)))
      "what the storyteller may decide is left to them, and all else is as the rule has it")
  (doseq [{:keys [id usual]} (terms/rules)]
    (is (= usual (:id (terms/in-force (terms/usual) id))) id)))

(deftest what-changes-holds-from-then-on
  (let [w (meadow)]
    (is (= [1.0 2.2 1.0] (map #(terms/value (played-by w %) :threats) [:fair :cruel :no-such-level])))
    (is (= [1.0 nil] [(terms/value (dissoc w :terms :storyteller) :threats) (terms/value w :no-such-term)]))))

;; --- where they are gone by -----------------------------------------------------------

(deftest nothing-is-set-that-nobody-goes-by
  (let [asked (set (for [f     (file-seq (io/file "src"))
                         :when (str/ends-with? (str f) ".clj")
                         [_ id] (re-seq #"\(terms/value world (:[a-z-]+)\)" (slurp f))]
                     (keyword (subs id 1))))]
    (is (= (set (defs/ids :term)) (disj asked :id)) "every term is asked for, and there is no other")
    (is (every? asked (mapcat (comp keys :sets) (concat (terms/levels) (mapcat :options (terms/rules))))))))

(defn- after-work
  "What lies about once somebody has done `job`, one tick short of its end, in `world`."
  [world job]
  (let [[w {:keys [id]}] (entity/spawn world (assoc (entity/make-pawn "Ana" [5 5]) :job (assoc job :state :in-progress)))
        w (td/apply-delta w (job/advance-delta w (entity/entity w id)))]
    (reduce + 0 (map :count (entity/items w)))))

(defn- harvested [world crop]
  (let [[w {:keys [id]}] (entity/spawn world (entity/make-flora crop [5 5] 1.0))]
    (after-work w (assoc (job/chop id [5 5]) :phase :chop :unasked? true :chop-progress 1000000))))

(defn- mined [world]
  (after-work (-> world
                  (update :grid tile/set-tile 6 5 :vault-wall)
                  (assoc :mine-cells #{[6 5]} :mine-progress {[6 5] 1000000}))
              (assoc (job/mine [6 5] [5 5]) :phase :mine)))

(defn- mean [xs] (/ (reduce + 0.0 xs) (count xs)))
(defn- near? [a b slack] (< (Math/abs (- (double a) (double b))) (double slack)))

(deftest a-field-gives-by-the-terms
  (let [corn (fn [level] (map #(harvested (played-by (assoc (meadow) :rng-seed %) level) :corn-plant) (range 200)))]
    (is (= #{22} (set (corn :fair))) "what its def says")
    (is (near? 26.4 (mean (corn :gentle)) 0.2))
    (is (near? 17.6 (mean (corn :cruel)) 0.2))))

(deftest rock-gives-by-the-terms
  (let [stone (fn [level] (map #(mined (played-by (assoc (meadow) :rng-seed %) level)) (range 60)))]
    (is (= [#{5} #{6} #{4}] (map (comp set stone) [:fair :gentle :cruel])))))

(deftest spirits-go-by-the-terms
  (let [mood (fn [level pawn] (mood/target (played-by (meadow) level) pawn))
        ana  (entity/make-pawn "Ana" [5 5])
        them (assoc ana :faction :kilners)]
    (is (near? 0.1 (- (mood :gentle ana) (mood :fair ana)) 1e-9))
    (is (near? -0.1 (- (mood :cruel ana) (mood :fair ana)) 1e-9))
    (is (= (mood :cruel them) (mood :gentle them)) "strangers have terms of their own")
    (is (= [["Difficulty" -0.1]] (keep #(when (= "Difficulty" (:label %)) [(:label %) (:offset %)]) (mood/reasons (played-by (meadow) :cruel) ana))))
    (is (not-any? #(= "Difficulty" (:label %)) (mood/reasons (played-by (meadow) :fair) ana)) "nothing is said of nothing")))

(deftest the-bench-goes-by-the-terms
  (let [points (fn [level]
                 (let [[w {bench :id}] (entity/spawn (played-by (meadow) level) (entity/make-built :research-bench [8 8]))
                       w (assoc-in w [:research :current] :carpentry)
                       [w {:keys [id]}] (entity/spawn w (assoc (entity/make-pawn "Ana" [5 5]) :job
                                                                  (assoc (job/research bench [5 5]) :phase :work :state :in-progress)))]
                   (get-in (td/apply-delta w (job/advance-delta w (entity/entity w id))) [:research :points :carpentry])))]
    (is (near? 1.2 (/ (points :gentle) (points :fair)) 1e-9))
    (is (near? 0.9 (/ (points :cruel) (points :fair)) 1e-9))))

(deftest skills-fade-by-the-terms
  (let [master (assoc (entity/make-pawn "Ana" [5 5]) :skills {:mining {:level 20 :passion :none :xp 0.0}})
        after  (fn [option] (let [w (played-by (entity/add-entity (assoc (meadow) :storyteller {:def :nobody}) master) :fair {:skills option})]
                              (get-in (first (entity/pawns (nth (iterate #(simulation/fade-skills-system (update % :clock inc) nil) w) 15000)))
                                      [:skills :mining])))]
    (is (= 19 (:level (after :fade))) "half a day")
    (is (= [20 0.0] ((juxt :level :xp) (after :keep-level)) ((juxt :level :xp) (after :never-fade))))))

(deftest a-map-knows-nothing-of-them
  (let [made (fn [level] (dissoc (worldgen/generate (played-by (world/initial-world {}) level) {:width 60 :height 60 :seed 7}) :terms))]
    (is (= (made :gentle) (made :cruel)))))
