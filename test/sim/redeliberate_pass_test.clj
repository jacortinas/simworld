(ns sim.redeliberate-pass-test
  "The idle-pawn pass shares ONE deliberation context across the pawns due on a
   tick (sim.think/context). These tests pin the two things that sharing must not
   change or lose: every choice matches a pass that rebuilds the context for each
   pawn, and the O(pawns) claims scan runs at most once per tick."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ai          :as ai]
   [sim.entity      :as entity]
   [sim.reservation :as reservation]
   [sim.schedule    :as schedule]
   [sim.simulation  :as simulation]
   [sim.tile        :as tile]
   [sim.world       :as world]
   [sim.zone        :as zone]))

(def ^:private interval (:rare schedule/bands))

(defn- reference-pass
  "The pass with nothing shared: a fresh context for every pawn."
  [world]
  (reduce (fn [w {:keys [id]}]
            (if (schedule/due? (:clock world) interval id)
              (ai/redeliberate w (entity/entity w id))
              w))
          world
          (entity/pawns world)))

(defn- add-pawns
  "Add `n` idle pawns whose ids are all multiples of the rare interval, so they
   all deliberate on the SAME tick and compete for the same targets."
  [world n fields]
  (reduce (fn [w i]
            (entity/add-entity w (merge (entity/make-pawn (str "p" i) [i 0])
                                        {:id (* interval (inc i))}
                                        fields)))
          world (range n)))

(defn- add-all [world entities] (reduce entity/add-entity world entities))

(defn- job-types [world] (frequencies (map (comp :type :job) (entity/pawns world))))

(def ^:private base (world/initial-world {:width 24 :height 24}))

(def ^:private wounded
  "Somebody lying down with a cut to dress."
  {:health [{:def :cut :part :torso :severity 5.0 :tended? false}]
   :job    {:type :sleep :phase :asleep :patient? true :state :in-progress}})

(def ^:private scenarios
  "name -> [world, job type that must be handed out, how many times]. Each has more
   idle pawns than targets, so a pass that missed an earlier pawn's claim differs."
  {:eat   [(-> base
               (add-all [(entity/make-item :food [5 5]) (entity/make-item :food [9 9])])
               (add-pawns 5 {:needs {:food 0.1}}))
           :eat 2]
   :haul  [(-> base
               (zone/add-stockpile [15 15] [18 18])
               (add-all [(entity/make-item :wood [5 5]) (entity/make-item :wood [9 9])])
               (add-pawns 5 {}))
           :haul 2]
   :chop  [(-> base
               (add-all [(assoc (entity/make-tree [6 6]) :chop? true)
                         (assoc (entity/make-tree [8 8]) :chop? true)])
               (add-pawns 5 {}))
           :chop 2]
   :mine  [(-> base
               (update :grid tile/set-tile 7 7 :stone)
               (update :grid tile/set-tile 12 7 :stone)
               (assoc :mine-cells #{[7 7] [12 7]})
               (add-pawns 5 {}))
           :mine 2]
   :roof  [(-> base
               (update :grid tile/set-tile 7 7 :stone) ; the holder that supports the roof
               (assoc :roof-cells #{[8 7] [9 7]})
               (add-pawns 5 {}))
           :build-roof 2]
   :tend  [(-> base
               (add-pawns 5 {})
               (entity/update-entity (* interval 2) merge wounded)
               (entity/update-entity (* interval 4) merge wounded))
           :tend 2]})

(deftest shared-context-matches-a-fresh-context-per-pawn
  (doseq [[scenario [w0 job-type n]] scenarios]
    (testing scenario
      (let [w      (assoc w0 :clock interval)
            shared (simulation/redeliberate-idle-system w nil)
            fresh  (reference-pass w)]
        (is (= n (get (job-types shared) job-type))
            "each target goes to exactly one pawn")
        (is (= (map :job (entity/pawns fresh)) (map :job (entity/pawns shared))))
        ;; true? keeps a failure from printing two whole worlds
        (is (true? (= fresh shared)) "nothing else in the world differs either")))))

(deftest claims-are-scanned-at-most-once-per-tick
  (let [[w0]  (:haul scenarios)
        calls (atom 0)
        scan  reservation/claims]
    (with-redefs [reservation/claims (fn [w] (swap! calls inc) (scan w))]
      (testing "five idle pawns share one scan"
        (simulation/redeliberate-idle-system (assoc w0 :clock interval) nil)
        (is (= 1 @calls)))
      (testing "a tick with nobody due scans nothing"
        (reset! calls 0)
        (simulation/redeliberate-idle-system (assoc w0 :clock (inc interval)) nil)
        (is (zero? @calls))))))
