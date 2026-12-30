(ns torches.torches-test
  "Who lights a torch, when, and what the dark does to those who cannot."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.actions    :as actions]
   [sim.alerts     :as alerts]
   [sim.command    :as command]
   [sim.curve      :as curve]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.fog        :as fog]
   [sim.gloom      :as gloom]
   [sim.job        :as job]
   [sim.light      :as light]
   [sim.mood       :as mood]
   [sim.plug       :as plug]
   [sim.roof       :as roof]
   [sim.simulation :as simulation]
   [sim.stats      :as stats]
   [sim.tile       :as tile]
   [torches.torches    :as torches]
   [sim.world      :as world]))

(def ^:private midnight 22500)

(defn- by-the-rule [w rule] (assoc-in w [:terms :house :torches] rule))

(defn- night
  "Everybody lights a torch in the dark, by the rule of the house."
  [& entities]
  (reduce entity/add-entity (by-the-rule (assoc (world/initial-world {:width 30 :height 30}) :clock midnight) :always) entities))

(defn- pass
  "`n` ticks go by, in which nobody does anything but see to their torch."
  [w n]
  (nth (iterate #(torches/torch-system (update % :clock inc) nil) w) n))

(defn- ana [w] (first (filter #(= "Ana" (:name %)) (entity/pawns w))))

(deftest a-torch-is-lit-in-the-dark-and-put-out-in-the-light
  (let [w (pass (night (entity/make-pawn "Ana" [5 5])) 20)]
    (is (torches/holds-torch? (ana w)))
    (is (not (light/dark? w [7 5])) "it lights those round about too")
    (is (not (torches/holds-torch? (ana (pass (assoc w :clock 7500) 20)))) "nobody needs one by day"))
  (testing "not beside a fire, nor does one flicker on and off at the edge of its light"
    (let [w (pass (night (entity/make-pawn "Ana" [5 5]) (entity/make-built :campfire [6 5])) 20)]
      (is (not (torches/holds-torch? (ana w)))))))

;; --- who lights one, and when --------------------------------------------------

(defn- hill
  "Rock under a mountain from column 10 on, with a tunnel along row 10 up to column 26, by night. Nobody
   has been in there."
  [& entities]
  (let [rock (reduce (fn [w [x y]] (-> w (update :grid tile/set-tile x y :stone) (update :roof-grid roof/set-roof x y :thick)))
                     (assoc (world/initial-world {:width 30 :height 20}) :clock midnight)
                     (for [x (range 10 30) y (range 20)] [x y]))]
    (reduce entity/add-entity
            (reduce (fn [w x] (update w :grid tile/set-tile x 10 :rough-stone)) rock (range 10 27))
            entities)))

(defn- all-known [w] (assoc-in w [:gloom :seen] (set (range (count (:tiles (:grid w)))))))

(defn- sent
  "`w` with Ana on their way to `cell`."
  [w cell]
  (job/assign w (:id (ana w)) (merge (job/go-to cell) job/forced-by-player)))

(defn- live
  "The worlds of `n` ticks of the whole game, without hunger or tiredness."
  [w n]
  (take (inc n) (iterate #(simulation/tick (entity/update-entity % (:id (ana %)) assoc :needs {:food 1.0 :rest 1.0 :recreation 1.0})) w)))

(defn- changes
  "Whether Ana holds a torch, each time that is different: (false true false)."
  [worlds]
  (map first (partition-by identity (map (comp boolean torches/holds-torch? ana) worlds))))

(deftest into-the-unknown-they-take-a-torch
  (let [w (hill (entity/make-pawn "Ana" [5 10]))]
    (testing "sent into a cave that nobody knows they light one, once, and put it out when all is known"
      (let [worlds (live (sent w [26 10]) 1500)
            lit    (first (filter (comp torches/holds-torch? ana) worlds))]
        (is (= [false true false] (changes worlds)) "it does not flicker")
        (is (some #(= [26 10] (:pos (ana %))) worlds))
        (is (light/dark? w (:pos (ana lit))))
        (is (not-any? #(gloom/hidden? (last worlds) [% 10]) (range 10 27)))))
    (testing "by day not before they are inside"
      (let [worlds (live (sent (assoc w :clock 7500) [26 10]) 1000)]
        (is (= [false true false] (changes worlds)))
        (is (<= 10 (first (:pos (ana (first (filter (comp torches/holds-torch? ana) worlds)))))))))
    (testing "on ground that is known they go without, by night and by day"
      (is (= [false] (changes (live (sent (all-known w) [26 10]) 1000))))
      (is (= [false] (changes (live (sent (all-known (assoc w :clock 7500)) [26 10]) 1000))))
      (is (= [false] (changes (live (sent w [2 2]) 300)))))))

(deftest rock-is-no-reason-for-a-torch
  (let [w  (all-known (hill (entity/make-pawn "Ana" [24 10])))
        w  (reduce #(update-in %1 [:gloom :seen] disj (tile/idx 30 (first %2) (second %2))) w (for [x (range 28 30) y (range 20)] [x y]))
        w  (assoc w :mine-cells #{[27 10] [28 10]})
        ws (live w 4000)]
    (is (= :rough-stone (tile/tile-at (:grid (last ws)) 27 10)) "it was dug")
    (is (= [false] (changes ws)))))

(deftest the-house-says-who-lights-one
  (let [w    (hill (entity/make-pawn "Ana" [5 10]) (assoc (entity/make-pawn "Mo" [3 3]) :faction :someone))
        held (fn [w] (set (map :name (filter torches/holds-torch? (entity/pawns w)))))
        by   (fn [w rule] (held (pass (by-the-rule w rule) 20)))]
    (is (= #{"Mo"} (by w :unknown) (by w :never)) "strangers carry theirs, whatever the house says")
    (is (= #{"Ana" "Mo"} (by w :always)))
    (is (= #{"Mo"} (held (pass w 20))) "and nobody has to choose: into the unknown it is")
    (testing "also from the middle of a game on"
      (let [lit (first (filter (comp torches/holds-torch? ana) (live (sent w [26 10]) 1500)))]
        (is (= #{"Mo"} (by lit :never)))
        (is (= #{"Ana" "Mo"} (by lit :unknown)))
        (is (= #{"Ana" "Mo"} (by (pass (by-the-rule lit :never) 20) :always)))))
    (is (= [false] (changes (live (sent (by-the-rule w :never) [26 10]) 1000))) "then they feel their way, and find out all the same")))

(deftest they-can-be-told-to-carry-one
  (let [w     (by-the-rule (night (entity/make-pawn "Ana" [5 5]) (entity/make-pawn "Bo" [20 20])) :never)
        id    (:id (ana w))
        press (fn [w] (actions/act w :torch [id]))
        on?   (fn [w] (boolean (:on? (some #(when (= :torch (:id %)) %) (actions/row w [id])))))
        held? (comp torches/holds-torch? ana)
        lit   (pass (press w) 20)]
    (is (= [false true] (map on? [w (press w)])))
    (is (held? lit) "also where the house says never")
    (is (= 1 (count (filter torches/holds-torch? (entity/pawns lit)))) "and nobody else")
    (testing "by day it is out, and lit again when it gets dark"
      (let [day (pass (assoc lit :clock 7500) 20)]
        (is (not (held? day)))
        (is (on? day))
        (is (held? (pass (assoc day :clock midnight) 20)))))
    (testing "pressed again it goes out"
      (is (not (held? (pass (press lit) 20))))
      (is (not (on? (press lit)))))
    (testing "it is forgotten in their sleep"
      (let [woken (-> lit (entity/update-entity id assoc :job {:type :sleep :phase :asleep}) (pass 20)
                      (entity/update-entity id assoc :job nil) (pass 20))]
        (is (not (on? woken)))
        (is (not (held? woken)))))
    (testing "one that burns by the rule of the house can be put out, until it has been light about them"
      (let [out (pass (press (pass (by-the-rule w :always) 20)) 200)]
        (is (not (held? out)))
        (is (held? (-> (assoc out :clock 7500) (pass 20) (assoc :clock midnight) (pass 20))))))
    (testing "not without a hand to hold it"
      (let [hurt (entity/update-entity w id assoc :health (for [hand [:left-arm :right-arm]] {:def :missing :part hand :severity 30.0 :age 0 :tended? true}))]
        (is (= "Has no hand that could hold one." (:cannot (some #(when (= :torch (:id %)) %) (actions/row hurt [id])))))))))

(defn- at-work
  "The torch of Ana after `n` ticks at the bench, or at what `job` says, in a room that is dark but for `lamps`."
  [n job & lamps]
  (let [w (apply night (assoc (entity/make-pawn "Ana" [5 5]) :job (merge {:type :research :phase :work} job)) lamps)
        w (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (for [x (range 12) y (range 12)] [x y]))]
    (pass (by-the-rule w :unknown) n)))

(defn- advised [w] (torches/lamp-advice w (entity/colonists w)))

(deftest a-lamp-is-advised-where-much-work-is-done-in-the-dark
  (let [w (at-work 9000 {})]
    (is (nil? (advised (at-work 3000 {}))) "not for an hour or two of it")
    (is (= [(:id (ana w))] (:pawn-ids (advised w))))
    (is (nil? (advised (at-work 9000 {} (entity/make-built :torch [6 6])))) "there is one")
    (is (nil? (advised (at-work 9000 {:phase :go-to-bench}))) "on the way they are not at work")
    (is (nil? (advised (at-work 9000 {:type :sow :phase :sow :crop :cellar-cap}))) "it would stop the mushrooms")
    (is (some? (advised (at-work 9000 {:type :mine :phase :mine}))))
    (is (nil? (advised (pass (entity/add-entity w (entity/make-built :torch [6 6])) 4000))) "it is gone some hours after the lamp is there")
    (is (nil? (advised (pass (entity/update-entity w (:id (ana w)) dissoc :job) 15000))) "or when they have other things to do")
    (is (some #(= :lamp (:id %)) (alerts/alerts w)))))

(deftest it-takes-a-hand
  (let [free (pass (night (entity/make-pawn "Ana" [5 5])) 20)
        full (entity/update-entity free (:id (ana free)) assoc :carrying 99)]
    (is (not (torches/holds-torch? (ana full))) "whoever carries something has none left")
    (is (light/dark? full [5 5]))
    (testing "so they go slower, and whoever works with a torch is slower than by a lamp"
      (is (< (stats/stat-now full (ana full) :move-speed) (stats/stat-now free (ana free) :move-speed)))
      (is (= 0.9 (/ (double (stats/stat-now free (ana free) :work-speed-global))
                    (double (stats/stat (ana free) :work-speed-global))))))))

(deftest who-goes-down-drops-the-torch-they-held
  (let [fell (fn [torch more]
               (let [w (entity/add-entity (night (entity/make-built :bed [14 8])) (merge (entity/make-pawn "Bo" [5 5]) {:torch torch} more))]
                 (some #(some (comp #{:torch-fell} :type) (:events %))
                       (reductions (fn [w _] (torches/torch-system (update w :clock inc) nil)) w (range 40)))))
        down {:health [{:def :cut :part :left-leg :severity 28.0 :age 0 :tended? true} {:def :cut :part :right-leg :severity 28.0 :age 0 :tended? true}]}]
    (is (fell {:lit? true :held? true :lit-until 0} down))
    (is (not (fell {:lit? true :held? false :lit-until 0} down)) "one who slept, or had their hands full, held none")
    (is (not (fell {:lit? true :held? true :lit-until 0} {})))))

(defn- by-the-light
  "What the dark leaves of the speed of somebody at `pos`, going by all the lights there are."
  [w pos]
  (curve/at [[0.0 0.8] [light/dark-below 1.0]] (light/glow-at w pos)))

(deftest the-lights-are-not-asked-where-they-cannot-matter
  (let [factor  (:factor (plug/entry :stat :darkness))
        burning {:lit? true :lit-until 0}
        cells   (for [x (range 1 30 4) y [5 6 15]] [x y])
        people  (for [[x y :as c] cells]
                  (cond-> (entity/make-pawn "Ana" c)
                    (even? (quot x 4)) (assoc :torch burning)
                    (= 15 y)           (assoc :carrying 99)))      ; no hand for it
        w       (reduce entity/add-entity (night (entity/make-built :campfire [14 8])) people)
        w       (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (for [x (range 10 30) y (range 30)] [x y]))]
    (doseq [clock (range 0 30000 500)
            :let  [w (assoc w :clock clock)]
            pawn  (entity/pawns w)]
      (is (= (by-the-light w (:pos pawn)) (factor w pawn)) [clock (:pos pawn)])
      (when (torches/holds-torch? pawn)
        (is (<= light/dark-below (light/glow-at w (:pos pawn))))))
    (testing "by day under the open sky, and with a torch, nobody looks at a lamp"
      (let [asked (atom 0) glow-at light/glow-at]
        (with-redefs [light/glow-at (fn ^double [w c] (swap! asked inc) (glow-at w c))]
          (doseq [p (entity/pawns w) :when (torches/holds-torch? p)] (factor w p))
          (doseq [p (entity/pawns w) :when (< (first (:pos p)) 10)] (factor (assoc w :clock 7500) p))
          (is (zero? @asked))
          (doseq [p (entity/pawns w) :when (not (torches/holds-torch? p))] (factor w p))
          (is (pos? @asked)))))
    (testing "somebody shut in where nobody has seen the land is in the dark, torch or no torch"
      (let [w    (update w :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y (if (= [1 5] [x y]) :gravel :stone)))
                                                 g (for [x (range 4) y (range 3 8)] [x y]))))
            pawn (first (filter #(= [1 5] (:pos %)) (entity/pawns w)))]
        (is (torches/holds-torch? pawn))
        (is (fog/fogged? (:grid w) 1 5))
        (is (= 0.8 (by-the-light w [1 5]) (factor w pawn)))))))

(deftest nobody-likes-the-dark
  (let [w     (pass (night (assoc (entity/make-pawn "Ana" [5 5]) :carrying 99)) 200)
        minds? (fn [w] (some #(= :darkness (:id %)) (mood/active-thoughts w (ana w))))]
    (is (minds? w))
    (is (not (minds? (pass (night (assoc (entity/make-pawn "Ana" [5 5]) :carrying 99)) 60))) "not at once")
    (is (not (minds? (pass (night (entity/make-pawn "Ana" [5 5])) 200))) "nor with a torch")
    (is (not (minds? (pass (assoc w :clock 7500) 20))) "nor in daylight")))

(deftest the-torches-are-worked-out-again-only-for-who-changed
  (let [held   (fn [w] (set (keep #(when (torches/holds-torch? %) [(:id %) (:pos %)]) (entity/pawns w))))
        shown  (fn [w] (set (map (juxt :carrier :pos) (filter :carrier (light/lights w)))))
        w      (pass (night (entity/make-pawn "Ana" [5 5]) (entity/make-pawn "Bea" [20 20])) 20)
        bea    (first (remove #(= "Ana" (:name %)) (entity/pawns w)))
        moved  (entity/update-entity w (:id (ana w)) assoc :pos [6 5])
        full   (entity/update-entity moved (:id bea) assoc :carrying 99)
        gone   (entity/remove-entity full (:id (ana w)))
        joined (entity/add-entity gone (entity/make-pawn "Cid" [10 10]))]
    (is (= 2 (count (held w))))
    (doseq [w [w moved full gone joined moved w]]
      (is (= (held w) (shown w))))
    (testing "and a world in which no light changed has the very same lights"
      (is (identical? (light/lights w) (light/lights (assoc w :clock (inc midnight))))))))

(deftest a-torch-that-stands-can-be-built-from-the-start
  (is (command/can-place? (night) :torch [5 5]))
  (is (= 20 (:wood (:cost (defs/thing :torch))))))

(deftest the-same-game-twice
  (let [w    (sent (hill (entity/make-pawn "Ana" [5 10]) (entity/make-pawn "Bo" [4 4])) [26 10])
        play (fn [] (last (live w 600)))]
    (is (= (play) (play)))))
