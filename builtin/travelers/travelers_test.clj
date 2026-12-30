(ns travelers.travelers-test
  "People from elsewhere, from the edge of the map and back to it, and whatever can go wrong
   on the way."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [research.research :as research]
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.log         :as log]
   [sim.party       :as party]
   [sim.pathgrid    :as pathgrid]
   [sim.plug        :as plug]
   [sim.rest        :as rest]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.systems     :as systems]
   [sim.think       :as think]
   [sim.tile        :as tile]
   [travelers.travelers]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- a small colony on a meadow --------------------------------------------

(def ^:private size 50)
(def ^:private morning (calendar/tick-of 1 8))

(defn- ours
  "Somebody of ours at `pos`, who will want nothing for a day."
  [name pos]
  (assoc (entity/make-pawn name pos) :needs {:food 1.0 :rest 1.0}))

(defn- meadow
  "Two of ours, and a wall that they have built, in the middle of a meadow."
  ([] (meadow 11))
  ([seed]
   (-> (world/initial-world {:width size :height size :seed seed})
       (assoc :clock morning :storyteller {:def :nobody})
       (entity/add-entity (ours "Ana" [24 26]))
       (entity/add-entity (ours "Bo" [26 26]))
       (entity/add-entity (entity/make-built :wall [25 25])))))

(defn- with-fire [w pos] (entity/spawn w (entity/make-built :campfire pos)))

(defn- happen
  "`w` with `incident` heard of in the next tick."
  [w incident]
  (simulation/tick (events/enqueue w (events/event :incident {:incident incident}))))

(defn- run-until [w limit pred]
  (first (filter pred (take limit (iterate simulation/tick w)))))

(defn- parties [w] (get-in w [:travelers :parties]))
(defn- the-party [w] (val (first (parties w))))
(defn- strangers [w] (remove entity/ours? (entity/pawns w)))
(defn- stage? [s] (fn [w] (= s (:stage (some-> (first (parties w)) val)))))
(defn- letter-defs [w] (set (map :def (letters/letters w))))

(defn- griefs
  "What a death has left in the minds of ours."
  [w]
  (set (filter #{:colonist-died :witnessed-death} (map :def (mapcat :thoughts (entity/colonists w))))))

(defn- set-party [w & kvs]
  (apply update-in w [:travelers :parties (key (first (parties w)))] assoc kvs))

(defn- visit
  "Visitors who have just settled down in `w`."
  [w]
  (run-until (happen w :visitors) 8000 (stage? :staying)))

(defn- over [w] (set-party w :until (:clock w)))   ; it is time to go

(defn- rock [w cells] (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :stone)) w cells))

(defn- ring
  "The cells of a square `r` cells around [x y]."
  [[x y] r]
  (for [dx (range (- r) (inc r)) dy (range (- r) (inc r))
        :when (= r (max (abs dx) (abs dy)))]
    [(+ x dx) (+ y dy)]))

(defn- on-the-way
  "Every world from `w` on until everybody from elsewhere is gone, but at most `limit`."
  [w limit]
  (let [[here gone] (split-with (comp seq strangers) (take limit (iterate simulation/tick w)))]
    (concat here (take 1 gone))))

;; --- who comes ---------------------------------------------------------------

(deftest the-peoples-can-be-told-apart
  (let [peoples (filter (comp :peaceful? val) (defs/all :faction))]
    (is (<= 2 (count peoples)))
    (is (apply distinct? (map (comp :dress val) peoples)))
    (is (apply distinct? (map (comp (juxt :coat :coat-color) :dress val) peoples)) "from afar")
    (doseq [[id {:keys [plural about goods stories]}] peoples]
      (is (and plural about (seq goods) (seq stories)) id))))

(deftest what-is-said-has-no-holes-in-it
  (let [w (meadow)
        [w-fire _] (with-fire w [22 28])
        said (fn [w] (map letters/body (letters/letters w)))]
    (doseq [text (concat (said (happen w :travelers-pass)) (said (happen w :visitors)) (said (happen w-fire :visitors))
                         (:tales (defs/incident :visitors)))]
      (is (not (re-find #"\{(?!teller|people|name|node)" text)) text))
    (is (not-any? #(str/includes? % "{") (mapcat said [(happen w :travelers-pass) (happen w :visitors) (happen w-fire :visitors)])))
    (is (contains? (letter-defs (happen w :visitors)) :visitors))
    (is (contains? (letter-defs (happen w-fire :visitors)) :visitors-to-the-fire))))

(deftest a-tale-says-who-told-whom-about-what
  (doseq [tale (:tales (defs/incident :visitors)), word ["{teller}" "{people}" "{name}" "{node}"]]
    (is (str/includes? tale word))))

(deftest all-the-peoples-come-by
  (is (= (set (keep (fn [[id p]] (when (:peaceful? p) id)) (defs/all :faction)))
         (set (map (comp :faction the-party #(happen (meadow %) :visitors)) (range 20))))))

;; --- passing through ---------------------------------------------------------

(deftest travelers-cross-the-map-together-and-are-gone
  (doseq [seed [1 2 3]]
    (let [w      (happen (meadow seed) :travelers-pass)
          n      (count (strangers w))
          at     (mapv :pos (strangers w))
          way    (vec (on-the-way w 8000))
          before (filter #(= n (count (strangers %))) way)
          spread (fn [w] (apply max (for [a (strangers w) b (strangers w)] (party/distance (:pos a) (:pos b)))))
          end    (peek way)
          out    (:out (the-party w))]
      (is (<= 2 n 4))
      (is (contains? (letter-defs w) :travelers-pass))
      (is (not-any? :pauses? (map (comp defs/letter :def) (letters/letters w))) "the game goes on")
      (is (every? (fn [[x y]] (or (#{0 (dec size)} x) (#{0 (dec size)} y) (<= (party/distance (first at) [x y]) 3.0))) at))
      (is (<= (dec size) (party/distance (first at) out)) "to the other side of the map")
      (is (every? #(<= (spread %) 16.0) (take-nth 100 before)) "together")
      (is (every? #(= :walk (:urgency (:job %) :walk)) (mapcat strangers (take-nth 50 before))) "at a walk")
      (is (empty? (strangers end)))
      (testing "without a trace"
        (let [end (run-until end 300 #(empty? (parties %)))]
          (is (some? end))
          (is (empty? (entity/items end)))
          (is (= (count (entity/pawns end)) 2))
          (is (not (contains? (letter-defs end) :travelers-pass)) "the notice goes when they do")
          (is (not-any? #(= :health/died (:type %)) (:log end))))))))

(deftest they-all-take-the-same-way-around
  ;; a ridge across the whole map with a gap at either end: from the middle it is as far to the
  ;; one as to the other
  (let [w      (rock (meadow) (for [x (range 2 (- size 2)) y [12 13 14]] [x y]))
        w      (happen w :travelers-pass)
        id     (key (first (parties w)))
        spot   [25 (dec size)]
        w      (reduce (fn [w [{:keys [id]} x]] (entity/update-entity w id assoc :pos [x 0] :job nil :move nil))
                       w (map vector (strangers w) [24 25 23 26]))
        w      (update-in w [:travelers :parties id] assoc :spot spot :out spot
                          :way (party/way w (first (strangers w)) spot))
        n      (count (strangers w))
        spread (fn [w] (apply max (for [a (strangers w) b (strangers w)] (party/distance (:pos a) (:pos b)))))
        way    (take-while #(= n (count (strangers %))) (on-the-way w 8000))]
    (is (< 1000 (count way)))
    (is (every? #(<= (spread %) 16.0) (take-nth 50 way)))))

(deftest a-shut-way-is-walked-around
  (let [w     (happen (meadow) :visitors)
        stop  (first (:way (the-party w)))
        w     (rock w (ring stop 2))
        there (run-until w 9000 (stage? :staying))]
    (is (some? there))
    (is (= (:spot (the-party w)) (:spot (the-party there))) "to where they were going all the same")))

(deftest a-fire-across-their-way-keeps-them-where-they-are
  ;; the walls are open, so somebody can be asked to come, and yet nobody goes through a fire
  (let [round (mapcat #(ring [22 28] %) [4 5 6])        ; deep, as the one or other goes out for a tick
        lit   (fn [w] (assoc w :fires (zipmap round (repeat 1.0))))]
    (doseq [seed [1 2 3 4]]
      (let [w     (-> (first (with-fire (meadow seed) [22 28])) lit (happen :visitors))
            from  (:pos (first (strangers w)))
            waits (vec (take 1500 (iterate (comp simulation/tick lit) w)))]
        (is (nil? (:way (the-party w))))
        (is (< (apply max (for [w (take-nth 20 waits), who (strangers w)] (party/distance from (:pos who)))) 15.0)
            "they stay where they came in")
        (testing "and leave again when it goes on for too long"
          (is (= :leaving (:stage (the-party (nth (iterate (comp simulation/tick lit) (set-party (peek waits) :until 0)) 101))))))
        (testing "but come as soon as it is out"
          (is (some? (run-until (dissoc (peek waits) :fires) 9000 (stage? :staying)))))))))

(deftest with-no-way-through-nobody-comes
  (let [room? (fn [w incident] (boolean ((:room? (plug/entry :incident incident)) w)))
        w     (meadow)
        shut  (rock w (ring [25 25] 9))]
    (is (room? w :travelers-pass))
    (is (not (room? shut :travelers-pass)) "nobody could get to where we would see them")
    (is (not (room? shut :visitors)))
    (is (empty? (parties (happen shut :travelers-pass))) "and if they are sent all the same, nothing happens")
    (is (empty? (parties (happen shut :visitors))))
    (testing "a map that is open on one side only: out again further along, if that is far enough"
      (let [one-side (rock w (concat (for [x (range size)] [x 0]) (for [x (range size)] [x (dec size)])
                                     (for [y (range size)] [(dec size) y])))
            w'       (happen one-side :travelers-pass)
            from     (:pos (first (strangers w')))
            out      (:out (the-party w'))]
        (is (= 0 (first out)))
        (is (<= 30.0 (party/distance from out)))
        (testing "and nobody at all when it is not"
          (let [narrow (rock one-side (for [y (range size) :when (not (<= 20 y 45))] [0 y]))]
            (is (seq (party/ways-in narrow)))
            (is (not (room? narrow :travelers-pass)))
            (is (room? narrow :visitors) "visitors go out as they came in")))))))

(deftest nobody-sets-out-in-the-cold
  (let [cold  (assoc (meadow) :active-incidents [{:def :cold-snap :since 0 :until 999999}])
        room? (fn [incident] (boolean ((:room? (plug/entry :incident incident)) cold)))]
    (is (not (room? :travelers-pass)))
    (is (not (room? :visitors)))))

;; --- a visit -----------------------------------------------------------------

(deftest without-a-fire-visitors-stay-outside
  (doseq [seed [1 2 3 4]]
    (let [w    (visit (meadow seed))
          spot (:spot (the-party w))]
      (is (nil? (:fire (the-party w))))
      (is (<= 8.0 (party/distance spot [25 25]) 14.0) "near what we built, but not on top of it")
      (is (<= 4000 (- (:until (the-party w)) (:clock w)) 11000))
      (is (every? #(<= (party/distance spot (:pos %)) 11.0)
                  (mapcat strangers (take-nth 100 (take 3000 (iterate simulation/tick w)))))
          "and there they stay"))))

(deftest they-do-not-stand-in-the-middle-of-the-colony
  (doseq [seed (range 1 7)]
    (let [w (reduce #(entity/add-entity %1 (entity/make-built :wall %2)) (meadow seed)
                    (for [x (range 15 36 5) y (range 15 36 5) :when (not= [25 25] [x y])] [x y]))
          spot (:spot (the-party (happen w :visitors)))]
      (is (every? #(<= 6.0 (party/distance spot (:pos %))) (entity/buildings w)) spot))))

(deftest visitors-sit-down-at-the-fire
  (let [[w fire] (with-fire (meadow) [22 28])
        w        (visit w)
        later    (take-nth 20 (take 4000 (iterate simulation/tick (nth (iterate simulation/tick w) 600))))
        near     (map #(party/distance [22 28] (:pos %)) (mapcat strangers later))]
    (is (= (:id fire) (:fire (the-party w))))
    (is (< 0.8 (/ (count (filter #(<= % 3.2) near)) (double (count near)))) "at the fire, but for the way round it now and then")
    (is (every? pos? near) "not in it")
    (is (< 4 (count (distinct (map :pos (mapcat strangers later))))) "not frozen to the spot either")
    (testing "and then they go home"
      (let [end (last (on-the-way (over (last later)) 6000))]
        (is (empty? (strangers end)))
        (is (= 2 (count (entity/colonists end))))))))

(deftest they-do-no-work-and-touch-nothing-of-ours
  (let [w     (-> (meadow)
                  (entity/add-entity (entity/make-item :food [24 24] 5))
                  (entity/add-entity (entity/make-built :bed [27 27]))
                  (assoc :clock (calendar/tick-of 1 21))
                  visit)
        hungry (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :needs {:food 0.05 :rest 0.2})) w (strangers w))
        way   (take-nth 10 (take 3900 (iterate simulation/tick hungry)))
        jobs  (keep :job (mapcat strangers way))]
    (is (= #{:go-to :sleep} (set (map :type jobs))))
    (is (every? nil? (keep :bed-id jobs)) "they sleep on the ground")
    (is (some rest/asleep? (mapcat strangers way)))
    (is (= 5 (:count (first (entity/items (last way))))) "and our food is all there")
    (is (every? #(< 0.5 (:food (:needs %))) (strangers (nth way 20))) "for they have brought their own")
    (is (= #{2} (set (map (comp :meals :travel) (strangers (last way))))))
    (is (= 0 (research/deed-count (last way) :slept-on-ground)) "and teach us nothing by it")))

;; --- what they leave behind --------------------------------------------------

(defn- with-chance
  "Content with chance `k` at `p`, for the rest of the test."
  [k p]
  (let [rule defs/rule]
    (fn [f] (with-redefs [defs/rule (fn ^double [id] (if (= k id) (double p) (double (rule id))))] (f)))))

(deftest a-present-lies-where-they-were
  (doseq [seed [1 2 3]]
    ((with-chance :present-chance 1.0)
     (fn []
       (let [w      (visit (meadow seed))
             people (:faction (the-party w))
             goods  (:goods (defs/entry :faction people))
             end    (run-until (over w) 200 (stage? :leaving))
             items  (entity/items end)
             letter (first (filter #(= :present (:def %)) (letters/letters end)))
             worth  (reduce + (map #(* (:count %) (goods (:def %))) items))]
         (is (some? letter))
         (is (str/includes? (letters/body letter) (:plural (defs/entry :faction people))))
         (is (str/includes? (letters/body letter) (str (reduce + (map :count items)))) "it says how much")
         (is (= 1 (count (distinct (map :def items)))))
         (is (<= 20 worth 200) "worth something, but no fortune")
         (is (<= (party/distance (first (:targets letter)) (:pos (first items))) 2.0) "and where"))))))

(deftest a-present-is-not-the-rule
  (let [gave? (fn [seed]
                (let [w (visit (meadow seed))]
                  (contains? (letter-defs (run-until (over w) 200 (stage? :leaving))) :present)))]
    (is (< 3 (count (filter gave? (range 40))) 18) "one time in four")))

(defn- hut
  "`w` with a wall `r` cells around the fire at [22 28], and a door in the south of it."
  [w r]
  (reduce (fn [w pos] (entity/add-entity w (entity/make-built (if (= pos [22 (+ 28 r)]) :door :wall) pos)))
          w (ring [22 28] r)))

(deftest they-sit-inside-with-the-fire
  (doseq [r [2 3]]
    (let [w     (visit (hut (first (with-fire (meadow) [22 28])) r))
          later (take-nth 50 (take 4000 (iterate simulation/tick (nth (iterate simulation/tick w) 900))))
          far   (fn [[x y]] (max (abs (- x 22)) (abs (- y 28))))]
      (is (every? #(< (far (:pos %)) r) (mapcat strangers later)) (str r " cells to the wall: not behind it, nor in the door")))))

(deftest nobody-sits-where-the-colony-builds
  (let [w     (nth (iterate simulation/tick (visit (first (with-fire (meadow) [22 28])))) 600)
        cells (set (map :pos (strangers w)))
        w     (reduce (fn [w pos] (entity/add-entity w (entity/make-blueprint :wall pos)))
                      (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :idle-until 999999 :job nil)) w (entity/colonists w))
                      cells)
        later (take 1500 (iterate simulation/tick (nth (iterate simulation/tick w) 300)))]
    (is (seq cells))
    (is (not-any? #(and (cells (:pos %)) (nil? (:move %)) (not= :go-to (:type (:job %)))) (mapcat strangers later))
        "whoever sat there gets up")))

(defn- at-the-fire
  "Visitors who have sat for more than an hour at a fire at [22 28], with Ana at `pos`, and Bo
   far away. She was asleep all the while if `asleep?`."
  [pos asleep?]
  (let [[w _] (with-fire (meadow 11) [22 28])
        w     (visit w)
        [ana bo] (map :id (entity/colonists w))]
    (-> w
        (set-party :since (- (:clock w) 1300))
        (entity/update-entity bo assoc :pos [2 2] :idle-until 999999 :job nil :move nil)
        (entity/update-entity ana assoc :pos pos :idle-until 999999 :move nil
                              :job (when asleep? (assoc (job/sleep nil) :state :in-progress)) :needs {:food 1.0 :rest (if asleep? 0.1 1.0)}))))

(deftest a-tale-at-the-fire-is-an-idea
  ((with-chance :tale-chance 1.0)
   (fn []
     (let [ideas  (fn [w] (count (get-in w [:research :ideas])))
           listen (fn [w] (last (take 1000 (iterate simulation/tick w))))
           told   (listen (at-the-fire [22 30] false))
           letter (first (filter #(= :idea (:def %)) (letters/letters told)))]
       (is (= 1 (ideas told)) "once, however long they sit there")
       (is (= "Ana" (:by (val (first (get-in told [:research :ideas]))))))
       (is (str/includes? (letters/body letter) (:plural (defs/entry :faction (:faction (the-party told))))))
       (is (not (str/includes? (letters/body letter) "{")) (letters/body letter))
       (is (zero? (ideas (listen (at-the-fire [22 30] true)))) "not in her sleep")
       (is (zero? (ideas (listen (at-the-fire [40 10] false)))) "nor out of earshot")
       (is (zero? (ideas (listen (hut (at-the-fire [22 24] false) 3)))) "nor through a wall")
       (testing "nor right after they sat down"
         (let [w (at-the-fire [22 30] false)]
           (is (zero? (ideas (listen (set-party w :since (:clock w))))))))))))

(deftest a-tale-does-all-who-hear-it-good
  ((with-chance :tale-chance 0.0)
   (fn []
     (let [heard  (fn [w] (into {} (map (juxt :name #(count (filter (comp #{:tale-at-the-fire} :def) (:thoughts %)))))
                                (entity/pawns w)))
           listen (fn [w] (nth (iterate simulation/tick w) 400))
           w      (listen (at-the-fire [22 30] false))]
       (is (= 1 (get (heard w) "Ana")) "with an idea in it or without, and once")
       (is (= 0 (get (heard w) "Bo")) "who is far away")
       (is (every? zero? (vals (heard (listen (at-the-fire [22 30] true)))))
           "and nobody tells one to somebody who is asleep")
       (is (empty? (get-in w [:research :ideas])))
       (testing "and that it was told is announced, once, with who heard it"
         (let [[{:keys [pawn hear says]} & more] (filter #(= :tale (:type %)) (map :event (log/of-type w :event)))]
           (is (nil? more))
           (is (= ["Ana"] (map #(:name (entity/entity w %)) hear)))
           (is (str/starts-with? says (:name (entity/entity w pawn))))
           (is (str/includes? says (:plural (defs/entry :faction (:faction (the-party w))))))))))))

(deftest most-have-nothing-new-to-tell
  (let [told? (fn [seed]
                (let [w (assoc (at-the-fire [22 30] false) :ground-seed seed)]
                  (seq (get-in (last (take 200 (iterate simulation/tick w))) [:research :ideas]))))
        n     (count (filter told? (range 60)))]
    (is (< 10 n 33) "one time in three")))

;; --- what can go wrong -------------------------------------------------------

(deftest the-fire-goes-out-and-another-is-lit
  (let [[w fire] (with-fire (meadow) [22 28])
        w        (visit w)
        outside  (run-until (entity/remove-entity w (:id fire)) 200 #(nil? (:fire (the-party %))))]
    (is (some? outside))
    (is (= :staying (:stage (the-party outside))))
    (is (not= [22 28] (:spot (the-party outside))) "they go and stand somewhere else")
    (let [[w fire] (with-fire outside [30 24])
          w        (run-until w 200 #(:fire (the-party %)))]
      (is (= [(:id fire) [30 24]] ((juxt :fire :spot) (the-party w))) "and come to the new one")
      (is (every? #(<= (party/distance [30 24] (:pos %)) 11.0) (strangers (last (take 2500 (iterate simulation/tick w)))))))))

(deftest the-cold-sends-them-home
  (let [w   (assoc (visit (meadow)) :active-incidents [{:def :cold-snap :since 0 :until 999999}])
        w'  (run-until w 200 (stage? :leaving))]
    (is (some? w'))
    (is (empty? (strangers (last (on-the-way w' 6000)))))))

(deftest nobody-sleeps-through-the-goodbye
  (let [w  (visit (assoc (meadow) :clock (calendar/tick-of 1 22)))
        w  (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :job (job/sleep nil) :needs {:food 1.0 :rest 0.1})) w (strangers w))
        w' (run-until (over w) 200 (stage? :leaving))]
    (is (not-any? rest/asleep? (strangers w')))
    (is (empty? (strangers (last (on-the-way w' 6000)))))))

(deftest walled-in-they-wait-until-there-is-a-way
  (let [w      (visit (meadow))
        spot   (:spot (the-party w))
        walls  (ring spot 11)
        shut   (rock (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :pos spot :move nil :job nil)) w (strangers w)) walls)
        way    (vec (take 6000 (iterate simulation/tick (over shut))))
        inside (fn [w] (every? (fn [{[x y] :pos}] (pathgrid/passable? (pathgrid/for-world w) x y)) (strangers w)))]
    (is (every? inside way) "nobody walks through a wall")
    (is (every? #(= (count (strangers w)) (count (strangers %))) way))
    (is (= 1 (count (filter #(= :visitors-shut-in (:def %)) (letters/letters (peek way))))) "and the player is told, once")
    (is (every? (fn [{:keys [id]}] (< 3 (count (distinct (map #(:pos (entity/entity % id)) (drop 1000 way)))))) (strangers w))
        "nobody stands frozen")
    (let [open (update (peek way) :grid tile/set-tile (first (first walls)) (inc (second (first walls))) :grass)]
      (is (not (contains? (letter-defs (nth (iterate simulation/tick open) 101)) :visitors-shut-in)) "that is over")
      (is (empty? (strangers (last (on-the-way open 8000)))) "and they are off as soon as there is a way"))))

(deftest nobody-lives-on-a-packed-lunch-for-ever
  (let [w     (visit (meadow))
        spot  (:spot (the-party w))
        shut  (-> (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :pos spot :move nil :job nil :needs {:food 0.0 :rest 1.0} :malnutrition 0.55
                                                                    :travel (assoc (:travel (entity/entity w id)) :meals 0))) w (strangers w))
                  (rock (ring spot 11))
                  over)
        end   (run-until shut 40000 #(empty? (parties %)))]
    (is (some? end))
    (is (empty? (strangers end)))
    (is (contains? (letter-defs end) :traveler-died))
    (is (= #{} (griefs end)) "we did not know them")))

(defn- break-legs [w id]
  (entity/update-entity w id assoc :health [{:def :crush :part :left-leg :severity 24.0 :age 0 :tended? false}
                                            {:def :crush :part :right-leg :severity 24.0 :age 0 :tended? false}]))

(deftest somebody-hurt-is-taken-home
  (let [w    (visit (meadow))
        id   (:id (last (strangers w)))
        way  (vec (on-the-way (break-legs w id) 12000))
        end  (peek way)]
    (is (some? (some #(when ((stage? :leaving) %) %) (take 200 way))) "they do not stay any longer")
    (is (empty? (strangers end)))
    (is (some #(:carried-by (entity/entity % id)) way) "in somebody's arms")
    (is (not-any? #(= :health/died (:type %)) (:log end)))
    (is (every? #(or (nil? (:carried-by (entity/entity % id))) (not (health/needs-tending? (entity/entity % id)))) way)
        "and bandaged before that")
    (is (not-any? #(= :tend (:type (:job %))) (mapcat entity/colonists way)) "our doctors have nothing to do with it")))

(deftest all-of-them-down-and-nobody-to-carry-them
  (let [w   (visit (meadow))
        w   (reduce (fn [w {:keys [id]}] (break-legs w id)) w (strangers w))
        end (run-until w (* 8 calendar/ticks-per-day) #(empty? (parties %)))]
    (is (some? end) "they get up again and go, or they die, but they do not stay for ever")))

(deftest a-death-sends-the-others-home-without-a-present
  ((with-chance :present-chance 1.0)
   (fn []
     (let [w     (visit (meadow))
           [a]   (strangers w)
           w'    (run-until (health/kill w a) 200 (stage? :leaving))]
       (is (contains? (letter-defs w') :traveler-died))
       (is (= [:corpse] (map :def (entity/items w'))))
       (is (= #{} (griefs w')) "nobody of ours grieves")
       (let [end (last (on-the-way w' 6000))]
         (is (empty? (strangers end)))
         (is (= [:corpse] (map :def (entity/items end)))))))))

(deftest the-last-of-them-dies
  (let [w     (visit (meadow))
        all   (strangers w)
        alone (reduce (fn [w {:keys [id]}] (entity/remove-entity w id)) w (rest all))]
    (testing "in whatever tick: their party may be forgotten before the news is out"
      (doseq [wait [0 37 99 100]]
        (let [w (nth (iterate simulation/tick alone) wait)
              w (nth (iterate simulation/tick (health/kill w (first (strangers w)))) 150)]
          (is (empty? (parties w)))
          (is (= [:last-traveler-died] (filter #{:last-traveler-died :traveler-died} (map :def (letters/letters w)))) wait))))))

(deftest what-they-were-heading-for-is-shut-off
  (let [w   (nth (iterate simulation/tick (happen (meadow) :visitors)) 300)
        end (run-until (rock w (ring (:spot (the-party w)) 2)) 9000 (stage? :staying))]
    (is (= :coming (:stage (the-party w))))
    (is (some? end) "they find another place")
    (is (not= (:spot (the-party w)) (:spot (the-party end))))))

(deftest two-parties-at-once
  (let [w     (-> (meadow) (happen :visitors) (happen :travelers-pass))
        [a b] (vals (parties w))]
    (is (= [:visit :pass] (map :errand [a b])))
    (is (empty? (filter (set (:members a)) (:members b))))
    (is (every? #(= (:party (:travel %)) (some (fn [[id p]] (when (some #{(:id %)} (:members p)) id)) (parties w))) (strangers w)))
    (let [w' (run-until w 8000 #(= 1 (count (parties %))))]
      (is (= [:visit] (map :errand (vals (parties w')))) "the one is gone, the other still here")
      (is (= (count (:members a)) (count (strangers w')))))
    (is (some? (run-until w 25000 #(empty? (parties %)))))))

;; --- as if nothing had happened ----------------------------------------------

(deftest a-save-in-the-middle-changes-nothing
  (let [dir (str (java.nio.file.Files/createTempDirectory "travelers" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (binding [save/*save-dir* dir]
      (let [w      (visit (first (with-fire (meadow) [22 28])))
            _      (save/save! w "half")
            loaded (save/load! "half")
            later  (fn [w] (let [w (nth (iterate simulation/tick w) 2000)] [(:travelers w) (:entities w) (:letters w)]))]
        (is (= (:travelers w) (:travelers loaded)))
        (is (= (later w) (later loaded)))))))

(deftest a-colony-from-before-there-were-travelers
  (let [w (systems/with-state (dissoc (meadow) :travelers))]
    (is (= {:next-id 1 :parties {}} (:travelers w)))
    (is (= 1 (count (parties (happen w :visitors)))))))

(deftest somebody-whose-party-is-forgotten-goes-home
  (let [w (assoc-in (visit (meadow)) [:travelers :parties] {})
        end (last (on-the-way w 8000))]
    (is (empty? (strangers end)))))

(deftest the-same-seed-brings-the-same-people
  (let [run (fn [] (let [w (nth (iterate simulation/tick (happen (meadow 3) :visitors)) 3000)] [(:travelers w) (:entities w)]))]
    (is (= (run) (run)))))

(deftest they-choose-by-the-plan-and-by-nothing-else
  (let [w     (visit (meadow))
        p     (assoc (first (strangers w)) :job nil :strolled? false)
        given (fn [w] (:type (think/deliberate w p)))]
    (is (= :go-to (given w)))
    (is (= :depart (given (set-party w :stage :leaving))))))
