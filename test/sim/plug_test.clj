(ns sim.plug-test
  "Can a system be added without touching any file of the core? This file adds one, raiders
   who prowl about and gloat over the dead, through every kind of point there is, and looks
   whether the core notices. It is taken out again after each test.

   Then the rules of sim.plug, and one check over all that is really plugged in: that what
   refers to something refers to something that is there."
  (:require
   [clojure.set         :as set]
   [clojure.string      :as str]
   [clojure.test        :refer [deftest is testing use-fixtures]]
   [sim.lock            :as lock]
   [sim.moment          :as moment]
   [research.research :as research]
   [sim.alerts          :as alerts]
   [sim.art.signs       :as signs]
   [sim.command         :as command]
   [sim.content-check   :as content-check]
   [sim.defs            :as defs]
   [sim.detail          :as detail]
   [sim.eating          :as eating]
   [sim.elements        :as elements]
   [sim.entity          :as entity]
   [sim.events          :as events]
   [sim.gone            :as gone]
   [sim.health          :as health]
   [sim.heat            :as heat]
   [sim.inspect         :as inspect]
   [sim.job             :as job]
   [sim.look            :as look]
   [sim.letters         :as letters]
   [sim.light           :as light]
   [sim.log             :as log]
   [sim.maps :as maps]
   [sim.mood            :as mood]
   [sim.movement        :as movement]
   [sim.pathgrid        :as pathgrid]
   [sim.people          :as people]
   [sim.plug            :as plug]
   [sim.record          :as record]
   [sim.record.words    :as words]
   [sim.remembered      :as remembered]
   [sim.render.layers.debug-hitboxes :as hitboxes]
   [sim.save            :as save]
   [sim.simulation      :as simulation]
   [sim.skill           :as skill]
   [sim.stats           :as stats]
   [sim.stock           :as stock]
   [sim.think           :as think]
   [sim.tick-delta      :as td]
   [sim.tile            :as tile]
   [sim.tools           :as tools]
   [sim.ui-state        :as ui]
   [sim.ui.build-pane   :as build-pane]
   [sim.ui.colonist-bar :as colonist-bar]
   [sim.ui.colony       :as colony-panes]
   [sim.ui.go           :as go]
   [sim.ui.kit          :as kit]
   [sim.ui.scene        :as scene]
   [sim.ui.side-list    :as side-list]
   [sim.ui.systems]
   [sim.weather         :as weather]
   [sim.zone            :as zone]
   [fire.wet             :as wet]
   [triggers.triggers   :as triggers]
   [sim.world           :as world]
   [sim.worldgen        :as worldgen]))

;; --- a system that is not there --------------------------------------------

(defn- gloat [world {:keys [name]}]
  (reduce (fn [w {:keys [id]}]
            (entity/update-entity w id update :thoughts mood/add-thought :pretend/gloating))
          (reduce #(record/noted %1 {:kind :pretend/mocked :who (:id %2) :how "loudly" :pretend/shout :coward})
                  (update-in world [:pretend/raids :deaths] conj name)
                  (entity/colonists world))
          (remove entity/ours? (entity/pawns world))))

(defn- raider [name pos]
  (assoc (entity/make-pawn name pos) :faction :pretend/raiders :mind :pretend/raider))

(defn- raid [world _size]
  (let [world' (entity/add-entity world (raider "Grub" [1 1]))]
    (letters/post world' {:def :pretend/raid :targets [(:next-entity-id world)]})))

(defn- dance [_world pawn]
  (td/delta [(td/update-op (:id pawn) {:danced (inc (long (:danced pawn 0)))})]))

(def ^:private raiders
  [[:state        {:id :pretend/raids :fresh (constantly {:ticks 0 :deaths []})
                   :mended (fn [{raids :pretend/raids}] (when (:lost raids) [(dissoc raids :lost) "a chest of theirs"]))}]
   [:tick/normal  {:id :pretend/count :run (fn [w _] (update-in w [:pretend/raids :ticks] inc))}]
   [:once         {:id :pretend/scars :person (fn [_ pawn] (cond-> pawn (entity/ours? pawn) (update :scars (fnil inc 0))))}]
   [:catch-up     {:id :pretend/count :run (fn [w missed] (update-in w [:pretend/raids :missed] (fnil + 0) missed))}]
   [:step         {:id :pretend/spoor :run (fn [w walkers] (update-in w [:pretend/raids :steps] (fnil into []) (map :name walkers)))}]
   [:event        {:id :pretend/gloat :on :pawn-died :hear gloat}]
   [:incident     {:id :pretend/raid :happen raid}]
   [:place        {:id :pretend/bait :for :present :order 1 :cells (constantly [[10 2]])}]
   [:think/reflex {:id :pretend/prowl :minds #{:pretend/raider}
                   :when (constantly true) :give (fn [_ _ _] (job/go-to [6 6]))}]
   [:think/state  {:id :pretend/spellbound :order 15 :beside-themselves? true
                   :when (fn [_ pawn] (some? (:spellbound pawn))) :give (constantly nil)}]
   [:trouble      {:id :pretend/robbed :order 45 :severity :warn :sign :alert :tab :mood :says "was robbed"
                   :when (fn [w pawn] (get-in w [:pretend/raids :robbed (:id pawn)]))}]
   [:think/view   {:id :pretend/raiders :view #(vec (remove entity/ours? (entity/pawns %)))}]
   [:work/type    {:id :pretend/party :label "Party" :order 1}]
   [:job          {:id :pretend/dance :go-on dance}]
   [:work/giver   {:id :pretend/dance :work {:pretend/party 10}
                   :give (fn [_ _ ctx] (when (empty? @(:pretend/raiders ctx))
                                         {:type :pretend/dance :state :pending :phase :dance}))}]
   [:pastime      {:id :pretend/dice :kind :games
                   :odds (fn [w _] (get-in w [:pretend/raids :dice] 0.0))
                   :give (fn [_ {:keys [name]} _] (when (= "Ana" name) {:type :pretend/dance :state :pending :phase :dance}))}]
   [:table        {:id :pretend/camp-stools :seats (fn [w _] (get-in w [:pretend/raids :stools]))}]
   [:need-bar     {:id :pretend/plunder :label "Loot" :order 15
                   :level (fn [_ pawn] (get-in pawn [:needs :pretend/plunder] 0.0))
                   :tone  (fn [_ pawn] (when-not (get-in pawn [:needs :pretend/plunder]) :bad))}]
   [:stock-note   {:id :pretend/loot :note (fn [w] (when-let [n (get-in w [:pretend/raids :loot])] (str "They have " n " of our crates.")))}]
   [:letter-answer {:id :pretend/ransom
                    :answers (fn [w {:keys [about]}]
                               (when-let [price (:pretend/ransom about)]
                                 [{:label "Pay" :do (fn [w id] (-> (letters/dismiss w id) (assoc-in [:pretend/raids :paid] price)))}
                                  {:label "Fight" :do letters/dismiss :cannot? (empty? (entity/colonists w)) :tip "Nobody is left."}]))}]
   [:treat        {:id :pretend/shakes
                   :wants (fn [pawn] (let [x (health/condition pawn :pretend/shakes)] (cond (<= 0.5 x) :now (<= 0.3 x) :soon :else :rest)))
                   :treat (fn [_ _ patient _] (health/with-condition patient :pretend/shakes (- (health/condition patient :pretend/shakes) 0.25)))}]
   [:unsafe       {:id :pretend/snare :unsafe? (fn [w cell] (= cell (get-in w [:pretend/raids :snare])))}]
   [:scripted     {:id :pretend/ambush :act (fn [w {:keys [size]} {:keys [place]} pawn-id]
                                              (assoc-in w [:pretend/raids :ambush] [size (take 2 place) pawn-id]))}]
   [:hitbox       {:id :pretend/snares :areas (fn [w] (when-let [[x y] (get-in w [:pretend/raids :snare])]
                                                        [{:area [x y 1 1] :label "Snare" :color [1 0 0]}]))}]
   [:command      {:id :pretend/taunt
                   :obey (fn [w {:keys [id]} cell]
                           (when (some #(= cell (:pos %)) (remove entity/ours? (entity/pawns w)))
                             (entity/update-entity w id assoc :taunts cell)))}]
   [:action       {:id :pretend/bribe :sign :basic :label "Bribe" :key "B" :order 1 :for (fn [_ e] (= :pretend/raiders (:faction e)))
                   :do (fn [w ids] (reduce #(entity/update-entity %1 %2 assoc :bribed? true) w ids))}]
   [:mood         {:id :pretend/dread
                   :thoughts (fn [w p] (when (and (entity/ours? p) (some (complement entity/ours?) (entity/pawns w)))
                                         [{:id :pretend/dread :label "Raiders are here" :offset -0.1}]))}]
   [:expects      {:id :pretend/greed
                   :expects (fn [_ p] (when-not (entity/ours? p) {:label "Expects to be rich" :offset -0.2 :says "They came for it."}))}]
   [:learns       {:id :pretend/practice :factor (fn [pawn skill] (if (and (= :melee skill) (not (entity/ours? pawn))) 2.0 1.0))}]
   [:remembered   {:id :pretend/robbed :lines (fn [w id] (when (get-in w [:pretend/raids :robbed id])
                                                           [{:says "Was robbed of a hat." :weight 0.2} {:says "Was robbed of everything." :weight 0.9}]))}]
   [:remembered   {:id :pretend/feared :lines (fn [w id] (when (get-in w [:pretend/raids :robbed id]) [{:says "Feared nobody." :weight 0.5}]))}]
   [:deed         {:id :pretend/was-robbed :needs #{:chest}}]
   [:deed-done    {:id :pretend/grudge :ops (fn [deed pawn-id] (when (= :pretend/was-robbed deed) [(td/tally-world-op [:pretend/raids :grudges pawn-id] 1)]))}]
   [:one-of-us    {:id :pretend/marked :welcome (fn [w pawn-id] (update-in w [:pretend/raids :marked] (fnil conj []) pawn-id))}]
   [:lock         {:id :pretend/ransom :by (fn [w thing] (when (and (= :door thing) (get-in w [:pretend/raids :sealed])) :pretend/seal))
                   :label {:pretend/seal "A broken seal"}}]
   [:link         {:id :pretend/seal :there? #{:pretend/seal} :open! (fn [_] (ui/open-pane! :pretend/taunts))}]
   [:word         {:id :pretend/shout :in-words #(str/upper-case (name %))}]
   [:content-check {:id :pretend/loot :problems (constantly ["Grub has no hat"])}]
   [:alert        {:id :pretend/raid :severity :critical
                   :detect (fn [w _] (when (some (complement entity/ours?) (entity/pawns w))
                                       {:count 1 :pawn-id nil :label "A raid"}))}]
   [:detail-tab   {:id :pretend/loot :label "Loot" :rows (constantly [{:type :note :s "Nothing yet"}])
                   :shown? (fn [_ pawn] (not (entity/ours? pawn)))}]
   [:tile-note    {:id :pretend/scent :note (fn [_ cell] (when (= [9 9] cell) "Smells of raiders"))}]
   [:architect    {:id :magic :label "Magic"}]
   [:tool         {:id :pretend/hex :in :magic :order 20 :label "Hex" :icon :icon/open
                   :drag? false :on-click (constantly nil)}]
   [:tools        {:id :pretend/spells :ids (constantly [:pretend/frost])
                   :tool #(when (= :pretend/frost %) {:id % :in :magic :order 30 :label "Frost" :icon :icon/open :drag? false :on-click (constantly nil)})}]
   [:zone         {:id :pretend/pit :label "Pit" :color [1 0 0 0.5]
                   :takes? (fn [_ {:keys [depth]} [x _]] (<= depth x)) :ground :depth :fresh (constantly [{:depth 3} {:depth 6}])
                   :says (fn [_ {:keys [depth]}] [(str "It is " depth " deep.") :warn]) :full (constantly "Nobody in it")
                   :note (fn [_ {:keys [depth]}] (str depth " deep"))
                   :mended (fn [_ {:keys [depth] :as z}] (case (long depth) 99 [(assoc z :depth 6) "the bottom of a pit"] 100 [nil "a pit"] nil))}]
   [:zone-pane    {:id :pretend/pit
                   :settings (fn [_ {:keys [id]} [x y w]]
                               {:h 40 :parts (kit/button [x y w 28] "Deeper" {:do #(command/change-zone! id (fn [_ {:keys [depth]}] {:depth (inc depth)}))})})}]
   [:pane         {:id :pretend/taunts :order 1 :on #{:pretend} :pane (fn [{[w] :room}] (kit/pane :pretend/taunts [0 0 w 40] nil))}]
   [:light        {:id :pretend/torches
                   :lights (fn [w] (for [{:keys [id pos]} (remove entity/ours? (entity/pawns w))]
                                     {:id id :pos pos :carrier id :radius 6 :color [1 1 1] :intensity 0.6}))}]
   [:heat         {:id :pretend/fever
                   :gives (fn [w] (for [{:keys [pos]} (remove entity/ours? (entity/pawns w))] {:at pos :degrees 3.0 :until 40}))}]
   [:wet          {:id :pretend/spit
                   :gives (fn [w] (for [{:keys [pos]} (remove entity/ours? (entity/pawns w))] {:at pos :units 100}))}]
   [:shun         {:id :pretend/lair :ticks (fn [{:keys [grid]}] (doto (double-array (* (long (:width grid)) (long (:height grid)))) (aset 0 Double/POSITIVE_INFINITY)))}]
   [:element      {:id :pretend/curse :pour (fn [w cells amount] (reduce #(assoc-in %1 [:pretend/raids :cursed %2] amount) w cells))}]
   [:reaction     {:id :pretend/wail
                   :react (fn [w cells _] (assoc-in w [:pretend/raids :wails] (count (filter (get-in w [:pretend/raids :cursed]) cells))))}]
   [:weather-odds {:id :pretend/omen :factor (fn [w kind] (if (and (= :fog kind) (some (complement entity/ours?) (entity/pawns w))) 9.0 1.0))}]
   [:underfoot    {:id :pretend/spikes :ticks (fn [_ cell] (if (= [3 3] cell) 40.0 0.0))}]
   [:stat         {:id :pretend/haste :stats #{:move-speed} :factor (fn [_ pawn] (if (entity/ours? pawn) 1.0 2.0))}]
   [:worldgen     {:id :pretend/camp :pass #(assoc-in % [:world :pretend/camp] true)}]])

(def ^:private content "defs/pretend.edn")

(defn- with-raiders [f]
  (try
    (defs/add-content! content)
    (doseq [[point entry] raiders] (plug/add! point entry))
    (f)
    (finally
      (doseq [[point {:keys [id]}] raiders] (plug/remove! point id))
      (defs/remove-content! content))))

(use-fixtures :each with-raiders)

(defn- colony
  "A small map with Ana and Bo on it."
  []
  (-> (world/initial-world {:width 12 :height 12})
      (entity/add-entity (entity/make-pawn "Ana" [4 4]))
      (entity/add-entity (entity/make-pawn "Bo" [8 8]))))

(defn- named [world name] (first (filter #(= name (:name %)) (entity/pawns world))))
(defn- ticks [world n] (nth (iterate simulation/tick world) n))

(deftest it-remembers-and-runs
  (let [w (ticks (colony) 3)]
    (is (= 3 (get-in w [:pretend/raids :ticks])))
    (testing "and a save from before it was there gets it"
      (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-plug-test")]
        (save/save! (dissoc w :pretend/raids) "old")
        (is (= {:ticks 0 :deaths []} (:pretend/raids (save/load! "old"))))
        (save/save! w "new")
        (is (= 3 (get-in (save/load! "new") [:pretend/raids :ticks])) "but not in place of its own")))))

(deftest people-of-an-old-save-get-what-they-lack-and-only-once
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-plug-test")]
    (let [w     (entity/add-entity (colony) (raider "Grub" [1 1]))
          again (fn [w] (save/save! w "once") (save/open "once"))
          scars (fn [w] (map #(:scars (named w %)) ["Ana" "Bo" "Grub"]))
          there (assoc (entity/make-pawn "Cy" [5 5]) :id 900)
          old   (-> (maps/add w (entity/add-entity (world/another-map w {:width 12 :height 12}) there))
                    (letters/post {:def :wanderer-joins :joiner (entity/make-pawn "Dee" [0 0])})
                    (dissoc :once))
          w'    (again old)]
      (is (= [nil nil nil] (scars (again w))) "a game that began with it needs none")
      (is (= [1 1 nil] (scars w')))
      (is (= [1 1] [(get-in w' [:elsewhere 2 :entities 900 :scars]) (:scars (:joiner (first (letters/letters w'))))])
          "on every map, and whoever waits for an answer")
      (is (= [1 1 nil] (scars (again w')) (scars (again (again w')))))
      (is (= [1 nil nil] (scars (again (update w' :entities (fn [es] (update-vals es #(cond-> % (= "Bo" (:name %)) (dissoc :scars))))))))
          "whoever lost it since then does not get it back")
      (testing "but if it was away in between, whoever joined meanwhile gets it"
        (let [scarred (plug/entry :once :pretend/scars)
              _       (plug/remove! :once :pretend/scars)
              away    (try (again (entity/add-entity w' (entity/make-pawn "Eve" [2 2]))) (finally (plug/add! :once scarred)))]
          (is (not (contains? (:once away) :pretend/scars)))
          (is (= 1 (:scars (named (again away) "Eve"))))))
      (testing "and a slip in it is not the fault of the file"
        (plug/add! :once {:id :pretend/slip :person (fn [_ _] (throw (ex-info "a slip" {})))})
        (try (is (= save/not-ready (:says (try (again w) (catch clojure.lang.ExceptionInfo e (ex-data e))))))
             (finally (plug/remove! :once :pretend/slip)))))))

(deftest it-makes-up-for-the-time-its-map-stood-still
  (let [w (assoc (colony) :clock 500 :still-since 101)]
    (is (= 400 (get-in (maps/awake w 500) [:pretend/raids :missed])))
    (is (nil? (get-in (ticks (colony) 5) [:pretend/raids :missed])))))

(deftest it-knows-a-good-place-for-a-present
  (doseq [seed (range 10)]
    (let [w (events/handle (assoc (colony) :rng-seed seed) (events/event :incident {:incident :resource-drop}))]
      (is (= [10 2] (:at (last (log/of-type w :incident/resource-drop)))) "cargo comes down round the cell it names"))))

(deftest it-hears-of-every-step
  (let [w     (ticks (entity/add-entity (colony) (raider "Grub" [1 6])) 400)
        steps (frequencies (get-in w [:pretend/raids :steps]))]
    (is (= 5 (steps "Grub")) "from [1 6] to [6 6], each of them once")
    (is (= (:steps (named w "Grub")) (steps "Grub")))))

(deftest what-it-puts-on-the-ground-is-slow-to-walk-in
  (let [w    (colony)
        cost #(movement/step-cost w (named w "Ana") %1 %2)]
    (is (= (- 40.0 (pathgrid/walk-cost w [3 4] [3 5]))
           (- (cost [3 4] [3 3]) (cost [3 4] [3 5])))
        "in place of what the grass costs, not on top of it")))

(deftest its-people-have-a-mind-of-their-own-and-are-not-ours
  (let [w    (ticks (events/enqueue (colony) (events/event :incident {:incident :pretend/raid})) 2)
        grub (named w "Grub")]
    (is (= [6 6] (get-in grub [:job :target])) "they prowl")
    (is (not-any? #{:pretend/raider} (map :mind (entity/colonists w))))
    (is (= ["Ana" "Bo"] (map :name (colonist-bar/colonists w))))
    (let [work (colony-panes/words (colony-panes/pane (colony-panes/frame [1280 800] w {:open :work}) :work))]
      (is (= [true true false] (map #(str/includes? work %) ["Ana" "Bo" "Grub"]))))
    (let [lines (inspect/describe-tile (entity/add-entity (colony) (raider "Grub" [1 1])) [1 1])]
      (is (some #{"  Raider"} lines))
      (is (not-any? #(str/includes? % "Mood") lines) "and their mood is their own business"))
    (is (= :pretend/raid (:def (last (letters/letters w)))))
    (testing "our alerts are not about them"
      (let [hurt (entity/update-entity w (:id grub) assoc :health [{:def :cut :part :torso :severity 9.0 :age 0 :tended? false}])]
        (is (= [:pretend/raid] (keep #(when (= :critical (:severity %)) (:id %)) (alerts/alerts hurt))))))
    (testing "ours dread them, and they do not dread themselves"
      (let [dreads? (fn [who] (some #(= :pretend/dread (:id %)) (mood/active-thoughts w (named w who))))]
        (is (dreads? "Ana"))
        (is (not (dreads? "Grub")))))
    (testing "even a mind without a word about it lies where it fell"
      (let [down (entity/update-entity w (:id grub) assoc :blood 0.2 :job nil)]
        (is (= :downed (:type (think/deliberate down (named down "Grub")))))))))

(deftest any-number-may-hear-of-a-death
  (let [w      (entity/add-entity (colony) (raider "Grub" [1 1]))
        after  (fn [who] (ticks (health/kill w (named w who)) 2))
        recall (fn [w who] (set (map :def (:thoughts (named w who)))))]
    (testing "one of ours: their friends grieve, there is a letter, and the raider gloats"
      (let [w (after "Bo")]
        (is (some #{:witnessed-death :colonist-died} (recall w "Ana")))
        (is (= #{:pretend/gloating} (recall w "Grub")))
        (is (= [:colonist-died] (map :def (letters/letters w))))
        (is (= ["Bo"] (get-in w [:pretend/raids :deaths])))
        (testing "and writes down a kind of fact that nobody in the core has heard of"
          (is (some #{"Was mocked loudly as a COWARD."} (map :label (words/life w (:id (named w "Ana")))))))))
    (testing "one of theirs: nobody here mourns"
      (let [w (after "Grub")]
        (is (= #{} (recall w "Ana")))
        (is (empty? (letters/letters w)))
        (is (= ["Grub"] (get-in w [:pretend/raids :deaths])))))))

(deftest its-people-expect-more-and-ours-do-not
  (let [w      (entity/add-entity (colony) (raider "Grub" [1 1]))
        wants  (fn [who] (some #(when (= :expectations (:id %)) ((juxt :label :offset :always?) %)) (mood/active-thoughts w (named w who))))]
    (is (= ["Expects to be rich" -0.2 true] (wants "Grub")))
    (is (= ["Extremely low expectations" 0.30 true] (wants "Ana")) "whom it has nothing to say of")))

(deftest its-people-learn-faster
  (let [skills {:skills {:melee {:level 1 :passion :minor :xp 0.0} :mining {:level 1 :passion :minor :xp 0.0}}}
        learnt (fn [pawn skill] (get-in (skill/gain-xp (merge pawn skills) skill 10.0) [:skills skill :xp]))]
    (is (= [20.0 10.0] (map #(learnt (raider "Grub" [1 1]) %) [:melee :mining])))
    (is (= 10.0 (learnt (entity/make-pawn "Ana" [1 1]) :melee)))))

(deftest it-has-something-to-say-of-somebody
  (let [w    (colony)
        bo   (:id (named w "Bo"))
        w    (assoc-in w [:pretend/raids :robbed bo] true)
        all  ["Was robbed of everything." "Feared nobody." "Was robbed of a hat."]
        life (fn [w id] (map :label (detail/rows w (entity/entity w id) :life)))]
    (is (= all (remembered/lines w bo)) "the weightiest first, whoever says it")
    (is (= all (take 3 (life w bo))))
    (is (not-any? (set all) (life w (:id (named w "Ana")))))
    (testing "and of the dead, in their letter"
      (let [w (ticks (health/kill w (named w "Bo")) 2)]
        (is (str/includes? (words/said w (last (letters/letters w))) (str/join " " all)))))))

(deftest its-deed-can-give-an-idea
  (is (= #{:chest} (:needs ((moment/deeds) :pretend/was-robbed))))
  (let [w (colony)]
    (is (= 1 (research/deed-count (moment/deed-done w :pretend/was-robbed (:id (named w "Ana"))) :pretend/was-robbed))))
  (is (thrown? AssertionError (moment/deed-ops :pretend/nobody-counts-this 1))))

(deftest it-hears-at-once-of-a-deed-and-of-whoever-joins
  (let [w   (colony)
        ana (:id (named w "Ana"))]
    (is (= {ana 1} (get-in (moment/deed-done w :pretend/was-robbed ana) [:pretend/raids :grudges])))
    (is (= [ana] (get-in (moment/one-of-us w ana) [:pretend/raids :marked])))))

(deftest it-can-keep-something-from-being-built
  (let [w (colony) sealed (assoc-in w [:pretend/raids :sealed] true)]
    (is (= [true false] (map #(command/can-place? % :door [2 2]) [w sealed])))
    (is (= "A broken seal" (lock/label (lock/by sealed :door))))
    (testing "and what is in the way can be looked at"
      (is (go/known? :pretend/seal))
      (colony-panes/with-atoms #(do (reset! world/world sealed)
                              (go/to! :build/door)
                              (is (= :pretend/taunts (ui/open-pane))))))))

(deftest its-content-is-checked-by-its-own-rules
  (is (some #{"Grub has no hat"} (content-check/problems))))

(deftest its-work-is-done-in-its-turn
  (let [w     (ticks (colony) 4)
        types (map :id (think/work-types))]
    (is (= :pretend/party (first types)) "its order puts it first")
    (is (pos? (long (:danced (named w "Ana") 0))) "a job nobody in the core has heard of")
    (is (contains? (think/default-priorities) :pretend/party))
    (testing "what every giver may ask is worked out once for all"
      (let [w (entity/add-entity (colony) (raider "Grub" [1 1]))]
        (is (not= :pretend/dance (:type (think/deliberate w (named w "Ana")))))))))

(deftest its-game-is-played-in-free-time
  (let [colony (entity/add-entity (colony) (raider "Grub" [1 1]))        ; whom ours do not dance with
        free   (fn [w who] (think/deliberate w (named w who)))
        likely (fn [n] (assoc-in colony [:pretend/raids :dice] n))]
    (is (= [:go-to :stroll] ((juxt :type :pastime) (free colony "Ana"))) "at odds of nothing they do what they always did")
    (is (= [:pretend/dance :pretend/dice] ((juxt :type :pastime) (free (likely 1.0e9) "Ana"))))
    (is (= :stroll (:pastime (free (likely 1.0e9) "Bo"))) "what has nothing for somebody is passed over")
    (testing "three times as likely as a stroll is three times out of four"
      (let [w (likely 3.0)
            n (count (filter #(= :pretend/dice (:pastime (free (assoc w :clock %) "Ana"))) (range 1000)))]
        (is (< 700 n 800) (str n))))
    (testing "whoever asks for some can be bored of a kind"
      (let [w (likely 3.0), ana (named w "Ana")
            of (fn [factor] (set (map #(:pastime (think/pastime (assoc w :clock %) ana (think/context w) factor)) (range 40))))]
        (is (= #{:stroll} (of #(if (= :games (:kind %)) 0.0 1.0))))
        (is (= #{:pretend/dice} (of #(if (= :walk (:kind %)) 0.0 1.0))))
        (is (= #{nil} (of (constantly 0.0))))))
    (testing "and nobody goes from a stroll straight to a game"
      (is (nil? (free (entity/update-entity (likely 1.0e9) (:id (named colony "Ana")) assoc :strolled? true) "Ana"))))))

(deftest one-can-sit-down-to-eat-at-its-table
  (let [meal  (fn [w pos] (entity/add-entity w (entity/make-item :food pos)))
        eats  (fn [w who meal] (let [{:keys [id]} (named w who)]
                                 (-> w (entity/update-entity id assoc :needs {:food 0.3 :rest 1.0} :thoughts [])
                                     (job/assign id (eating/eat (:id (first (entity/items-at w meal))))))))
        ate   (fn [w reconcile]       ; {name [where they ate, how they liked it]}
                (loop [w w, n 0, at {}]
                  (let [at (into at (for [{:keys [job pos name] :as p} (entity/pawns w) :when (= :consume (:phase job))] [name pos]))]
                    (if (or (= n 2000) (every? (comp job/done? :job) (entity/pawns w)))
                      (into {} (for [{:keys [name thoughts]} (entity/pawns w)] [name [(at name) (mapv :def thoughts)]]))
                      (recur (reconcile w job/advance-delta) (inc n) at)))))
        start (-> (colony) (meal [4 5]) (meal [8 7]) (eats "Ana" [4 5]) (eats "Bo" [8 7]))
        with  (fn [stools] (assoc-in start [:pretend/raids :stools] stools))]
    (is (= {"Ana" [[4 5] [:ate-without-table]] "Bo" [[8 7] [:ate-without-table]]} (ate start td/reconcile-sequential)) "with none it is as ever")
    (doseq [reconcile [td/reconcile-sequential td/reconcile-parallel]]
      (is (= {"Ana" [[6 5] []] "Bo" [[6 7] []]} (ate (with [[6 5] [6 7]]) reconcile)) "nobody takes the seat of another")
      (is (= {"Ana" [] "Bo" [:ate-without-table]} (update-vals (ate (with [[6 6]]) reconcile) second)) "with one seat for two the other goes without"))
    (testing "a seat nobody can get to is none"
      (let [w (update (with [[11 11] [6 5]]) :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) g [[10 11] [10 10] [11 10]])))]
        (is (= [[6 5] []] ((ate w td/reconcile-sequential) "Ana")) "so the next one is taken")))
    (testing "and one that is walled in on the way there neither: they eat where they are"
      (let [w (loop [w (with [[11 11]])]
                (if (= :go-to-seat (:phase (:job (named w "Ana")))) w (recur (td/reconcile-sequential w job/advance-delta))))
            w (update w :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) g [[10 11] [10 10] [11 10]])))]
        (is (= [:ate-without-table] (second ((ate w td/reconcile-sequential) "Ana"))))))))

(deftest its-need-is-shown-wherever-needs-are
  (let [w     (entity/add-entity (colony) (raider "Grub" [1 1]))
        w     (entity/update-entity w (:id (named w "Ana")) assoc-in [:needs :pretend/plunder] 0.4)
        table (people/table w {:tab :everyone :sort :pretend/plunder})]
    (is (= [:mood :pretend/plunder :food :rest] (map :id (people/bars (named w "Ana")))) "in its order")
    (is (= [["Bo" {:n 0 :tone :bad}] ["Ana" {:n 40 :tone nil}]] (map (juxt :name #(get-in % [:needs :pretend/plunder])) table)) "one can sort by it")
    (is (empty? (people/bars (named w "Grub"))) "how strangers feel is not ours to know")))

(deftest its-trouble-is-shown-in-its-turn
  (let [w    (colony)
        id   (:id (named w "Ana"))
        w    (assoc-in w [:pretend/raids :robbed id] true)
        says (fn [w] (:says (alerts/trouble w (entity/entity w id))))
        hurt (fn [severity] (entity/update-entity w id assoc :health [{:def :cut :part :torso :severity severity :age 1}]))]
    (is (= ["was robbed" "was robbed" "is bleeding to death"] (map says [w (hurt 2.0) (hurt 28.0)])) "worse than a scratch")
    (is (= [id] (map :id (filter #(= "was robbed" (:says (alerts/trouble w %))) (entity/colonists w)))))))

(deftest whoever-is-under-its-spell-is-left-alone
  (let [w    (entity/update-entity (colony) (:id (named (colony) "Ana")) merge {:spellbound true :needs {:food 0.5 :rest 0.5 :recreation 0.5}})
        w    (entity/update-entity w (:id (named w "Bo")) assoc :needs {:food 0.5 :rest 0.5 :recreation 0.5})
        w'   (ticks w 130)
        left (fn [who k] (get-in (named w' who) [:needs k]))]
    (is (= [true false] (map #(think/beside-themselves? w (named w %)) ["Ana" "Bo"])))
    (is (= 0.5 (left "Ana" :recreation)) "they are not bored")
    (is (every? #(< (double (left "Bo" %)) 0.5) [:food :recreation]))
    (is (< (double (left "Ana" :food)) 0.5))))

(deftest it-has-a-kind-of-zone
  (let [[w id] (zone/paint (colony) :pretend/pit [0 0] [4 1] :props {:depth 3})
        cells  (fn [w] (into {} (map (juxt :depth (comp count :cells))) (zone/zones w :pretend/pit)))
        view   (fn [w id] (colony-panes/pane (colony-panes/frame [1280 800] w {:selected-zone id}) :zone))
        said   (colony-panes/words (view w id))]
    (is (= {3 4} (cells w)) "where its rule lets it")
    (is (= {3 4 6 2} (cells (first (zone/paint w :pretend/pit [6 0] [6 1] :props {:depth 6})))))
    (is (every? #(str/includes? said %) ["Pit 1" "It is 3 deep." "Nobody in it" "Deeper" "Delete"]))
    (is (some #{"  Pit 1: 3 deep"} (inspect/describe-tile w [3 0])))
    (testing "painted and changed by the player"
      (colony-panes/with-atoms
       (fn []
         (reset! world/world (colony))
         (command/paint-zone! :pretend/pit [0 0] [8 0])
         (is (= {3 6} (cells @world/world)) "the first takes what it can, and nothing is left for the second")
         (colony-panes/click! (view @world/world 1) "Deeper")
         (is (= {4 6} (cells @world/world))))))
    (testing "what the game has lost is mended, or goes, and a kind that is gone goes too"
      (let [old (fn [z] (gone/cleared (assoc (colony) :zones [(merge {:id 1 :kind :pretend/pit :cells #{[3 3]}} z)])))
            see (fn [w] [(map :depth (zone/zones w)) (get-in (first (letters/letters w)) [:params :what])])]
        (is (= [[[3] nil] [[6] "the bottom of a pit"] [[] "a pit"] [[] "zone x1"]]
               (map (comp see old) [{:depth 3} {:depth 99} {:depth 100} {:kind :nobodys/moat}])))))))

(deftest what-it-remembers-of-things-that-are-gone-is-mended
  (let [w (gone/cleared (assoc-in (colony) [:pretend/raids :lost] true))]
    (is (= {:ticks 0 :deaths []} (:pretend/raids w)))
    (is (= "a chest of theirs" (get-in (first (letters/letters w)) [:params :what])))))

(deftest nobody-goes-near-its-snare-of-their-own-accord
  (let [w (assoc-in (colony) [:pretend/raids :snare] [5 5])]
    (is (= [true false] (map #(think/unsafe? w %) [[5 5] [6 5]])))
    (is (some #{{:label "Snare" :color [1 0 0] :rect [160.0 192.0 32.0 32.0]}} (hitboxes/shapes w [0 0 8 8] 32 12)))))

(deftest a-script-can-do-its-deed
  (is (= [3 [5 6] 1] (get-in (triggers/act (colony) {:do :pretend/ambush :size 3} {:place [5 6 2 2]} 1) [:pretend/raids :ambush]))))

(deftest it-has-a-line-under-the-stock
  (is (= [] (:notes (stock/shown (colony)))))
  (is (= ["They have 3 of our crates."] (:notes (stock/shown (assoc-in (colony) [:pretend/raids :loot] 3))))))

(deftest its-letter-can-be-answered
  (let [w       (letters/post (colony) {:def :pretend/raid :about {:pretend/ransom 50}})
        letter  (first (letters/letters w))
        [pay]   (letters/answers w letter)
        paid    ((:do pay) w (:id letter))]
    (is (= ["Pay" "Fight"] (map :label (letters/answers w letter))))
    (is (letters/question? w letter))
    (is (not (letters/question? w (dissoc letter :about))) "news of a raid are no question")
    (is (= [50 []] [(get-in paid [:pretend/raids :paid]) (letters/letters paid)]))
    (testing "it stands with what needs the player"
      (is (= [[:letter (:id letter)]] (map :key (side-list/needs w))))
      (is (= [:needs] (map :id (filter (fn [g] (some #(= [:letter (:id letter)] (:key %)) (:lines g))) (side-list/groups w))))))))

(deftest a-doctor-sees-to-its-illness
  (let [ill   (fn [w who x] (entity/update-entity w (:id (named w who)) health/with-condition :pretend/shakes x))
        asks  (fn [x] ((juxt health/emergency? health/needs-tending? health/wounded?) (named (ill (colony) "Ana" x) "Ana")))
        needs #(reduce (fn [w p] (entity/update-entity w (:id p) assoc :needs {:food 1.0 :rest 1.0} :work-priorities {:pretend/party 0})) % (entity/colonists %))]   ; or they would dance
    (is (= [[true true true] [false true true] [false false true]] (map asks [0.6 0.4 0.1])) "at once, soon, or rest alone")
    (is (not (health/wounded? (named (colony) "Ana"))))
    (testing "what cannot wait comes first, but for blood"
      (let [cut   (fn [severity] (fn [p] (assoc p :health [{:def :cut :part :torso :severity severity :age 1}])))
            after (fn [x severity] (let [p (health/treated (colony) nil ((cut severity) (named (ill (colony) "Ana" x) "Ana")) 0.5)]
                                     [(health/condition p :pretend/shakes) (boolean (:tended? (first (:health p))))]))]
        (is (= [0.5 false] (after 0.75 2.0)))
        (is (= [0.75 true] (after 0.75 28.0)) "they bleed to death")
        (is (= [0.375 true] (after 0.375 2.0)) "one that can wait")))
    (testing "they lie down for it, are treated until it is over, and get up"
      (let [days  (iterate simulation/tick (ill (needs (colony)) "Ana" 0.8))
            ana   #(named % "Ana")
            first-of (fn [pred] (first (keep-indexed (fn [i w] (when (pred w) i)) (take 4000 days))))]
        (is (= "Ana needs a doctor at once" (:label (alerts/emergency-alert (first days) (entity/colonists (first days))))))
        (is (< (first-of #(:patient? (:job (ana %)))) 5))
        (is (< (first-of #(= :tend (:type (:job (named % "Bo"))))) 300) "after a stroll, at most")
        (is (some? (first-of #(< (health/condition (ana %) :pretend/shakes) 0.3))) "three treatments")
        (is (not (health/needs-tending? (ana (nth days 4000)))))
        (is (not= :sleep (:type (:job (ana (nth days 4000))))) "with no bed to rest in")))
    (testing "in an emergency also when there is nobody to do it"
      (let [alone (fn [x] (let [w (ill (needs (colony)) "Ana" x)]
                            (:patient? (:job (named (nth (iterate simulation/tick (entity/remove-entity w (:id (named w "Bo")))) 5) "Ana")))))]
        (is (= [true nil] [(alone 0.8) (alone 0.4)]))))))

(deftest it-has-a-word-to-say-about-a-cell
  (is (some #{"  Smells of raiders"} (inspect/describe-tile (colony) [9 9])))
  (is (not-any? #(str/includes? % "raiders") (inspect/describe-tile (colony) [9 8]))))

(deftest its-order-comes-before-going-there
  (let [w (entity/add-entity (colony) (raider "Grub" [1 1]))]
    (reset! world/world w)
    (ui/set-mode! :select)
    (ui/select! (:id (named w "Ana")))
    (command/right-click! 1 1)
    (is (= [1 1] (:taunts (named @world/world "Ana"))))
    (is (nil? (:job (named @world/world "Ana"))))
    (command/right-click! 2 3)
    (is (= [2 3] (get-in (named @world/world "Ana") [:job :target])) "elsewhere they just go")
    (testing "and nobody orders a raider about"
      (ui/select! (:id (named w "Grub")))
      (command/right-click! 2 3)
      (is (nil? (:job (named @world/world "Grub")))))))

(deftest something-can-be-done-with-its-people
  (let [w     (entity/add-entity (colony) (raider "Grub" [1 1]))
        grub  (:id (named w "Grub"))
        pane  (fn [who] (colony-panes/pane (colony-panes/frame [1280 800] w {:chosen [(:id (named w who))]}) [:actions 0]))]
    (is (str/includes? (colony-panes/words (pane "Grub")) "Bribe"))
    (is (not (str/includes? (colony-panes/words (pane "Ana")) "Bribe")))
    (reset! world/world w)
    (ui/select! grub)
    (colony-panes/click! (pane "Grub") "Bribe")
    (is (:bribed? (named @world/world "Grub")))))

(deftest its-buttons-are-there
  (let [magic (first (filter #(= :magic (:id %)) (build-pane/categories)))]
    (is (= [:build/totem :pretend/hex :pretend/frost] (map :id (:tools magic))) "a building needs no more than its def")
    (is (= "Frost" (:label (tools/tool :pretend/frost))))
    (is (= :totem (:builds (tools/tool :build/totem))))
    (let [grub (raider "Grub" [1 1])]
      (is (= [{:type :note :s "Nothing yet"}] (detail/rows (colony) grub :pretend/loot)))
      (is (= [:skills :health :pretend/loot] (remove #{:gear} (map :id (detail/tabs (colony) grub)))) "after the core's own")
      (is (not-any? #{:pretend/loot} (map :id (detail/tabs (colony) (named (colony) "Ana")))) "only raiders loot"))))

(deftest it-has-a-pane-on-its-screen
  (is (= [[0 0 960 40]] (map :rect (scene/look {:screen :pretend :room [960 600]})))))

(deftest it-shines-hurries-and-has-a-part-in-the-map
  (let [night (assoc (colony) :clock 22500)                 ; midnight
        w     (entity/add-entity night (raider "Grub" [2 2]))]
    (is (light/dark? night [3 3]))
    (is (not (light/dark? w [3 3])) "their torch counts as light, with no word of it in sim.light")
    (is (= [1.0 9.0] (map #(:fog (weather/odds %)) [night w])) "and fog is likelier where they are")
    (is (= (* 2.0 (stats/stat (named w "Grub") :move-speed)) (stats/stat-now w (named w "Grub") :move-speed)))
    (let [w (ticks (assoc w :clock 0) 11)
          grub (:pos (named w "Grub"))]
      (is (< 2.0 (- (heat/degrees w grub) (heat/degrees w [0 11]))) "and it is warm by them"))
    (let [w (ticks (assoc w :clock 74) 1)]
      (is (= 0.1 (wet/share w (:pos (named w "Grub")))) "and wet"))
    (is (= [true false] (map #(pathgrid/shuns? w %) [[0 0] [1 0]])))
    (is (= {:cursed {[1 1] 7} :wails 1} (select-keys (:pretend/raids (elements/pour w [[1 1]] {:pretend/curse 7})) [:cursed :wails]))
        "and what they throw lands before anything reacts to it")
    (is (:pretend/camp (worldgen/generate (world/initial-world {:width 40 :height 40}) {:seed 1})))))

;; --- the rules -------------------------------------------------------------

(deftest the-order-of-loading-does-not-matter
  (let [entries [{:id :b :order 20 :gives 1} {:id :c :order 10} {:id :a :order 20} {:id :d}]
        added   (fn [entries]
                  (doseq [e entries] (plug/add! :think/idle (assoc e :give (constantly nil))))
                  (let [ids (filterv #{:a :b :c :d} (map :id (plug/entries :think/idle)))]
                    (doseq [{:keys [id]} entries] (plug/remove! :think/idle id))
                    ids))]
    (is (= [:c :a :b :d] (added entries) (added (reverse entries))))))

(deftest what-does-not-fit-is-refused
  (is (thrown-with-msg? Exception #"no point :nowhere" (plug/add! :nowhere {:id :x})))
  (is (thrown-with-msg? Exception #"lacks \[:hear\]" (plug/add! :event {:id :x :on :pawn-died})))
  (testing "the id of somebody else"
    (is (thrown-with-msg? Exception #"belongs to sim.simulation"
                          (plug/add! :event {:id :grief :on :pawn-died :hear (fn [w _] w)}))))
  (testing "content that somebody else has"
    (let [before (defs/thing :wall)]
      (with-redefs [sim.defs/read-resource (let [read @#'sim.defs/read-resource]
                                             #(if (= "defs/thief.edn" %1) {:thing {:wall {}}} (apply read %1 %&)))]
        (is (thrown-with-msg? Exception #"there is one already" (defs/add-content! "defs/thief.edn"))))
      (defs/load!)
      (is (= before (defs/thing :wall)) "and nothing of it stays"))))

(deftest a-view-is-made-anew-only-when-something-changes
  (let [made (atom 0)
        view (plug/view :think/idle (fn [es] (swap! made inc) (count es)))
        n    (long (view))]
    (view)
    (is (= 1 @made))
    (plug/add! :think/idle {:id ::more :give (constantly nil)})
    (is (= (inc n) (view)))
    (plug/remove! :think/idle ::more)
    (is (= n (view)))))

;; --- what is really there --------------------------------------------------

(deftest a-people-wears-and-gives-what-there-is
  (doseq [[id {:keys [dress goods]}] (defs/all :faction)]
    (doseq [[k part] dress]
      (is (= (look/layers k :no-such-key) (:layer (defs/look part))) [id k part]))
    (doseq [item (keys goods)]
      (is (= :item (:kind (defs/thing item))) [id item]))))

(deftest everything-plugged-in-refers-to-something
  (let [ids    (fn [point] (set (map :id (plug/entries point))))
        absent (fn [wanted have] (set/difference (set wanted) (set have)))]
    (is (= #{} (absent (mapcat (comp keys :work) (plug/entries :work/giver)) (ids :work/type))))
    (is (= #{} (absent (map :work (plug/entries :work/skilled)) (ids :work/type))))
    (is (= #{} (absent (ids :work/type) (mapcat (comp keys :work) (plug/entries :work/giver)))) "no work without any")
    (is (= (ids :incident) (defs/ids :incident)) "an incident is content and code, under one id")
    (is (= #{} (absent (map :in (tools/tools)) (ids :architect))))
    (is (= #{} (absent (map :at (plug/entries :layer)) [:land :ground :air :marks])))
    (is (= #{} (absent (map :sign (plug/entries :action)) signs/all)))
    (is (= #{} (absent (map :severity (plug/entries :alert)) [:critical :warn :note :advice])))
    (is (= #{} (absent (keep :tab (plug/entries :alert)) (ids :detail-tab))))))
