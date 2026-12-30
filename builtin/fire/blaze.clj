(ns fire.blaze
  "What the player hears of a fire near what is theirs: a letter that stops the game when it
   starts, an alert for as long as it burns, and a letter when it is over that says what it took.
   All of it happened: what lit it, who was nearest and what they were doing, what is gone.

   Two plain, saved values. (:blaze world) is the fire of now, {:since tick :seen tick :lost {what
   units} :dead [name]}, nil when there is none. (:sparked world) is the last thing that may
   have lit one, {:at cell :tick tick :says s}."
  (:require
   [clojure.string   :as str]
   [sim.calendar     :as calendar]
   [sim.defs         :as defs]
   [sim.doing        :as doing]
   [sim.entity       :as entity]
   [fire.fire         :as fire]
   [fire.firefighting :as firefighting]
   [sim.letters      :as letters]
   [sim.plug         :as plug]
   [sim.record       :as record]
   [sim.schedule     :as schedule]
   [sim.think        :as think]
   [sim.tile         :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private over-after "Ticks without a flame until a fire counts as over." calendar/ticks-per-hour)

(defn- first-name [nm] (first (str/split (str nm) #" ")))

(defn- on-fire
  "The cells whose fires matter, the largest first."
  [world]
  (sort-by #(- (fire/size world %)) (filter #(pos? (fire/size world %)) (firefighting/to-fight world))))

;; ---------------------------------------------------------------------------
;; How it started
;; ---------------------------------------------------------------------------

(defn- note-spark [says]
  (fn [world {:keys [at] :as event}]
    (assoc world :sparked {:at at :tick (:clock world 0) :says (says event)})))

(defn- cause
  "What lit the fire on `cell`, if anybody can tell."
  [{:keys [sparked clock]} cell]
  (when (and sparked
             (< (- (long clock) (long (:tick sparked))) (long calendar/ticks-per-hour))
             (<= (long (think/manhattan cell (:at sparked))) 10))
    (:says sparked)))

(defn- what-lit-it
  "`world` with what lit the fire on `cell` in the record, if anybody can tell."
  [world cell]
  (let [lit (cause world cell)]
    (cond-> world lit (record/add (record/now world [:blaze]) {:lit lit}))))

(defn- what-burns [world [x y :as cell]]
  (let [thing (ffirst (fire/fuel world cell))]
    (or (some-> thing :def defs/thing-label)
        (str/capitalize (name (tile/tile-at (:grid world) x y))))))

(defn- nearest
  "Who of ours is nearest to `cell`, and what they are doing."
  [world cell]
  (when-let [who (first (sort-by (juxt #(think/manhattan cell (:pos %)) :id) (filter :pos (entity/colonists world))))]
    (str "Nearest to it: " (first-name (:name who)) ", " (str/lower-case (doing/says world who)) ".")))

(defn- tell-of-it [world cell]
  (letters/post world {:def     :fire
                       :targets [cell]
                       :params  {:what (what-burns world cell)
                                 :told (str/join " " (keep identity [(cause world cell) (nearest world cell)]))}}))

;; ---------------------------------------------------------------------------
;; What it took
;; ---------------------------------------------------------------------------

(defn- called
  "What the letter counts `thing` as, and how many it is."
  [{:keys [kind def count]}]
  (case kind
    :tree ["plant" 1]
    :item [(str/lower-case (defs/thing-label def)) (or count 1)]
    [(str/lower-case (defs/thing-label def)) 1]))

(defn- lose
  "While there is a fire near what is ours, all that burns is counted, wherever it stood."
  [world {:keys [thing]}]
  (if (and (:blaze world) (some #(pos? (fire/size world %)) (entity/footprint thing)))
    (let [[what n] (called thing)]
      (update-in world [:blaze :lost [(:kind thing) what]] (fnil + 0) n))
    world))

(defn- mourn [world {:keys [name cause faction]}]
  (cond-> world
    (and (:blaze world) (= :burn cause) (nil? faction))
    (update-in [:blaze :dead] (fnil conj []) (first-name name))))

(defn- listed [words]
  (if (next words) (str (str/join ", " (butlast words)) " and " (last words)) (first words)))

(defn- amount
  "\"3 wood walls\", \"75 wood\"."
  [[[kind what] n]]
  (str n " " what (when (and (not= :item kind) (< 1 (long n))) "s")))

(defn- tell-the-end [world {:keys [since seen lost dead]}]
  (if (and (empty? lost) (empty? dead))
    world
    (letters/post world {:def    :fire-over
                         :params {:span (calendar/span (- (long seen) (long since)))
                                  :lost (if (seq lost) (listed (map amount (sort-by (juxt (comp - val) key) lost))) "nothing that was built or stored")
                                  :dead (if (seq dead) (str "It also took " (listed dead) ".") "Everybody got out alive.")}})))

(defn blaze-system
  "Normal band. In the record somebody who caught fire may have begun it before this has seen any
   (fire.burning), so it is over there whenever there is none here."
  [{:keys [blaze] :as world} _due]
  (let [clock (long (:clock world 0))]
    (if-not (and (or blaze (seq (:fires world)) (record/now world [:blaze])) (schedule/due? clock fire/every 0))
      world
      (if-let [cell (first (on-fire world))]
        (-> (cond-> world (nil? blaze) (tell-of-it cell))
            (record/begin {:kind :blaze :cell cell})
            (cond-> (nil? blaze) (what-lit-it cell))
            (assoc :blaze (assoc (or blaze {:since clock}) :seen clock)))
        (if (and blaze (<= (- clock (long (:seen blaze))) (long over-after)))
          world
          (-> (cond-> world blaze (tell-the-end blaze))
              (assoc :blaze nil)
              (record/over [:blaze])))))))

;; ---------------------------------------------------------------------------
;; Alerts
;; ---------------------------------------------------------------------------

(defn- fire-alert [world _colonists]
  (when-let [cells (seq (on-fire world))]
    (let [n (count cells)]
      {:count n :cells [(first cells)] :label "Fire" :value (str n (if (= 1 n) " tile" " tiles"))})))

(defn- people-alert [_world colonists]
  (when-let [alight (seq (filter :burning colonists))]
    {:count    (count alight)
     :pawn-id  (:id (first alight))
     :pawn-ids (mapv :id alight)
     :label    (if (next alight) (str (count alight) " are on fire") (str (first-name (:name (first alight))) " is on fire"))}))

;; ---------------------------------------------------------------------------

(plug/add! :state {:id :blaze :fresh (constantly nil)})
(plug/add! :state {:id :sparked :fresh (constantly nil)})
(plug/add! :event {:id :lightning-lit :on :struck :hear (note-spark (constantly "Lightning struck there."))})
(plug/add! :event {:id :torch-lit :on :torch-fell
                   :hear (note-spark #(str (first-name (:name %)) " went down there with a lit torch in hand."))})
(plug/add! :event {:id :fire-losses :on :destroyed :hear lose})
(plug/add! :event {:id :fire-deaths :on :pawn-died :hear mourn})
(plug/add! :tick/normal {:id :blaze :order 161 :run blaze-system})
(plug/add! :alert {:id :on-fire :order 5 :severity :critical :sign :fire :tab :health :detect people-alert
                   :says "Whoever is on their feet rolls it out in seconds. Somebody who is down needs another to beat it out, and soon."})
(plug/add! :alert {:id :fire :order 6 :severity :critical :sign :fire :detect fire-alert
                   :says "Everybody with [Fire work](work) goes to a [fire](fire) near what is yours. They cannot get at one in a [burning room](burning-room)."})
