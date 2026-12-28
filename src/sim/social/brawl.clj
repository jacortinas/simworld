(ns sim.social.brawl
  "Two colonists go for each other with their fists. RimWorld's rules: who has been slighted or
   insulted may answer with blows, likelier the less they think of the other; each strikes
   every other second, and it is over when one of them is beaten, or once both have had enough.

   Who fights whom is world state, one entry for the two of them, so that it always starts and
   ends for both: (:brawls (:social world)) is [{:who [id id] :since tick :hit {id tick} :fact id}],
   whoever began it first; :fact is what the record knows it as. It is a state they cannot help
   (:think/state), its job is to get to the other and strike, and a blow is an event: what it
   does to the other is done here."
  (:require
   [clojure.string     :as str]
   [sim.curve          :as curve]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.events         :as events]
   [sim.health         :as health]
   [sim.job            :as job]
   [sim.letters        :as letters]
   [sim.log            :as log]
   [sim.movement       :as movement]
   [sim.pathgrid       :as pathgrid]
   [sim.plug           :as plug]
   [sim.record         :as record]
   [sim.rng            :as rng]
   [sim.skill          :as skill]
   [sim.social.opinion :as opinion]
   [sim.social.words   :as words]
   [sim.think          :as think]
   [sim.tick-delta     :as td]))

(set! *warn-on-reflection* true)

(defn brawls [world] (:brawls (:social world)))

(defn- brawl-of [world id]
  (some #(when (some #{id} (:who %)) %) (brawls world)))

(defn foe
  "The id of whoever the pawn with this id is brawling with, or nil."
  [world id]
  (when-let [{:keys [who]} (brawl-of world id)]
    (first (remove #{id} who))))

(defn- roll
  "A number in 0..1 for what `who` do now, `salt` telling one such number from another."
  ^double [world who salt]
  (double (first (rng/next-double
                  (apply rng/derive-seed (:rng-seed world 0) (:clock world 0) salt who)))))

(def ^:const ^:private fist "What a fist does, in points, give or take a fifth." 8.2)

(defn- battered?
  "Could the next blow be the death of `pawn`? OURS, not RimWorld's: there one goes on until
   the other is down, and with a fist that kills in one brawl of twenty. Nobody here is beaten
   to death over soup."
  [pawn]
  (some (fn [[part {:keys [hp vital? inside]}]]
          (and vital? (not inside)
               (<= (* (double hp) (health/part-health pawn part)) (* 1.2 (double fist)))))
        (:parts (defs/body :humanlike))))

(defn- up-to-it?
  "Can somebody fight, or go on doing so? Whoever breaks down, falls asleep, is off their feet
   or has had a real beating does not."
  [pawn]
  (and pawn (:pos pawn)
       (entity/ours? pawn)
       (not (:mental-state pawn))
       (not (health/lying? pawn))
       (not (battered? pawn))))

;; ---------------------------------------------------------------------------
;; How it begins.
;; ---------------------------------------------------------------------------

(def ^:private by-opinion
  "How much likelier somebody is to hit back at whom they have this opinion of."
  [[-100 4.0] [0 1.0] [100 0.6]])

(def ^:private by-years
  "The young do not hit the old, nor the old the young."
  [[10 1.0] [50 0.25]])

(defn- able
  "How much of the wish to fight is left by hands or legs that work this well."
  ^double [capacity]
  (max 0.0 (min 1.0 (/ (- (double capacity) 0.3) 0.7))))

(defn chance
  "How likely it is that `b` answers what `a` has just said, in a talk with this :fight, with
   their fists. OURS: nobody goes for somebody in a sickbed, or from one."
  ^double [world fight a b]
  (if-not (and fight (up-to-it? a) (up-to-it? b))
    0.0
    (min 1.0
         (* (double fight)
            (able (health/capacity b :manipulation))
            (able (health/capacity b :moving))
            (curve/at by-opinion (opinion/opinion world b a))
            (curve/at by-years (Math/abs (- (double (:age a 0)) (double (:age b 0)))))
            (double (reduce * 1.0 (map #(get-in (defs/trait %) [:manner :fights] 1.0) (:traits b))))))))

(defn start
  "`b` goes for `a`, who has just done what `why` tells. Both let go of everything else."
  [world a b why]
  (let [ids         [(:id b) (:id a)]
        [an bn]     (words/called a b)
        drop-it-all (fn [w id]
                      (-> (entity/drop-carried w id)
                          (entity/update-entity id assoc :job nil :idle-until nil)))
        [world said]  (record/note world {:kind :words :who (:id a) :to (:id b) :says why})
        [world brawl] (record/note world {:kind :brawl :who (:id b) :to (:id a) :because [said]})]
    (-> (reduce drop-it-all world ids)
        (update-in [:social :brawls] (fnil conj []) {:who ids :since (:clock world 0) :fact brawl})
        (words/note :brawl (:id b) (:id a) (str "That was one too many: " bn " went for " an "."))
        (letters/post {:def :brawl :subject (str bn " and " an) :targets ids
                       :params {:why why :a an :b bn}})
        (log/append {:type :social/brawl :pawn (:id b) :with (:id a)}))))

;; ---------------------------------------------------------------------------
;; The fight: get to the other, and strike.
;; ---------------------------------------------------------------------------

(def ^:const strike-every "Ticks between two blows of one person, two seconds." 60)

(defn- brawl-job [_world _pawn _ctx]
  {:type :brawl :state :pending :priority :normal :source :auto-assigned :path nil :path-index 0})

(plug/add! :think/state {:id   :brawl
                         :when (fn [world pawn] (some? (foe world (:id pawn))))
                         :give brawl-job})

(defn- began?
  "Is it the pawn with this id who went for the other?"
  [world id]
  (= id (first (:who (brawl-of world id)))))

(defn- apart
  "Cells between two people: 1 is beside each other, corners included."
  ^long [a b]
  (let [[ax ay] (:pos a) [bx by] (:pos b)]
    (max (Math/abs (- (long ax) (long bx))) (Math/abs (- (long ay) (long by))))))

(defn- in-reach? [world a b]
  (let [[ax ay] (:pos a) [bx by] (:pos b)]
    (case (apart a b)
      0 true
      1 (pathgrid/step-open? (pathgrid/for-world world) ax ay bx by)
      false)))

(defn- beside
  "A cell next to `pawn` that they can step into, or nil."
  [world {[x y :as pos] :pos}]
  (let [open (pathgrid/for-world world)]
    (first (filter (fn [[nx ny]] (pathgrid/step-open? open x y nx ny))
                   (think/adjacent-passable world pos)))))

(defn- strike-delta
  "`pawn`, within reach, strikes when it is time to. Who began it strikes first, and the other
   half a turn later."
  [world pawn]
  (let [clock (long (:clock world))
        next  (get-in pawn [:job :next-blow]
                      (if (began? world (:id pawn)) clock (+ clock (quot (long strike-every) 2))))
        now?  (<= (long next) clock)]
    (td/delta (cond-> [(td/assoc-in-op (:id pawn) [:job :next-blow]
                                       (if now? (+ clock (long strike-every)) next))]
                now? (conj (td/event-op (events/event :blow {:pawn (:id pawn) :foe (foe world (:id pawn))})))))))

(defn- approach-delta
  "`pawn` goes to `cell`. Whoever they are after moves too, so the way is worked out anew when
   it leads somewhere else by now."
  [world {:keys [id job] :as pawn} cell]
  (if (and (:path job) (not= cell (peek (:path job))))
    (td/delta [(td/assoc-in-op id [:job :path] nil) (td/assoc-in-op id [:job :path-index] 0)])
    (let [[result d] (movement/walk-toward world pawn cell)]
      (if (= :failed result)
        (td/cat-delta d (job/mark-state-delta pawn :failed))
        d))))

(defmethod job/advance-delta :brawl
  [world {:keys [id job] :as pawn}]
  (let [other   (some->> (foe world id) (entity/entity world))
        second? (not (began? world id))]
    (cond
      (job/done? job) td/empty-delta
      (nil? other)    (job/mark-state-delta pawn :complete)

      ;; a step always ends before anything else begins
      (and (:move pawn) (<= (apart pawn other) 1))
      (td/delta (second (movement/glide pawn)))

      ;; two people in one cell are hard to tell apart: one makes room
      (and second? (= (:pos pawn) (:pos other)) (beside world pawn))
      (approach-delta world pawn (or (peek (:path job)) (beside world pawn)))

      (in-reach? world pawn other) (strike-delta world pawn)

      ;; with one cell between them only one steps into it
      (and second? (= 2 (apart pawn other)))
      (td/delta (second (movement/glide pawn)))

      :else (approach-delta world pawn (:pos other)))))

;; ---------------------------------------------------------------------------
;; A blow.
;; ---------------------------------------------------------------------------

(def ^:const ^:private xp-per-blow
  "What a swing teaches, whether it lands or not."
  400)

(defn- better-by
  "What it adds, in levels of the skill, to have more or less than whole hands, eyes, legs."
  ^double [pawn capacity levels]
  (* (double levels) (- (health/capacity pawn capacity) 1.0)))

(defn- fighting-level ^double [pawn] (double (get-in pawn [:skills :melee :level] 0)))

(defn hit-chance
  "The chance that a blow of `pawn` lands, if it is not dodged."
  ^double [pawn]
  (curve/at [[-20 0.05] [-10 0.10] [0 0.50] [10 0.80] [20 0.90]]
            (+ (fighting-level pawn) (better-by pawn :manipulation 12) (better-by pawn :sight 12))))

(defn dodge-chance
  "The chance that `pawn` is not there when it does."
  ^double [pawn]
  (curve/at [[5 0.0] [20 0.30]]
            (+ (fighting-level pawn) (better-by pawn :moving 18) (better-by pawn :sight 8))))

(defn- learn
  "The world after the pawn with this id has learned from having a go at somebody."
  [world {:keys [id skills]}]
  (if-let [{:keys [skills leveled?]} (skill/gain-xp skills :melee xp-per-blow)]
    (cond-> (entity/update-entity world id assoc :skills skills)
      leveled? (log/append {:type :skill/level-up :pawn id :skill :melee :level (get-in skills [:melee :level])}))
    world))

(defn- land
  "A fist of `a` lands on `b`: a bruise somewhere on the outside."
  [world a b]
  (let [ids    [(:id a) (:id b)]
        amount (* (double fist) (+ 0.8 (* 0.4 (roll world ids 31))))
        world' (health/apply-damage world (:id b) {:kind :bruise :amount amount :by (:id a) :because [(:fact (brawl-of world (:id b)))]}
                                    (apply rng/derive-seed (:rng-seed world 0) (:clock world) 32 ids)
                                    (complement :inside))]
    (if (entity/entity world' (:id b))
      (-> world'
          (entity/update-entity (:id b) opinion/remember (:clock world) a :struck-me 1.0)
          (update-in [:social :brawls]
                     (fn [all] (mapv #(cond-> % (some #{(:id b)} (:who %)) (assoc-in [:hit (:id b)] (:clock world))) all))))
      world')))

(defn- blow
  "Somebody strikes at whom they are brawling with."
  [world event]
  (let [a (entity/entity world (:pawn event))
        b (entity/entity world (:foe event))]
    (if-not (and a b (= (:id b) (foe world (:id a))))
      world
      (let [ids   [(:id a) (:id b)]
            hits? (and (< (roll world ids 33) (hit-chance a))
                       (>= (roll world ids 34) (dodge-chance b)))]
        (cond-> (learn world a)
          hits? (land a b))))))

(plug/add! :event {:id :brawl-blow :on :blow :hear blow})

;; ---------------------------------------------------------------------------
;; How it ends.
;; ---------------------------------------------------------------------------

(def ^:const ^:private at-least "Ticks before anybody has had enough." 210)
(def ^:const ^:private had-enough "Mean ticks from then until they have." 600)
(def ^:const ^:private asked-every 15)

(defn- over? [world {:keys [who since]}]
  (or (not-every? #(up-to-it? (entity/entity world %)) who)
      (let [clock (long (:clock world))]
        (and (<= (long at-least) (- clock (long since)))
             (zero? (mod clock (long asked-every)))
             (< (roll world who 35) (/ (double asked-every) (double had-enough)))))))

(defn- outcome
  "What is told of it afterwards: who won, if anybody, and who feels the better for it."
  [a b a-better? b-better?]
  (let [[an bn] (words/called a b)
        lost?   #(or (health/downed? %) (battered? %))]
    (str (cond (lost? a) (str bn " has beaten " an ". ")
               (lost? b) (str an " has beaten " bn ". ")
               :else              (str an " and " bn " fought it out. "))
         (cond (and a-better? b-better?) "They shook hands on it."
               a-better?                 (str an " feels better for it, " bn " does not.")
               b-better?                 (str bn " feels better for it, " an " does not.")
               :else                     "Neither of them is done with it."))))

(defn- finish
  "The brawl is over. If both are alive, each will think better or worse of the other for it."
  [world {:keys [who] :as brawl}]
  (let [world (update-in world [:social :brawls] #(into [] (remove #{brawl}) %))
        [a b] (map #(entity/entity world %) who)]
    (if-not (and a b)
      world
      (let [better? (fn [p q] (< (roll world [(:id p) (:id q)] 36) 0.5))
            [a? b?] [(better? a b) (better? b a)]
            keep-it (fn [w p q well?]
                      (entity/update-entity w (:id p) opinion/remember (:clock world) q
                                            (if well? :cleared-the-air :still-angry) 1.0))]
        (-> world
            (keep-it a b a?)
            (keep-it b a b?)
            (words/note :brawl (:id a) (:id b) (outcome a b a? b?))
            (log/append {:type :social/brawl-over :pawn (:id a) :with (:id b)}))))))

(defn- brawl-system
  "Normal band: ends the brawls that are over."
  [world _due]
  (reduce #(if (over? %1 %2) (finish %1 %2) %1) world (brawls world)))

(plug/add! :tick/normal {:id :brawls :run brawl-system})

(plug/add! :doing {:id :brawl :says (fn [world pawn _]
                                      (if-let [f (some->> (foe world (:id pawn)) (entity/entity world))]
                                        (str "Fighting " (first (words/called f pawn)))
                                        "Fighting"))})

(plug/add! :alert
           {:id :brawl :severity :warn :sign :alert :tab :social
            :says "Two who could not stand each other any longer. It ends by itself before a blow that could kill."
            :detect (fn [world _colonists]
                      (when-let [{:keys [who]} (first (brawls world))]
                        (let [[a b] (map #(entity/entity world %) who)]
                          (when (and a b)
                            {:count   (* 2 (count (brawls world)))
                             :pawn-id (:id a)
                             :pawn-ids [(:id a) (:id b)]
                             :label   (str (str/join " and " (words/called a b)) " brawl")}))))})
