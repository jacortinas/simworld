(ns sim.social.talk
  "Colonists talk: when, to whom, and what about. RimWorld's rules, its ticks halved like
   everywhere here.

   Every person wants to talk to somebody now and then, some nine times a day if they were
   awake for all of it. They look for company within six cells that they can see, and if there
   is none they keep looking until there is, so people who work apart make up for it at the
   fire. It takes no time and stops nobody from anything: they talk while they walk, work and
   eat. Whoever sleeps, is down or is in the middle of a brawl neither talks nor is talked to;
   in a mental break people still do.

   Which kind of talk it is hangs on how the two fit and on what the one who speaks thinks of
   the other. Everybody has their turn in the same tick, once a second, so that who is near
   whom is worked out only once for all."
  (:require
   [sim.curve          :as curve]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.health         :as health]
   [sim.log            :as log]
   [sim.plug           :as plug]
   [sim.rest           :as rest]
   [sim.rng            :as rng]
   [sim.roof-support   :as roof-support]
   [sim.skill          :as skill]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]
   [sim.social.words   :as words]))

(set! *warn-on-reflection* true)

(def ^:const every "Ticks from one round of talking to the next." 30)
(def ^:const ^:private silence "Ticks without a word after a talk, for both." 160)
(def ^:const ^:private mean-wait "Mean ticks from then until somebody wants to talk again." 3300)
(def ^:const ^:private earshot "Cells." 6)

;; ---------------------------------------------------------------------------
;; With whom.
;; ---------------------------------------------------------------------------

(defn- sociable? [world pawn]
  (and (:pos pawn)
       (not (health/downed? pawn))
       (not (rest/asleep? pawn))
       (nil? (brawl/foe world (:id pawn)))))

(defn sees?
  "Is there nothing between the cells `from` and `to` that one cannot see through: rock, a
   wall, or a door, open or not? (That is also what holds a roof up.)"
  [world [x0 y0] [x1 y1]]
  (let [x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        dx (Math/abs (- x1 x0))
        dy (Math/abs (- y1 y0))
        sx (if (< x0 x1) 1 -1)
        sy (if (< y0 y1) 1 -1)]
    (loop [x x0, y y0, off (- dx dy)]
      (cond
        (and (= x x1) (= y y1))                                                   true
        (and (not (and (= x x0) (= y y0))) (roof-support/holds? world x y)) false
        :else (let [e2  (* 2 off)
                    x?  (> e2 (- dy))
                    y?  (< e2 dx)]
                (recur (if x? (+ x sx) x) (if y? (+ y sy) y)
                       (cond-> off x? (- dy) y? (+ dx))))))))

(defn- block [[x y]] [(quot (long x) (long earshot)) (quot (long y) (long earshot))])

(defn- company
  "The ids of the people `pawn` could talk to, in order. `blocks` are the sociable ones by the
   square of the map they are in."
  [world blocks {:keys [id pos]}]
  (let [[px py] pos
        [bx by] (block pos)]
    (sort (for [dx [-1 0 1] dy [-1 0 1]
                other (blocks [(+ (long bx) (long dx)) (+ (long by) (long dy))])
                :let  [[x y] (:pos other)
                       ox (- (long x) (long px)) oy (- (long y) (long py))]
                :when (and (not= id (:id other))
                           (<= (+ (* ox ox) (* oy oy)) (* (long earshot) (long earshot)))
                           (nil? (brawl/foe world (:id other)))
                           (sees? world pos (:pos other)))]
            (:id other)))))

;; ---------------------------------------------------------------------------
;; What kind of talk.
;; ---------------------------------------------------------------------------

(def ^:private unkind-by-opinion
  "How much likelier an unkind word is, by what the speaker thinks of the other."
  [[-100 6.0] [-50 4.0] [-25 2.0] [0 1.0] [50 0.1] [100 0.0]])

(def ^:private unkind-by-fit
  [[-2.5 4.0] [-1.5 3.0] [-0.5 2.0] [0.5 1.0] [1.0 0.75] [2.0 0.5] [3.0 0.4]])

(defn- manner
  "How much likelier than most `pawn` is to be `tone`, by their traits."
  ^double [pawn tone usual]
  (let [theirs (keep #(get-in (defs/trait %) [:manner tone]) (:traits pawn))]
    (if (seq theirs) (double (reduce * 1.0 theirs)) (double usual))))

(defn weight
  "How likely `a` is to have this `talk` (a def) with `b`, against the others."
  ^double [world {:keys [weight by-fit tone]} a b]
  (let [fit (opinion/fit world a b)]
    (* (double weight)
       (if by-fit (curve/at by-fit fit) 1.0)
       (case tone
         :unkind (* (manner a :unkind 1)
                    (curve/at unkind-by-opinion (opinion/opinion world a b))
                    (curve/at unkind-by-fit fit))
         :kind   (manner a :kind 0)
         1.0))))

(defn- kinds "Every kind of talk there is, in order." [] (sort (defs/ids :talk)))

;; ---------------------------------------------------------------------------
;; The talk.
;; ---------------------------------------------------------------------------

(defn impact
  "How much the words of `pawn` leave with others: 0.82 with no Social skill, 1.37 at the
   highest level. Somebody without skills at all is like anybody."
  ^double [pawn]
  (if-let [{:keys [level]} (get-in pawn [:skills :social])]
    (+ 0.82 (* 0.0275 (double level)))
    1.0))

(defn- learn
  "The world after the pawn with this id got `xp` better at talking."
  [world {:keys [id skills]} xp]
  (if-let [{:keys [skills leveled?]} (when xp (skill/gain-xp skills :social xp))]
    (cond-> (entity/update-entity world id assoc :skills skills)
      leveled? (log/append {:type :skill/level-up :pawn id :skill :social :level (get-in skills [:social :level])}))
    world))

(defn talk
  "The world after `a` had a talk of `kind` with `b`: both remember it, the speaker gets better
   at it, and `b` may answer with their fists. `seed` is for what was said."
  [world kind a b seed]
  (let [clock (:clock world 0)
        def   (defs/entry :talk kind)
        says  (words/sentence world def a b seed)
        [r _] (rng/next-double (rng/derive-seed seed 5))
        feel  (fn [w who about]
                (entity/update-entity w (:id who) opinion/remember clock about (:leaves def) (impact about)))
        world (-> (reduce #(entity/update-entity %1 (:id %2) update :social
                                                 (fn [s] (-> (assoc s :last clock) (dissoc :wants?))))
                          world [a b])
                  (words/note kind (:id a) (:id b) says)
                  (feel b a)
                  (cond-> (:both def) (feel a b))
                  (learn a (:xp def)))
        [a b] (map #(entity/entity world (:id %)) [a b])]
    (if (< (double r) (brawl/chance world (:fight def) a b))
      (brawl/start world a b says)
      world)))

(defn- wants-to-talk? [world {:keys [id social]}]
  (or (:wants? social)
      (< (double (first (rng/next-double (rng/derive-seed (:rng-seed world 0) (:clock world 0) id 50))))
         (/ (double every) (double mean-wait)))))

(defn- turn
  "The world after the pawn with this id has had their turn: they talk to somebody, if they
   want to and there is anybody."
  [world blocks id]
  (let [{:keys [social] :as pawn} (entity/entity world id)
        clock (long (:clock world 0))]
    (if-not (and (< (long silence) (- clock (long (:last social (- (inc (long silence)))))))
                 (wants-to-talk? world pawn))
      world
      (let [seed      (rng/derive-seed (:rng-seed world 0) clock id 51)
            [with s]  (rng/pick seed (company world @blocks pawn))
            other     (some->> with (entity/entity world))
            [kind s]  (when other (rng/pick-weighted s (kinds) #(weight world (defs/entry :talk %) pawn other)))]
        (cond
          kind              (talk world kind pawn other s)
          (:wants? social)  world
          :else             (entity/update-entity world id assoc-in [:social :wants?] true))))))

(defn talk-system
  "Normal band, once every `every` ticks: a round of talking."
  [world _due]
  (if-not (zero? (mod (long (:clock world 0)) (long every)))
    world
    (let [people (filterv #(sociable? world %) (entity/colonists world))
          blocks (delay (group-by (comp block :pos) people))]
      (reduce #(turn %1 blocks (:id %2)) world people))))

(plug/add! :tick/normal {:id :talk :run talk-system})
