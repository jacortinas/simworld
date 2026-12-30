(ns sim.health
  "Health: body parts, hediffs, derived capacities, bleeding, downed, dead.
   Phase 2 of the story-generator roadmap, the threat gate: 'shot in the left
   lung, bleeding' is the story, HP subtraction is not.

   STATE is three plain pawn fields (they save for free):
     :health [{:def :cut :part :left-leg :severity 7.0 :age 250 :tended? false} ...]
             (:age in ticks; a dressed wound also carries its :tend-quality 0..1, and one of
             ours :from, the id of the fact in the record that says how they came by it)
     :blood  0..1 (absent = 1.0, the pristine fast path)
     :malnutrition  0..1 (absent = 0.0), how far hunger has wasted them. It is of the whole
             body, not a wound: no bandage helps, and no bed. Only food does.
     :conditions {id 0..1}, whatever else is wrong with the whole body (absent = nothing). A
             system says how each comes and goes (`with-condition`); what its :stages do is
             content, as with malnutrition, and at 1 it kills.
   A part that is destroyed is gone for good: one {:def :missing} entry takes the place of
   its wounds (`missing?`). It never heals, and once dressed or old it asks for nothing.
   Injuries, diseases, and (later) prosthetics all share the hediff shape
   (RimWorld's unification); the KINDS are content (hediffs.edn), the part
   table per body-type is content (bodies.edn, a flat coverage table).

   CAPACITIES are pure derived numbers (the sim.stats/sim.mood discipline,
   never stored): part-health folds the hediffs over the body def, a tag's
   capacity averages its parts, and consciousness (brain, pain, heart, lungs, blood
   and hunger) gates moving and manipulation. sim.stats multiplies moving into
   :move-speed, so a shot leg IS a slow pawn with no new movement wiring; sim.skill
   does the same for work.

   THE RULES of bleeding, blood, healing and starving are RimWorld's, and so are the numbers,
   kept per DAY because the two games count ticks differently.

   FLOW: damage enters through `apply-damage` (seeded coverage-weighted part
   pick, so same-seed runs stay bit-identical); `dead?` says what nobody
   survives, `downed?` what nobody walks away from; `health-system` (normal band,
   per-pawn rare due, only the impaired and the starving do work) bleeds untended
   wounds, heals, regenerates blood, wastes the starving, and kills; death drops a
   :corpse ITEM and ENQUEUES :pawn-died, so mood/social fallout are event CONSUMERS (the
   simulation-level handler adds the colony-wide grief thought), keeping this
   namespace below sim.mood in the require graph."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.look :as look]
   [sim.log      :as log]
   [sim.plug     :as plug]
   [sim.record   :as record]
   [sim.rng      :as rng]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(def ^:private ^:const body-type
  "All pawns are humanlike until body-type becomes pawn data (Phase 3 animals)."
  :humanlike)

;; Downed: consciousness below = knocked out; moving at or below = can't walk; pain at or
;; above = in shock.
(def ^:const downed-consciousness 0.3)
(def ^:const downed-moving        0.15)
(def ^:const pain-shock           0.8)

(def ^:const ^:private lethal-wounds "Points of wounds, all together, that kill." 150.0)

;; Points of severity healed in a day. All of a pawn's wounds SHARE these: each due they
;; go to one wound picked at random, so ten small cuts take as long as one deep one.
(def ^:const ^:private natural-heal 8.0)
(def ^:const ^:private lying-heal   4.0)   ; on top, while lying down; a bed adds its :heal-per-day
(def ^:const ^:private tended-heal  8.0)   ; on top, to one dressed wound: x0.5 to x1.5 by :tend-quality

;; Blood, as a share of all of it, per day.
(def ^:const ^:private min-bleed   0.1)           ; bleeding slower than this, the body keeps up
(def ^:const ^:private blood-regen (/ 1.0 3.0))
(def ^:const ^:private emergency   0.75)          ; days left to live that make it an emergency

(def ^:const ^:private stump-closes
  "Ticks after which the place where a limb was stops hurting and bleeding by itself."
  45000)

(defn- per-due
  "A per-day amount as the share that falls on one rare due."
  ^double [^double per-day]
  (/ (* per-day (double (:rare schedule/bands))) (double calendar/ticks-per-day)))

(defn- parts [] (:parts (defs/body body-type)))

(defn blood
  "Pawn's blood pool 0..1; absent reads as full."
  ^double [pawn]
  (double (:blood pawn 1.0)))

(defn starving?
  "Is there no food at all left in `pawn`?"
  [pawn]
  (<= (double (get-in pawn [:needs :food] 1.0)) 0.0))

(defn malnutrition
  "How far hunger has wasted `pawn`, 0..1. At 1 it kills."
  ^double [pawn]
  (double (:malnutrition pawn 0.0)))

(defn malnutrition-stage
  "Which stage of malnutrition (its :stages in hediffs.edn) `pawn` is in, counted from 0,
   which is also what somebody who has only just run out of food is in."
  ^long [pawn]
  (let [m (malnutrition pawn)]
    (max 0 (dec (count (take-while #(<= (double (:from %)) m)
                                   (:stages (defs/hediff :malnutrition))))))))

(defn malnutrition-effects
  "The def of the stage that `pawn` is in; nil when they are not malnourished."
  [pawn]
  (when (pos? (malnutrition pawn))
    (nth (:stages (defs/hediff :malnutrition)) (malnutrition-stage pawn) nil)))

(defn condition
  "How far gone `pawn` is with the condition `id`, 0..1."
  ^double [pawn id]
  (double (get (:conditions pawn) id 0.0)))

(defn with-condition
  "`pawn` with the condition `id` at `x`, 0..1. At none they are as they were before it."
  [pawn id x]
  (let [x    (min 1.0 (max 0.0 (double x)))
        left (if (pos? x) (assoc (:conditions pawn) id x) (dissoc (:conditions pawn) id))]
    (if (seq left) (assoc pawn :conditions left) (dissoc pawn :conditions))))

(defn- stage-at
  "The stage that whatever is wrong as `id` is in at `x`, or nil before the first."
  [id ^double x]
  (reduce (fn [found stage] (if (<= (double (:from stage)) x) stage (reduced found)))
          nil (:stages (defs/hediff id))))

(defn ailments
  "What is wrong with the whole of `pawn`'s body and can be noticed, the def of the stage each
   thing is in with its :id and how far it is, :severity."
  [{:keys [conditions malnutrition]}]
  (when (or conditions malnutrition)
    (for [[id x] (sort (cond-> (or conditions {}) malnutrition (assoc :malnutrition malnutrition)))
          :let   [stage (stage-at id (double x))]
          :when  (and stage (pos? (double x)))]
      (assoc stage :id id :severity x))))

(defn- over-stages
  "(f out stage) over the stages of all `ailments` of `pawn`. Asked several times a tick of
   everybody who is not well, so it makes nothing."
  [f out {:keys [conditions malnutrition]}]
  (let [f   (fn [out id x] (if-let [stage (when (pos? (double x)) (stage-at id (double x)))] (f out stage) out))
        out (if malnutrition (f out :malnutrition malnutrition) out)]
    (if conditions (reduce-kv f out conditions) out)))

(defn- all-in-all
  "What the `ailments` of `pawn` together do to `what`."
  ^double [pawn what]
  (double (over-stages (fn [sum stage] (+ (double sum) (double (what stage 0.0)))) 0.0 pawn)))

(def ^:const ^:private wasted-away
  "Malnutrition that leaves about a day to live, and half of that on one's feet."
  0.6)

(defn starving-to-death?
  "Will `pawn` be dead within about a day unless they eat?"
  [pawn]
  (and (starving? pawn) (>= (malnutrition pawn) (double wasted-away))))

(defn hunger-factor
  "How much faster than usual `pawn` gets hungry: a wasted body asks for more."
  ^double [pawn]
  (+ 1.0 (double (:hunger (malnutrition-effects pawn) 0.0))))

(defn impaired?
  "Fast pristine check: anything wrong at all? A few keyword lookups for the
   healthy majority, the guard every derived read starts with."
  [pawn]
  (boolean (or (seq (:health pawn)) (< (blood pawn) 1.0) (pos? (malnutrition pawn)) (:conditions pawn))))

(defn missing?
  "Does this entry of :health stand for a part that is gone?"
  [hediff]
  (= :missing (:def hediff)))

(defn- outer?
  "Is `part` neither an organ nor the torso: a limb, an eye, the head?"
  [part]
  (let [p (get (parts) part)]
    (not (or (:inside p) (:core? p)))))

(defn- open?
  "Does `hediff` still want a bandage? Every undressed wound does. A missing part does only
   where it left a stump, and only while that is fresh."
  [{:keys [part age tended?] :as hediff}]
  (and (not tended?)
       (or (not (missing? hediff))
           (and (outer? part) (< (long (or age 0)) (long stump-closes))))))

(defn part-damage
  "Summed hediff severity on `part`."
  ^double [pawn part]
  (reduce (fn [^double a h] (if (= part (:part h)) (+ a (double (:severity h 0.0))) a))
          0.0 (:health pawn)))

(defn- hp-left
  "What is left of `part`, in whole points. At none it is destroyed."
  ^long [pawn part]
  (max 0 (Math/round (- (double (:hp (get (parts) part) 1)) (part-damage pawn part)))))

(defn part-health
  "Remaining fraction of `part`: 1.0 pristine, 0.0 destroyed."
  ^double [pawn part]
  (/ (double (hp-left pawn part)) (double (:hp (get (parts) part) 1))))

(defn- efficiency
  "How well `part` still does its work, 0..1. An organ weakens with its health; a limb or an
   eye is of no use before it is quite destroyed, at a tenth of it."
  ^double [pawn part]
  (let [health (part-health pawn part)]
    (if (outer? part)
      (max 0.0 (/ (- health 0.1) 0.9))
      health)))

(defn- efficiencies
  "`efficiency` of each part serving capacity `tag`."
  [pawn tag]
  (keep (fn [[id p]] (when (contains? (:tags p) tag) (efficiency pawn id))) (parts)))

(defn- tag-health
  "Mean efficiency across the parts serving capacity `tag` (1.0 if none). Without a wound all
   parts are whole and there is nothing to look through: in a cold snap that is everybody."
  ^double [pawn tag]
  (if (empty? (:health pawn))
    1.0
    (let [es (efficiencies pawn tag)]
      (if (empty? es)
        1.0
        (/ (double (reduce + es)) (double (count es)))))))

(defn pain
  "Total pain 0..1: severity x the hediff kind's :pain-per-sev, summed, and what the whole body
   aches with. A bandage does not help, except on a stump. Feeds sim.mood's In-pain thoughts."
  ^double [pawn]
  (min 1.0
       (reduce (fn [^double a {:keys [def severity] :as h}]
                 (if (and (missing? h) (not (open? h)))
                   a
                   (+ a (* (double (:pain-per-sev (defs/hediff def) 0.0))
                           (double (or severity 0.0))))))
               (all-in-all pawn :pain) (:health pawn))))

(defn- lost-to-pain
  "The consciousness that pain takes: nothing up to about 12% of it, 40% at the worst."
  ^double [pawn]
  (let [loss (* (/ 4.0 9.0) (- (pain pawn) 0.1))]
    (if (< loss 0.01) 0.0 loss)))

(defn- hundredths ^double [^double x]
  (/ (double (Math/round (* 100.0 x))) 100.0))

(defn- circulation
  "What a hurt heart and hurt lungs leave of consciousness, and again of moving: up to a
   fifth less for each."
  ^double [pawn]
  (let [left (fn ^double [tag] (- 1.0 (* 0.2 (- 1.0 (hundredths (tag-health pawn tag))))))]
    (* (double (left :breathing)) (double (left :blood-pumping)))))

(defn- after-blood-loss
  "Consciousness `c` with `blood` 0..1 left. It falls in steps, and past 60% lost nobody
   stays awake: that is hours before it kills."
  ^double [^double c ^double blood]
  (let [lost (- 1.0 blood)]
    (cond
      (>= lost 0.60) (min c 0.1)
      (>= lost 0.45) (- c 0.4)
      (>= lost 0.30) (- c 0.2)
      (>= lost 0.15) (- c 0.1)
      :else          c)))

(defn- consciousness
  "The brain, less pain, a weak heart or lungs, hunger, cold and blood loss. All that these
   take off comes before the limits they set, so that nobody dies of a limit."
  ^double [pawn]
  (-> (* (- (tag-health pawn :consciousness) (lost-to-pain pawn)) (circulation pawn))
      (+ (all-in-all pawn :consciousness))
      (after-blood-loss (blood pawn))
      (min (double (over-stages (fn [least stage] (min (double least) (double (:at-most stage 1.0)))) 1.0 pawn)))))

(defn capacity
  "Derived capacity `tag` for `pawn`, 0..1 in hundredths. Moving/manipulation are their
   limbs GATED by consciousness (RimWorld's cascade); sight is mostly the better eye.
   Pristine pawns short-circuit to 1.0."
  ^double [pawn tag]
  (if-not (impaired? pawn)
    1.0
    (->> (case tag
           :consciousness (consciousness pawn)
           :moving        (+ (* (tag-health pawn tag) (circulation pawn) (capacity pawn :consciousness))
                             (all-in-all pawn tag))
           :manipulation  (+ (* (tag-health pawn tag) (capacity pawn :consciousness))
                             (all-in-all pawn tag))
           :sight         (if (empty? (:health pawn))
                            1.0
                            (let [eyes (efficiencies pawn tag)]
                              (+ (* 0.75 (double (apply max eyes))) (* 0.25 (double (apply min eyes))))))
           (tag-health pawn tag))
         double
         (max 0.0)
         hundredths)))

(defn- clotted?
  "Has a wound this old stopped bleeding by itself? A scratch takes a day and a half, the
   worst wound three days."
  [age severity]
  (let [depth (-> (/ (- (double severity) 1.0) 29.0) (max 0.0) (min 1.0))]
    (>= (double age) (* 1.5 (+ 1.0 depth) (double calendar/ticks-per-day)))))

(defn- wound-bleed
  "Share of all blood one wound loses per day: severity x its kind's rate x its part's."
  ^double [{:keys [def part severity age] :as hediff}]
  (let [severity (double (or severity 0.0))]
    (if (or (not (open? hediff))
            (and (not (missing? hediff)) (clotted? (or age 0) severity)))
      0.0
      (* severity
         (double (:bleed-per-day (defs/hediff def) 0.0))
         (double (:bleed (get (parts) part) 1.0))))))

(defn bleed-rate
  "Share of all blood `pawn` loses per day. Dressing a wound stops its bleeding at once."
  ^double [pawn]
  (reduce (fn [^double a h] (+ a (wound-bleed h))) 0.0 (:health pawn)))

(defn bleeding-out?
  "Will `pawn` be dead within 18 hours unless somebody dresses their wounds?"
  [pawn]
  (let [rate (bleed-rate pawn)]
    (and (pos? rate) (< (/ (blood pawn) rate) (double emergency)))))

(defn- treatment-for
  "What there is to do (an entry of :treat) for the first condition of `pawn` that wants one of `what`, a set."
  [{:keys [conditions] :as pawn} what]
  (when conditions
    (some (fn [id]
            (let [{:keys [wants] :as entry} (plug/entry :treat id)]
              (when (and entry (what (wants pawn))) entry)))
          (sort (keys conditions)))))

(defn emergency?
  "Does `pawn` need a doctor at once, before all else that they or the doctor might do?"
  [pawn]
  (or (bleeding-out? pawn) (some? (treatment-for pawn #{:now}))))

(defn needs-tending?
  "Is there anything a doctor could do for `pawn`: an undressed wound, or a condition that wants one? A bruise
   counts: it does not bleed, but it heals faster bandaged. What give-tend and the tend job check."
  [pawn]
  (boolean (or (some open? (:health pawn)) (treatment-for pawn #{:now :soon}))))

(defn wounded?
  "Has the pawn anything a bandage or rest would help? A part long gone is neither."
  [pawn]
  (boolean (or (some #(or (not (missing? %)) (open? %)) (:health pawn))
               (treatment-for pawn #{:now :soon :rest}))))

(defn downed?
  "Can the pawn act at all? Down when out cold, unable to walk or in too much pain. The ai
   gate interrupts a downed pawn's job; the think-tree's downed reflex parks it in the
   :downed job until it recovers."
  [pawn]
  (and (impaired? pawn)
       (or (< (capacity pawn :consciousness) (double downed-consciousness))
           (<= (capacity pawn :moving) (double downed-moving))
           (>= (pain pawn) (double pain-shock)))))

(defn- fatal
  "What is wrong with the whole body of `pawn` and has killed them, or nil."
  [pawn]
  (if (>= (malnutrition pawn) 1.0)
    :malnutrition
    (when-let [conditions (:conditions pawn)]
      (reduce-kv (fn [_ id x] (when (>= (double x) 1.0) (reduced id))) nil conditions))))

(defn dead?
  "Bled out, starved, frozen, a vital part or both lungs destroyed, no consciousness left at all, or
   simply too many wounds."
  [pawn]
  (and (impaired? pawn)
       (boolean (or (<= (blood pawn) 0.0)
                    (some? (fatal pawn))
                    (and (seq (:health pawn))
                         (some (fn [[id p]] (and (:vital? p) (zero? (hp-left pawn id)))) (parts)))
                    (zero? (capacity pawn :breathing))
                    (zero? (capacity pawn :consciousness))
                    (>= (double (transduce (comp (remove missing?) (map #(:severity % 0.0)))
                                           + 0.0 (:health pawn)))
                        (double lethal-wounds))))))

(defn lying?
  "Is `pawn` off their feet: downed, or lying down (asleep or not)?"
  [pawn]
  (or (downed? pawn) (= :asleep (:phase (:job pawn)))))

;; ---------------------------------------------------------------------------
;; Tending.
;; ---------------------------------------------------------------------------

(def ^:const ^:private no-medicine-potency 0.3)
(def ^:const ^:private no-medicine-best    0.7)

(defn tend-quality
  "How well `doctor`, Medicine `level` (nil: no such skill), dresses a wound with nothing
   but their hands, 0..0.7. `roll` 0..1 is luck, worth up to a quarter either way."
  ^double [doctor level roll]
  (let [skill (if level (+ 0.2 (* 0.1 (double level))) 0.75)
        eyes  (+ 0.3 (* 0.7 (capacity doctor :sight)))
        x     (* skill eyes (capacity doctor :manipulation))
        x     (cond                             ; past 100% skill counts half, past 200% a quarter
                (<= x 1.0) x
                (<= x 2.0) (+ 1.0 (* 0.5 (- x 1.0)))
                :else      (+ 1.5 (* 0.25 (- x 2.0))))]
    (-> (+ (* x (double no-medicine-potency))
           (* 0.5 (- (double roll) 0.5)))
        (max 0.0)
        (min (double no-medicine-best)))))

(defn tend-worst
  "Pure: `health` with its most urgent undressed wound dressed at `quality`: the one
   bleeding most, then the deepest. One treatment, one wound."
  [health quality]
  (let [health (vec health)
        open   (filter #(open? (nth health %)) (range (count health)))]
    (if (empty? open)
      health
      (update health
              (first (sort-by (fn [i]
                                (let [h (nth health i)]
                                  [(- (wound-bleed h)) (- (double (:severity h))) i]))
                              open))
              assoc :tended? true :tend-quality quality))))

;; ---------------------------------------------------------------------------
;; Damage entry + death.
;; ---------------------------------------------------------------------------

(defn treated
  "`patient` after one treatment of `quality` by `doctor`: what cannot wait comes first, blood before all else,
   then the wounds, then whatever else ails them."
  [world doctor patient quality]
  (let [open?   (some open? (:health patient))
        dressed #(update patient :health tend-worst quality)
        cure    (fn [{:keys [treat]}] (treat world doctor patient quality))]
    (if-let [now (when-not (and open? (bleeding-out? patient)) (treatment-for patient #{:now}))]
      (cure now)
      (if open?
        (dressed)
        (if-let [soon (treatment-for patient #{:soon})] (cure soon) patient)))))

(defn- pick-part
  "Seeded coverage-weighted pick among the parts `pawn` still has and `aim` (a predicate on
   part defs) allows. [part-id or nil, advanced seed]; sorted iteration, deterministic."
  [pawn aim seed]
  (let [ids     (vec (sort (for [[id p] (parts) :when (and (aim p) (pos? (hp-left pawn id)))] id)))
        weights (mapv (fn [id] (double (:coverage (get (parts) id) 0.0))) ids)
        total   (reduce + weights)
        [r s]   (rng/next-double seed)
        target  (* (double r) (double total))]
    (loop [i 0, acc 0.0]
      (let [acc' (+ acc (double (nth weights i 0.0)))]
        (if (or (< target acc') (>= i (dec (count ids))))
          [(nth ids i nil) s]
          (recur (inc i) acc'))))))

(defn- spared
  "How much of `amount` really lands on `part`. A blow that would just take off a limb, an
   eye or the head mostly leaves it hanging on by one point; the further past the end it
   goes, the likelier it is to take it off after all. `roll` 0..1 is luck."
  [pawn part kind amount roll]
  (let [amount  (double amount)
        left    (hp-left pawn part)
        over    (/ (- amount left) (double (:hp (get (parts) part))))
        [lo hi] (:overkill (defs/hediff kind) [0.0 0.7])]
    (if (or (not (outer? part))
            (neg? over)
            (< (double roll) (/ (- over (double lo)) (- (double hi) (double lo)))))
      amount
      (double (dec left)))))

(defn- add-wound
  "`pawn` with what a blow of `kind` worth `amount` leaves on `part`, :from the fact with that id.
   Every hit is its own wound: hitting a bandaged leg again opens a second cut and leaves the
   bandage on. The one that finishes the part takes its other wounds with it."
  [pawn part {:keys [kind amount from]}]
  (let [{:keys [hp skin? vital?]} (get (parts) part)
        kind  (or (when skin? (:on-skin (defs/hediff kind))) kind)
        entry (fn [kind severity]
                (cond-> {:def kind :part part :severity (double severity) :age 0 :tended? false}
                  from (assoc :from from)))
        hurt  (cond-> pawn
                (pos? (double amount)) (update :health (fnil conj []) (entry kind amount)))]
    (if (or vital? (pos? (hp-left hurt part)))
      hurt
      (assoc hurt :health (conj (filterv #(not= part (:part %)) (:health pawn))
                                (entry :missing hp))))))

(defn corpse
  "The body of `pawn` at `pos`, still recognizably them. It knows :who they were: {:id :name :age :side :died},
   with no :id for somebody who never was in the world alive, no :side for one of ours, and the tick they
   :died if anybody can tell."
  ([pawn pos] (corpse pawn pos nil))
  ([{:keys [id name age faction] :as pawn} pos tick]
   (assoc (entity/make-item :corpse pos 1)
          :name (str "Corpse of " (or name "colonist"))
          :who  (into {} (filter (comp some? val)) {:id id :name name :age age :side faction :died tick})
          :look (look/of pawn))))

(defn worst-first
  "The wounds of `pawn`, the worst first."
  [pawn]
  (sort-by (comp - double :severity) (:health pawn)))

(defn- can-bleed? [{:keys [def]}] (pos? (double (:bleed-per-day (defs/hediff def) 0.0))))

(defn- written-death
  "[world id]: that `pawn` died, of what, and what that came from. `cause` is a fatal state of the whole
   body, if it was that, and otherwise it was their three worst wounds, of which some have to bleed for
   somebody to bleed to death. The `blow` is what killed them on the spot; one that kills whatever they
   still had left has nothing to do with their wounds."
  [world {:keys [id pos] :as pawn} cause {:keys [kind because] :as blow}]
  (let [bled?     (<= (blood pawn) 0.0)
        of-wounds (when (or (nil? blow) (dead? pawn)) (keep :from (take 3 (filter (if bled? can-bleed? any?) (worst-first pawn)))))]
    (record/note world {:kind    :death :who id :cell pos
                        :of      (or cause (when bled? :bled) kind :wounds)
                        :because (case cause
                                   nil           (concat because of-wounds)
                                   :malnutrition [(record/now world [:hungry id])]
                                   [(record/now world [:laid-low id cause])])})))

(defn kill
  "Death: replace the pawn with a :corpse ITEM at its cell, drop anything carried, log,
   and ENQUEUE :pawn-died, for whoever cares (see sim.events). Both have a :cause, the id of the
   hediff that did it, if that is one with something to tell: hunger, cold, or a burn. It is
   the :kind of the `blow` that was too much, if none of the others is fatal. The event has
   the :person too, as they were, for they are nowhere to be looked up any more, and of one of
   ours the :fact in the record."
  [world pawn & [{:keys [kind] :as blow}]]
  (let [pid    (:id pawn)
        pos    (:pos pawn)
        fatal  (fatal pawn)
        cause  (or fatal (when (:death-letter (defs/hediff kind)) kind))
        [world fact] (written-death world pawn fatal blow)
        death  (cond-> {:name (:name pawn) :at pos}
                 (:faction pawn) (assoc :faction (:faction pawn))
                 cause           (assoc :cause cause))
        lay-there (vec (entity/items-at world pos))
        body   (corpse pawn pos (long (:clock world 0)))]
    ;; One stack to a cell: the body lies where they died, what lay there or in their hands
    ;; goes beside it.
    (-> (reduce #(entity/place %1 %2 pos) (entity/add-entity (record/over-for world pid) body) lay-there)
        (entity/drop-carried pid)
        (entity/remove-entity pid)
        (events/enqueue (events/event :pawn-died (cond-> (assoc death :pawn-id pid :person pawn) fact (assoc :fact fact))))
        (log/append (assoc death :type :health/died :pawn pid)))))

(defn- toughness
  "The share of a blow that gets through to `pawn`: their traits' :damage-factor."
  ^double [pawn]
  (reduce (fn [^double a t] (* a (double (:damage-factor (defs/trait t) 1.0))))
          1.0 (:traits pawn)))

(defn- lost
  "Which of `these` parts `after` has lost that `before` still had."
  [before after these]
  (let [gone (fn [pawn] (into #{} (comp (filter missing?) (map :part)) (:health pawn)))]
    (filter (reduce disj (gone after) (gone before)) these)))

(defn apply-damage
  "Damage entry point: `blow`, a map of its :kind and the :amount it is worth, and as far as the
   caller knows it the id of whoever struck, :by, and those of the facts that it came from,
   :because. It goes to a seeded coverage-weighted body part of pawn `pawn-id`, of the parts
   `aim` (a predicate on part defs, e.g. :top?) allows. What hits an organ goes through the
   part around it, which takes as much again. Kills on the spot if the pawn cannot live with it.
   `seed` comes from the caller's (rng-seed, clock, ...) derivation so same-seed runs place the
   same wounds. No-op on a non-pawn or missing id (a stale id degrades, never NPEs)."
  ([world pawn-id blow seed]
   (apply-damage world pawn-id blow seed (constantly true)))
  ([world pawn-id {:keys [kind amount] :as blow} seed aim]
   (let [pawn        (entity/entity world pawn-id)
         [part seed] (when (= :pawn (:kind pawn)) (pick-part pawn aim seed))]
     (if-not part
       world
       (let [[roll _] (rng/next-double seed)
             amount   (spared pawn part kind (* (double amount) (toughness pawn)) roll)
             around   (:inside (get (parts) part))
             [world from] (if (pos? amount)
                            (record/note world (-> (select-keys blow [:by :because]) (assoc :kind :hurt :who pawn-id :of kind)))
                            [world nil])
             wound    {:kind kind :amount amount :from from}
             pawn'    (cond-> (add-wound pawn part wound)
                        around (add-wound around wound))
             world'   (-> (reduce #(record/noted %1 {:kind :lost-part :who pawn-id :part %2 :because [from]})
                                  world (lost pawn pawn' (remove nil? [part around])))
                          (entity/update-entity pawn-id assoc :health (:health pawn'))
                          (log/append {:type :health/injured :pawn pawn-id
                                       :hediff kind :part part :severity amount}))]
         (if (dead? pawn') (kill world' pawn' blow) world'))))))

(defn hurt-until-dying
  "Pawn `pawn-id` as somebody who has been badly hurt: blows of 4 to 10 points, cuts and
   bruises, until they are off their feet, and then cuts until they will bleed to death.
   None of them is one that kills. (RimWorld stops at the first; ours are said to be dying.)"
  [world pawn-id seed]
  (loop [world world, seed (long seed), left 60]
    (if (or (zero? left)
            (let [pawn (entity/entity world pawn-id)] (and (downed? pawn) (bleeding-out? pawn))))
      world
      (let [[kind s0] (rng/pick seed (if (downed? (entity/entity world pawn-id)) [:cut] [:cut :bruise :bruise]))
            [n s1]    (rng/next-int s0 7)
            struck    (apply-damage world pawn-id {:kind kind :amount (+ 4 (long n))} s1)]
        (recur (if (entity/entity struck pawn-id) struck world)
               (long (second (rng/next-long s1)))
               (dec left))))))

;; ---------------------------------------------------------------------------
;; The band system: bleed, heal, regenerate, waste away, die.
;; ---------------------------------------------------------------------------

(defn- bed-heal
  "What the bed `pawn` is lying in adds to healing per day; 0 on the ground."
  ^double [world pawn]
  (double (or (some (fn [b]
                      (when (and (= (:pos pawn) (:pos b)) (entity/built? b))
                        (:heal-per-day (defs/thing (:def b)))))
                    (entity/buildings world))
              0.0)))

(defn- close-wound
  "`health` with `amount` off wound `i`, which is gone once nothing is left of it."
  [health i ^double amount]
  (let [left (- (double (:severity (nth health i))) amount)]
    (if (pos? left)
      (assoc-in health [i :severity] left)
      (into (subvec health 0 i) (subvec health (inc (long i)))))))

(defn- heal
  "One due of healing. One wound at random closes a little by itself, more if the pawn is
   lying down; then one dressed wound at random closes a little more. A missing part does
   not grow back, and a starving body heals nothing."
  [world pawn]
  (let [health (vec (:health pawn))
        wounds (fn [health] (filterv #(not (missing? (nth health %))) (range (count health))))]
    (if (or (empty? (wounds health)) (starving? pawn))
      health
      (let [seed    (rng/for-game world (:clock world 0) (:id pawn) 0x4EA1)
            by-self (cond-> (double natural-heal)
                      (lying? pawn) (+ (double lying-heal) (bed-heal world pawn)))
            [i s]   (rng/pick seed (wounds health))
            health  (close-wound health i (per-due by-self))
            dressed (filterv #(:tended? (nth health %)) (wounds health))
            [j _]   (rng/pick s dressed)]
        (if (nil? j)
          health
          (close-wound health j
                       (per-due (* (double tended-heal)
                                   (+ 0.5 (double (:tend-quality (nth health j) 0.0)))))))))))

(defn- waste-away
  "The malnutrition `pawn` has one due from now: further along with no food left in them,
   on the mend with any. Everybody has a pace of their own at it, 0.8 to 1.2 of the usual."
  ^double [world pawn]
  (let [[roll _] (rng/next-double (rng/for-game world (:id pawn) 0xF00D))
        step     (* (per-due (:per-day (defs/hediff :malnutrition) 0.0))
                    (+ 0.8 (* 0.4 (double roll))))]
    (-> (malnutrition pawn)
        (+ (if (starving? pawn) step (- step)))
        (max 0.0)
        (min 1.0))))

(def ^:const ^:private noticed-hunger "Malnutrition from which on it is in the record." 0.2)

(defn- written-of-hunger
  "`world` with it in the record that `pawn` has nothing to eat and it tells on them, or that they have
   got over it."
  [world {:keys [id] :as pawn}]
  (let [wasted (malnutrition pawn)]
    (cond
      (zero? wasted)                       (record/over world [:hungry id])
      (or (record/now world [:hungry id])
          (< wasted (double noticed-hunger))) world
      :else                                (record/begin world {:kind :hungry :who id}))))

(defn- tick-health
  "One rare due for an impaired or starving pawn: bleed or make new blood, heal, age the
   wounds, waste away or recover from that, then die or write back. A fully-recovered pawn
   returns to the pristine shape (fields dissoc'd, restoring the fast path)."
  [world pawn]
  (let [bleed   (bleed-rate pawn)
        blood'  (if (>= bleed (double min-bleed))
                  (max 0.0 (- (blood pawn) (per-due bleed)))
                  (min 1.0 (+ (blood pawn) (per-due blood-regen))))
        health' (mapv (fn [h] (update h :age #(+ (long (or % 0)) (long (:rare schedule/bands)))))
                      (heal world pawn))
        wasted' (waste-away world pawn)
        pawn'   (cond-> (if (and (empty? health') (>= (double blood') 1.0))
                          (dissoc pawn :health :blood)
                          (assoc pawn :health health' :blood blood'))
                  (pos? wasted')  (assoc :malnutrition wasted')
                  (zero? wasted') (dissoc :malnutrition))
        world'  (written-of-hunger (assoc-in world [:entities (:id pawn)] pawn') pawn')]
    (if (dead? pawn') (kill world' pawn') world')))

(defn health-system
  "Normal + sub-throttled (rare, the decay-needs cadence): each due pawn that is IMPAIRED
   or starving bleeds/heals/regenerates/wastes away and may die; the healthy majority costs
   a few keyword lookups."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w stale]
              (if (schedule/due? clock interval (:id stale))
                (let [pawn (entity/entity w (:id stale))]
                  (if (and pawn (or (impaired? pawn) (starving? pawn)))
                    (tick-health w pawn)
                    w))
                w))
            world
            (entity/pawns world))))
