(ns sim.health
  "Health: body parts, hediffs, derived capacities, bleeding, downed, dead.
   Phase 2 of the story-generator roadmap, the threat gate: 'shot in the left
   lung, bleeding' is the story, HP subtraction is not.

   STATE is two plain pawn fields (they save for free):
     :health [{:def :cut :part :left-leg :severity 7.0 :age 250 :tended? false} ...]
             (:age in ticks; a dressed wound also carries its :tend-quality 0..1)
     :blood  0..1 (absent = 1.0, the pristine fast path)
   Injuries, diseases, and (later) prosthetics all share the hediff shape
   (RimWorld's unification); the KINDS are content (hediffs.edn), the part
   table per body-type is content (bodies.edn, a flat coverage table).

   CAPACITIES are pure derived numbers (the sim.stats/sim.mood discipline,
   never stored): part-health folds the hediffs over the body def, a tag's
   capacity averages its parts, and consciousness (brain x blood) gates moving
   and manipulation. sim.stats multiplies capacities into :move-speed and
   :work-speed-global, so a shot leg IS a slow pawn with no new movement wiring.

   THE RULES of bleeding, blood and healing are RimWorld's, and so are the numbers,
   kept per DAY because the two games count ticks differently.

   FLOW: damage enters through `apply-damage` (seeded coverage-weighted part
   pick, so same-seed runs stay bit-identical); `health-system` (normal band,
   per-pawn rare due, only impaired pawns do work) bleeds untended wounds,
   heals, regenerates blood, and kills; death drops a :corpse ITEM and
   ENQUEUES :pawn-died, so mood/social fallout are event CONSUMERS (the
   simulation-level handler adds the colony-wide grief thought), keeping this
   namespace below sim.mood in the require graph."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.look :as look]
   [sim.log      :as log]
   [sim.rng      :as rng]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(def ^:private ^:const body-type
  "All pawns are humanlike until body-type becomes pawn data (Phase 3 animals)."
  :humanlike)

;; Downed thresholds: consciousness below = knocked out; moving below = can't walk.
(def ^:const downed-consciousness 0.3)
(def ^:const downed-moving        0.15)

;; Points of severity healed in a day. All of a pawn's wounds SHARE these: each due they
;; go to one wound picked at random, so ten small cuts take as long as one deep one.
(def ^:const ^:private natural-heal 8.0)
(def ^:const ^:private lying-heal   4.0)   ; on top, while lying down; a bed adds its :heal-per-day
(def ^:const ^:private tended-heal  8.0)   ; on top, to one dressed wound: x0.5 to x1.5 by :tend-quality

;; Blood, as a share of all of it, per day.
(def ^:const ^:private min-bleed   0.1)           ; bleeding slower than this, the body keeps up
(def ^:const ^:private blood-regen (/ 1.0 3.0))

(defn- per-due
  "A per-day amount as the share that falls on one rare due."
  ^double [^double per-day]
  (/ (* per-day (double (:rare schedule/bands))) (double calendar/ticks-per-day)))

(defn- parts [] (:parts (defs/body body-type)))

(defn blood
  "Pawn's blood pool 0..1; absent reads as full."
  ^double [pawn]
  (double (:blood pawn 1.0)))

(defn impaired?
  "Fast pristine check: anything wrong at all? One keyword lookup for the
   healthy majority, the guard every derived read starts with."
  [pawn]
  (boolean (or (seq (:health pawn)) (< (blood pawn) 1.0))))

(defn part-damage
  "Summed hediff severity on `part`."
  ^double [pawn part]
  (reduce (fn [^double a h] (if (= part (:part h)) (+ a (double (:severity h 0.0))) a))
          0.0 (:health pawn)))

(defn part-health
  "Remaining fraction of `part`: 1.0 pristine, 0.0 destroyed."
  ^double [pawn part]
  (let [hp (double (:hp (get (parts) part) 1))]
    (max 0.0 (- 1.0 (/ (part-damage pawn part) hp)))))

(defn- tag-health
  "Mean part-health across the parts serving capacity `tag` (1.0 if none)."
  ^double [pawn tag]
  (let [tagged (keep (fn [[id p]] (when (contains? (:tags p) tag) id)) (parts))]
    (if (empty? tagged)
      1.0
      (/ (reduce (fn [^double a id] (+ a (part-health pawn id))) 0.0 tagged)
         (double (count tagged))))))

(defn- after-blood-loss
  "Consciousness `c` with `blood` 0..1 left. It falls in steps, and past 60% lost nobody
   stays awake: that is hours before it kills."
  ^double [^double c ^double blood]
  (let [lost (- 1.0 blood)]
    (cond
      (>= lost 0.60) (min c 0.1)
      (>= lost 0.45) (max 0.0 (- c 0.4))
      (>= lost 0.30) (max 0.0 (- c 0.2))
      (>= lost 0.15) (max 0.0 (- c 0.1))
      :else          c)))

(defn capacity
  "Derived capacity `tag` for `pawn`, 0..1. Consciousness is the brain, less what blood
   loss takes; moving/manipulation are their limbs GATED by consciousness (RimWorld's
   cascade); sight is its eyes. Pristine pawns short-circuit to 1.0."
  ^double [pawn tag]
  (if-not (impaired? pawn)
    1.0
    (case tag
      :consciousness (after-blood-loss (tag-health pawn :consciousness) (blood pawn))
      (:moving :manipulation) (* (tag-health pawn tag) (capacity pawn :consciousness))
      (tag-health pawn tag))))

(defn pain
  "Total pain 0..1: severity x the hediff kind's :pain-per-sev, summed. Feeds
   sim.mood's In-pain thoughts."
  ^double [pawn]
  (min 1.0
       (reduce (fn [^double a {:keys [def severity]}]
                 (+ a (* (double (:pain-per-sev (defs/hediff def) 0.0))
                         (double (or severity 0.0)))))
               0.0 (:health pawn))))

(defn- clotted?
  "Has a wound this old stopped bleeding by itself? A scratch takes a day and a half, the
   worst wound three days."
  [age severity]
  (let [depth (-> (/ (- (double severity) 1.0) 29.0) (max 0.0) (min 1.0))]
    (>= (double age) (* 1.5 (+ 1.0 depth) (double calendar/ticks-per-day)))))

(defn- wound-bleed
  "Share of all blood one wound loses per day: severity x its kind's rate x its part's."
  ^double [{:keys [def part severity age tended?]}]
  (let [severity (double (or severity 0.0))]
    (if (or tended? (clotted? (or age 0) severity))
      0.0
      (* severity
         (double (:bleed-per-day (defs/hediff def) 0.0))
         (double (:bleed (get (parts) part) 1.0))))))

(defn bleed-rate
  "Share of all blood `pawn` loses per day. Dressing a wound stops its bleeding at once."
  ^double [pawn]
  (reduce (fn [^double a h] (+ a (wound-bleed h))) 0.0 (:health pawn)))

(defn needs-tending?
  "Does the pawn carry an undressed wound? A bruise counts: it does not bleed, but it heals
   faster bandaged. What give-tend and the tend job check."
  [pawn]
  (boolean (some (complement :tended?) (:health pawn))))

(defn downed?
  "Can the pawn act at all? Down when consciousness or moving falls under the
   thresholds. The ai gate interrupts a downed pawn's job; the think-tree's
   downed reflex parks it in the :downed job until it recovers."
  [pawn]
  (and (impaired? pawn)
       (or (< (capacity pawn :consciousness) (double downed-consciousness))
           (< (capacity pawn :moving) (double downed-moving)))))

(defn dead?
  "Bled out, or a vital part destroyed."
  [pawn]
  (and (impaired? pawn)
       (boolean (or (<= (blood pawn) 0.0)
                    (some (fn [[id p]] (and (:vital? p) (<= (part-health pawn id) 0.0)))
                          (parts))))))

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
        hands (+ 0.1 (* 0.9 (capacity doctor :manipulation)))
        x     (* skill eyes hands)
        x     (if (<= x 1.0) x (+ 1.0 (* 0.5 (- x 1.0))))]    ; past 100%, skill counts half
    (-> (+ (* x (double no-medicine-potency))
           (* 0.5 (- (double roll) 0.5)))
        (max 0.0)
        (min (double no-medicine-best)))))

(defn tend-worst
  "Pure: `health` with its most urgent undressed wound dressed at `quality`: the one
   bleeding most, then the deepest. One treatment, one wound."
  [health quality]
  (let [health (vec health)
        open   (remove #(:tended? (nth health %)) (range (count health)))]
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

(defn- pick-part
  "Seeded coverage-weighted part pick (sorted iteration, deterministic)."
  [seed]
  (let [ids     (vec (sort (keys (parts))))
        weights (mapv (fn [id] (double (:coverage (get (parts) id) 0.0))) ids)
        total   (reduce + weights)
        [r _]   (rng/next-double seed)
        target  (* (double r) (double total))]
    (loop [i 0, acc 0.0]
      (let [acc' (+ acc (double (nth weights i)))]
        (if (or (< target acc') (= i (dec (count ids))))
          (nth ids i)
          (recur (inc i) acc'))))))

(defn- add-wound
  "`health` with a new wound of `kind` at `part`. Every hit is its own wound: hitting a
   bandaged leg again opens a second cut and leaves the bandage on."
  [health kind part amount]
  (conj (vec health)
        {:def kind :part part :severity (double amount) :age 0 :tended? false}))

(defn kill
  "Death: drop anything carried, replace the pawn with a :corpse ITEM at its
   cell, log, and ENQUEUE :pawn-died (mood/social fallout are event consumers,
   see sim.simulation's handler)."
  [world pawn]
  (let [pid    (:id pawn)
        pos    (:pos pawn)
        world  (if-let [item-id (:carrying pawn)]
                 (entity/update-entity world item-id assoc :carried-by nil :pos pos)
                 world)
        corpse (assoc (entity/make-item :corpse pos 1)
                      :name (str "Corpse of " (:name pawn "colonist"))
                      :look (look/of pawn))]          ; still recognizably them
    (-> world
        (entity/remove-entity pid)
        (entity/add-entity corpse)
        (events/enqueue (events/event :pawn-died {:pawn-id pid :name (:name pawn) :at pos}))
        (log/append {:type :health/died :pawn pid :name (:name pawn) :at pos}))))

(defn- toughness
  "The share of a blow that gets through to `pawn`: their traits' :damage-factor."
  ^double [pawn]
  (reduce (fn [^double a t] (* a (double (:damage-factor (defs/trait t) 1.0))))
          1.0 (:traits pawn)))

(defn apply-damage
  "Damage entry point: `amount` severity of hediff `kind` to a seeded
   coverage-weighted body part of pawn `pawn-id`. Kills on the spot if a vital
   part is destroyed. `seed` comes from the caller's (rng-seed, clock, ...)
   derivation so same-seed runs place the same wounds. No-op on a non-pawn or
   missing id (a stale id degrades, never NPEs)."
  [world pawn-id kind amount seed]
  (let [pawn (entity/entity world pawn-id)]
    (if-not (= :pawn (:kind pawn))
      world
      (let [amount (* (double amount) (toughness pawn))
            part   (pick-part seed)
            world' (-> world
                       (entity/update-entity pawn-id update :health
                                             add-wound kind part amount)
                       (log/append {:type :health/injured :pawn pawn-id
                                    :hediff kind :part part :severity (double amount)}))
            pawn'  (entity/entity world' pawn-id)]
        (if (dead? pawn') (kill world' pawn') world')))))

;; ---------------------------------------------------------------------------
;; The band system: bleed, heal, regenerate, die.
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
   lying down; then one dressed wound at random closes a little more. A starving body
   heals nothing."
  [world pawn]
  (let [health (vec (:health pawn))]
    (if (or (empty? health) (<= (double (get-in pawn [:needs :food] 1.0)) 0.0))
      health
      (let [seed    (rng/derive-seed (:rng-seed world 0) (:clock world 0) (:id pawn) 0x4EA1)
            by-self (cond-> (double natural-heal)
                      (lying? pawn) (+ (double lying-heal) (bed-heal world pawn)))
            [i s]   (rng/next-int seed (count health))
            health  (close-wound health i (per-due by-self))
            dressed (filterv #(:tended? (nth health %)) (range (count health)))
            [j _]   (rng/pick s dressed)]
        (if (nil? j)
          health
          (close-wound health j
                       (per-due (* (double tended-heal)
                                   (+ 0.5 (double (:tend-quality (nth health j) 0.0)))))))))))

(defn- tick-health
  "One rare due for an impaired pawn: bleed or make new blood, heal, age the wounds, then
   die or write back. A fully-recovered pawn returns to the pristine shape (fields
   dissoc'd, restoring the fast path)."
  [world pawn]
  (let [bleed   (bleed-rate pawn)
        blood'  (if (>= bleed (double min-bleed))
                  (max 0.0 (- (blood pawn) (per-due bleed)))
                  (min 1.0 (+ (blood pawn) (per-due blood-regen))))
        health' (mapv (fn [h] (update h :age #(+ (long (or % 0)) (long (:rare schedule/bands)))))
                      (heal world pawn))
        world'  (entity/update-entity world (:id pawn)
                                      (fn [p]
                                        (if (and (empty? health') (>= (double blood') 1.0))
                                          (dissoc p :health :blood)
                                          (assoc p :health health' :blood blood'))))
        pawn'   (entity/entity world' (:id pawn))]
    (if (dead? pawn') (kill world' pawn') world')))

(defn health-system
  "Normal + sub-throttled (rare, the decay-needs cadence): each due IMPAIRED
   pawn bleeds/heals/regenerates and may die; the healthy majority costs one
   keyword lookup."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))]
    (reduce (fn [w stale]
              (if (schedule/due? clock interval (:id stale))
                (let [pawn (entity/entity w (:id stale))]
                  (if (and pawn (impaired? pawn))
                    (tick-health w pawn)
                    w))
                w))
            world
            (entity/pawns world))))
