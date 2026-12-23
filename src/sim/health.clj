(ns sim.health
  "Health: body parts, hediffs, derived capacities, bleeding, downed, dead.
   Phase 2 of the story-generator roadmap, the threat gate: 'shot in the left
   lung, bleeding' is the story, HP subtraction is not.

   STATE is two plain pawn fields (they save for free):
     :health [{:def :cut :part :left-leg :severity 7.0 :tended? false} ...]
     :blood  0..1 (absent = 1.0, the pristine fast path)
   Injuries, diseases, and (later) prosthetics all share the hediff shape
   (RimWorld's unification); the KINDS are content (hediffs.edn), the part
   table per body-type is content (bodies.edn, a flat coverage table).

   CAPACITIES are pure derived numbers (the sim.stats/sim.mood discipline,
   never stored): part-health folds the hediffs over the body def, a tag's
   capacity averages its parts, and consciousness (brain x blood) gates moving
   and manipulation. sim.stats multiplies capacities into :move-speed and
   :work-speed-global, so a shot leg IS a slow pawn with no new movement wiring.

   FLOW: damage enters through `apply-damage` (seeded coverage-weighted part
   pick, so same-seed runs stay bit-identical); `health-system` (normal band,
   per-pawn rare due, only impaired pawns do work) bleeds untended wounds,
   heals, regenerates blood, and kills; death drops a :corpse ITEM and
   ENQUEUES :pawn-died, so mood/social fallout are event CONSUMERS (the
   simulation-level handler adds the colony-wide grief thought), keeping this
   namespace below sim.mood in the require graph."
  (:require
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

;; Per rare due (~4.2 s): severity healed (tended wounds close fast, untended
;; linger and keep bleeding) and blood regained once nothing bleeds.
(def ^:const tended-heal   0.5)
(def ^:const untended-heal 0.1)
(def ^:const blood-regen   0.01)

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

(defn- blood-factor
  "Consciousness factor from blood loss: full above 0.7, scaling to 0 below
   (heavy blood loss knocks a pawn out before it kills)."
  ^double [pawn]
  (min 1.0 (/ (blood pawn) 0.7)))

(defn capacity
  "Derived capacity `tag` for `pawn`, 0..1. Consciousness = brain x blood;
   moving/manipulation are their limbs GATED by consciousness (RimWorld's
   cascade); sight is its eyes. Pristine pawns short-circuit to 1.0."
  ^double [pawn tag]
  (if-not (impaired? pawn)
    1.0
    (case tag
      :consciousness (* (tag-health pawn :consciousness) (blood-factor pawn))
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

(defn bleed-rate
  "Blood lost per rare due: severity x :bleed-per-sev over UNTENDED hediffs.
   Tending zeroes it."
  ^double [pawn]
  (reduce (fn [^double a {:keys [def severity tended?]}]
            (if tended?
              a
              (+ a (* (double (:bleed-per-sev (defs/hediff def) 0.0))
                      (double (or severity 0.0))))))
          0.0 (:health pawn)))

(defn needs-tending?
  "Does the pawn carry an untended hediff of a BLEEDING kind? (Bruises heal on
   their own; nobody bandages them.) What give-tend and the tend job check."
  [pawn]
  (boolean (some (fn [{:keys [def tended?]}]
                   (and (not tended?)
                        (pos? (double (:bleed-per-sev (defs/hediff def) 0.0)))))
                 (:health pawn))))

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

(defn tend-all
  "Pure: every hediff in `health` marked tended (bleeding stops, healing speeds
   up). What the :tend job writes to its patient."
  [health]
  (mapv #(assoc % :tended? true) health))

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

(defn- merge-hediff
  "Add `amount` severity of `kind` at `part`: an existing same-kind same-part
   hediff deepens (and re-opens: :tended? drops), else a fresh one is added."
  [health kind part amount]
  (let [health (vec health)
        idx    (first (keep-indexed
                       (fn [i h] (when (and (= kind (:def h)) (= part (:part h))) i))
                       health))]
    (if idx
      (update health idx (fn [h] (-> h
                                     (update :severity + (double amount))
                                     (assoc :tended? false))))
      (conj health {:def kind :part part :severity (double amount) :tended? false}))))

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
      (let [part   (pick-part seed)
            world' (-> world
                       (entity/update-entity pawn-id update :health
                                             merge-hediff kind part amount)
                       (log/append {:type :health/injured :pawn pawn-id
                                    :hediff kind :part part :severity (double amount)}))
            pawn'  (entity/entity world' pawn-id)]
        (if (dead? pawn') (kill world' pawn') world')))))

;; ---------------------------------------------------------------------------
;; The band system: bleed, heal, regenerate, die.
;; ---------------------------------------------------------------------------

(defn- heal-step
  "One rare due of natural healing: severity falls (tended wounds close five
   times faster), fully-healed hediffs drop."
  [health]
  (into []
        (keep (fn [{:keys [severity tended?] :as h}]
                (let [sev' (- (double severity)
                              (if tended? (double tended-heal) (double untended-heal)))]
                  (when (pos? sev') (assoc h :severity sev')))))
        health))

(defn- tick-health
  "One rare due for an impaired pawn: bleed (pre-heal rate), heal, regenerate
   blood once nothing bleeds, then die or write back. A fully-recovered pawn
   returns to the pristine shape (fields dissoc'd, restoring the fast path)."
  [world pawn]
  (let [bleed   (bleed-rate pawn)
        health' (heal-step (:health pawn))
        blood'  (if (pos? bleed)
                  (max 0.0 (- (blood pawn) bleed))
                  (min 1.0 (+ (blood pawn) (double blood-regen))))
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
