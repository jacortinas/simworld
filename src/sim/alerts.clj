(ns sim.alerts
  "Pure alert content: (world) -> [alert ...], the colony problems the player
   must be told about without hunting for them.

   The sim.detail pattern, one level up: a DATA registry of DETECTORS, each a
   pure (world, pawns) -> alert-or-nil, and one dispatcher that runs them in
   order. sim.ui.alert-stack is the dumb GL interpreter. Nothing here reads GL,
   ui-state or the clock, so the whole thing is headless-tested.

   An alert:
     {:id kw :severity :critical|:warn|:note :label s :count n :pawn-id id :tab kw}
   :count aggregates: ONE alert per detector, never one per pawn, or a six-
   colonist starvation event would push everything else off the screen.
   :pawn-id is the LOWEST-id affected pawn (deterministic, since entity/pawns
   iterates the sorted :kinds index), so a click can select the right colonist;
   :tab is the details-pane tab that click should open.

   Two deliberate non-goals:

   - Detectors never define a condition that already has a definition elsewhere.
     'Starving' is whatever sim.mood's situational detector says it is, and
     'needs treatment' is health/needs-tending?, so retuning either retunes the
     alert for free and the UI can never disagree with the sim.
   - Cold snap is NOT an alert. It is a world CONDITION, not a colony problem,
     and the environment cluster (sim.ui.environment) is where conditions are
     read. Alerting it in both places would double-report the only lingering
     incident that exists.

   The registry order IS the display order and is already severity-descending by
   construction, so there is no sort. Cost is O(pawns) x 9 per frame with the
   health fns' pristine fast paths; low-food is the one detector that walks all
   items, and if item counts ever reach the thousands it memoizes on
   (:kinds :item) identity the way sim.pathgrid memoizes on grid identity. Not
   before."
  (:require
   [sim.entity :as entity]
   [sim.health :as health]
   [sim.mental :as mental]
   [sim.mood   :as mood]
   [sim.research :as research]
   [sim.think  :as think]))

(set! *warn-on-reflection* true)

(def ^:const low-food-per-colonist
  "Food units per colonist under which the low-food alert fires. Roughly a day
   and a half of meals at the current :food decay. The one judgement call in this
   ns rather than a value derived from something else; it moves into needs.edn
   only if it earns a second consumer."
  4)

;; --- helpers ---------------------------------------------------------------

(defn- living
  "Pawns that are not dead. A corpse is an item, not a colonist with problems."
  [pawns]
  (remove health/dead? pawns))

(defn- aggregate
  "Fold the pawns matching `pred` into ONE alert body, or nil when none match.
   `one` labels the single-pawn case (it gets the pawn), `many` the plural case
   (it gets the count). `pawns` is already id-ascending, so :pawn-id is
   deterministically the lowest affected id."
  [pawns pred one many]
  (let [hits (filterv pred pawns)
        n    (count hits)]
    (when (pos? n)
      {:count   n
       :pawn-id (:id (first hits))
       :label   (if (= 1 n) (one (first hits)) (many n))})))

(defn- pawn-name ^String [pawn] (str (:name pawn "colonist")))

;; --- detectors -------------------------------------------------------------

(defn downed-alert
  "Colonists on the ground: alive but under the act thresholds. The most urgent
   thing in a colony, because a downed pawn cannot feed or tend itself."
  [_world pawns]
  (aggregate (living pawns)
             health/downed?
             #(str "Downed: " (pawn-name %))
             #(str % " colonists downed")))

(defn tending-alert
  "Undressed wounds, defined by health/needs-tending? and nowhere else."
  [_world pawns]
  (aggregate (living pawns)
             health/needs-tending?
             #(str "Needs treatment: " (pawn-name %))
             #(str % " colonists need treatment")))

(defn starving-alert
  "Starvation, defined by sim.mood's situational detector and nowhere else."
  [world pawns]
  (aggregate (living pawns)
             (fn [p] (boolean (some #(= :starving (:id %)) (mood/active-thoughts world p))))
             #(str "Starving: " (pawn-name %))
             #(str % " colonists starving")))

(defn exhausted-alert
  "Colonists about to drop, or who just did, defined by sim.mood's detector."
  [world pawns]
  (aggregate (living pawns)
             (fn [p] (boolean (some #(= :exhausted (:id %)) (mood/active-thoughts world p))))
             #(str "Exhausted: " (pawn-name %))
             #(str % " colonists exhausted")))

(defn no-research-alert
  "A research bench stands idle because nothing has been chosen, and there is something
   to choose."
  [world _pawns]
  (when (and (nil? (research/current world))
             (some #(research/available? world %) (research/nodes))
             (some research/bench? (entity/buildings world)))
    {:count 1 :pawn-id nil :label "No research chosen"}))

(defn no-doctor-alert
  "Somebody needs tending and NOBODY able is available to do it.

   The naive form ('nobody has Doctor enabled') can never fire: think/
   pawn-priorities merges default-priorities, where every work type is enabled
   at 3, so a fresh pawn always reads as a doctor. Reading (:work-priorities
   pawn) directly would be the same trap from the other side, showing a false
   alarm for every un-customized colony. Hence the USEFUL form: wounded present,
   and no living, non-downed pawn has a positive Doctor priority."
  [_world pawns]
  (let [alive   (living pawns)
        wounded (filterv health/needs-tending? alive)
        able?   (fn [p] (and (not (health/downed? p))
                             (pos? (long (get (think/pawn-priorities p) :doctor 0)))))]
    (when (and (seq wounded) (not-any? able? alive))
      {:count   (count wounded)
       :pawn-id (:id (first wounded))
       :label   "No colonist can treat the wounded"})))

(defn break-alert
  "Mental breaks in progress. mental/break-label doubles as the detector: it is
   nil for a pawn who is fine."
  [_world pawns]
  (aggregate (living pawns)
             #(some? (mental/break-label %))
             #(str (pawn-name %) ": " (mental/break-label %))
             #(str % " colonists are breaking")))

(defn major-break-risk-alert
  "Somebody's mood is far under their line: a breakdown is a matter of hours. The label
   says how deep the worst of them is."
  [world pawns]
  (let [risk  #(mental/break-risk world %)
        pawns (living pawns)
        level (if (some #(= :extreme (risk %)) pawns) "Extreme" "Major")]
    (aggregate pawns
               (comp #{:extreme :major} risk)
               #(str level " break risk: " (pawn-name %))
               #(str level " break risk: " % " colonists"))))

(defn minor-break-risk-alert
  "Somebody's mood is under their line. Quiet while the worse alert is up."
  [world pawns]
  (when-not (major-break-risk-alert world pawns)
    (aggregate (living pawns)
               #(= :minor (mental/break-risk world %))
               #(str "Minor break risk: " (pawn-name %))
               #(str "Minor break risk: " % " colonists"))))

(defn food-stock
  "Total GROUNDED food units in the colony. Counts a stack's :count (not one per
   entity), and skips carried food (:pos nil), which is about to be eaten rather
   than stock on hand."
  ^long [world]
  (reduce (fn [^long acc item]
            (if (and (:pos item) (= :food (:material item)))
              (+ acc (long (:count item 1)))
              acc))
          0
          (entity/items world)))

(defn low-food-alert
  "Food stock under low-food-per-colonist per living colonist. Reports both
   numbers, because 'low food' with no scale tells the player nothing."
  [world pawns]
  (let [colonists (count (living pawns))
        want      (* colonists (long low-food-per-colonist))
        have      (food-stock world)]
    (when (and (pos? colonists) (< have want))
      {:count   1
       :pawn-id nil
       :label   (str "Low food (" have " of " want ")")})))

;; --- registry (DATA) -------------------------------------------------------

(def detectors
  "Ordered alert detectors, severity-descending by construction. Adding an alert
   is one entry here plus one pure fn. :tab is the details-pane tab a click on
   the alert opens for its :pawn-id."
  [{:id :pawn-downed   :severity :critical :tab :health :detect downed-alert}
   {:id :needs-tending :severity :critical :tab :health :detect tending-alert}
   {:id :starving      :severity :critical :tab :needs  :detect starving-alert}
   {:id :break-risk-major :severity :critical :tab :needs :detect major-break-risk-alert}
   {:id :no-doctor     :severity :warn     :tab :health :detect no-doctor-alert}
   {:id :mental-break  :severity :warn     :tab :needs  :detect break-alert}
   {:id :break-risk-minor :severity :warn :tab :needs :detect minor-break-risk-alert}
   {:id :exhausted     :severity :warn     :tab :needs  :detect exhausted-alert}
   {:id :low-food      :severity :warn     :tab :needs  :detect low-food-alert}
   ;; not about a colonist: a click opens the Research tab instead (:pane)
   {:id :no-research   :severity :note     :pane :research :detect no-research-alert}])

(defn alerts
  "Every firing alert for `world`, in registry (severity) order. [] for a healthy
   colony: quiet by default is the whole point of an alert stack. The pawn list
   is queried ONCE and passed to every detector (this runs per frame)."
  [world]
  (let [pawns (vec (entity/pawns world))]
    (into []
          (keep (fn [{:keys [id severity tab pane detect]}]
                  (when-let [a (detect world pawns)]
                    (cond-> (assoc a :id id :severity severity :tab tab)
                      pane (assoc :pane pane)))))
          detectors)))
