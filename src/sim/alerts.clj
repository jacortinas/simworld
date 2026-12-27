(ns sim.alerts
  "Pure alert content: (world) -> [alert ...], the colony problems the player
   must be told about without hunting for them.

   The sim.detail pattern, one level up: DETECTORS plugged in at the point :alert, each a
   pure (world, colonists) -> alert-or-nil, and one dispatcher that runs them in
   order. sim.ui.alert-stack is the dumb GL interpreter. Nothing here reads GL or
   ui-state, so the whole thing is headless-tested.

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

   They are shown by severity, and within one by :order. Every detector goes through all the
   colonists, so they are asked once for each world, however many widgets want to know.
   low-food is the one that walks all items, and if item counts ever reach the thousands it
   memoizes on (:kinds :item) identity the way sim.pathgrid memoizes on grid identity. Not
   before."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.health :as health]
   [sim.job    :as job]
   [sim.mental :as mental]
   [sim.mood   :as mood]
   [sim.plug   :as plug]
   [sim.research :as research]
   [sim.rest   :as rest]
   [sim.think  :as think]
   [sim.zone   :as zone]))

(set! *warn-on-reflection* true)

(def ^:const low-food-per-colonist
  "Full stomachs in storage per colonist under which the low-food alert fires: two and a
   half days of eating."
  4)

(def ^:const low-food-silent
  "Ticks a new colony gets to lay in food before the alert may fire: two and a half days."
  75000)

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
  "Colonists on the ground: alive but unable to act. The most urgent thing in a colony,
   because a downed pawn cannot feed or tend itself. One in a bed is where they should be,
   for good if they have no legs left, and one being carried is on the way there."
  [_world pawns]
  (aggregate (living pawns)
             #(and (health/downed? %) (nil? (rest/bed-of %)) (nil? (:carried-by %)))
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
  "Starvation, defined by sim.mood's situational detector and nowhere else. Once it is about
   to kill somebody, the alert is about them alone, so that a click leads there."
  [world pawns]
  (let [pawns (living pawns)]
    (or (aggregate pawns health/starving-to-death?
                   #(str "Starving to death: " (pawn-name %))
                   #(str % " colonists starving to death"))
        (aggregate pawns
                   #(mood/feels? world % :starving)
                   #(str "Starving: " (pawn-name %))
                   #(str % " colonists starving")))))

(defn exhausted-alert
  "Colonists about to drop, or who just did, defined by sim.mood's detector."
  [world pawns]
  (aggregate (living pawns)
             #(mood/feels? world % :exhausted)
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

(defn- by-break-risk
  "{:extreme [pawn ...] :major [...] :minor [...]}: the living whose mood is under their line."
  [world pawns]
  (dissoc (group-by #(mental/break-risk world %) (living pawns)) nil))

(defn major-break-risk-alert
  "Somebody's mood is far under their line: a breakdown is a matter of hours. The label
   says how deep the worst of them is."
  [world pawns]
  (let [{:keys [extreme major]} (by-break-risk world pawns)
        level (if extreme "Extreme" "Major")]
    (aggregate (sort-by :id (concat extreme major))
               any?
               #(str level " break risk: " (pawn-name %))
               #(str level " break risk: " % " colonists"))))

(defn minor-break-risk-alert
  "Somebody's mood is under their line. Quiet while the worse alert is up."
  [world pawns]
  (let [{:keys [extreme major minor]} (by-break-risk world pawns)]
    (when-not (or extreme major)
      (aggregate minor
                 any?
                 #(str "Minor break risk: " (pawn-name %))
                 #(str "Minor break risk: " % " colonists")))))

(defn stored-food
  "The stacks of food lying in a stockpile. Food elsewhere on the map is not laid in: it
   may be anywhere, and the player should be told to bring it home."
  [world]
  (let [stored? (zone/stockpile-cells world)]
    (filter #(and (job/food? %) (stored? (:pos %))) (entity/items world))))

(defn low-food-alert
  "Too little food in storage for the living colonists. It says how many meals it comes to,
   berries and all, because 'low food' with no scale tells the player nothing."
  [world pawns]
  (let [colonists (count (living pawns))]
    (when (and (pos? colonists) (>= (long (:clock world 0)) (long low-food-silent)))
      (let [fills (transduce (map #(* (long (:count % 1)) (job/nutrition %))) + 0.0
                             (stored-food world))
            meals (long (/ (+ fills 1.0e-6) (job/nutrition {:def :food})))]
        (when (< fills (* colonists (long low-food-per-colonist)))
          {:count   1
           :pawn-id nil
           :label   (str "Low food (" meals " meals stored)")})))))

;; --- registry (DATA) -------------------------------------------------------

;; :tab is the details-pane tab a click on the alert opens for its :pawn-id.
(plug/add-all! :alert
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

(def ^:private by-severity
  "() -> the detectors, the most severe first."
  (plug/view :alert #(vec (sort-by (comp {:critical 0 :warn 1 :note 2} :severity) %))))

(defn- detected
  "What `detectors` find in `world`, in their order. The list of colonists is made ONCE and
   passed to every one of them."
  [world detectors]
  (let [colonists (vec (entity/colonists world))]
    (into []
          (keep (fn [{:keys [id severity tab pane detect]}]
                  (when-let [a (detect world colonists)]
                    (cond-> (assoc a :id id :severity severity :tab tab)
                      pane (assoc :pane pane)))))
          detectors)))

(defonce ^:private last-asked (atom nil))    ; {:from [world detectors content] :alerts}

(defn alerts
  "Every firing alert for `world`, the most severe first. [] for a healthy
   colony: quiet by default is the whole point of an alert stack. Two widgets ask in every
   frame, and a click asks again, so the answer is kept until the world is another one, or
   what is plugged in, or the content: that may be loaded anew while the game is paused."
  [world]
  (let [from [world (by-severity) (defs/content)]
        c    @last-asked]
    (if (and c (every? true? (map identical? from (:from c))))
      (:alerts c)
      (let [found (detected world (by-severity))]
        (reset! last-asked {:from from :alerts found})
        found))))
