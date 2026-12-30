(ns sim.alerts
  "Pure alert content: (world) -> [alert ...], the colony problems the player
   must be told about without hunting for them.

   The sim.detail pattern, one level up: DETECTORS plugged in at the point :alert, each a
   pure (world, colonists) -> alert-or-nil, and one dispatcher that runs them in
   order. sim.ui.side-list shows them. Nothing here reads GL or
   ui-state, so the whole thing is headless-tested.

   An alert:
     {:id kw :severity kw :label s :shorter [s ...] :value s :count n :pawn-id id :pawn-ids [id ...] :tab kw
      :sign kw :says s :go kw}
   :severity is :critical (somebody will die of it), :warn, :note (it can wait), or :advice,
   which is no trouble at all but something the player could do now.
   :count aggregates: ONE alert per detector, never one per pawn, or a six-
   colonist starvation event would push everything else off the screen.
   :pawn-ids are all it is about, lowest first (deterministic, since entity/pawns
   iterates the sorted :kinds index), and :pawn-id is the first of them. One about something
   that stands somewhere has :thing-ids instead, and one about a place :cells;
   :tab is the tab of their pane that says more, and :go what else to open, a pane, a tool or
   a node of research (sim.ui.go). :says is the explanation, with links as in topics.edn.

   Whoever says what is wrong with ONE person asks `trouble`: the first that holds of
   bleeding, starving, down, breaking down, hurt, idle. So nobody has two colors at once.

   Two deliberate non-goals:

   - Detectors never define a condition that already has a definition elsewhere.
     'Starving' is whatever sim.mood's situational detector says it is, and
     'needs treatment' is health/needs-tending?, so retuning either retunes the
     alert for free and the UI can never disagree with the sim.
   - Cold snap is NOT an alert. It is a world CONDITION, not a colony problem,
     and the bottom bar is where conditions are
     read. Alerting it in both places would double-report the only lingering
     incident that exists.

   They are shown by severity, and within one by :order. Every detector goes through all the
   colonists, so they are asked once for each world, however many widgets want to know.
   None walks all items: what there is of everything is kept by sim.holdings.
   `everywhere` has those of the other maps of the game as well."
  (:require
   [clojure.string :as str]
   [sim.defs   :as defs]
   [sim.derived :as derived]
   [sim.entity :as entity]
   [sim.food   :as food]
   [sim.health :as health]
   [sim.holdings :as holdings]
   [sim.job    :as job]
   [sim.maps   :as maps]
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
   (it gets the count). `pawns` is already id-ascending, so the ids are too."
  [pawns pred one many]
  (let [hits (filterv pred pawns)
        n    (count hits)]
    (when (pos? n)
      {:count   n
       :pawn-id (:id (first hits))
       :pawn-ids (mapv :id hits)
       :label   (if (= 1 n) (one (first hits)) (many n))})))

(defn- pawn-name
  "The first name, which is what everybody is called by."
  ^String [pawn]
  (first (str/split (str (:name pawn "Somebody")) #" ")))

;; --- what is wrong with one of them ------------------------------------------

(defn- down?
  "Unable to act, and not where they should be then. In a bed they are, for good if they have
   no legs left, and carried they are on the way there."
  [pawn]
  (and (health/downed? pawn) (nil? (rest/bed-of pawn)) (nil? (:carried-by pawn))))

(defn idle?
  "Has `pawn` nothing to do but stroll about?"
  [world pawn]
  (let [{:keys [job idle-until]} pawn]
    (and (nil? (think/state-of world pawn))
         (if job
           (and (job/stroll? job) (not= :forced (:priority job)))
           (< (long (:clock world 0)) (long (or idle-until 0)))))))

(def ^:private troubles
  "What can be wrong with somebody, the worst first."
  [{:id :bleeding :severity :critical :sign :bleeding :tab :health :says "is bleeding to death"
    :when (fn [_w p] (health/bleeding-out? p))}
   {:id :emergency :severity :critical :sign :patient :tab :health :says "needs a doctor at once"
    :when (fn [_w p] (health/emergency? p))}
   {:id :starving :severity :critical :sign :food :tab :mood :says "is starving"
    :when (fn [w p] (mood/feels? w p :starving))}
   {:id :down     :severity :critical :sign :patient :tab :health :says "is down"
    :when (fn [_w p] (health/downed? p))}
   {:id :breaking :severity :warn :sign :mood :tab :mood :says "has broken down"
    :when (fn [_w p] (some? (mental/break-label p)))}
   {:id :close-to-breaking :severity :warn :sign :mood :tab :mood :says "may break down"
    :when (fn [w p] (some? (mental/break-risk w p)))}
   {:id :hurt     :severity :warn :sign :patient :tab :health :says "is hurt"
    :when (fn [_w p] (health/needs-tending? p))}
   {:id :idle     :severity :note :sign :feet :tab :skills :says "has nothing to do"
    :when idle?}])

(defn trouble
  "The worst that is wrong with `pawn` right now, {:id :severity :sign :tab :says}, or nil."
  [world pawn]
  (some #(when ((:when %) world pawn) (dissoc % :when)) troubles))

;; --- detectors -------------------------------------------------------------

(defn- with-the-drafted
  "`alert`, with a word about those in it who are drafted: they do not lie down, so no doctor can see to them."
  [alert pawns]
  (let [hit?    (set (:pawn-ids alert))
        drafted (filterv #(and (:drafted %) (hit? (:id %))) pawns)]
    (cond-> alert
      (seq drafted)
      (assoc :more (if (next drafted)
                     (str (count drafted) " of them are [drafted](drafted) and do not lie down for a doctor.")
                     (str (pawn-name (first drafted)) " is [drafted](drafted) and does not lie down for a doctor."))))))

(defn bleeding-alert
  "Those who will bleed to death within the day unless somebody dresses their wounds."
  [_world pawns]
  (-> (aggregate (living pawns)
                 health/bleeding-out?
                 #(str (pawn-name %) " is bleeding to death")
                 #(str % " are bleeding to death"))
      (with-the-drafted pawns)))

(defn emergency-alert
  "Those whom something else than a wound will kill unless a doctor comes."
  [_world pawns]
  (-> (aggregate (living pawns)
                 #(and (health/emergency? %) (not (health/bleeding-out? %)))
                 #(str (pawn-name %) " needs a doctor at once")
                 #(str % " need a doctor at once"))
      (with-the-drafted pawns)))

(defn downed-alert
  "Colonists on the ground: alive but unable to act. A downed pawn cannot feed or tend itself."
  [_world pawns]
  (aggregate (living pawns)
             down?
             #(str (pawn-name %) " is down")
             #(str % " are down")))

(defn tending-alert
  "Undressed wounds, defined by health/needs-tending? and nowhere else. Those who cannot wait are
   spoken of already."
  [_world pawns]
  (-> (aggregate (living pawns)
                 #(and (health/needs-tending? %) (not (health/emergency? %)))
                 #(str (pawn-name %) " is hurt")
                 #(str % " are hurt"))
      (with-the-drafted pawns)))

(defn starving-alert
  "Starvation, defined by sim.mood's situational detector and nowhere else. Once it is about
   to kill somebody, the alert is about them alone, so that it leads there."
  [world pawns]
  (let [pawns (living pawns)]
    (or (aggregate pawns health/starving-to-death?
                   #(str (pawn-name %) " is starving to death")
                   #(str % " are starving to death"))
        (aggregate pawns
                   #(mood/feels? world % :starving)
                   #(str (pawn-name %) " is starving")
                   #(str % " are starving")))))

(defn exhausted-alert
  "Colonists about to drop, or who just did, defined by sim.mood's detector."
  [world pawns]
  (aggregate (living pawns)
             #(mood/feels? world % :exhausted)
             #(str (pawn-name %) " is exhausted")
             #(str % " are exhausted")))

(defn idle-alert
  "Hands with nothing to do."
  [world pawns]
  (aggregate (living pawns)
             #(idle? world %)
             #(str (pawn-name %) " is idle")
             #(str % " are idle")))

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
      {:count    (count wounded)
       :pawn-id  (:id (first wounded))
       :pawn-ids (mapv :id wounded)
       :label    "Nobody can treat them"})))

(defn break-alert
  "Mental breaks in progress. mental/break-label doubles as the detector: it is
   nil for a pawn who is fine."
  [_world pawns]
  (let [a (aggregate (living pawns)
                     #(some? (mental/break-label %))
                     #(str (pawn-name %) ": " (str/lower-case (mental/break-label %)))
                     #(str % " have broken down"))]
    (cond-> a
      (= 1 (:count a)) (assoc :shorter [(str (first (str/split (:label a) #":")) " broke down")]))))

(defn- by-break-risk
  "{:extreme [pawn ...] :major [...] :minor [...]}: the living whose mood is under their line."
  [world pawns]
  (dissoc (group-by #(mental/break-risk world %) (living pawns)) nil))

(defn major-break-risk-alert
  "Somebody's mood is far under their line: a breakdown is a matter of hours. The label
   says how deep the worst of them is."
  [world pawns]
  (let [{:keys [extreme major]} (by-break-risk world pawns)
        how (if extreme "about to break" "close to breaking")]
    (aggregate (sort-by :id (concat extreme major))
               any?
               #(str (pawn-name %) " is " how)
               #(str % " are " how))))

(defn minor-break-risk-alert
  "Somebody's mood is under their line. Quiet while the worse alert is up."
  [world pawns]
  (let [{:keys [extreme major minor]} (by-break-risk world pawns)]
    (when-not (or extreme major)
      (aggregate minor
                 any?
                 #(str (pawn-name %) " is unhappy")
                 #(str % " are unhappy")))))

(defn stored-food
  "How many full stomachs the food in stockpiles comes to. Food elsewhere on the map is not laid
   in: it may be anywhere, and the player should be told to bring it home."
  ^double [world]
  (transduce (keep (fn [[def {:keys [stored]}]]
                     (when (food/food? {:def def}) (* (long stored) (food/nutrition {:def def})))))
             + 0.0 (holdings/held world)))

(defn low-food-alert
  "Too little food in storage for the living colonists. It says how many meals it comes to,
   berries and all, because 'low food' with no scale tells the player nothing."
  [world pawns]
  (let [colonists (count (living pawns))]
    (when (and (pos? colonists) (>= (long (:clock world 0)) (long low-food-silent)))
      (let [fills (stored-food world)
            meals (long (/ (+ fills 1.0e-6) (food/nutrition {:def :food})))]
        (when (< fills (* colonists (long low-food-per-colonist)))
          {:count   1
           :pawn-id nil
           :label   (if (zero? meals) "No meals left" "Little food left")
           :value   (when (pos? meals) (str meals (if (= 1 meals) " meal" " meals")))})))))

;; --- advice: what one could do now ---------------------------------------------

(defn- with-key
  "All buildings whose def has `k`, those that are only planned too."
  [world k]
  (filter #(k (defs/thing (:def %))) (entity/buildings world)))

(defn no-research-advice
  "A research bench stands idle because nothing has been chosen, and there is something
   to choose."
  [world _pawns]
  (when (and (nil? (research/current world))
             (some #(research/available? world %) (research/nodes))
             (some research/bench? (entity/buildings world)))
    {:count 1 :label "Choose what to research"}))

(defn bench-advice
  "There is something to learn and nowhere to do it."
  [world _pawns]
  (when (and (some #(research/available? world %) (research/nodes))
             (empty? (with-key world :bench-for)))
    {:count 1 :label "Build a research bench"}))

(defn bed-advice
  "Fewer beds than people, though the colony can build them. Those that are planned count."
  [world pawns]
  (let [beds (count (with-key world :sleep-quality))
        lack (- (count (living pawns)) beds)]
    (when (and (pos? lack) (nil? (research/locked-by world :bed)))
      {:count lack :label (if (= 1 lack) "Build a bed" (str "Build " lack " beds"))})))

(defn stockpile-advice
  "Nowhere to bring things to."
  [world pawns]
  (when (and (seq pawns) (empty? (zone/zones world :stockpile)))
    {:count 1 :label "Lay out a stockpile"}))

;; --- registry (DATA) -------------------------------------------------------

(plug/add-all! :alert
  [{:id :bleeding      :severity :critical :sign :bleeding :tab :health :detect bleeding-alert
    :says "They have less than a day to live. A [doctor](treatment) goes to them at once, if one is awake."}
   {:id :starving      :severity :critical :sign :food :tab :mood   :detect starving-alert
    :says "Nothing left in them. Three days of this kill. They eat by themselves when there is [food](food) they can get to."}
   {:id :pawn-downed   :severity :critical :sign :patient :tab :health :detect downed-alert
    :says "They cannot get up, nor eat by themselves. Somebody with Doctor work carries them to a [free bed](free-bed)."}
   {:id :needs-tending :severity :critical :sign :patient :tab :health :detect tending-alert
    :says "Wounds without a bandage. [Treatment](treatment) stops the bleeding, and they close faster."}
   {:id :break-risk-major :severity :critical :sign :mood :tab :mood :detect major-break-risk-alert
    :says "A matter of hours until they [break down](breaking). Their pane says what weighs on them."}
   {:id :no-doctor     :severity :warn     :sign :doctor :tab :health :go :work :detect no-doctor-alert
    :says "Nobody who is on their feet has Doctor work. [Give it to somebody](work)."}
   {:id :mental-break  :severity :warn     :sign :mood :tab :mood  :detect break-alert
    :says "They do as they like for most of a day, and take no orders. It passes, and they feel better for it."}
   {:id :break-risk-minor :severity :warn  :sign :mood :tab :mood :detect minor-break-risk-alert
    :says "Low enough that they may [break down](breaking) in the next days."}
   {:id :exhausted     :severity :warn     :sign :rest :tab :mood  :detect exhausted-alert
    :says "They will fall asleep where they stand. They go to a [free bed](free-bed) by themselves when they are let."}
   {:id :low-food      :severity :warn     :sign :food :tab :mood  :detect low-food-alert
    :says "Less than two and a half days of eating lie in stockpiles. What lies about elsewhere is not counted. Ways to get [food](food)."}
   {:id :idle          :severity :note     :sign :feet :tab :skills :go :work :detect idle-alert
    :says "Nothing to do of the work they are [set to](work)."}
   {:id :no-research   :severity :advice   :sign :research :go :research :detect no-research-advice
    :says "The bench stands idle. [Choose something](research) to learn."}
   {:id :no-bench      :severity :advice   :sign :research :go :build/research-bench :detect bench-advice
    :says "Better walls, beds and fields have to be learned first, at a [research bench](build/research-bench)."}
   {:id :beds          :severity :advice   :sign :bed :go :build/bed :detect bed-advice
    :says "Who has no bed sleeps on the ground and is the worse for it all day. [Build one](build/bed)."}
   {:id :no-stockpile  :severity :advice   :sign :haul :go :zone-stockpile :detect stockpile-advice
    :says "Things lie where they fell. Food in a [stockpile](zone-stockpile) is found, counted and close by."}])

(def ^:private grades {:critical 0 :warn 1 :note 2 :advice 3})

(def ^:private by-severity
  "() -> the detectors, the most severe first."
  (plug/view :alert #(vec (sort-by (comp grades :severity) %))))

(defn- detected
  "What `detectors` find in `world`, in their order. The list of colonists is made ONCE and
   passed to every one of them."
  [world detectors]
  (let [colonists (vec (entity/colonists world))]
    (into []
          (keep (fn [{:keys [detect] :as entry}]
                  (when-let [a (detect world colonists)]
                    (merge {:pawn-ids (if-let [id (:pawn-id a)] [id] [])}
                           (select-keys entry [:id :severity :tab :sign :says :go])
                           (dissoc a :more)
                           (when-let [more (:more a)] {:says (str (:says entry) " " more)})))))
          detectors)))

(defonce ^:private last-asked (atom nil))    ; of each map {:from [world detectors content] :alerts}

(defn alerts
  "Every firing alert for `world`, the most severe first. [] for a healthy
   colony: quiet by default is the whole point of an alert. Several panes ask in every
   frame, and a click asks again, so the answer is kept until the world is another one, or
   what is plugged in, or the content: that may be loaded anew while the game is paused."
  [world]
  (let [from [world (by-severity) (defs/content)]
        c    (derived/latest last-asked world)]
    (if (and c (every? true? (map identical? from (:from c))))
      (:alerts c)
      (let [found (detected world (by-severity))]
        (derived/remember! last-asked world {:from from :alerts found})
        found))))

(defn- from-elsewhere
  "What is wrong on map `id`, which is not in view."
  [world id]
  (let [there (maps/view world id)
        named #(str (:colony-name there) ": " %)]
    (for [{:keys [severity] :as a} (alerts there) :when (not= :advice severity)]
      (-> a (assoc :map id) (update :label named) (update :shorter (partial map named))))))

(defonce ^:private last-everywhere (atom nil))

(defn everywhere
  "The alerts of the map in view, and with them what is wrong on any other live one: those have the :map
   they are about and say what it is called."
  [world]
  (if-not (maps/several? world)
    (alerts world)
    (derived/of-world last-everywhere world
                      (fn [_ world]
                        (let [others (filter #(and (not= % (maps/here world)) (maps/live? world %)) (maps/ids world))]
                          (vec (sort-by (comp grades :severity)
                                        (into (alerts world) (mapcat #(from-elsewhere world %)) others))))))))

(plug/add! :alert
  {:id :emergency :order 15 :severity :critical :sign :patient :tab :health :detect emergency-alert
   :says "It will not wait. A [doctor](treatment) goes to them at once, if one is awake, and may have to try more than once."})
