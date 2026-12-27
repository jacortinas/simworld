(ns sim.doing
  "What somebody is doing, in a few words: \"Hauling wood\", \"Sleeping\". PURE. Asked by the People
   table, the pane of a colonist and what lies under the mouse.

   A system with a job or a state of its own says what that is at the point :doing, under the
   same :id. One that says nothing is called by the name of its job."
  (:require
   [clojure.string :as str]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.flora   :as flora]
   [sim.job     :as job]
   [sim.mental  :as mental]
   [sim.plug    :as plug]
   [sim.rest    :as rest]
   [sim.think   :as think]))

(set! *warn-on-reflection* true)

(defn- thing-word
  "What the entity `id` is called in the middle of a sentence, or nil if it is gone."
  [world id]
  (when-let [{:keys [def kind material]} (some->> id (entity/entity world))]
    (str/lower-case (defs/thing-label (or def material kind)))))

(defn- first-name [world id]
  (when-let [n (:name (some->> id (entity/entity world)))]
    (first (str/split n #" "))))

(defn- about
  "`verb` with what it is done to, if that is still there."
  [verb what]
  (if what (str verb " " what) verb))

(defn- in-hand
  "The thing a job is about: what is carried, or else what it goes for."
  [world pawn job]
  (or (thing-word world (:carrying pawn)) (thing-word world (:item-id job))))

(plug/add-all! :doing
  [{:id :downed       :says "Unable to get up"}
   {:id :mental-break :says (fn [_ pawn _] (or (mental/break-label pawn) "Not themselves"))}
   {:id :go-to        :says (fn [_ _ job] (if (job/stroll? job) "Strolling" "On their way"))}
   {:id :haul         :says (fn [world pawn job] (about "Hauling" (in-hand world pawn job)))}
   {:id :eat          :says "Eating"}
   {:id :feed         :says (fn [world _ job] (about "Feeding" (first-name world (:patient-id job))))}
   {:id :deliver      :says (fn [_ _ job] (about "Bringing" (some-> (:material job) name)))}
   {:id :construct    :says (fn [world _ job] (about "Building" (thing-word world (:blueprint-id job))))}
   {:id :deconstruct  :says (fn [world _ job] (about "Taking down" (thing-word world (:building-id job))))}
   {:id :open         :says (fn [world _ job] (about "Opening" (thing-word world (:container-id job))))}
   {:id :chop         :says (fn [world _ job]
                              (let [plant (some->> (:tree-id job) (entity/entity world))]
                                (about (if (and plant (= :harvest (flora/order plant))) "Picking" "Cutting")
                                       (thing-word world (:tree-id job)))))}
   {:id :sow          :says (fn [_ _ job] (about "Sowing" (some-> (:crop job) defs/thing-label str/lower-case)))}
   {:id :mine         :says "Mining"}
   {:id :build-roof   :says "Building a roof"}
   {:id :remove-roof  :says "Taking down a roof"}
   {:id :rescue       :says (fn [world _ job] (about "Carrying" (first-name world (:patient-id job))))}
   {:id :tend         :says (fn [world _ job] (about "Treating" (first-name world (:patient-id job))))}
   {:id :research     :says "Research"}
   {:id :sleep        :says (fn [_ pawn _] (if (rest/asleep? pawn) "Sleeping" (if (:patient? (:job pawn)) "Lying up" "Going to bed")))}])

(defn says
  "What `pawn` is doing."
  ^String [world pawn]
  (let [{:keys [type] :as job} (:job pawn)
        {:keys [says]} (or (some->> (think/state-of world pawn) :id (plug/entry :doing))
                           (plug/entry :doing type))]
    (cond (fn? says)   (says world pawn job)
          says         says
          type         (str/capitalize (str/replace (name type) "-" " "))
          :else        "Looking about")))
