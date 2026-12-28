(ns sim.draft
  "Drafted people leave their work, stand where they are and go where they are sent. They do nothing else:
   no work, no food, no sleep, no warm place. RimWorld's rule, but for two things.

   It ends by the button, when they fall, break down or come to blows, or when they have stood about for
   :draft-lasts without an order. OURS: it also ends at no food or no rest at all, as there is no enemy yet
   who would be worth starving for.

   A state decides alone, so a reflex is asked only if it says :even-drafted? (point :think/reflex): that is
   getting out of a fire. A state that comes first ends this one, unless it says :stays-drafted?.

   (:drafted pawn) is {:since tick}, absent if they are not."
  (:require
   [sim.actions    :as actions]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.letters    :as letters]
   [sim.plug       :as plug]
   [sim.schedule   :as schedule]
   [sim.think      :as think]
   [sim.tick-delta :as td]))

(set! *warn-on-reflection* true)

(defs/add-content! "defs/draft.edn")

(def ^:const ^:private look-every "Ticks from one look at whether it is over to the next." 15)

;; --- standing there -----------------------------------------------------------

(defn- stand
  "The job of whoever has nothing else to do while drafted. It claims nothing."
  [world]
  {:type :stand :state :pending :priority :normal :source :auto-assigned :idle? true :since (:clock world 0)})

(defmethod job/advance-delta :stand
  [_world {:keys [job drafted] :as pawn}]
  (if (or drafted (job/done? job)) td/empty-delta (job/mark-state-delta pawn :complete)))

(defn- give [world pawn ctx]
  (or (some (fn [{:keys [when give even-drafted?]}]
              (and even-drafted? (when world pawn) (give world pawn ctx)))
            (plug/entries :think/reflex))
      (stand world)))

;; --- how it begins and ends -----------------------------------------------------

(defn- let-go
  "`world` in which `pawn` is free to choose what to do."
  [world {:keys [id]}]
  (-> world
      (entity/drop-carried id)
      (entity/update-entity id assoc :job nil :idle-until nil :strolled? false)))

(defn draft [world {:keys [id drafted] :as pawn}]
  (if drafted
    world
    (-> (let-go world pawn)
        (entity/update-entity id assoc :drafted {:since (:clock world 0)}))))

(defn dismiss [world {:keys [id] :as pawn}]
  (-> (let-go world pawn)
      (entity/update-entity id dissoc :drafted)))

(defn- worn-out
  "What is wrong with somebody who has no food or no rest left, in a word, or nil."
  [{:keys [needs]}]
  (some (fn [[need word]] (when-not (pos? (double (get needs need 1.0))) word))
        [[:food "hungry"] [:rest "tired"]]))

(defn- next-look
  "`world` after a look at whether `pawn` is still drafted."
  [world {:keys [id job name] :as pawn}]
  (let [state (think/state-of world pawn)]
    (cond
      ;; whatever has them now has taken their job from them as well
      (and (not= :drafted (:id state)) (not (:stays-drafted? state)))
      (entity/update-entity world id dissoc :drafted)

      (worn-out pawn)
      (-> (dismiss world pawn)
          (letters/post {:def :left-post :subject name :targets [id] :params {:name name :why (worn-out pawn)}}))

      (and (= :stand (:type job))
           (<= (defs/rule :draft-lasts) (- (long (:clock world 0)) (long (:since job)))))
      (dismiss world pawn)

      :else world)))

(defn draft-system
  "Normal band: looks after all who are drafted, by id."
  [world _due]
  (if (schedule/due? (:clock world 0) look-every 0)
    (reduce next-look world (filter :drafted (entity/colonists world)))
    world))

;; ---------------------------------------------------------------------------

;; After every state that takes somebody's will from them.
(plug/add! :think/state {:id :drafted :order 5000 :takes-orders? true :when (fn [_ pawn] (some? (:drafted pawn))) :give give})
;; Before :jobs, so that who fell in this tick is not drafted any more.
(plug/add! :tick/normal {:id :drafted :order 105 :run draft-system})
(plug/add! :doing {:id :drafted :says "Drafted"})
(plug/add! :action
           {:id :draft :order 10 :sign :guard :label "Draft" :key "R"
            :tip    "Stand here, go where you are sent, and do nothing else: no work, no food, no sleep."
            :for    actions/one-of-ours?
            :on?    (fn [_ pawn] (some? (:drafted pawn)))
            :cannot (fn [world pawn]
                      (or (actions/refuses world pawn)
                          (when-let [why (worn-out pawn)] (str "Too " why " to stand anywhere."))))
            :do     (actions/each draft)
            :off    (actions/each dismiss)})
