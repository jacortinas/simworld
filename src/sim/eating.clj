(ns sim.eating
  "Eating, and feeding whoever cannot get up. The two differ only in whose mouth it is: both walk to a
   stack, take one meal's worth into their hands, and use it up over the time a meal takes.

   What food is and who is hungry is asked of sim.food."
  (:require
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.food        :as food]
   [sim.job         :as job]
   [sim.movement    :as movement]
   [sim.person      :as person]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.think       :as think]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

(def ^:const ^:private meal-ticks 250)       ; about 12 minutes on the colony's clock
(def ^:const ^:private feeding-ticks 375)    ; feeding somebody takes half as long again

;; ---------------------------------------------------------------------------
;; The jobs
;; ---------------------------------------------------------------------------

(defn eat
  "A job that walks the pawn to food item `food-id`, takes a meal's worth of it and eats
   that, refilling the pawn's :food need. Uses :item-id (like haul) so reservations cover
   it, until the meal is in hand: then the rest of the stack is anybody's again. They take it to a :seat,
   if there is one, and claim that."
  [food-id]
  {:type       :eat
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :item-id    food-id
   :phase      :go-to-food    ; :go-to-food | :pickup | :go-to-seat | :consume
   :ticks      0
   :path       nil
   :path-index 0})

(defn feed
  "A job to FEED the bedridden `patient-id`: take a meal's worth of food `food-id`, bring
   it to the cell `stand` beside them, and feed it to them. Reserves the patient, and the
   food until it is in hand."
  [patient-id food-id stand]
  {:type       :feed
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :patient-id patient-id
   :item-id    food-id
   :stand      stand
   :phase      :go-to-food    ; :go-to-food | :pickup | :go-to-patient | :feed
   :ticks      0
   :path       nil
   :path-index 0})

(defn- fetch-food-delta
  "The first two phases of :eat and :feed: walk to the food, then take a helping for
   `eater` and go on with the delta that `(go-on)` gives. The job forgets the stack once the helping is in
   hand, which frees the rest of it for others."
  [world pawn eater go-on]
  (let [pid  (:id pawn)
        food (entity/entity world (:item-id (:job pawn)))]
    (cond
      ;; Eaten, or carried off, by someone else.
      (nil? (:pos food))
      (job/mark-state-delta pawn :failed)

      (= :go-to-food (:phase (:job pawn)))
      (job/walk-delta world pawn (:pos food) (job/next-phase-delta pid :pickup))

      ;; :pickup, with the same same-tick reservation guard as :haul.
      (not (reservation/can-reserve? world (:id food) pid))
      (job/mark-state-delta pawn :failed)

      :else
      (td/cat-delta
       (td/delta [(td/take-op pid (:id food) (food/helping eater food))
                  (td/assoc-in-op pid [:job :item-id] nil)])
       (go-on)))))

(defn- seat-for
  "The first seat at a table (point :table) that `pawn` can have, or nil: nobody else has it, and they
   would go there."
  [world {:keys [id pos] :as pawn}]
  (when-let [tables (seq (plug/entries :table))]
    (let [claims (reservation/claims world)]
      (first (for [{:keys [seats]} tables
                   seat            (seats world pawn)
                   :when (and (reservation/reservable? claims seat id) (regions/goes-to? world pos seat))]
               seat)))))

(defn- sit-down-delta
  "On to a seat, if there is one for `pawn`, or else they eat where they stand."
  [world {:keys [id] :as pawn}]
  (if-let [seat (seat-for world pawn)]
    (td/cat-delta (td/delta [(td/assoc-in-op id [:job :seat] seat)])
                  (job/next-phase-delta id :go-to-seat))
    (td/cat-delta (if (:seat (:job pawn)) (td/delta [(td/assoc-in-op id [:job :seat] nil)]) td/empty-delta)
                  (job/next-phase-delta id :consume))))

(defn- go-to-seat-delta
  "To the seat they have claimed. Two may have done so in the same tick: the one of them who is not to
   have it finds that out there, and looks for another."
  [world {:keys [id] :as pawn}]
  (let [seat       (:seat (:job pawn))
        [result d] (movement/walk-toward world pawn seat)]
    (case result
      :walking d
      :arrived (td/cat-delta d (if (reservation/can-reserve? world seat id)
                                 (job/next-phase-delta id :consume)
                                 (sit-down-delta world pawn)))
      :failed  (td/cat-delta d (td/delta [(td/assoc-in-op id [:job :seat] nil)]) (job/next-phase-delta id :consume)))))

(defn- eat-up-delta
  "`eater` eats what `pawn` (themself, or whoever feeds them) holds, over `ticks` ticks."
  [world pawn eater ticks]
  (let [pid  (:id pawn)
        food (entity/entity world (:carrying pawn))
        done (inc (long (:ticks (:job pawn) 0)))
        self? (= pid (:id eater))
        bare? (and self? (nil? (:seat (:job pawn))))        ; somebody fed lying down does not miss a table
        after (:after-eating (defs/thing (:def food)))]
    (cond
      (nil? food)            (job/mark-state-delta pawn :failed)
      (< done (long ticks))  (td/delta [(td/assoc-in-op pid [:job :ticks] done)])
      :else
      (td/cat-delta
       (td/delta [(td/assoc-in-op (:id eater) [:needs :food]
                                  (food/level (person/refresh eater :food (* (food/nutrition food) (long (:count food 1))))))])
       (job/used-up-delta pawn)
       {:ops (cond-> [(td/event-op (events/event :ate {:pawn (:id eater) :food food :at (:pos eater)}))]
               (or bare? after)
               (conj (td/think-op (:id eater) (cond-> []
                                                bare? (conj :ate-without-table)
                                                after (conj after)))))
        :log [(cond-> {:type     :job/eat
                       :pawn     (:id eater)
                       :item     (:id food)
                       :material (:material food)
                       :count    (:count food 1)
                       :at       (:pos eater)}
                (not self?) (assoc :fed-by pid))]}
       (job/mark-state-delta pawn :complete)))))

(defn- eat-delta
  [world pawn]
  (cond
    (job/done? (:job pawn))                td/empty-delta
    (= :go-to-seat (:phase (:job pawn)))   (go-to-seat-delta world pawn)
    (= :consume (:phase (:job pawn)))      (eat-up-delta world pawn pawn meal-ticks)
    :else                                  (fetch-food-delta world pawn pawn #(sit-down-delta world pawn))))

(defn- feed-delta
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        patient (entity/entity world (:patient-id job))]
    (cond
      (job/done? job) td/empty-delta

      ;; Dead, or up and about: the food stays where it is.
      (not (and patient (rest/bedridden? patient)))
      (job/fail-carrying-delta world pawn)

      :else
      (case (:phase job)
        (:go-to-food :pickup)
        (fetch-food-delta world pawn patient #(job/next-phase-delta pid :go-to-patient))

        :go-to-patient
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (job/next-phase-delta pid :feed))
            :failed  (td/cat-delta d (job/fail-carrying-delta world pawn))
            :walking d))

        ;; Somebody carried them to another bed meanwhile: go and look again.
        :feed
        (if (> (job/chebyshev (:pos pawn) (:pos patient)) 1)
          (job/fail-carrying-delta world pawn)
          (eat-up-delta world pawn patient feeding-ticks))))))

;; ---------------------------------------------------------------------------
;; Who goes for what
;; ---------------------------------------------------------------------------

(def ^:const ^:private use-it-up
  "How many cells further somebody goes for food that will spoil within half a day."
  12)

(defn food-for
  "The food that `pawn` fetches for `eater`, who may be themself, or nil: of all they can
   reserve AND reach, the nearest by Manhattan distance, give or take the def's :appeal
   (ties broken by id for determinism). Nobody eats :raw? food before they are very hungry.
   Without the reach check, walled-off food nearer than the rest is picked, fails,
   and is picked again until the pawn starves. Pathing is deferred to job
   execution, so this stays cheap (reachable? is O(1), no per-candidate A*)."
  [world pawn eater ctx]
  (let [pos    (:pos pawn)
        claims (:claims ctx)
        soon   (+ (long (:clock world 0)) (quot (long calendar/ticks-per-day) 2))
        raw?   (food/very-hungry? eater)
        walk   (fn [item]
                 (- (long (think/manhattan pos (:pos item)))
                    (long (:appeal (defs/thing (:def item)) 0))
                    (if (< (long (:spoils-at item soon)) soon) (long use-it-up) 0)))]
    (think/cheapest @(:food ctx) walk
              #(and (or raw? (not (:raw? (defs/thing (:def %)))))
                    (food/edible? world claims pawn %)))))

(defn give-eat
  "Go and eat."
  [world pawn ctx]
  (some-> (food-for world pawn pawn ctx) :id eat))

(defn- give-feed
  "The nearest hungry patient who cannot or should not get up to eat, and food for them. Like
   treatment, it comes after a bed."
  [world pawn ctx]
  (some (fn [q]
          (when-let [food (food-for world pawn q ctx)]
            (when-let [stand (think/nearest-stand world pawn ctx (think/adjacent-passable world (:pos q)))]
              (feed (:id q) (:id food) stand))))
        (think/patients-for pawn ctx #(and (rest/to-feed? %)
                                     (nil? (think/bed-to-carry-to world % ctx))))))

;; The food that lies somewhere, ascending by id: a pass over many idle pawns looks for it once.
(plug/add! :think/view
  {:id :food :view (fn [world] (filterv #(and (:pos %) (food/food? %)) (entity/items world)))})
;; Before sleep, however tired they are, so that hunger does not get them up again.
;; the food until it is in hand, as with :haul, and the seat they will eat it at
(plug/add! :job {:id :eat :go-on eat-delta :claims (reservation/under :item-id :seat)})
;; Both ends of the errand: who, and what for them.
(plug/add! :job {:id :feed :go-on feed-delta :claims (reservation/under :patient-id :item-id)})
(plug/add! :think/reflex {:id :eat :order 30 :when (fn [_ pawn] (food/hungry? pawn)) :give give-eat})
(plug/add! :work/giver {:id :feed :work {:doctor 20} :give give-feed})
