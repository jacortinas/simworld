(ns sim.repair
  "Builders mend what is damaged (sim.damage), unasked, once everything else there is to build
   or take down is done, as in RimWorld. It takes time and skill, but no material: an ordinary
   builder makes good a wooden wall that is half gone in under half an hour of the colony's clock.

   OURS: it teaches as much as building does, where RimWorld gives a fifth of that. Old walls that
   nobody built are left to fall."
  (:require
   [clojure.string  :as str]
   [sim.damage      :as damage]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.fire        :as fire]
   [sim.job         :as job]
   [sim.movement    :as movement]
   [sim.plug        :as plug]
   [sim.reservation :as reservation]
   [sim.skill       :as skill]
   [sim.think       :as think]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

(def ^:const ^:private mended-per-tick
  "What an ordinary builder makes good in a tick. RimWorld: a point in 20 of its ticks, at 1.7
   times their speed, and two of its ticks are one of ours."
  0.17)

(defn- to-mend?
  "Is `b` a building of ours that is damaged, and to stay?"
  [b]
  (and (:damage b)
       (not (:deconstruct? b))
       (not (:found-only? (defs/thing (:def b))))))

(defn repair
  "A job to MEND building `building-id` from the cell `stand` beside it. What is done is done, so
   whoever comes next goes on from there. Reserves the building."
  [building-id stand]
  {:type        :repair
   :state       :pending
   :priority    :normal
   :source      :auto-assigned
   :building-id building-id
   :stand       stand
   :phase       :go-to-site    ; :go-to-site | :mend
   :path        nil
   :path-index  0})

(defmethod reservation/reserved-targets :repair [job]
  [(:building-id job)])

(defmethod job/advance-delta :repair
  [world pawn]
  (let [{:keys [building-id stand phase] :as job} (:job pawn)
        b (entity/entity world building-id)]
    (cond
      (job/done? job)      td/empty-delta
      (not (to-mend? b))   (job/mark-state-delta pawn (if b :complete :failed))

      (= :go-to-site phase)
      (let [[result d] (movement/walk-toward world pawn stand)]
        (td/cat-delta d (case result
                          :arrived (job/next-phase-delta (:id pawn) :mend)
                          :failed  (job/mark-state-delta pawn :failed)
                          :walking (job/mark-in-progress-delta pawn))))

      :else
      (td/cat-delta (job/work-xp-delta pawn :build)
                    (td/delta [(td/harm-op building-id (- (* (double mended-per-tick)
                                                             (skill/work-speed world pawn :build))))])))))

(defn- give-repair
  "The nearest damaged building that is not on fire."
  [world pawn ctx]
  (->> @(:to-mend ctx)
       (remove (fn [b] (some #(pos? (fire/size world %)) (entity/footprint b))))
       (filter #(reservation/reservable? (:claims ctx) (:id %) (:id pawn)))
       (sort-by (juxt #(think/manhattan (:pos pawn) (:pos %)) :id))
       (some (fn [b]
               (when-let [stand (think/nearest-stand world pawn ctx (think/adjacent-stand-cells world b))]
                 (repair (:id b) stand))))))

(plug/add! :think/view {:id :to-mend :view #(filterv to-mend? (entity/buildings %))})
(plug/add! :work/giver {:id :repair :work {:build 80} :give give-repair})
(plug/add! :work/skilled {:id :repair :phase :mend :work :build})
(plug/add! :doing {:id   :repair
                   :says (fn [world _ {:keys [building-id]}]
                           (str "Repairing " (some->> (entity/entity world building-id) :def
                                                      defs/thing-label str/lower-case (str "a "))))})
