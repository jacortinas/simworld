(ns sim.sixty-days
  "Sixty days with a storyteller, to be looked at before one chooses. PURE.

   It is the real director (sim.storyteller) at work on a small imaginary colony, always of the same
   seed: three people on a meadow who let in whoever asks. So the picture cannot say anything else
   than the game does, and a storyteller who is only content has one too. Nothing else happens there,
   and nobody dies.

   An event of it is {:id incident :day n :days how long :sort :hard how bad}, where :sort is :great or
   :lesser of a danger, :passing of who comes by themselves and goes again, and :good of all else."
  (:require
   [sim.calendar    :as calendar]
   [sim.danger      :as danger]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.letters     :as letters]
   [sim.storyteller :as storyteller]
   [sim.terms       :as terms]
   [sim.world       :as world]))

(set! *warn-on-reflection* true)

(def ^:const days 60)
(def ^:const ^:private seed
  "One on which all three storytellers of the game show what is usual with them."
  19)

(defn- colony [choice]
  (reduce (fn [w i] (entity/add-entity w (entity/make-pawn (str "P" i) [(+ 4 (long i)) 5])))
          (terms/played-by (world/initial-world {:width 12 :height 10 :seed seed}) choice)
          (range 3)))

(defn- sort-of [id]
  (let [{:keys [own-rate]} (defs/incident id)]
    (or (danger/grade id) (if own-rate :passing :good))))

(defn- matters?
  "Does what comes later depend on incident `id`? The rest is only noted, or the meadow would fill up."
  [id]
  (or (danger/grade id) (:newcomer? (defs/incident id))))

(defn- let-in [world]
  (reduce storyteller/welcome world (keep #(when (:joiner %) (:id %)) (letters/letters world))))

(defn- happened
  "What incident `id` made of `world`, as an event."
  [world id]
  (let [clock (:clock world)
        {:keys [until hard]} (last (:active-incidents world))
        {:keys [since lasts] stormy :hard} (:weather world)
        [ticks hard] (cond (not (danger/grade id)) [0 1.0]
                           (and until (= id (:def (last (:active-incidents world))))) [(- (long until) (long clock)) hard]
                           (= clock since) [lasts stormy]
                           :else [0 1.0])
        in-days #(/ (double %) (double calendar/ticks-per-day))]
    {:id id :day (in-days clock) :days (in-days ticks) :sort (sort-of id) :hard (or hard 1.0)}))

(defn- play [choice]
  (loop [w (colony choice), out []]
    (if (<= (* (long days) (long calendar/ticks-per-day)) (long (:clock w)))
      out
      (let [[evs w] (events/drain (storyteller/storyteller-system w nil))
            [w out] (reduce (fn [[w out] {:keys [type incident] :as event}]
                              (cond
                                (not= :incident type) [w out]
                                (matters? incident)   (let [w (let-in (events/handle w event))]
                                                        [w (conj out (happened w incident))])
                                :else                 [w (conj out (happened w incident))]))
                            [w out] evs)]
        (recur (update w :clock + storyteller/check-interval) out)))))

(defonce ^:private seen (atom nil))     ; {:content :by {choice events}}

(defn with
  "The events of sixty days under `choice`, in their order. Worked out once for each."
  [choice]
  (let [content (defs/content)
        by      (when (identical? content (:content @seen)) (:by @seen))]
    (or (get by choice)
        (let [events (play choice)]
          (reset! seen {:content content :by (assoc by choice events)})
          events))))
