(ns sim.record.system
  "THE RECORD in the game: what a colony starts with, what is written down of the events that everybody
   hears, the Life tab, and tidying up once a day. What it is and how to write to it is told in
   sim.record; most facts are written there where they happen."
  (:require
   [sim.calendar       :as calendar]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.maps           :as maps]
   [sim.plug           :as plug]
   [sim.record         :as record]
   [sim.record.death]
   [sim.record.words   :as words]
   [sim.remembered     :as remembered]
   [sim.schedule       :as schedule]
   [sim.social.opinion :as opinion]))

(set! *warn-on-reflection* true)

(plug/add! :state {:id :record :of :game :fresh (constantly record/blank)})

;; ---------------------------------------------------------------------------
;; What events tell
;; ---------------------------------------------------------------------------

(defn- helped
  "A listener: the pawn of the event did something for its patient, a fact of this `kind`."
  [kind]
  (fn [world {:keys [pawn patient]}]
    (cond-> world (not= pawn patient) (record/noted {:kind kind :who pawn :to patient}))))

(defn- opened [world {:keys [id pawn]}]
  (record/noted world {:kind :opened :who pawn :thing (:def (entity/entity world id))}))

;; Before anybody else hears of it and changes what it is about.
(doseq [[on hear] {:joined    (fn [world {:keys [pawn]}] (record/noted world {:kind :joined :who pawn}))
                   :tended    (helped :tended)
                   :rescued   (helped :carried)
                   :opened    opened
                   :refuelled (fn [world {:keys [pawn]}] (record/noted world {:kind :fed-fire :who pawn}))}]
  (plug/add! :event {:id [:record on] :order 5 :on on :hear hear}))

;; ---------------------------------------------------------------------------
;; Once a day
;; ---------------------------------------------------------------------------

(defn- standing
  "How `a` stands to `b`, as far as it is news: :rivals if they cannot stand them, :friends if both like
   each other, which is said of the pair and so only of the one with the lower id; else nil."
  [world a b]
  (let [thinks (fn [a b] (opinion/standing (opinion/opinion world a b)))]
    (case (thinks a b)
      :rival  :rivals
      :friend (when (and (< (long (:id a)) (long (:id b))) (= :friend (thinks b a))) :friends)
      nil)))

(defn- look-at-two
  "`world` with how `a` stands to `b` now, and a fact of it if that is news: not at the first look, for
   nobody knows since when it has been so, nor soon after the same was news before."
  [world {a-id :id :as a} {b-id :id :as b}]
  (let [clock (long (:clock world 0))
        now   (standing world a b)
        {:keys [is told] :as was} (get-in (record/all world) [:stood [a-id b-id]])
        news? (and was now (not= is now)
                   (if-let [before (get told now)]
                     (<= (long (defs/rule :news-again-after)) (- clock (long before)))
                     true))]
    (if (and was (= is now))
      world
      (-> (cond-> world news? (record/noted {:kind now :who a-id :to b-id}))
          (assoc-in [:record :stood [a-id b-id]]
                    (cond-> {:is now} told (assoc :told told) news? (assoc-in [:told now] clock)))))))

(defn- look-at-friends
  "Each of ours looks once a day at how they stand to all others, everybody at a time of their own."
  [world]
  (let [clock (long (:clock world 0))
        ours  (entity/colonists world)]
    (reduce (fn [w a] (reduce #(look-at-two %1 a %2) w (remove #(= (:id a) (:id %)) ours)))
            world
            (filter #(schedule/due? clock calendar/ticks-per-day (:id %)) ours))))

(defn- without-the-gone
  "`world` without how those stood who are no longer with us, on any map."
  [world]
  (let [ours (into #{} (map :id) (maps/colonists world))]
    (update world :record update :stood #(into {} (filter (fn [[pair _]] (every? ours pair))) %))))

(defn- once-a-day [world _due]
  (cond-> (look-at-friends world)
    (and (maps/home? world) (zero? (mod (long (:clock world 0)) (long calendar/ticks-per-day))))
    (-> record/tidied without-the-gone)))

(plug/add! :tick/normal {:id :record :order 900 :run once-a-day})

;; ---------------------------------------------------------------------------
;; The Life tab
;; ---------------------------------------------------------------------------

(defn- rows [world {:keys [id]}]
  (or (seq (concat (for [s (take remembered/in-a-life (remembered/lines world id))] {:type :line :label s})
                   (words/life world id)))
      [{:type :note :s "Nothing worth telling yet."}]))

(plug/add! :detail-tab {:id :life :label "Life" :order 40 :rows rows
                        :shown? (fn [_world pawn] (entity/ours? pawn))})
