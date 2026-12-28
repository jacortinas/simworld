(ns sim.record.system
  "THE RECORD in the game: what a colony starts with, what is written down of the events that everybody
   hears, the Life tab, and tidying up once a day. What it is and how to write to it is told in
   sim.record; most facts are written there where they happen."
  (:require
   [sim.calendar     :as calendar]
   [sim.entity       :as entity]
   [sim.plug         :as plug]
   [sim.record       :as record]
   [sim.record.death]
   [sim.record.words :as words]))

(set! *warn-on-reflection* true)

(plug/add! :state {:id :record :fresh (constantly record/blank)})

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

(defn- daily [world _due]
  (cond-> world
    (zero? (mod (long (:clock world 0)) (long calendar/ticks-per-day))) record/tidied))

(plug/add! :tick/normal {:id :record :order 900 :run daily})

;; ---------------------------------------------------------------------------
;; The Life tab
;; ---------------------------------------------------------------------------

(defn- rows [world {:keys [id]}]
  (or (seq (words/life world id))
      [{:type :note :s "Nothing worth telling yet."}]))

(plug/add! :detail-tab {:id :life :label "Life" :order 40 :rows rows
                        :shown? (fn [_world pawn] (entity/ours? pawn))})
