(ns sim.social.tab
  "The Social tab of whoever is selected, as rows (sim.detail): everybody else in the colony with
   what this colonist thinks of them, the strongest feelings first, and why; under that what was
   said lately."
  (:require
   [sim.calendar       :as calendar]
   [sim.entity         :as entity]
   [sim.plug           :as plug]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]
   [sim.text           :as text]))

(set! *warn-on-reflection* true)

(defn- person-row
  "Somebody else, and what this colonist thinks of them."
  [world pawn {:keys [other mine theirs]}]
  (let [word    (opinion/standing mine)
        reasons (opinion/reasons world pawn other)]
    {:type  :line
     :label (str (:name other) (when (not= :acquaintance word) (str ", " (name word))))
     :value (text/signed mine)
     :tone  (case word :friend :good :rival :bad nil)
     :explain {:title (:name other)
               :lines (concat (if (seq reasons)
                                (map (fn [{:keys [label points]}] (str label " " (text/signed points))) reasons)
                                ["No feelings about them to speak of."])
                              [(str "They think " (text/signed theirs) " in return.")])}}))

(def ^:const ^:private just-now "Hours for which something counts as news." 3)

(defn- talk-rows
  "What was said lately, newest first. Older things are dim."
  [world pawn]
  (let [news? (fn [{:keys [at]}]
                (<= (- (long (:clock world 0)) (long at)) (* (long just-now) (long calendar/ticks-per-hour))))
        log   (rseq (:log (:social pawn) []))]
    (if (empty? log)
      [{:type :note :s "Has not said a word yet."}]
      (for [entry log]
        (if (news? entry) {:type :text :items [(:says entry)]} {:type :note :s (:says entry)})))))

(defn rows
  "The rows of the tab for `pawn`."
  [world pawn]
  (let [foe    (some->> (brawl/foe world (:id pawn)) (entity/entity world))
        circle (opinion/circle world pawn)]
    (vec (concat (when foe [{:type :header :s (str "Fighting " (:name foe)) :tone :warn}])
                 (if (seq circle)
                   (map #(person-row world pawn %) circle)
                   [{:type :note :s "There is nobody else."}])
                 [{:type :header :s "Lately"}]
                 (talk-rows world pawn)))))

;; What strangers think of each other they keep to themselves.
(plug/add! :detail-tab {:id :social :label "Social" :rows rows
                        :shown? (fn [_world pawn] (entity/ours? pawn))})
