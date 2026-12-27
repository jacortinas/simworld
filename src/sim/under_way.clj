(ns sim.under-way
  "Work of the colony that takes a while: what is being built, learned and grown, and how far it
   is. PURE. A system adds its own at the point :under-way.

   One line each, {:key :label :sign :value :progress :lines :go}: :value and :progress (0 to 1)
   only where they are certain, :shorter are labels for when that has no room, :lines explain it, and :go is where to look, [:entity id],
   [:zone id] or [:open pane]."
  (:require
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.farming  :as farming]
   [sim.plug     :as plug]
   [sim.research :as research]
   [sim.text     :as text]
   [sim.zone     :as zone]))

(set! *warn-on-reflection* true)

(defn- percent [x] (str (Math/round (* 100.0 (double x))) "%"))

(defn- built
  "How much of the work on `blueprint` is done, 0 to 1."
  ^double [blueprint]
  (min 1.0 (/ (double (:work-done blueprint 0))
              (double (max 1 (long (:work-to-build (defs/thing (:def blueprint)) 1)))))))

(defn- to-bring
  "What is still to be brought to `sites`, \"35 wood\"; nil when all of it is there."
  [sites]
  (let [lack (reduce (fn [m {:keys [def delivered]}]
                       (reduce-kv (fn [m material n]
                                    (update m material (fnil + 0) (- (long n) (long (get delivered material 0)))))
                                  m (:cost (defs/thing def))))
                     {} sites)
        lack (filter (comp pos? val) (sort lack))]
    (when (seq lack) (text/in-words (map (fn [[m n]] (str n " " (name m))) lack)))))

(defn- sites
  "Everything planned and not yet built, one line for each kind."
  [world]
  (for [[def-id sites] (sort-by key (group-by :def (entity/blueprints world)))
        :let [n    (count sites)
              done (/ (double (reduce + 0.0 (map built sites))) n)
              lack (to-bring sites)]]
    {:key      [:site def-id]
     :label    (defs/thing-label def-id)
     :sign     :build
     :value    (cond (< 1 n)      (str n " left")
                     (pos? done) (percent done)
                     lack         "needs goods")
     :progress done
     :lines    [(if lack (str "Still to be brought: " lack ".") "Everything it takes is there.")
                "Somebody with [Build](work) work does the rest."]
     :go       [:entity (:id (first sites))]}))

(defn- learning [world]
  (when-let [node (research/current world)]
    (let [cost (research/cost world node)
          part (if (pos? cost) (min 1.0 (/ (research/points world node) cost)) 1.0)]
      [{:key      [:node node]
        :label    (:label (defs/research node))
        :sign     :research
        :value    (percent part)
        :progress part
        :lines    [(if (some research/bench? (entity/buildings world))
                     "Somebody with [Research](work) work learns this at the bench."
                     "It waits for a [research bench](build/research-bench).")]
        :go       [:open :research]}])))

(defn- fields [world]
  (for [z (zone/zones world :growing)
        :let [{:keys [cells sown growth dark held-up]} (farming/summary world z)
              days (Math/ceil (* (farming/days world z (:crop z)) (- 1.0 (double growth))))]
        :when (pos? (long sown))]
    {:key      [:field (:id z)]
     :label    (str (farming/crop-name (:crop z)) " field")
     :shorter  [(farming/crop-name (:crop z))]
     :sign     :grow
     :value    (cond (= :cold held-up) "too cold"
                     (< days 1.0)      "nearly ripe"
                     :else             (text/many (long days) "day" "days"))
     :progress growth
     :lines    [(str sown " of " cells " cells sown.")
                (cond (= :cold held-up)   "Nothing grows in this cold."
                      (pos? (long dark))  (str (text/many dark "cell lies" "cells lie") " under a roof, where nothing grows.")
                      :else               "Harvested by itself when it is ripe, by somebody with [Grow](work) work.")]
     :go       [:zone (:id z)]}))

(plug/add-all! :under-way
  [{:id :sites    :look sites}
   {:id :research :look learning}
   {:id :fields   :look fields}])

(defn work
  "All there is under way."
  [world]
  (into [] (mapcat (fn [{:keys [look]}] (look world))) (plug/entries :under-way)))
