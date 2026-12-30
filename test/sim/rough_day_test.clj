(ns sim.rough-day-test
  "After every tick of a rough day nothing is lost, doubled or held by nobody.

   One day of one seed in the suite. A longer look, by hand:
     mise exec -- clojure -J-Drough.days=5 -J-Drough.seeds=1,2,3,4,5,6 -M:test -n sim.rough-day-test"
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.pathgrid    :as pathgrid]
   [sim.reservation :as reservation]
   [sim.rough-day   :as rough-day]
   [sim.schedule    :as schedule]
   [sim.simulation  :as simulation]))

;; --- what has to hold ---------------------------------------------------------------

(def ^:private with-full-hands
  "The jobs for which something is carried, with the phases in which it is not in hand yet."
  {:eat     #{:go-to-food}    :haul   #{:go-to-item} :deliver #{:go-to-item}   :refuel #{:go-to-item :go-to-fuel}
   :feed    #{:go-to-food}    :rescue #{:go-to-patient} :depart #{:go-to-friend}})

(defn- twice "Those of `xs` that are there more than once." [xs]
  (keep (fn [[x n]] (when (< 1 (long n)) x)) (frequencies xs)))

(defn broken
  "What does not hold in `world`, which was `was` a tick ago, each as [rule who ...]."
  [was {:keys [entities] :as world}]
  (let [pawns (entity/pawns world)
        ;; who falls down late in a tick lies down in the next
        down? (fn [p] (and (health/downed? p) (some-> (entity/entity was (:id p)) health/downed?)))
        items (entity/items world)
        held  (fn [x] (get entities (:carrying x)))]
    (concat
     (for [i items :when (= (nil? (:pos i)) (nil? (:carried-by i)))] [:nowhere-or-in-two-places i])
     (for [c (twice (keep :pos items))] [:two-stacks-on-one-cell c])
     (for [i items :let [n (:count i 1)] :when (not (<= 1 n (:stack-limit (defs/thing (:def i)) 1)))] [:no-such-stack i])
     (for [x (concat pawns items) :let [by (:carried-by x)] :when (and by (not= (:id x) (:carrying (get entities by))))] [:carried-by-nobody x])
     (for [p pawns :when (and (:carrying p) (not= (:id p) (:carried-by (held p))))] [:carries-what-is-not-there p])
     (for [c (twice (keep :carrying pawns))] [:carried-by-two c])
     ;; or nobody will ever put it down
     (for [{{:keys [type phase]} :job :as p} pawns
           :when (and (:carrying p) (let [not-yet (with-full-hands type)] (or (nil? not-yet) (not-yet phase))))]
       [:holds-what-its-job-does-not-know (:id p) type phase (:def (held p))])
     (for [p pawns :when (and (:move p) (not= (:to (:move p)) (:pos p)))] [:walks-elsewhere p])
     (for [p pawns :when (and (or (:carried-by p) (down? p)) (not (contains? #{nil :downed :sleep} (:type (:job p)))))] [:busy-though-down p])
     (for [p pawns :when (health/dead? p)] [:dead-and-about p])
     (for [p pawns, [need v] (:needs p) :when (not (<= 0.0 v 1.0))] [:no-such-need (:id p) need v])
     ;; it may have burned down while they were up; no id is given twice, so nothing else can be taken for it
     (for [p pawns :let [bed (get entities (:own-bed p))] :when (and bed (not= :bed (:def bed)))] [:own-bed-is-none p])
     (for [p pawns :let [party (get-in p [:travel :party])] :when (and party (not (get-in world [:travelers :parties party])))] [:party-is-gone p])
     (for [b (get-in world [:social :brawls]), id (:who b) :when (not (get entities id))] [:brawls-with-nobody id])
     (for [[cell size] (:fires world) :when (not (<= 0.1 size 1.75))] [:no-such-fire cell size]))))

(defn- full [index] (into {} (remove (comp empty? val)) index))

(defn broken-deep
  "What does not hold of what is dear to ask."
  [world]
  (let [again (entity/reindex-kinds world)
        open  (pathgrid/for-world world)
        given (for [p (entity/pawns world) :when (not (job/done? (:job p))) t (reservation/reserved-targets (:job p))] [t p])]
    (concat
     (for [k [:kinds :item-cells] :when (not= (full (k world)) (full (k again)))] [:index-is-off k])
     (when (not= (:schedule world) (:schedule (schedule/reindex world))) [[:index-is-off :schedule]])
     (when (<= (:next-entity-id world) (entity/max-entity-id world)) [[:ids-come-again]])
     (for [{[x y] :pos :as p} (entity/pawns world) :when (not (or (:carried-by p) (pathgrid/passable? open x y)))] [:stands-in-a-wall p])
     (for [c (twice (mapcat entity/footprint (entity/buildings world)))] [:two-buildings-on-one-cell c])
     (for [[t ps] (group-by first given) :when (and (next ps) (not-any? #(= :forced (:priority (:job (second %)))) ps))]
       [:claimed-by-two t (map #(:id (second %)) ps)]))))

(defn- faults
  "The first of each kind of fault in `ticks` of a rough day, {rule [clock fault]}, and the world as
   it is then, under :world."
  [seed ticks]
  (loop [w (rough-day/camp seed), n 0, found {}]
    (if (= n (long ticks))
      (assoc found :world w)
      (let [was w, w (simulation/tick (rough-day/befall w seed))]
        (recur w (inc n)
               (reduce (fn [found [rule :as fault]] (cond-> found (not (found rule)) (assoc rule [(:clock w) fault])))
                       found (concat (broken was w) (when (zero? (rem n 50)) (broken-deep w)))))))))

;; --- the day ------------------------------------------------------------------------

(def ^:private days  (some-> (System/getProperty "rough.days") parse-long))
(def ^:private seeds (map parse-long (str/split (System/getProperty "rough.seeds" "3") #",")))

(deftest nothing-is-lost-on-a-rough-day
  (rough-day/fresh-content!)
  (doseq [seed seeds]
    (let [{:keys [world] :as found} (faults seed (if days (* 30000 days) 8000))]
      (is (= {} (dissoc found :world)) (str "seed " seed ": {rule [clock what]}, the first of each"))
      (when days (println "seed" seed "clock" (:clock world) "people" (count (entity/colonists world)) "faults" (keys (dissoc found :world)))))))
