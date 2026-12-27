(ns sim.people
  "The people there are, as a table to read: what each is doing and how they are. PURE.

   Which of them it shows is a TAB (everyone, the unwell, the idle, strangers), and one can go by
   any column. No tab can hide a danger: that is told by sim.alerts, whatever is shown here."
  (:require
   [clojure.string :as str]
   [sim.alerts :as alerts]
   [sim.defs   :as defs]
   [sim.doing  :as doing]
   [sim.entity :as entity]
   [sim.gloom  :as gloom]
   [sim.health :as health]
   [sim.mental :as mental]
   [sim.mood   :as mood]))

(set! *warn-on-reflection* true)

(defn first-name
  "What everybody calls `pawn`."
  ^String [pawn]
  (first (str/split (str (:name pawn "Somebody")) #" ")))

(defn- percent ^long [x] (Math/round (* 100.0 (double x))))

(defn tone
  "Is it bad that `pawn`'s `what`, :mood, :food or :rest, is as it is? :bad, :warn, or nil when
   that is fine."
  [world pawn what]
  (let [feels? #(mood/feels? world pawn %)]
    (case what
      :mood (cond (#{:extreme :major} (mental/break-risk world pawn))          :bad
                  (or (:mental-state pawn) (mental/break-risk world pawn))     :warn)
      :food (cond (feels? :starving) :bad, (feels? :ravenous) :warn)
      :rest (when (feels? :exhausted) :warn))))

(defn level
  "How much `pawn` has of `what`, :mood, :food or :rest, from 0 to 1."
  ^double [world pawn what]
  (double (if (= :mood what) (mood/mood world pawn) (get-in pawn [:needs what] 1.0))))

(defn- healthy
  "The state of their body in a word or two, {:s :tone :rank}, the worst of it."
  [pawn]
  (cond
    (health/bleeding-out? pawn)      {:s "Bleeding to death" :tone :bad :rank 0}
    (health/downed? pawn)            {:s "Down" :tone :bad :rank 1}
    (health/malnutrition-effects pawn) {:s "Malnourished" :tone :bad :rank 2}
    (seq (health/ailments pawn))     {:s (:label (defs/hediff (:id (first (health/ailments pawn))))) :tone :warn :rank 2.5}
    (health/needs-tending? pawn)     {:s "Hurt" :tone :warn :rank 3}
    (health/wounded? pawn)           {:s "Healing" :rank 4}
    (or (< (health/blood pawn) 1.0)
        (pos? (health/malnutrition pawn))
        (:conditions pawn))          {:s "Recovering" :rank 5}
    (health/impaired? pawn)          {:s "Lasting injury" :rank 6}
    :else                            {:s "Well" :rank 7}))

(defn- best-at
  "[label level] of their best skill, or nil."
  [pawn]
  (when-let [[id {:keys [level]}] (first (sort-by (fn [[id s]] [(- (long (:level s 0))) id]) (:skills pawn)))]
    [(:label (defs/skill id)) (long (or level 0))]))

(defn row
  "What the table says of `pawn`. How a stranger feels is not ours to know."
  [world pawn]
  (let [ours? (entity/ours? pawn)
        need  (fn [what] (when ours? {:n (percent (level world pawn what)) :tone (tone world pawn what)}))
        [skill lv] (best-at pawn)]
    {:id     (:id pawn)
     :pawn   pawn
     :name   (str (:name pawn))
     :doing  (doing/says world pawn)
     :mood   (need :mood)
     :food   (need :food)
     :rest   (need :rest)
     :health (healthy pawn)
     :best   (if ours? (if skill (str skill " " lv) "") (str (entity/side pawn)))
     :level  (or lv 0)}))

(defn- unwell? [world pawn]
  (let [t (:id (alerts/trouble world pawn))]
    (or (and t (not= :idle t)) (< (long (:rank (healthy pawn))) 6))))

(defn- strangers [world]
  (remove #(or (entity/ours? %) (health/dead? %) (gloom/out-of-sight? world %)) (entity/pawns world)))

(defn- ours [world] (remove health/dead? (entity/colonists world)))

(def ^:private tabs
  [{:id :everyone  :label "Everyone"  :who ours}
   {:id :unwell    :label "Unwell"    :who (fn [w] (filter #(unwell? w %) (ours w)))}
   {:id :idle      :label "Idle"      :who (fn [w] (filter #(alerts/idle? w %) (ours w)))}
   {:id :travelers :label "Travelers" :who strangers}])

(defn tabs-of
  "The tabs, {:id :label :count}."
  [world]
  (mapv (fn [{:keys [who] :as t}] (-> (dissoc t :who) (assoc :count (count (who world))))) tabs))

(def ^:private by
  "What each column is sorted by, the first on top being what one looks for: the worst off, the
   best at something."
  {:name   :name
   :doing  :doing
   :mood   #(:n (:mood %) 101)
   :food   #(:n (:food %) 101)
   :rest   #(:n (:rest %) 101)
   :health #(:rank (:health %))
   :best   #(- (long (:level %)))})

(defn table
  "The rows of `tab`, sorted by the column `sort`, the other way round if `up?`."
  [world {:keys [tab sort up?]}]
  (let [who  (or (some #(when (= tab (:id %)) (:who %)) tabs) ours)
        rows (sort-by (juxt (by sort :id) :id) (map #(row world %) (who world)))]
    (vec (if up? (reverse rows) rows))))
