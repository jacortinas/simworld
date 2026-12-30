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
   [sim.mood   :as mood]
   [sim.plug   :as plug]))

(set! *warn-on-reflection* true)

(defn first-name
  "What everybody calls `pawn`."
  ^String [pawn]
  (first (str/split (str (:name pawn "Somebody")) #" ")))

(defn- percent ^long [x] (Math/round (* 100.0 (double x))))

(plug/add-all! :need-bar
  [{:id    :mood :label "Mood" :level mood/mood :mark mental/break-line
    :tone  (fn [world pawn]
             (let [risk (mental/break-risk world pawn)]
               (cond (#{:extreme :major} risk)      :bad
                     (or (:mental-state pawn) risk) :warn)))}
   {:id    :food :label "Food" :level (fn [_ pawn] (get-in pawn [:needs :food] 1.0))
    :tone  (fn [world pawn]
             (cond (mood/feels? world pawn :starving) :bad
                   (mood/feels? world pawn :ravenous) :warn))}
   {:id    :rest :label "Rest" :level (fn [_ pawn] (get-in pawn [:needs :rest] 1.0))
    :tone  (fn [world pawn] (when (mood/feels? world pawn :exhausted) :warn))}])

(defn bars
  "What is shown of `pawn` at any time, the entries of :need-bar: how strangers feel is not ours to know."
  [pawn]
  (when (entity/ours? pawn) (plug/entries :need-bar)))

(defn tone
  "Is it bad that `pawn` has as much as they have of `what`, the id of a :need-bar? :bad, :warn, or nil
   when that is fine."
  [world pawn what]
  (when-let [f (:tone (plug/entry :need-bar what))] (f world pawn)))

(defn level
  "How much `pawn` has of `what`, the id of a :need-bar, from 0 to 1."
  ^double [world pawn what]
  (double ((:level (plug/entry :need-bar what)) world pawn)))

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
        [skill lv] (best-at pawn)]
    {:id     (:id pawn)
     :pawn   pawn
     :name   (str (:name pawn))
     :doing  (doing/says world pawn)
     :needs  (into {} (for [{:keys [id]} (bars pawn)] [id {:n (percent (level world pawn id)) :tone (tone world pawn id)}]))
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
   best at something. Any other is a need, and who has the least of it comes first."
  {:name   :name
   :doing  :doing
   :health #(:rank (:health %))
   :best   #(- (long (:level %)))})

(defn table
  "The rows of `tab`, sorted by the column `sort`, the other way round if `up?`."
  [world {:keys [tab sort up?]}]
  (let [who  (or (some #(when (= tab (:id %)) (:who %)) tabs) ours)
        rows (sort-by (juxt (by sort #(get-in % [:needs sort :n] 101)) :id) (map #(row world %) (who world)))]
    (vec (if up? (reverse rows) rows))))
