(ns sim.detail
  "What there is to say about one person, for the pane of whoever is selected
   (sim.ui.colonist-pane). PURE. Each TAB is a (world, pawn) -> [row ...], a ROW being one of

     {:type :text   :items [s ...]}      running text; an item is a string or {:s :bold? true}
     {:type :header :s s :tone t}        a heading
     {:type :note   :s s}                something that matters less
     {:type :bar    :label s :frac f}    how much of something, 0 to 1
     {:type :line   :label s :value s}   something at the left, its value at the right
     {:type :skill  :label s :value n :passion 0..2}   these stand in two columns

   A :line, :bar or :header can have a :tone, :good, :warn or :bad, and a :line or :bar can have
   :explain {:title s :lines [s ...]}, where words [lead on](like-this), see topics.edn.

   Tabs are plugged in at the point :detail-tab, so a system brings its own. A tab may say whom
   it is for (:shown?): what a stranger feels is not ours to know."
  (:require
   [clojure.string :as str]
   [sim.calendar :as calendar]
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.health :as health]
   [sim.mental :as mental]
   [sim.mood   :as mood]
   [sim.plug   :as plug]
   [sim.text   :as text]))

(set! *warn-on-reflection* true)

(defn- points
  "A share as the player reads it, of a hundred."
  ^long [x]
  (Math/round (* 100.0 (double x))))

;; --- skills ---------------------------------------------------------------

(defn who-they-are
  "Age, trades and temper in one line of text, as items."
  [pawn]
  (let [person (case (:gender pawn) :female "Woman" :male "Man" "Somebody")
        title  (fn [when] (:title (defs/backstory (get-in pawn [:backstory when]))))
        trades (remove nil? [(title :childhood) (title :adulthood)])
        traits (sort (keep #(:label (defs/trait %)) (:traits pawn)))
        lower  #(str (str/lower-case (subs % 0 1)) (subs % 1))]
    (cond-> []
      (:age pawn)       (conj {:s (str person ", " (:age pawn) ".") :bold? true})
      (entity/side pawn) (conj (str " " (entity/side pawn) "."))
      (seq trades)      (conj (str " " (first trades) (when-let [t (second trades)] (str ", then " (lower t))) "."))
      (seq traits)      (conj (str " " (str/join ". " traits) ".")))))

(defn skill-rows
  "Who they are, and what they can do, the best of it first."
  [_world pawn]
  (into [{:type :text :items (or (seq (who-they-are pawn)) [(str (:name pawn))])}]
        (for [[id {:keys [level passion]}] (sort-by (fn [[id s]] [(- (long (:level s 0))) (:label (defs/skill id) (name id))])
                                                    (:skills pawn))]
          {:type :skill :label (:label (defs/skill id) (name id)) :value (long (or level 0))
           :passion (case passion :major 2 :minor 1 0)})))

;; --- mood -----------------------------------------------------------------

(defn- reason-row
  "A reason for somebody's mood, one of sim.mood/reasons."
  [{:keys [label offset left says]}]
  (let [n (points offset)]
    {:type :line :label label :value (text/signed n) :tone (if (neg? n) :bad :good)
     :explain {:title label
               :lines (cond-> [(str (if (neg? n) "Costs " "Gives ") (Math/abs n) " mood"
                                    (when left (str ", for " (calendar/span left) " more")) ".")]
                        says (conj says))}}))

(defn mood-rows
  "How they feel, where that is going, and all it is made of, the worst first."
  [world pawn]
  (let [now      (points (mood/mood world pawn))
        goal     (points (mood/target world pawn))
        breaking (mental/break-label pawn)]
    (vec
     (concat
      (when breaking [{:type :header :s breaking :tone :warn}])
      [{:type :text :items [{:s (str "Mood " now) :bold? true}
                            (cond (< now goal) (str ", rising to " goal)
                                  (> now goal) (str ", falling to " goal)
                                  :else        ", steady")]}]
      (map reason-row (remove #(zero? (points (:offset %))) (mood/reasons world pawn)))
      [{:type :note :s (str "May break down below " (points (mental/break-line pawn)))}]))))

;; --- health ---------------------------------------------------------------

(def ^:private capacity-order
  "Capacities shown, in display order."
  [[:consciousness "Consciousness"] [:moving "Moving"]
   [:manipulation "Manipulation"] [:sight "Sight"]])

(defn- wound-row
  "'Cut, left leg' and how bad it is. A part that is gone reads 'Missing left leg'."
  [{:keys [def part severity tended?] :as hediff}]
  (let [label (:label (defs/hediff def) (name def))
        part  (str/lower-case (:label (get-in (defs/body :humanlike) [:parts part]) (name part)))
        open? (health/needs-tending? {:health [hediff]})
        gone? (health/missing? hediff)
        title (if gone? (str label " " part) (str label ", " part))]
    {:type  :line
     :label title
     :value (cond open? "no bandage" tended? "bandaged" gone? "healed over" :else "healing")
     :tone  (when open? :warn)
     :explain {:title title
               :lines (cond-> []
                        (not gone?) (conj (str (long (Math/ceil (double severity))) " points, which have to heal."))
                        true        (conj (cond open?   "It wants [treatment](treatment)."
                                                gone?   "It will not grow back."
                                                tended? "Bandaged wounds close faster, most of all in a [free bed](free-bed)."
                                                :else   "It closes by itself.")))}}))

(defn health-rows
  "What the body can do, blood, pain and hunger, then every wound."
  [_world pawn]
  (if-not (health/impaired? pawn)
    [{:type :text :items ["No injuries."]}]
    (let [bad (fn [label x] {:type :bar :label label :frac x :tone :warn})
          pain (health/pain pawn)]
      (vec
       (concat
        (when (health/downed? pawn) [{:type :header :s "Unable to get up" :tone :bad}])
        (map wound-row (:health pawn))
        (when (pos? pain) [(bad "Pain" pain)])
        (for [{:keys [id label severity]} (health/ailments pawn)]
          (let [{:keys [says] :as def} (defs/hediff id)
                title (str (if (= :malnutrition id) "Hunger" (:label def)) ", " (str/lower-case label))]
            (cond-> (bad title severity)
              says (assoc :explain {:title title :lines [says]}))))
        (for [[label x] (cons ["Blood" (health/blood pawn)]
                              (map (fn [[tag label]] [label (health/capacity pawn tag)]) capacity-order))]
          {:type :bar :label label :frac x}))))))

;; --- the tabs -------------------------------------------------------------

(defn gear-rows
  "Nothing yet: there is no gear."
  [_world _pawn]
  [{:type :text :items ["Unarmed, no apparel."]}])

(plug/add-all! :detail-tab
  [{:id :skills :label "Skills" :rows skill-rows}
   {:id :mood   :label "Mood"   :rows mood-rows :shown? (fn [_world pawn] (entity/ours? pawn))}
   {:id :health :label "Health" :rows health-rows}
   {:id :gear   :label "Gear"   :rows gear-rows :order 2000}])

(defn tabs
  "The tabs that `pawn` has, left to right, each {:id :label :rows (world pawn)->rows}."
  [world pawn]
  (filterv (fn [{:keys [shown?]}] (or (nil? shown?) (shown? world pawn)))
           (plug/entries :detail-tab)))

(defn tab
  "The tab to show of `pawn` when `tab-id` is wanted: the first one if they have no such tab,
   so the pane always has content."
  [world pawn tab-id]
  (let [have (tabs world pawn)]
    (or (first (filter #(= tab-id (:id %)) have)) (first have))))

(defn rows
  "The rows of `pawn`'s tab `tab-id`, see `tab`."
  [world pawn tab-id]
  ((:rows (tab world pawn tab-id)) world pawn))
