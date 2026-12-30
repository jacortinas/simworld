(ns breakdowns.told
  "What the player is told of who breaks down, and who may soon: on the bar of the colonists, in the list at the right, in the
   pane of a colonist."
  (:require
   [breakdowns.breakdowns :as breakdowns]
   [clojure.string        :as str]
   [sim.health            :as health]
   [sim.plug              :as plug]))

(set! *warn-on-reflection* true)

(plug/add! :doing {:id :mental-break :says (fn [_ pawn _] (or (breakdowns/break-label pawn) "Not themselves"))})

;; --- what is wrong with one of them ----------------------------------------

(plug/add! :trouble {:id :breaking :order 50 :severity :warn :sign :mood :tab :mood :says "has broken down"
                     :when (fn [_w p] (some? (breakdowns/break-label p)))})
(plug/add! :trouble {:id :close-to-breaking :order 60 :severity :warn :sign :mood :tab :mood :says "may break down"
                     :when (fn [w p] (some? (breakdowns/break-risk w p)))})

;; --- the alerts ------------------------------------------------------------

(defn- first-name ^String [pawn] (first (str/split (str (:name pawn "Somebody")) #" ")))

(defn- about
  "One alert about all of `pawns`, or nil if that is nobody: labelled (one name) if it is about one, else (many how-many)."
  [pawns one many]
  (when-let [ids (seq (sort (map :id pawns)))]
    {:count (count ids) :pawn-id (first ids) :pawn-ids (vec ids)
     :label (if (next ids) (many (count ids)) (one (first-name (first pawns))))}))

(defn- living [pawns] (remove health/dead? pawns))

(defn break-alert
  "Mental breaks in progress."
  [_world pawns]
  (let [broken (filter breakdowns/break-label (living pawns))
        a      (about broken
                      #(str % ": " (str/lower-case (breakdowns/break-label (first broken))))
                      #(str % " have broken down"))]
    (cond-> a
      (= 1 (:count a)) (assoc :shorter [(str (first-name (first broken)) " broke down")]))))

(defn- by-break-risk
  "{:extreme [pawn ...] :major [...] :minor [...]}: the living whose mood is under their line."
  [world pawns]
  (dissoc (group-by #(breakdowns/break-risk world %) (living pawns)) nil))

(defn major-break-risk-alert
  "Somebody's mood is far under their line: a breakdown is a matter of hours. The label says how deep the worst of them is."
  [world pawns]
  (let [{:keys [extreme major]} (by-break-risk world pawns)
        how (if extreme "about to break" "close to breaking")]
    (about (concat extreme major) #(str % " is " how) #(str % " are " how))))

(defn minor-break-risk-alert
  "Somebody's mood is under their line. Quiet while the worse alert is up."
  [world pawns]
  (let [{:keys [extreme major minor]} (by-break-risk world pawns)]
    (when-not (or extreme major)
      (about minor #(str % " is unhappy") #(str % " are unhappy")))))

(plug/add! :alert {:id :break-risk-major :order 50 :severity :critical :sign :mood :tab :mood :detect major-break-risk-alert
                   :says "A matter of hours until they [break down](breaking). Their pane says what weighs on them."})
(plug/add! :alert {:id :mental-break :order 70 :severity :warn :sign :mood :tab :mood :detect break-alert
                   :says "They do as they like for most of a day, and take no orders. It passes, and they feel better for it."})
(plug/add! :alert {:id :break-risk-minor :order 80 :severity :warn :sign :mood :tab :mood :detect minor-break-risk-alert
                   :says "Low enough that they may [break down](breaking) in the next days."})

;; --- their mood ------------------------------------------------------------

;; The bar of their mood says from where on it is serious.
(plug/wrap! :need-bar :mood
  {:id   :breakdowns/line
   :mark (fn [_before pawn] (breakdowns/break-line pawn))
   :tone (fn [before world pawn]
           (let [risk (breakdowns/break-risk world pawn)]
             (cond (#{:extreme :major} risk)      :bad
                   (or (:mental-state pawn) risk) :warn
                   :else                          (before world pawn))))})

(plug/wrap! :detail-tab :mood
  {:id   :breakdowns/line
   :rows (fn [before world pawn]
           (let [breaking (breakdowns/break-label pawn)]
             (vec (concat (when breaking [{:type :header :s breaking :tone :warn}])
                          (before world pawn)
                          [{:type :note :s (str "May break down below " (Math/round (* 100.0 (breakdowns/break-line pawn))))}]))))})
