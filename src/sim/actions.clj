(ns sim.actions
  "What can be done with those who are chosen: the row of buttons beside the pane (sim.ui.action-row). PURE.

   An action is an entry at the point :action, and says for which entity it makes sense and why it cannot
   be done. This file merges the entries for all the chosen: one button for each that is for at least one
   of them, and it acts on those who can.

   The core's own are at the bottom. A system adds its own in its own file, as draft.draft does."
  (:require
   [sim.choosing :as choosing]
   [sim.entity   :as entity]
   [sim.flora    :as flora]
   [sim.job      :as job]
   [sim.orders   :as orders]
   [sim.plug     :as plug]
   [sim.think    :as think]))

(set! *warn-on-reflection* true)

(defn- button
  "The button of `entry` for the entities `es`, or nil if it is for none of them:
     :id :sign :label :key :tip  as in the entry
     :ids                        those it acts on
     :cannot                     why nobody can, in words
     :on?                        it is switched on for all of them"
  [world es {:keys [on? cannot] :as entry}]
  (when-let [its (seq (filter #((:for entry) world %) es))]
    (let [can (if cannot (remove #(cannot world %) its) its)]
      (cond-> (assoc (select-keys entry [:id :sign :label :key :tip]) :ids (mapv :id can))
        (empty? can)                               (assoc :cannot (cannot world (first its)))
        (and on? (seq can) (every? #(on? world %) can)) (assoc :on? true)))))

(defn row
  "The buttons for the chosen `ids`, in order."
  [world ids]
  (if-let [es (seq (choosing/entities world ids))]
    (into [] (keep #(button world es %)) (plug/entries :action))
    []))

(defn for-key
  "The button of the `row` with key `k`, or nil."
  [row k]
  (first (filter #(= k (:key %)) row)))

(defn questions
  "What the player has to be asked before action `id` is done with some of the `ids`, {id words}: what the :ask
   of the entry, (ask world entity), has to say of them."
  [world id ids]
  (let [{:keys [ask] :as entry} (plug/entry :action id)]
    (into {} (for [e     (when ask (choosing/entities world (:ids (button world (choosing/entities world ids) entry))))
                   :let  [words (ask world e)]
                   :when words]
               [(:id e) words]))))

(defn act
  "World after a press on the button of action `id` for the chosen `ids`. What is switched on for all of
   them is switched off. Those there are `questions` about are left out, unless the player is `sure?`."
  [world id ids & [{:keys [sure?]}]]
  (let [{:keys [off] :as entry} (plug/entry :action id)
        asked                   (if sure? {} (questions world id ids))
        {:keys [ids on?]}       (some->> entry (button world (choosing/entities world (remove asked ids))))]
    (cond (empty? ids)  world
          (and on? off) (off world ids)
          :else         ((:do entry) world ids))))

(defn target
  "What the camera is to be taken to by action `id`, an entity id, or nil."
  [world id ids]
  (when-let [look (:look (plug/entry :action id))]
    (look world ids)))

(defn each
  "The :do of an action that does (f world entity) for one after the other."
  [f]
  (fn [world ids]
    (reduce (fn [w id] (if-let [e (entity/entity w id)] (f w e) w)) world ids)))

;; --- people -------------------------------------------------------------------

(defn one-of-ours?
  "Is `e` one of our people? For the :for of an action."
  [_ e]
  (= :ours (choosing/kind-of e)))

(def ^:const ^:private breath "Ticks somebody stands about after they were told to stop." 125)

(defn stop
  "World in which `pawn` has let go of their job and of what they carried for it."
  [world {:keys [id]}]
  (job/interrupt world id {:strolled? false :idle-until (+ (long (:clock world 0)) (long breath))}))

(defn- idle? [{:keys [job]}] (or (nil? job) (:idle? job) (job/done? job)))

(defn refuses
  "Why `pawn` takes no orders, or nil."
  [world pawn]
  (when-not (think/obeys? world pawn)
    "In no state to take orders."))

;; --- things -------------------------------------------------------------------

(def ^:private ordered "That is ordered already.")

(defn- plant-action [order]
  {:for    (fn [_ e] (and (= :tree (:kind e)) (= order (flora/order e))))
   :cannot (fn [_ e] (cond (:chop? e)              ordered
                           (not (flora/ripe? e)) "Too young to give anything."))
   :do     (each #(orders/plant %1 %2 true))})

(defn- built? [e] (and (= :building (:kind e)) (not (entity/blueprint? e))))

(plug/add-all! :action
  [{:id :stop :sign :stop :label "Stop" :key "X" :order 20
    :tip    "Let go of the job, and put down what is carried for it."
    :for    one-of-ours?
    :cannot (fn [w e] (or (refuses w e) (when (idle? e) "Nothing to stop.")))
    :do     (each stop)}
   {:id :look :sign :look :label "Look" :key "L" :order 30
    :tip  "Take the camera there."
    :for  one-of-ours?
    :do   (fn [world _] world)
    :look (fn [_ ids] (first ids))}
   (merge (plant-action :chop) {:id :chop :sign :plants :label "Chop" :key "C" :order 40 :tip "Have it felled."})
   (merge (plant-action :harvest) {:id :harvest :sign :grow :label "Harvest" :key "H" :order 50 :tip "Have it picked, once."})
   {:id :open :sign :open :label "Open" :key "O" :order 60
    :tip    "Have it opened, whatever is in it."
    :for    (fn [_ e] (and (= :building (:kind e)) (entity/sealed? e)))
    :cannot (fn [_ e] (when (:open? e) ordered))
    :do     (each #(orders/open-up %1 %2 true))}
   {:id :take-down :sign :take-down :label "Take down" :key "X" :order 70
    :tip    "Have it taken apart. Half of the material is left."
    :for    (fn [_ e] (built? e))
    :cannot (fn [_ e] (when (:deconstruct? e) ordered))
    :ask    orders/warning
    :do     (each orders/take-down)}
   {:id :cancel :sign :close :label "Cancel" :key "Z" :order 80
    :tip "Call the order off. A plan is given up, and what was brought there stays."
    :for (fn [_ e] (orders/ordered? e))
    :do  (each orders/call-off)}])
