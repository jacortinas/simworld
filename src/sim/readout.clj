(ns sim.readout
  "Pure resource-readout content: (world) -> per-category item tallies, the
   colony's holdings at a glance (RimWorld's top-left readout).

   The sim.alerts discipline one more time: all the thinking lives here,
   headless-tested; sim.ui.resource-readout is the dumb GL interpreter. The
   grouping axis is the item's :def (so a wood stack and a lone wood log tally
   together), and the category each def files under is CONTENT (:category on
   the thing def, a use-time read like :cost), so a modded item lands in the
   readout without any code change here.

   Carried items count too: a stack in a pawn's arms is still colony property,
   it just happens to be moving. (Contrast sim.alerts/food-stock, which
   deliberately skips carried food because a meal being carried is about to
   stop existing.)

   Cost is one O(items) pass per call. The readout is drawn per frame; if item
   counts ever reach the thousands this memoizes on (:kinds :item) identity the
   way sim.pathgrid memoizes on grid identity. Not before."
  (:require
   [clojure.string :as str]
   [sim.defs       :as defs]
   [sim.entity     :as entity]))

(set! *warn-on-reflection* true)

(def category-order
  "Display order of readout categories, most player-relevant first. A category
   absent here (new content) sorts after these, alphabetically."
  [:food :resources :misc])

(defn- category-rank
  ^long [c]
  (let [i (.indexOf ^java.util.List category-order c)]
    (if (neg? i) (count category-order) i)))

(defn- row
  "One readout row for item type `def-id` totalling `n` units."
  [def-id n]
  (let [d (defs/thing def-id)]
    {:def      def-id
     :graphic  (:graphic d)
     :label    (str/capitalize (name def-id))
     :count    n
     :category (:category d :misc)}))

(defn counts
  "Per-category tallies of every item in `world`:
     [{:category :food :label \"Food\" :total 12 :rows [row ...]} ...]
   Categories in category-order; rows within a category ascending by :def
   (deterministic, nothing depends on map iteration order). [] for a colony
   that owns nothing: quiet by default, like the alert stack."
  [world]
  (let [by-def (reduce (fn [acc item]
                         (if-let [d (:def item)]
                           (update acc d (fnil + 0) (long (:count item 1)))
                           acc))
                       {}
                       (entity/items world))
        rows   (map (fn [[def-id n]] (row def-id n)) (sort by-def))]
    (->> (group-by :category rows)
         (sort-by (fn [[c _]] [(category-rank c) c]))
         (mapv (fn [[c rs]]
                 {:category c
                  :label    (str/capitalize (name c))
                  :total    (reduce + 0 (map :count rs))
                  :rows     (vec rs)})))))

(defn rows-model
  "Flatten `groups` (the counts result) into draw rows, honoring the set of
   `collapsed` category ids: every category yields a :category header row (a
   collapsed one folds its total into the label), an open one yields its :item
   rows beneath. This is the exact top-down row list the widget draws and
   hit-tests, which is why it lives on the pure side."
  [groups collapsed]
  (into []
        (mapcat (fn [{:keys [category label total rows]}]
                  (let [closed? (contains? (or collapsed #{}) category)]
                    (cons {:type     :category
                           :category category
                           :label    (str (if closed? "+ " "- ") label
                                          (when closed? (str "  " total)))}
                          (when-not closed?
                            (map #(assoc % :type :item) rows))))))
        groups))
