(ns sim.choosing
  "What a click or a box takes. PURE.

   There are five KINDS of what one can choose, and what is chosen is always of one kind:
     :ours :others :goods :buildings :plants
   So whoever shows the chosen, or does something with them, never has a mixture before them. With Shift
   one adds more of the kind that is chosen; what is of another is passed over.

   What is chosen is kept as a vector of ids in sim.ui-state; the first one leads."
  (:require
   [sim.entity :as entity]))

(set! *warn-on-reflection* true)

(def kinds "The best first." [:ours :others :goods :buildings :plants])

(defn kind-of
  "Which of the kinds entity `e` is, or nil."
  [e]
  (case (:kind e)
    :pawn     (if (entity/ours? e) :ours :others)
    :item     :goods
    :building :buildings
    :tree     :plants
    nil))

(defn entities
  "The entities of `ids` that there still are, in that order."
  [world ids]
  (into [] (keep #(entity/entity world %)) ids))

(defn kind
  "The kind of what is chosen, `ids`, or nil."
  [world ids]
  (some-> (first (entities world ids)) kind-of))

(defn toggled
  "`ids` after a click with Shift on what lies under the mouse, `there`, the topmost first: the first of the
   kind that is chosen comes to them, or goes if it is one of them."
  [world ids there]
  (let [k (kind world ids)]
    (if-let [{:keys [id]} (first (if k (filter #(= k (kind-of %)) there) there))]
      (if (some #{id} ids) (filterv #(not= id %) ids) (conj (vec ids) id))
      ids)))
