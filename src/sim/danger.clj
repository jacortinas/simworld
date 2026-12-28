(ns sim.danger
  "How bad a danger is. PURE.

   Which incidents are dangers their defs say (incidents.edn): :danger :great can cost a life,
   :danger :lesser costs work or goods. Everything else that happens is no danger and has no size.

   The SIZE of a danger is a factor, 1 being the ordinary one. It is what the difficulty makes of all
   threats, times what the storyteller makes of this one; so a danger to come, raiders or beasts, has
   its number here as well. What a size comes to is content: under :by-size an incident has a curve
   for each thing about it that can be more or less, and by-size reads it."
  (:require
   [sim.curve :as curve]
   [sim.defs  :as defs]
   [sim.terms :as terms]))

(set! *warn-on-reflection* true)

(defn grade
  ":great or :lesser, or nil if incident `id` is no danger."
  [id]
  (:danger (defs/incident id)))

(defn size
  "The size incident `id` has when it comes in `world`, `times` what the difficulty says."
  ^double [world id times]
  (if (grade id)
    (* (double times) (double (terms/value world :threats)))
    1.0))

(defn by-size
  "By how much `what`, a thing about incident `id` that can be more or less, is multiplied when it
   comes in `size`; 1 if its def does not say."
  ^double [id what size]
  (if-let [points (get-in (defs/incident id) [:by-size what])]
    (curve/at points size)
    1.0))
