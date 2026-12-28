(ns sim.fungus
  "The field in the dark: a crop that wants a fungal floor (sim.groundwork) and no light. It is sown,
   grows and is harvested by the rules of all crops (sim.farming, sim.flora), which ask the content
   what it needs."
  (:require
   [sim.defs :as defs]))

(set! *warn-on-reflection* true)

(defs/add-content! "defs/fungus.edn")
