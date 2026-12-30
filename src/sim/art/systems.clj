(ns sim.art.systems
  "The pictures of the parts of the game that lie in `builtin`. Those of the core are in sim.art.forge."
  (:require
   [sim.mod-folder :as mod-folder]
   [sim.systems]))

(mod-folder/load-own-pictures!)
