(ns sim.ui.systems
  "Everything of the interface, one line for every file that plugs in panes, layers, tools or
   buttons of the bottom bar. See sim.plug. What the parts in `builtin` draw comes after it."
  (:require
   [sim.mod-folder :as mod-folder]
   [sim.systems]
   ;; one to a line, with nothing else on it: git then merges two new ones by itself
   [sim.render.layers.heat]
   [sim.render.layers.sky]
   [sim.render.layers.line-up]
   [sim.ui.cell-note]
   [sim.ui.stock-pane]
   [sim.ui.colonist-bar]
   [sim.ui.minimap]
   [sim.ui.overlay-row]
   [sim.ui.side-list]
   [sim.ui.bottom-bar]
   [sim.ui.build-pane]
   [sim.ui.people-pane]
   [sim.ui.work-pane]
   [sim.ui.research-pane]
   [sim.ui.colonist-pane]
   [sim.ui.zone-pane]
   [sim.ui.chosen-pane]
   [sim.ui.action-row]
   [sim.ui.crash-notice]
   [sim.ui.letter-pane]
   [sim.ui.question-pane]
   [sim.ui.size-pane]
   [sim.ui.terms-pane]
   [sim.ui.saves-pane]
   [sim.ui.mods-notice]
   [sim.ui.mods-pane]
   ))

(mod-folder/load-own-screens!)
