(ns sim.ui.systems
  "Everything of the interface, one line for every file that plugs in panes, layers, tools or
   buttons of the bottom bar. See sim.plug."
  (:require
   [sim.plug]
   ;; one to a line, with nothing else on it: git then merges two new ones by itself
   [sim.render.layers.speech]
   [sim.render.layers.torch]
   [sim.render.layers.trails]
   [sim.render.layers.dirt]
   [sim.render.layers.traffic]
   [sim.render.layers.heat]
   [sim.render.layers.fire]
   [sim.render.layers.snow]
   [sim.render.layers.sky]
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
   [sim.ui.crash-notice]
   [sim.ui.letter-pane]
   [sim.ui.size-pane]
   [sim.ui.terms-pane]
   ))
