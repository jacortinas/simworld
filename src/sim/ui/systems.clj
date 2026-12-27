(ns sim.ui.systems
  "What the systems of the game draw: one line for every file that plugs in layers, tools or
   tabs of the bottom bar. See sim.plug."
  (:require
   [sim.plug]
   ;; one to a line, with nothing else on it: git then merges two new ones by itself
   [sim.render.layers.speech]
   [sim.render.layers.torch]
   [sim.render.layers.trails]
   [sim.render.layers.dirt]
   [sim.render.layers.traffic]
   ))
