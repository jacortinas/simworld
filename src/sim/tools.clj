(ns sim.tools
  "Interaction tools (RimWorld's Designators): each placement MODE is a self-
   contained value, so adding a verb (mine, chop, build a floor) is a new entry
   here, not edits scattered across sim.input's five event handlers.

   A tool is a map keyed by its ui-state :mode. The :drag? flag picks the gesture:
     :drag? false  a CLICK gesture: left-click fires (:on-click tool) [tx ty shift?]
     :drag? true   a RECTANGLE gesture: left-DRAG paints a preview rect, and
                   (:on-commit tool) [start current erase?] fires on release.
   Either way the tool's handlers call sim.command verbs (the world-mutating
   bridge). sim.input owns the raw libGDX events plus the key->mode bindings, and
   dispatches the left-press / drag / commit / cancel through this registry.

   :select (the default selection + order mode) is intentionally NOT a tool: it is
   the base behavior sim.input falls through to when no tool owns the current mode.
   Cursor/preview rendering still lives in the render layers (build-cursor, zones),
   which read ui-state directly; folding the cursor into the tool spec is a natural
   later extension."
  (:require
   [sim.command :as command]))

(set! *warn-on-reflection* true)

(def by-mode
  "ui-state :mode -> tool spec. Add a placement verb by adding ONE entry here
   plus a key->mode binding in sim.input/tool-keys."
  {;; Walls DRAG to paint a line (a click = a 1-cell drag = one wall); each cell is
   ;; its own 1x1 wall blueprint, placed where buildable. SHIFT+drag erases.
   :build
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/deconstruct-span! start current)
                   (command/build-wall-line! start current)))}

   ;; Wood walls DRAG to paint a line, exactly like the stone-wall tool but a wood
   ;; bill (:cost {:wood 5}); each cell is its own 1x1 blueprint. SHIFT+drag erases.
   :build-wood-wall
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/deconstruct-span! start current)
                   (command/build-wood-wall-line! start current)))}

   ;; Doors DRAG to span a gate (a click = a 1-cell drag = a 1x1 door); the drag's
   ;; length becomes the door's footprint (ONE sized entity). SHIFT+drag erases.
   :build-door
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/deconstruct-span! start current)
                   (command/build-door-span! start current)))}

   ;; A campfire is a single-cell CLICK placement (it has no line or span to
   ;; drag): one blueprint per click, wood hauled and built like any structure.
   :build-campfire
   {:drag?    false
    :on-click (fn [tx ty _shift?]
                (command/build-campfire! tx ty))}

   ;; Chop DRAGs a marquee over trees to designate them for felling. SHIFT+drag
   ;; cancels the designation. A pawn with Chop work then fells the marked trees.
   :chop
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/cancel-chop! start current)
                   (command/designate-chop! start current)))}

   ;; Mine DRAGs a marquee over rock to designate cells for mining. SHIFT+drag
   ;; cancels. A pawn with Mine work then digs the marked rock into floor + stone.
   :mine
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/cancel-mine! start current)
                   (command/designate-mine! start current)))}

   :zone-stockpile
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/erase-stockpile! start current)
                   (command/commit-stockpile! start current)))}

   ;; Roof area DRAGs a marquee to force a roof over passable cells (beyond the
   ;; auto-roof of enclosed rooms). SHIFT+drag clears it. A Build pawn roofs them.
   :roof-area
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/cancel-roof! start current)
                   (command/designate-roof! start current)))}

   ;; No-roof area DRAGs a marquee to FORBID roofing (and tear down existing thin
   ;; roof). SHIFT+drag clears it. RimWorld's Remove-Roof zone.
   :no-roof-area
   {:drag?     true
    :on-commit (fn [start current erase?]
                 (if erase?
                   (command/cancel-no-roof! start current)
                   (command/designate-no-roof! start current)))}

   ;; Orders/Deconstruct: a click designator that removes the building (or cancels
   ;; the blueprint, refunding material) at the clicked cell. No drag, no shift.
   :deconstruct
   {:drag?    false
    :on-click (fn [tx ty _shift?]
                (command/deconstruct-building! tx ty))}})

(defn tool
  "The active tool spec for `mode`, or nil when `mode` is the default :select
   (no placement tool owns it)."
  [mode]
  (get by-mode mode))
