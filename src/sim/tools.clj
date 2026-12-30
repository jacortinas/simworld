(ns sim.tools
  "What the player can hold (RimWorld's Designators). A tool is an entry at the point :tool:
     :id          the ui-state :mode while it is in hand
     :in          its category of the build menu; :order places it there
     :label :icon what the button says and shows
     :drag? false a CLICK gesture: left-click fires (:on-click tool) [tx ty shift?]
     :drag? true  a RECTANGLE gesture: left-DRAG paints a preview rect, and
                  (:on-commit tool) [start current erase?] fires on release
     :locked-by   if it waits for research: world -> the node, or nil
     :about       a sentence or two that say what it does, for the build menu
   Either way the handlers call commands (sim.command, or a system's own) and no other file
   has to know the tool: sim.input dispatches the gestures through here, and
   sim.ui.build-pane makes the buttons.

   A BUILDING needs no entry. A thing def with :architect {:in :order :by} has a tool, :id
   :build/<def>, that builds it: one to a click, or with :by one on every cell of the
   dragged line (:line, walls), or one along all of it (:span, doors). Its icon is
   :icon/<def>, and what it says is :about in the def. Its tool says :builds, for the build
   cursor. Defs that differ only in what they are made of share one place in the menu: they
   have the same :one-of, the name of that place, and each its :choice.

   :select (the default selection + order mode) is intentionally NOT a tool: it is
   the base behavior sim.input falls through to when no tool owns the current mode."
  (:require
   [sim.command :as command]
   [sim.defs    :as defs]
   [sim.farming :as farming]
   [sim.plug    :as plug]
   [sim.research :as research]))

(set! *warn-on-reflection* true)

(defn- marquee
  "The gesture of a tool that marks what is in the dragged rectangle, by (mark start current),
   and with SHIFT takes the marks off again."
  [mark unmark]
  {:drag?     true
   :on-commit (fn [start current erase?] ((if erase? unmark mark) start current))})

(plug/add-all! :tool
  [(merge {:id :zone-stockpile :in :zone :label "Stockpile" :icon :icon/stockpile
           :about "Loose things are brought here, and food in it is found and counted."}
          (marquee command/commit-stockpile! (partial command/erase-zone! :stockpile)))
   ;; What grows there is chosen in the zone's pane.
   (merge {:id :zone-growing :in :zone :label "Growing" :icon :icon/grow-zone
           :about "A field. It is sown, harvested and sown again without orders. Soil takes Planting first. A fungal floor takes nothing but the dark."
           :locked-by farming/locked-by}
          (marquee command/commit-growing! (partial command/erase-zone! :growing)))
   ;; Cells to roof beyond the rooms, which are roofed by themselves; and cells to leave open.
   (merge {:id :roof-area :in :zone :label "Roof" :icon :icon/roof-area
           :about "Put up a roof here, as far as walls hold it. Closed rooms get one by themselves."}
          (marquee command/designate-roof! command/cancel-roof!))
   (merge {:id :no-roof-area :in :zone :label "No roof" :icon :icon/no-roof
           :about "Keep this open to the sky. A roof that is there is taken down."}
          (marquee command/designate-no-roof! command/cancel-no-roof!))

   (merge {:id :chop :in :orders :label "Chop" :icon :icon/chop
           :about "Fell these trees for their wood."}
          (marquee command/designate-chop! command/cancel-chop!))
   (merge {:id :harvest :in :orders :label "Harvest" :icon :icon/harvest
           :about "Pick what is ripe on these plants. The bushes stay and bear again."}
          (marquee command/designate-harvest! command/cancel-harvest!))
   (merge {:id :mine :in :orders :label "Mine" :icon :icon/mine
           :about "Dig this rock away, for stone and for room. Leave some to hold up the roof."}
          (marquee command/designate-mine! command/cancel-mine!))
   (merge {:id :open :in :orders :label "Open" :icon :icon/open
           :about "Open these crates and caskets."}
          (marquee command/designate-open! command/cancel-open!))
   ;; A click marks the building there for a builder to take down (or cancels the blueprint,
   ;; refunding material). SHIFT+click takes the mark off.
   {:id :deconstruct :in :orders :label "Take down" :icon :icon/deconstruct
    :about "Take down a building. Half of what it cost comes back."
    :drag?    false
    :on-click (fn [tx ty shift?]
                (if shift?
                  (command/cancel-deconstruct! tx ty)
                  (command/deconstruct-building! tx ty)))}])

(defn tool-id
  "The id of the tool that builds `def-id`: :build/bed, and with all of the id in it for one of a mod, :build/drum/drum."
  [def-id]
  (keyword "build" (subs (str def-id) 1)))

(defn- building-tool
  "The tool that builds `def-id`, or nil if the player cannot."
  [def-id]
  (when-let [{:keys [in order by one-of choice]} (:architect (defs/thing def-id))]
    {:id        (tool-id def-id)
     :in        in
     :order     order
     :label     (defs/thing-label def-id)
     :icon      (defs/sign def-id)
     :about     (:about (defs/thing def-id))
     :one-of    one-of
     :choice    choice
     :locked-by #(research/locked-by % def-id)
     :builds    def-id
     :by        by
     :drag?     (some? by)
     :on-click  (fn [tx ty _shift?] (command/build! def-id tx ty))
     :on-commit (fn [start current erase?]
                  (cond
                    erase?       (command/deconstruct-span! start current)
                    (= :span by) (command/build-span! def-id start current)
                    :else        (command/build-line! def-id start current)))}))

(defn tool
  "The tool for `mode`, or nil when `mode` is the default :select (no tool in hand)."
  [mode]
  (or (plug/entry :tool mode)
      (some #((:tool %) mode) (plug/entries :tools))
      (when (= "build" (some-> mode namespace))
        (building-tool (keyword (name mode))))))   ; the whole id is in the name, see tool-id

(defn tools
  "Every tool, in the order of the menu."
  []
  (sort-by (juxt :order :id)
           (concat (plug/entries :tool)
                   (for [{:keys [ids tool]} (plug/entries :tools), id (ids)] (tool id))
                   (keep building-tool (defs/ids :thing)))))
