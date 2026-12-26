(ns sim.tools
  "What the player can hold (RimWorld's Designators). A tool is an entry at the point :tool:
     :id          the ui-state :mode while it is in hand
     :in          its category of the Architect menu; :order places it there
     :label :icon what the button says and shows
     :drag? false a CLICK gesture: left-click fires (:on-click tool) [tx ty shift?]
     :drag? true  a RECTANGLE gesture: left-DRAG paints a preview rect, and
                  (:on-commit tool) [start current erase?] fires on release
     :locked-by   if it waits for research: world -> the node, or nil
     :banner      what to say over the bar while it is in hand
   Either way the handlers call commands (sim.command, or a system's own) and no other file
   has to know the tool: sim.input dispatches the gestures through here, and
   sim.ui.build-menu makes the buttons.

   A BUILDING needs no entry. A thing def with :architect {:in :order :by} has a tool, :id
   :build/<def>, that builds it: one to a click, or with :by one on every cell of the
   dragged line (:line, walls), or one along all of it (:span, doors). Its icon is
   :icon/<def>. Its tool says :builds, for the build cursor.

   :select (the default selection + order mode) is intentionally NOT a tool: it is
   the base behavior sim.input falls through to when no tool owns the current mode."
  (:require
   [sim.command :as command]
   [sim.defs    :as defs]
   [sim.farming :as farming]
   [sim.plug    :as plug]))

(set! *warn-on-reflection* true)

(defn- marquee
  "The gesture of a tool that marks what is in the dragged rectangle, by (mark start current),
   and with SHIFT takes the marks off again."
  [mark unmark]
  {:drag?     true
   :on-commit (fn [start current erase?] ((if erase? unmark mark) start current))})

(plug/add-all! :tool
  [(merge {:id :zone-stockpile :in :zone :label "Stockpile" :icon :icon/stockpile :banner "STOCKPILE"}
          (marquee command/commit-stockpile! (partial command/erase-zone! :stockpile)))
   ;; What grows there is chosen in the zone's pane.
   (merge {:id :zone-growing :in :zone :label "Growing" :icon :icon/grow-zone :banner "GROWING ZONE"
           :locked-by farming/locked-by}
          (marquee command/commit-growing! (partial command/erase-zone! :growing)))
   ;; Cells to roof beyond the rooms, which are roofed by themselves; and cells to leave open.
   (merge {:id :roof-area :in :zone :label "Roof Area" :icon :icon/roof-area}
          (marquee command/designate-roof! command/cancel-roof!))
   (merge {:id :no-roof-area :in :zone :label "No Roof" :icon :icon/no-roof}
          (marquee command/designate-no-roof! command/cancel-no-roof!))

   (merge {:id :chop :in :orders :label "Chop" :icon :icon/chop}
          (marquee command/designate-chop! command/cancel-chop!))
   (merge {:id :harvest :in :orders :label "Harvest" :icon :icon/harvest}
          (marquee command/designate-harvest! command/cancel-harvest!))
   (merge {:id :mine :in :orders :label "Mine" :icon :icon/mine}
          (marquee command/designate-mine! command/cancel-mine!))
   (merge {:id :open :in :orders :label "Open" :icon :icon/open}
          (marquee command/designate-open! command/cancel-open!))
   ;; A click marks the building there for a builder to take down (or cancels the blueprint,
   ;; refunding material). SHIFT+click takes the mark off.
   {:id :deconstruct :in :orders :label "Deconstruct" :icon :icon/deconstruct
    :drag?    false
    :on-click (fn [tx ty shift?]
                (if shift?
                  (command/cancel-deconstruct! tx ty)
                  (command/deconstruct-building! tx ty)))}])

(defn- building-tool
  "The tool that builds `def-id`, or nil if the player cannot."
  [def-id]
  (when-let [{:keys [in order by]} (:architect (defs/thing def-id))]
    {:id        (keyword "build" (name def-id))
     :in        in
     :order     order
     :label     (defs/thing-label def-id)
     :icon      (keyword "icon" (name def-id))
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
      (when (= "build" (some-> mode namespace))
        (building-tool (keyword (name mode))))))

(defn tools
  "Every tool, in the order of the menu."
  []
  (sort-by (juxt :order :id)
           (concat (plug/entries :tool) (keep building-tool (defs/ids :thing)))))
