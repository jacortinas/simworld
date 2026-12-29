(ns sim.ui.go
  "Ways to get somewhere from a part of the interface: to a place on the map, or to what one of
   the names in content stands for."
  (:require
   [sim.defs     :as defs]
   [sim.maps     :as maps]
   [sim.plug     :as plug]
   [sim.tools    :as tools]
   [sim.ui-state :as ui]
   [sim.world    :as world]))

(set! *warn-on-reflection* true)

(defn jump-target
  "PURE: the world-pixel [wx wy] center of `target`, an entity id or a cell [x y], in
   `world` (the render Y-flip against the grid height), or nil when the entity is gone
   or has no :pos. What ui/center-camera! wants."
  [world target tile-size]
  (when-let [[tx ty] (if (vector? target) target (:pos (get-in world [:entities target])))]
    (let [ts (double tile-size)
          h  (double (:height (:grid world)))]
      [(+ (* (double tx) ts) (/ ts 2.0))
       (+ (* (- h (double ty) 1.0) ts) (/ ts 2.0))])))

(defn to-map!
  "Have map `id` in view. Whatever was chosen or in hand belongs to the other one."
  [id]
  (when-not (= id (maps/here @world/world))
    (world/in-turn! maps/view id)
    (ui/put-tool-away!)
    (ui/select! nil)))

(defn show!
  "Move the camera to the first of `targets`, ids and cells, that is on the map."
  [tile-size & targets]
  (when-let [[wx wy] (some #(jump-target @world/world % tile-size) targets)]
    (ui/center-camera! wx wy)
    true))

(defn person!
  "Select colonist `id` with `tab` of their pane open, and move the camera there."
  [id tab tile-size]
  (ui/put-tool-away!)
  (ui/select! id)
  (when tab (ui/set-detail-tab! tab))
  (show! tile-size id))

(defn- pane? [id]
  (some? (plug/entry :main-tab id)))

(defn known?
  "PURE: does `id` lead anywhere: a pane, a tool, a node of research?"
  [id]
  (boolean (or (pane? id) (tools/tool id) (defs/research id))))

(defn to!
  "Open what `id` stands for: a pane, by its tab on the bottom bar; a tool, taken in hand, or what
   it waits for; a node of research."
  [id]
  (let [{:keys [in one-of locked-by] :as tool} (tools/tool id)
        node (if tool (when locked-by (locked-by @world/world)) (when (defs/research id) id))]
    (cond
      node      (do (ui/look-at-node! node) (ui/open-pane! :research))
      tool      (ui/take-tool! id in one-of)
      (pane? id) (ui/open-pane! id))))
