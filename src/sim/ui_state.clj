(ns sim.ui-state
  "View state — deliberately separate from simulation state.

   The camera (where you're looking, how zoomed) is *how you view* the
   world, not part of the world itself. It lives here so:
     - save-game! serializes only `sim.world/world`, never your scroll pos
     - a headless server could run the sim with no ui-state at all
     - the renderer reads BOTH atoms; nothing in the sim reads this one

   `defonce` so it survives REPL reloads, same as the world atom.

   Camera is stored as plain data {:x :y :zoom} — the libGDX
   OrthographicCamera is a *derived* view, synced from this each frame.
   Source of truth stays in Clojure data you can inspect and poke from
   the REPL.")

(set! *warn-on-reflection* true)

(def ^:const min-zoom 0.25)
;; max-zoom raised so the larger default map (160x160 = 5120px wide) fits on
;; screen when zoomed fully out; the terrain LOD (sim.render.cull) drops detail
;; sprites past ~zoom 8, so a far overview stays cheap.
(def ^:const max-zoom 10.0)
(def ^:const standard-zoom
  "The normal viewing distance: where the game starts, and where a jump to a colonist
   returns to. Below 1.0 is zoomed IN (OrthographicCamera semantics)."
  0.8)

(def ^:private at-first
  "The view before anybody has touched it. The camera is a placeholder until a game starts
   (start-over!)."
  {:camera          {:x 400.0 :y 200.0 :zoom standard-zoom}
   :selected        nil
   :hover           nil
   :debug?          false
   :debug-regions?  false
   :debug-pathgrid? false
   :debug-rooms?    false
   :debug-roof?     false
   :debug-hitboxes? false
   :traffic-view    nil         ; the traffic overlay: nil (off), :people or :ways
   :mode            :select     ; :select, or the :id of the tool in hand (sim.tools)
   :drag            nil         ; in-progress placement rect {:start [tx ty] :current [tx ty]}
   :build-menu-open nil         ; expanded build-menu category id (nil = collapsed)
   :work-tab-open?  false       ; is the Work-priorities tab showing?
   :detail-tab      :bio})      ; active tab of the selection detail pane

(defonce ui-state (atom at-first))

(defn camera [] (:camera @ui-state))

(defn selected
  "Currently selected entity id, or nil."
  []
  (:selected @ui-state))

(defn select!
  "Set the selection to `id` (or nil to clear)."
  [id]
  (swap! ui-state assoc :selected id :selected-zone nil))

(defn selected-zone
  "Id of the selected zone, or nil. Either an entity is selected or a zone, never both."
  []
  (:selected-zone @ui-state))

(defn select-zone!
  "Select zone `id`."
  [id]
  (swap! ui-state assoc :selected-zone id :selected nil))

(defn hover
  "Tile [tx ty] currently under the cursor, or nil. May be off-map: callers
   (sim.inspect/describe-tile) bounds-check. View state — never serialized."
  []
  (:hover @ui-state))

(defn hover-point
  "Where in that tile the cursor is: [x y] in tiles, with fractions, or nil."
  []
  (:hover-point @ui-state))

(defn set-hover!
  "Store the hovered tile [tx ty] (or nil) and the point in it, by default its middle.
   Called from sim.input/mouseMoved."
  ([pos] (set-hover! pos (when pos (mapv #(+ 0.5 (double %)) pos))))
  ([pos point]
   (swap! ui-state assoc :hover pos :hover-point point)))

(def ^:const ^:private click-slack-px 4.0)

(defn click-slack
  "How far beside a drawn body a click still counts, in tiles of `tile-size` pixels: always
   the same few pixels on screen, so that people can be hit from far away too."
  ^double [tile-size]
  (/ (* (double click-slack-px) (double (:zoom (camera)))) (double tile-size)))

(defn debug?
  "Is the debug overlay currently shown? Falsey by default — and because the
   atom survives `defonce` across reloads, a session that predates the key
   simply reads nil (off) until toggled."
  []
  (:debug? @ui-state))

(defn toggle-debug!
  "Flip the debug overlay on/off. Returns the NEW boolean so REPL/HUD callers
   can echo the state. `not` on a nil (absent key) yields true — reload-safe."
  []
  (:debug? (swap! ui-state update :debug? not)))

(defn debug-regions?
  "Is the regions debug overlay currently shown?"
  []
  (:debug-regions? @ui-state))

(defn toggle-debug-regions?
  "Flip the regions debug overlay on/off. Returns the NEW boolean."
  []
  (:debug-regions? (swap! ui-state update :debug-regions? not)))

(defn debug-pathgrid?
  "Is the pathgrid debug overlay currently shown?"
  []
  (:debug-pathgrid? @ui-state))

(defn toggle-debug-pathgrid?
  "Flip the pathgrid debug overlay on/off. Returns the NEW boolean."
  []
  (:debug-pathgrid? (swap! ui-state update :debug-pathgrid? not)))

(defn debug-rooms?
  "Is the rooms debug overlay currently shown?"
  []
  (:debug-rooms? @ui-state))

(defn toggle-debug-rooms?
  "Flip the rooms debug overlay on/off. Returns the NEW boolean."
  []
  (:debug-rooms? (swap! ui-state update :debug-rooms? not)))

(defn debug-roof?
  "Is the roof (indoor/outdoor) overlay currently shown?"
  []
  (:debug-roof? @ui-state))

(defn toggle-debug-roof?
  "Flip the roof overlay on/off. Returns the NEW boolean."
  []
  (:debug-roof? (swap! ui-state update :debug-roof? not)))

(defn debug-hitboxes?
  "Is the overlay of everything one can click on shown?"
  []
  (:debug-hitboxes? @ui-state))

(defn toggle-debug-hitboxes?
  "Flip the hitbox overlay on/off. Returns the NEW boolean."
  []
  (:debug-hitboxes? (swap! ui-state update :debug-hitboxes? not)))

(defn traffic-view
  "What the traffic overlay shows, :people or :ways (sim.render.layers.traffic); nil when it is
   off."
  []
  (:traffic-view @ui-state))

(defn next-traffic-view!
  "On from off to :people, to :ways, and off again. Returns the new view."
  []
  (:traffic-view (swap! ui-state update :traffic-view {nil :people, :people :ways})))

;; ---------------------------------------------------------------------------
;; Interaction mode + in-progress placement drag. Both VIEW state — the mode is
;; how you're interacting (select vs. zoning), the drag is a live preview. Never
;; serialized. mode/drag default safely when absent (reload/reset-safe).
;; ---------------------------------------------------------------------------

(defn mode
  "Current interaction mode: :select (default), or the :id of the tool in hand (sim.tools)."
  []
  (:mode @ui-state :select))

(defn set-mode!
  "Set the interaction mode; returns it."
  [m]
  (swap! ui-state assoc :mode m)
  m)

(defn drag
  "In-progress placement rectangle {:start [tx ty] :current [tx ty]}, or nil."
  []
  (:drag @ui-state))

(defn set-drag!
  "Store the in-progress placement rectangle (tile coords)."
  [d]
  (swap! ui-state assoc :drag d))

(defn clear-drag!
  "Drop the in-progress placement rectangle."
  []
  (swap! ui-state assoc :drag nil))

(defn build-menu-open
  "The currently EXPANDED build-menu category id, or nil when collapsed. View
   state; defaults safely when absent (reload/reset-safe)."
  []
  (:build-menu-open @ui-state))

(defn set-build-menu-open!
  "Expand build-menu category `cat-id` (or nil to collapse). Returns it."
  [cat-id]
  (swap! ui-state assoc :build-menu-open cat-id)
  cat-id)

(defn toggle-build-menu-category!
  "Toggle category `cat-id`: collapse if it is the open one, else expand it.
   Returns the new open category (cat-id or nil)."
  [cat-id]
  (:build-menu-open
   (swap! ui-state update :build-menu-open #(when-not (= % cat-id) cat-id))))

(defn architect-open?
  "Is the Architect strip (the build-menu category row) showing? View state;
   defaults false, so the bottom bar boots clean (RimWorld's collapsed tabs)."
  []
  (:architect-open? @ui-state false))

(defn toggle-architect!
  "Flip the Architect strip open/closed. Returns the new boolean."
  []
  (:architect-open? (swap! ui-state update :architect-open? not)))

(defn work-tab-open?
  "Is the Work-priorities tab currently showing? View state; defaults false."
  []
  (:work-tab-open? @ui-state))

(defn toggle-work-tab!
  "Flip the Work tab open/closed; opening it closes the Research tab. Returns the new
   boolean."
  []
  (:work-tab-open? (swap! ui-state #(-> % (update :work-tab-open? not) (assoc :research-tab-open? false)))))

(defn research-tab-open?
  "Is the Research tab showing? View state; defaults false."
  []
  (boolean (:research-tab-open? @ui-state)))

(defn toggle-research-tab!
  "Flip the Research tab open/closed; opening it closes the Work tab. Returns the new
   boolean."
  []
  (:research-tab-open? (swap! ui-state #(-> % (update :research-tab-open? not) (assoc :work-tab-open? false)))))

(defn standing
  "The view without what changes with every move of the mouse or the camera: what the panes are
   made from."
  []
  (dissoc @ui-state :camera :hover :hover-point :drag))

(defn open-letter
  "Id of the letter currently open in the letter dialog, or nil. View state:
   which letter you are READING is not world history."
  []
  (:open-letter @ui-state))

(defn set-open-letter!
  "Open letter `id` in the dialog (nil closes it). Returns id."
  [id]
  (swap! ui-state assoc :open-letter id)
  id)

(defn readout-collapsed
  "Set of resource-readout category ids the player has folded shut. View state;
   defaults to the empty set when absent (reload/reset-safe)."
  []
  (:readout-collapsed @ui-state #{}))

(defn toggle-readout-category!
  "Fold/unfold resource-readout category `c`. Returns the new collapsed set."
  [c]
  (:readout-collapsed
   (swap! ui-state update :readout-collapsed
          (fn [s] (let [s (or s #{})]
                    (if (contains? s c) (disj s c) (conj s c)))))))

(defn detail-tab
  "Active tab id of the selection detail pane (sim.ui.detail-pane). View state;
   defaults to :bio when absent (reload/reset-safe)."
  []
  (:detail-tab @ui-state :bio))

(defn set-detail-tab!
  "Set the active detail-pane tab; returns it."
  [id]
  (swap! ui-state assoc :detail-tab id)
  id)

(defn back-out
  "Pure: `state` one step closer to the default view, or nil when there is nothing
   left to back out of. One level per call, innermost first: the armed tool (and
   its live drag), the selection, the open build-menu category, the Architect strip."
  [state]
  (cond
    (not= :select (:mode state :select)) (assoc state :mode :select :drag nil)
    (some? (:selected state))            (assoc state :selected nil)
    (some? (:selected-zone state))       (assoc state :selected-zone nil)
    (:build-menu-open state)             (assoc state :build-menu-open nil)
    (:architect-open? state)             (assoc state :architect-open? false)))

(defn back-out!
  "Step the live view state back one level (see back-out)."
  []
  (swap! ui-state #(or (back-out %) %))
  nil)

(defn pan!
  "Shift the camera center by [dx dy] world units."
  [dx dy]
  (swap! ui-state update :camera
         (fn [c]
           (-> c
               (update :x + (double dx))
               (update :y + (double dy))))))

(defn zoom-by!
  "Multiply zoom by `factor`, clamped to [min-zoom max-zoom]. Matches
   OrthographicCamera semantics: factor >1 zooms OUT (more world visible),
   <1 zooms IN."
  [factor]
  (swap! ui-state update-in [:camera :zoom]
         (fn [z]
           (-> (* (double z) (double factor))
               (max min-zoom)
               (min max-zoom)))))

(defn center-camera!
  "Point the camera at world coordinate [x y], leaving zoom unchanged unless given."
  ([x y]
   (swap! ui-state update :camera assoc :x (double x) :y (double y)))
  ([x y zoom]
   (swap! ui-state update :camera assoc :x (double x) :y (double y) :zoom (double zoom))))

(defn start-over!
  "The view a game opens with: the camera over world coordinate [x y], and nothing selected,
   open or in hand. Whatever the last game left behind points into a map that is gone."
  [x y]
  (reset! ui-state at-first)
  (center-camera! x y standard-zoom))
