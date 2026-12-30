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
   :chosen          []          ; the ids of who or what is chosen; the first one leads
   :left-out        0           ; how many more a box would have taken than there may be
   :box             nil         ; the box being drawn, {:from [x y] :to [x y]} in cells with fractions
   :line            nil         ; the line along which they are to stand, likewise, while it is drawn
   :word            nil         ; what was last said at the mouse, {:says :at [x y]}
   :hover           nil
   :debug?          false
   :debug-regions?  false
   :debug-pathgrid? false
   :debug-rooms?    false
   :debug-roof?     false
   :debug-hitboxes? false
   :traffic-view    nil         ; the traffic overlay: nil (off), :people or :ways
   :heat-view?      false       ; the overlay of how warm it is
   :mode            :select     ; :select, or the :id of the tool in hand (sim.tools)
   :drag            nil         ; in-progress placement rect {:start [tx ty] :current [tx ty]}
   :open            nil         ; the pane opened from the bottom bar, or nil
   :build-tab       :structure  ; the category of the build menu that is open
   :last-used       []          ; tools, the latest first
   :chosen-of       {}          ; {"Wall" tool-id}, what was last built of things that are one kind
   :short?          false       ; does the pane of a colonist show one line only?
   :detail-tab      :skills     ; its tab
   :people          {:tab :everyone :sort :mood}
   :folded          #{}         ; groups of the list at the right that are shut
   :last-need       nil         ; where `N` led last
   :menu-page       nil         ; the page of the menu that is open, :interface, :terms or :saves, or nil
   :deleting        nil         ; the save that is to be deleted there, once the player has said so twice
   :terms           nil})       ; what is chosen on the page :terms, and holds only once it is confirmed

(defonce ui-state (atom at-first))

(defn camera [] (:camera @ui-state))

(defn chosen
  "The ids of all who are chosen, the one that leads first. One of them may be gone since the last frame."
  []
  (:chosen @ui-state []))

(defn the-one
  "PURE: the id of the one that is chosen in `state`, or nil if there is none or more than one."
  [{:keys [chosen]}]
  (when (= 1 (count chosen)) (first chosen)))

(defn selected
  "The id of the one that is chosen; nil if there is none or more than one."
  []
  (the-one @ui-state))

(defn- shown
  "`state` with the pane of the selection in sight: there is one place for panes, so another one
   goes. But not while a tool is in hand, which belongs to the build menu."
  [state]
  (cond-> state (= :select (:mode state :select)) (assoc :open nil)))

(defn choose!
  "Have `ids` chosen, and nothing else. `left-out`: how many more there would have been."
  ([ids] (choose! ids 0))
  ([ids left-out]
   (swap! ui-state #(cond-> (assoc % :chosen (vec (distinct ids)) :left-out left-out :selected-zone nil) (seq ids) shown))))

(defn select!
  "Have `id` alone chosen, or nothing if it is nil."
  [id]
  (choose! (when id [id])))

(defn forget-gone!
  "Drop the chosen that are not among `entities`, {id entity}, any more. Once a frame."
  [entities]
  (when-not (every? #(contains? entities %) (chosen))
    (swap! ui-state update :chosen #(filterv (partial contains? entities) %))))

(defn selected-zone
  "Id of the selected zone, or nil. Either a zone is selected or something is chosen, never both."
  []
  (:selected-zone @ui-state))

(defn select-zone!
  "Select zone `id`."
  [id]
  (swap! ui-state #(shown (assoc % :selected-zone id :chosen []))))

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

(defn heat-view?
  "Is the overlay of how warm it is shown (sim.render.layers.heat)?"
  []
  (:heat-view? @ui-state))

(defn toggle-heat-view!
  "Flip it on/off. Returns the NEW boolean."
  []
  (:heat-view? (swap! ui-state update :heat-view? not)))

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

(defn box
  "The box being drawn to choose what is in it, {:from [x y] :to [x y]}, or nil."
  []
  (:box @ui-state))

(defn set-box! [box] (swap! ui-state assoc :box box))

(defn line
  "The line being drawn along which the chosen are to stand, {:from [x y] :to [x y]}, or nil."
  []
  (:line @ui-state))

(defn set-line! [line] (swap! ui-state assoc :line line))

(defn say!
  "Say something short to the player at the point [x y] of the map, in cells. sim.ui.order-labels shows it
   for a while."
  [says at]
  (swap! ui-state assoc :word {:says says :at at})
  nil)

(defn word
  "What was last said, {:says :at}, or nil. Another object each time, even if it says the same."
  []
  (:word @ui-state))

(defn standing
  "The view without what changes with every move of the mouse or the camera: what the panes are
   made from."
  []
  (dissoc @ui-state :camera :hover :hover-point :drag :box :line :word))

;; --- the one pane at the bottom left ----------------------------------------

(defn open-pane
  "What is open at the bottom left, the :id of a tab of the bottom bar such as :build, or nil:
   then the selection has the place."
  []
  (:open @ui-state))

(defn opened
  "Pure: `state` with pane `id` open, or none. The tool in hand goes back with the build menu,
   where it is explained."
  [state id]
  (cond-> (assoc state :open id)
    (not= :build id) (assoc :mode :select :drag nil)))

(defn open-pane!
  "Open pane `id`; nil shuts the one that is open. Returns id."
  [id]
  (swap! ui-state opened id)
  id)

(defn toggle-pane!
  "Open pane `id`, or shut it."
  [id]
  (:open (swap! ui-state #(opened % (when-not (= id (:open %)) id)))))

(defn build-tab "The category of the build menu that is open." [] (:build-tab @ui-state :structure))

(defn set-build-tab! [id] (swap! ui-state assoc :build-tab id) id)

(def ^:const ^:private remembered "How many of the tools used last are kept." 6)

(defn take-tool!
  "Take tool `id` in hand, with the build menu open at `category`. `of` is the kind of thing it is
   one of, like \"Wall\", if there are several."
  [id category of]
  (swap! ui-state
         (fn [s]
           (cond-> (assoc s :mode id :drag nil :open :build :build-tab category
                          :last-used (vec (take remembered (cons id (remove #{id} (:last-used s))))))
             of (assoc-in [:chosen-of of] id))))
  id)

(defn put-tool-away! "Nothing in hand." []
  (swap! ui-state assoc :mode :select :drag nil))

(defn toggle-short! "Show the pane of a colonist as one line, or whole again." []
  (swap! ui-state update :short? not))

(defn toggle-group!
  "Fold or unfold group `id` of the list at the right."
  [id]
  (swap! ui-state update :folded #(let [s (or % #{})] (if (s id) (disj s id) (conj s id)))))

(defn set-people!
  "Change what the People table shows: :tab, or the column to :sort by."
  [what value]
  (swap! ui-state assoc-in [:people what] value))

(defn look-at-node! "Show research node `id`." [id] (swap! ui-state assoc :node id))

(defn menu-page [] (:menu-page @ui-state))
(defn open-menu-page! "Open page `id` of the menu, or none." [id] (swap! ui-state assoc :menu-page id :deleting nil) id)
(defn ask-to-delete! "Ask whether the save `slot` is to go for good; nil takes the question back." [slot] (swap! ui-state assoc :deleting slot))

(defn open-terms! "Open the page of the menu where one chooses what to play by, with `choice` chosen." [choice]
  (swap! ui-state assoc :menu-page :terms :terms choice))
(defn draft-terms! "Choose `choice` there." [choice] (swap! ui-state assoc :terms choice))

(defn last-need [] (:last-need @ui-state))
(defn set-last-need! [id] (swap! ui-state assoc :last-need id))

(defn asking
  "What the player is asked before it is done, {:action id :ids [entity-id ...]}, or nil."
  []
  (:asking @ui-state))

(defn ask! "Ask that, or take the question back with nil." [question]
  (swap! ui-state assoc :asking question)
  nil)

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

(defn detail-tab
  "Active tab id of the pane of a person (sim.ui.colonist-pane). View state;
   defaults to :skills when absent (reload/reset-safe)."
  []
  (:detail-tab @ui-state :skills))

(defn set-detail-tab!
  "Set the active tab of the pane of a person; returns it."
  [id]
  (swap! ui-state assoc :detail-tab id)
  id)

(defn back-out
  "Pure: `state` one step closer to the default view, or nil when there is nothing
   left to back out of. One level per call, innermost first: the armed tool (and
   its live drag), the open pane, the selection."
  [state]
  (cond
    (not= :select (:mode state :select)) (assoc state :mode :select :drag nil)
    (:open state)                        (assoc state :open nil)
    (seq (:chosen state))                (assoc state :chosen [])
    (some? (:selected-zone state))       (assoc state :selected-zone nil)))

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
