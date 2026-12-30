(ns sim.command
  "Player commands issued from input. RimWorld grammar: left-click selects a
   subject (writes ui-state), right-click orders the selection (writes world).

   This is the one namespace that deliberately touches BOTH atoms — it's the
   bridge between 'how you're looking at the game' (ui-state) and 'what the
   game is doing' (world). Keeping that bridge in a single file makes the
   coupling explicit and easy to audit."
  (:require
   [sim.world    :as world]
   [sim.ui-state :as ui]
   [sim.actions  :as actions]
   [sim.choosing :as choosing]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.farming  :as farming]
   [sim.flora    :as flora]
   [sim.formation :as formation]
   [sim.gloom    :as gloom]
   [sim.inspect  :as inspect]
   [sim.job      :as job]
   [sim.letters  :as letters]
   [sim.maps     :as maps]
   [sim.orders   :as orders]
   [sim.plug     :as plug]
   [sim.research :as research]
   [sim.settings :as settings]
   [sim.storyteller :as storyteller]
   [sim.think    :as think]
   [sim.tile     :as tile]
   [sim.zone     :as zone]))

(set! *warn-on-reflection* true)

(defn- in-bounds? [grid tx ty]
  (and (<= 0 (long tx)) (< (long tx) (long (:width grid)))
       (<= 0 (long ty)) (< (long ty) (long (:height grid)))))

(defn pawn-at
  "First pawn standing on tile [tx ty], or nil."
  [w tx ty]
  (->> (entity/pawns w)
       (filter #(= [tx ty] (:pos %)))
       first))

(defn building-at
  "First building entity whose footprint covers tile [tx ty], or nil.
   Footprint-aware via entity/building-at, so a multi-cell building is found
   (and so deconstructed) from any of its cells."
  [w tx ty]
  (entity/building-at w [tx ty]))

(defn can-build?
  "True if a building of footprint `size` ([w h], default [1 1]) anchored at
   origin [ox oy] may be placed: EVERY footprint cell is in-bounds, on passable
   terrain, in sight, free of pawns, and free of existing buildings. The rule is
   independent of WHAT is placed (walls and doors share it); can-place? adds whether
   the colony knows how. Pure."
  ([world origin] (can-build? world origin [1 1]))
  ([world [ox oy] [w h]]
   (let [grid (:grid world)
         ox (long ox) oy (long oy)]
     (every? (fn [[x y]]
               (and (in-bounds? grid x y)
                    (tile/passable? (tile/tile-at grid x y))
                    (not (gloom/hidden? world [x y]))
                    (nil? (pawn-at world x y))
                    (nil? (building-at world x y))))
             (for [dy (range h) dx (range w)] [(+ ox (long dx)) (+ oy (long dy))])))))

(defn line-span
  "Clamp a drag from `start` to `current` to a 1-wide LINE (a gate fills a wall
   gap, which is a line), returning [origin [w h]]: the dominant axis sets the
   length, the other stays 1; origin is the min corner. A zero-length drag (a
   click) yields a single [1 1] cell. Pure."
  [[sx sy] [cx cy]]
  (let [sx (long sx) sy (long sy) cx (long cx) cy (long cy)
        dx (Math/abs (- cx sx))
        dy (Math/abs (- cy sy))]
    (if (>= dx dy)
      [[(min sx cx) sy] [(inc dx) 1]]      ; horizontal line at row sy
      [[sx (min sy cy)] [1 (inc dy)]])))   ; vertical line at column sx

(defn there
  "What a click at `point` in the tile [tx ty] is meant for: {:ids :zone :letter}. :ids are the entities
   under the mouse, people by their drawn body and the rest by tile (inspect/selectable-at), :zone the one
   the tile lies in. Somebody who is waiting for an answer is not of the colony yet: a click on them is
   for their :letter. `slack` is how close a miss still counts, in tiles. It is asked when the button goes
   down: until it is up again, whoever was under the mouse may have walked on."
  [tx ty point slack]
  (let [w     @world/world
        found (inspect/selectable-at w [tx ty] point slack)]
    {:ids    (mapv :id found)
     :zone   (:id (zone/zone-at w [tx ty]))
     :letter (when-not (= :pawn (:kind (first found)))
               (:id (inspect/asker-at w point slack)))}))

(defn choose-next!
  "RimWorld left-click on what was `there`: cycle the selection through it, the zone last. Repeated clicks
   on one spot advance and wrap; where the current selection isn't present it starts at the first; an empty
   spot clears. Returns the id of the entity that this click was on, for a second one that follows at once:
   the one that was chosen, if it is there, else the one that is now. Nil if there is none."
  [{:keys [ids zone letter]}]
  (let [w         @world/world
        was       (ui/selected)
        all       (cond-> (mapv (fn [e] [:entity (:id e)]) (choosing/entities w ids))
                    (some #(= zone (:id %)) (zone/zones w)) (conj [:zone zone]))
        now       (if-let [z (ui/selected-zone)] [:zone z] [:entity was])
        idx       (.indexOf ^java.util.List all now)          ; -1 when absent / nil
        [kind id] (cond
                    (empty? all) nil
                    (neg? idx)   (first all)             ; new tile or nothing selected yet
                    :else        (nth all (mod (inc idx) (count all))))]
    (if letter
      (do (ui/set-open-letter! letter) nil)
      (do (if (= :zone kind) (ui/select-zone! id) (ui/select! id))
          (if (and was (some #{was} ids)) was (ui/selected))))))

(defn left-click!
  "A click on tile [tx ty], pressed and let go at once: see `there` and `choose-next!`. `point` is by default
   the middle of the tile."
  ([tx ty] (left-click! tx ty [(+ 0.5 (double tx)) (+ 0.5 (double ty))] 0.0))
  ([tx ty point slack]
   (choose-next! (there tx ty point slack))
   nil))

(defn- toggle-chosen!
  "Of those that lie `there`, the topmost first, one comes to the chosen or goes: see choosing/toggled."
  [there]
  (let [ids  (ui/chosen)
        ids' (choosing/toggled @world/world ids there)]
    (when (not= ids ids') (ui/choose! ids')))
  nil)

(defn add-to-chosen!
  "Entity `id` comes to the chosen, or goes if it is one of them."
  [id]
  (toggle-chosen! (choosing/entities @world/world [id])))

(defn shift-click!
  "A left click with Shift held on what was `there`: it comes to the chosen, or goes. Where there is
   nothing, nothing happens."
  [{:keys [ids]}]
  (toggle-chosen! (choosing/entities @world/world ids)))

(defn- open-there
  "The world after `pawn` was told to open the sealed container on `cell`, or nil if there is
   none, or no way to it. It is marked as well, so that it gets opened even if they are called
   away."
  [w {:keys [id] :as pawn} cell]
  (let [c (entity/building-at w cell)]
    (when (and (entity/sealed? c) (not (gloom/out-of-sight? w c)))   ; else the click finds it
      (when-let [open (think/open-job w pawn (think/context w) c)]
        (-> (entity/update-entity w (:id c) assoc :open? true)
            (job/assign id open job/forced-by-player))))))

(defn- go-there
  "The world after `pawn` was told to go to the cell."
  [w {:keys [id]} cell]
  (job/assign w id (job/go-to cell) job/forced-by-player))

(plug/add-all! :command
  [{:id :open :obey open-there :for-one? true}
   {:id :go   :obey go-there :spread? true :order think/last-resort}])

(defn- those-who-obey
  "Those of ours among `ids` who take orders now."
  [w ids]
  (filterv #(and (= :ours (choosing/kind-of %)) (:pos %) (think/obeys? w %)) (choosing/entities w ids)))

(defn- to-each
  "[world' left]: `w` after each of the `people`, or only the first who can if it is `for-one?`, was given the
   order `obey`, each for the cell that `cells` has for them. `left` are those it is not for."
  [w people obey cells for-one?]
  (reduce (fn [[w left done?] {:keys [id] :as pawn}]
            (let [cell (cells id)
                  w'   (when (and cell (not (and for-one? done?))) (obey w (entity/entity w id) cell))]
              (if w' [w' left true] [w (conj left pawn) done?])))
          [w [] false] people))

(defn- order-all
  "`w` after the people with these ids were told to see to `cell`: the first order that it can mean for each
   of them. The same `w` if there is nobody who can."
  [w ids cell]
  (let [near (sort-by (juxt #(think/manhattan (:pos %) cell) :id) (those-who-obey w ids))]
    (first
     (reduce (fn [[w left] {:keys [obey spread? for-one?]}]
               (if (empty? left)
                 [w left]
                 (let [told  (remove (into #{} (map :id) left) (map :id near))
                       taken (into #{} (map #(formation/bound-for (entity/entity w %))) told)
                       cells (if spread? (formation/gather w left cell taken) (constantly cell))]
                   (to-each w left obey cells for-one?))))
             [w near] (plug/entries :command)))))

(defn- say-why-not!
  "Tell the player at the mouse, over `point`, why none of `ids` goes."
  [w ids point]
  (when-let [why (if (empty? (those-who-obey w ids))
                   (some #(actions/refuses w %) (choosing/entities w ids))
                   "Nobody can get there.")]
    (ui/say! why point)))

(defn- order!
  "Give the chosen an order: (give world ids) -> world, the same one if nobody can."
  [give point]
  (let [ids      (ui/chosen)
        [was is] (world/in-turn! give ids)]
    (when (identical? was is) (say-why-not! was ids point))
    nil))

(defn orders?
  "Is the right button for sending people somewhere: are any of ours chosen, and no tool in hand?"
  []
  (and (= :select (ui/mode)) (= :ours (choosing/kind @world/world (ui/chosen)))))

(defn lined-up
  "PURE: {id cell}: where those of `ids` who take orders go when they are to stand along the line between two
   points."
  [w ids from to]
  (let [people (those-who-obey w ids)]
    (formation/spread w people (formation/line from to (count people)))))

(defn line-up!
  "Send the chosen to stand along the line between two points, in cells. Nothing, if they are not people of
   ours any more: they may have died while the line was drawn, or something else was chosen."
  [from to]
  (when (orders?)
    (order! (fn [w ids]
              (reduce-kv (fn [w id cell] (go-there w {:id id} cell)) w (into (sorted-map) (lined-up w ids from to))))
            to)))

(defn take-box!
  "Choose what is in the box between two points, in cells with fractions: see choosing/boxed. An empty one
   leaves nothing chosen, unless it is to `add?`."
  [from to add?]
  (let [[ids left-out] (choosing/boxed @world/world (ui/chosen) from to add?)]
    (ui/choose! ids left-out))
  nil)

(defn double-click!
  "Choose all that are like entity `id` and in view, that is between two points."
  [id from to]
  (when-let [[ids left-out] (choosing/alike @world/world id from to)]
    (ui/choose! ids left-out))
  nil)

(defn right-click!
  "RimWorld right-click. With a tool armed it only disarms the tool. With PEOPLE
   of ours chosen it is an order to each of them: the first of those plugged in at the point :command that
   the tile can be meant for, and in the end to go there, each to a cell of their own (sim.formation).
   When none can, a word at the mouse says why and they stay chosen. Somebody in a state they cannot
   help, down or breaking down, takes no orders (think/obeys?). With neither, there is nobody to order, so it steps back
   toward the default view (ui/back-out!): deselect the stranger, tree, item or zone, then
   close the build menu."
  [tx ty]
  (if (orders?)
    (order! #(order-all %1 %2 [tx ty]) [(+ 0.5 (double tx)) (+ 0.5 (double ty))])
    (ui/back-out!))
  nil)

(defn- ask!
  "Ask the player whether action `id` is really to be done with `ids`, if there are any."
  [id ids]
  (when (seq ids) (ui/ask! {:action id :ids (vec ids)})))

(defn act!
  "Do action `id` (point :action) with the chosen, and ask about those with whom it is not done just so."
  [id]
  (let [ids (ui/chosen) w @world/world]
    (swap! world/world actions/act id ids)
    (ask! id (keys (actions/questions w id ids))))
  nil)

(defn answer-question!
  "What is asked in the middle of the window is done after all, or not."
  [yes?]
  (when-let [{:keys [action ids]} (ui/asking)]
    (ui/ask! nil)
    (when yes? (swap! world/world actions/act action ids {:sure? true})))
  nil)

(defn- deselect-gone-zone!
  "Nothing is selected any more if that was a zone which is not there now."
  []
  (when-let [id (ui/selected-zone)]
    (when-not (zone/zone @world/world id)
      (ui/select! nil))))

(defn- paint-zone!
  "Zone the dragged rectangle (tile coords `start`..`current`) as `kind`, see zone/paint, and
   select the zone it went to, so that its pane shows what can be set. It is added to the
   selected zone if it touches that one, and starts a new zone if not, as in RimWorld; with
   none selected, to one that it touches. One click on a zone of the kind selects that.
   There is one of `props` for each ground that is painted, and the zone on the first of them is selected."
  [kind start current props]
  (let [into-id  (ui/selected-zone)
        paint    (fn [w]
                   (reduce (fn [[w id] props]
                             (let [[w new] (zone/paint w kind start current :into-id into-id :props props)]
                               [w (or id new)]))
                           [w nil] props))
        [before] (swap-vals! world/world #(first (paint %)))
        [_ id]   (paint before)
        clicked  (when (= start current) (zone/zone-at before start))]
    (when-let [id (or id (when (= kind (:kind clicked)) (:id clicked)))]
      (ui/select-zone! id)))
  nil)

(defn commit-stockpile!
  "Make the dragged rectangle a stockpile, or part of one: see paint-zone!."
  [start current]
  (paint-zone! :stockpile start current [nil]))

(defn commit-growing!
  "Make the dragged rectangle a growing zone, or part of one: see paint-zone!. Nothing
   happens where the colony does not know how to grow anything on that ground."
  [start current]
  (paint-zone! :growing start current (for [crop (farming/first-crops @world/world)] {:crop crop})))

(defn erase-zone!
  "Take the dragged rectangle out of the zones of `kind`: the shift-drag twin of painting.
   Zones left empty are dropped."
  [kind start current]
  (swap! world/world zone/remove-cells kind start current)
  (deselect-gone-zone!)
  nil)

(defn grow!
  "Have growing zone `id` sown with `crop`, if the colony knows how and it would grow there. What
   else grows there is cleared."
  [id crop]
  (swap! world/world
         (fn [w]
           (if (some #{crop} (some->> (zone/zone w id) (farming/choices w)))
             (zone/change w id {:crop crop})
             w)))
  nil)

(defn toggle-field!
  "Switch `what` of growing zone `id` off, or on again: :sow?, sowing (what is ripe is
   harvested all the same), or :cut?, cutting the other plants in it."
  [id what]
  (swap! world/world #(zone/change % id {what (not (get (zone/zone % id) what true))}))
  nil)

(defn delete-zone!
  "Remove zone `id`, leaving all that lies or grows there."
  [id]
  (swap! world/world zone/remove-zone id)
  (ui/select! nil)
  nil)

(defn can-place?
  "May the player put `def-id` at `origin`: does the colony know how to build it (see
   sim.research/locked-by), which it never does for a :found-only? thing, is every cell of its footprint free,
   and all of it ground that it can stand :on, where the def names some? `size` defaults to the def's own
   :size. What the build cursor shows and every build command obeys."
  ([world def-id origin] (can-place? world def-id origin (:size (defs/thing def-id) [1 1])))
  ([world def-id origin size]
   (let [{:keys [found-only? on]} (defs/thing def-id)
         ground (fn [[x y]] (tile/tile-at (:grid world) x y))]
     (and (not found-only?)
          (nil? (research/locked-by world def-id))
          (can-build? world origin size)
          (or (nil? on) (every? (comp on ground) (entity/footprint {:pos origin :size size})))))))

(defn- add-blueprint
  "World with `blueprint` in it. No zone goes on under something that will block the way."
  [w blueprint]
  (reduce (fn [w cell] (zone/remove-cells w cell cell))
          (entity/add-entity w blueprint)
          (when (:blocks-path? (defs/thing (:def blueprint)))
            (filter #(zone/cell-zoned? w %) (entity/footprint blueprint)))))

(defn build!
  "Designate one `def-id` at tile [tx ty], if can-place?: a BLUEPRINT that colonists
   bring material to and then build. Until it is built it neither blocks paths nor acts
   as a portal."
  [def-id tx ty]
  (swap! world/world
         (fn [w]
           (if (can-place? w def-id [tx ty])
             (add-blueprint w (entity/make-blueprint def-id [tx ty]))
             w)))
  (deselect-gone-zone!)
  nil)

(defn build-wall!     "Designate a stone wall. See build!."  [tx ty] (build! :wall tx ty))
(defn build-door!     "Designate a 1x1 door. See build!."    [tx ty] (build! :door tx ty))
(defn build-campfire! "Designate a campfire. See build!."    [tx ty] (build! :campfire tx ty))

(defn build-line!
  "Swap in a LINE of blueprints of buildable `def-id` along the dragged line
   (start..current, clamped to a dominant-axis line by line-span). Each cell becomes
   its OWN 1x1 blueprint, placed only where can-place? holds, so dragging across an
   obstacle fills the buildable cells and silently skips the rest. A click (zero-
   length drag) designates one. For what is built :by :line, such as walls."
  [def-id start current]
  (let [[[ox oy] [w h]] (line-span start current)
        ox (long ox) oy (long oy)
        cells (for [dy (range h) dx (range w)] [(+ ox (long dx)) (+ oy (long dy))])]
    (swap! world/world
           (fn [wd]
             (reduce (fn [wd' cell]
                       (if (can-place? wd' def-id cell)
                         (add-blueprint wd' (entity/make-blueprint def-id cell))
                         wd'))
                     wd
                     cells)))
    (deselect-gone-zone!)
    nil))

(defn build-span!
  "Designate ONE `def-id` along the dragged line (start..current, clamped to a line
   by line-span) as a BLUEPRINT, if its whole footprint is buildable. The drag's
   length becomes its :size, so this is how a multi-cell gate is designated;
   a click (zero-length drag) designates a 1x1 one. For what is built :by :span."
  [def-id start current]
  (let [[origin size] (line-span start current)]
    (swap! world/world
           (fn [w]
             (if (can-place? w def-id origin size)
               (entity/add-entity w (assoc (entity/make-blueprint def-id origin) :size size))
               w))))
  nil)

(defn- buildings-on
  "The buildings that the dragged line (start..current) touches with any of their cells."
  [wd start current]
  (let [[[ox oy] [w h]] (line-span start current)
        ox (long ox) oy (long oy)]
    (distinct (for [dy (range h) dx (range w)
                    :let  [b (building-at wd (+ ox (long dx)) (+ oy (long dy)))]
                    :when b]
                b))))

(defn take-down-span
  "Pure: world `wd` with every building that the dragged line (start..current) touches ordered down, see
   orders/take-down, but for those about which the player is to be asked first. One nobody can see is left
   alone, or a drag across the mountain would find it."
  [wd start current]
  (reduce orders/take-down wd (remove #(orders/warning wd %) (buildings-on wd start current))))

(defn deconstruct-span!
  "Order down every building intersecting the dragged line (start..current), see
   take-down-span, and ask about those that are left out. The shift-drag erase twin of build-span!."
  [start current]
  (let [w @world/world]
    (swap! world/world take-down-span start current)
    (ask! :take-down (keys (actions/questions w :take-down (map :id (buildings-on w start current))))))
  nil)

(defn deconstruct-building!
  "Order down the building at tile [tx ty], if any (wall or door alike). See orders/take-down."
  [tx ty]
  (deconstruct-span! [tx ty] [tx ty]))

(defn cancel-deconstruct!
  "Let the building at tile [tx ty] stand after all: the shift-click twin of
   deconstruct-building!."
  [tx ty]
  (swap! world/world
         (fn [w]
           (if-let [b (building-at w tx ty)] (orders/leave-standing w b) w)))
  nil)

(defn mark-containers
  "Pure: set (`on?` true) or clear the :open? mark on every sealed container that the
   rectangle spanned by `start`..`current` touches, see orders/open-up."
  [w start current on?]
  (let [cells (zone/cells-in-rect start current)]
    (reduce (fn [w b]
              (if (and (entity/sealed? b) (some cells (entity/footprint b)))
                (orders/open-up w b on?)
                w))
            w
            (entity/buildings w))))

(defn designate-open!
  "Have every sealed container in the dragged rectangle opened."
  [start current]
  (swap! world/world mark-containers start current true)
  nil)

(defn cancel-open!
  "Leave every container in the dragged rectangle shut: the shift-drag twin of
   designate-open!."
  [start current]
  (swap! world/world mark-containers start current false)
  nil)

(defn mark-plants
  "Pure: set (`on?` true) or clear (`on?` false) the :chop? mark on every plant in the
   rectangle spanned by `start`..`current` that `order` is for (flora/order: :chop fells
   trees, :harvest picks bushes), see orders/plant."
  [w order start current on?]
  (let [cells (zone/cells-in-rect start current)]
    (reduce (fn [w t]
              (if (and (cells (:pos t)) (= order (flora/order t)))
                (orders/plant w t on?)
                w))
            w
            (entity/trees w))))

(defn designate-chop!
  "Mark every tree in the dragged rectangle for chopping. The world-side of the
   chop designator tool (a drag marquee, like stockpile zoning)."
  [start current]
  (swap! world/world mark-plants :chop start current true)
  nil)

(defn cancel-chop!
  "Clear the chop designation on every tree in the dragged rectangle: the shift-
   drag erase twin of designate-chop!."
  [start current]
  (swap! world/world mark-plants :chop start current false)
  nil)

(defn designate-harvest!
  "Mark every ripe bush in the dragged rectangle for picking, once."
  [start current]
  (swap! world/world mark-plants :harvest start current true)
  nil)

(defn cancel-harvest!
  "Clear the mark on every bush in the dragged rectangle: the shift-drag twin of
   designate-harvest!."
  [start current]
  (swap! world/world mark-plants :harvest start current false)
  nil)

(defn mark-mine
  "Pure: add (`on?` true) / remove (false) :mine-cells for every cell of the rect spanned by
   `start`..`current` that an order to mine can stand on (gloom/diggable?); the others are
   ignored. World -> world. The mark is plain world state, so it saves for free, and a
   mined-out cell is cleared by the :mine job. One that turns out not to be rock shows no
   more and is nobody's work."
  [w start current on?]
  (let [cells (zone/cells-in-rect start current)]
    (if on?
      (update w :mine-cells (fnil into #{}) (filter (fn [[x y]] (gloom/diggable? w x y))) cells)
      (update w :mine-cells #(reduce disj (or % #{}) cells)))))

(defn designate-mine!
  "Mark every rock cell in the dragged rectangle for mining. The world-side of the
   mine designator tool (a drag marquee, like the chop designator)."
  [start current]
  (swap! world/world mark-mine start current true)
  nil)

(defn cancel-mine!
  "Clear the mine designation on every cell in the dragged rectangle: the shift-drag
   erase twin of designate-mine!."
  [start current]
  (swap! world/world mark-mine start current false)
  nil)

(defn- mark-passable-cells
  "Pure: add (`on?` true) / remove (false) the rect's in-bounds PASSABLE cells in
   the world-level set at `set-key`. Shared by the roof-area / no-roof designators.
   The gesture ignores rock, and a cave nobody has found, which it would give away."
  [w set-key start current on?]
  (let [{:keys [width height] :as grid} (:grid w)]
    (reduce (fn [w [x y :as cell]]
              (cond
                (not (and (tile/in-bounds? width height x y)
                          (tile/passable? (tile/tile-at grid x y))
                          (not (gloom/hidden? w cell)))) w
                on?   (update w set-key (fnil conj #{}) cell)
                :else (update w set-key (fnil disj #{}) cell)))
            w
            (zone/cells-in-rect start current))))

(defn designate-roof!
  "Mark every passable cell in the dragged rectangle as a manual ROOF area
   (:roof-cells): a pawn with Build work roofs them even if they are not an
   enclosed room (open or pillar builds)."
  [start current]
  (swap! world/world mark-passable-cells :roof-cells start current true)
  nil)

(defn cancel-roof!
  "Clear the roof-area designation in the rectangle: the shift-drag erase twin."
  [start current]
  (swap! world/world mark-passable-cells :roof-cells start current false)
  nil)

(defn designate-no-roof!
  "Mark every passable cell in the dragged rectangle as a NO-ROOF area
   (:no-roof-cells, RimWorld's Remove Roof): suppresses auto-roof there and queues
   any existing thin roof for teardown by a pawn."
  [start current]
  (swap! world/world mark-passable-cells :no-roof-cells start current true)
  nil)

(defn cancel-no-roof!
  "Clear the no-roof designation in the rectangle: the shift-drag erase twin."
  [start current]
  (swap! world/world mark-passable-cells :no-roof-cells start current false)
  nil)

(defn set-work-priority!
  "Give work type `wt-id` the priority `p` for pawn `pawn-id`: 1 comes first, 4 last, 0 is never."
  [pawn-id wt-id p]
  (swap! world/world entity/update-entity pawn-id assoc-in [:work-priorities wt-id] p)
  nil)

(defn cycle-work-priority!
  "Cycle pawn `pawn-id`'s priority for work-type `wt-id` to the next value
   (think/next-priority: 1->2->3->4->off->1). What a click in the Work pane does; the
   world-mutating bridge, like the build verbs."
  [pawn-id wt-id]
  (swap! world/world entity/update-entity pawn-id
         (fn [p] (assoc-in p [:work-priorities wt-id]
                           (think/next-priority (get-in p [:work-priorities wt-id])))))
  nil)

(defn answer-letter!
  "Change the world by (f world id), the :do of one of `letters/answers` to letter `id`, on the map it came from,
   and close the dialog if it was showing that letter. World writes, so the letter dialog's verbs live here at the
   bridge (opening a letter is pure view state and calls
   ui/set-open-letter! directly)."
  [f id]
  (swap! world/world (fn [w] (maps/on w (:map (letters/by-id w id) (maps/here w)) f id)))
  (when (= id (ui/open-letter))
    (ui/set-open-letter! nil))
  nil)

(defn dismiss-letter!
  "Remove letter `id` from the feed."
  [id]
  (answer-letter! letters/dismiss id))

(defn accept-joiner!
  "The person asking in letter `id` may join."
  [id]
  (answer-letter! storyteller/welcome id))

(defn reject-joiner!
  "The person asking in letter `id` is turned away."
  [id]
  (answer-letter! storyteller/turn-away id))

(defn change-terms!
  "This game goes on by `choice` (sim.terms), and the next one is offered the same."
  [choice]
  (swap! world/world storyteller/change choice)
  (settings/choose! :terms choice)
  nil)

(defn toggle-research!
  "Research `node` from now on, or stop if it is already the one being researched."
  [node]
  (swap! world/world #(research/choose % (when-not (= node (research/current %)) node)))
  nil)
