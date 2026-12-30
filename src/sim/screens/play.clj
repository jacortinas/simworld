(ns sim.screens.play
  "The :play screen. Draws the world under the world cam, then the panes
   under the UI cam. This is the body that USED to live in sim.render.gdx/render.

   World order (Phase B's depth pass replaced the old flora -> items ->
   buildings -> pawns stack):
     terrain+fog (FBO cache) -> zones -> mine/roof designation tints -> shadows
     of items -> items -> shadows of bodies -> night, shade and light on all of that (sim.render.layers.lighting)
     -> the y-SORTED bodies (pawns/flora/built structures), each lit as it is drawn
     -> chop overlay -> blueprints -> selection box -> debug overlays -> roof -> build cursor.
   Three rules hold that order together: flat ground things draw below the sort,
   DESIGNATIONS (chop marks, blueprints) draw above it so a body can never hide
   them, and the light is done before the first player affordance, so night dims the
   world and never the UI.

   Over it, under the UI cam, come the names of people and then the interface: the panes that
   are plugged in for this screen (sim.ui.scene, sim.ui.systems). Where each one goes is told by
   sim.ui.layout, how it looks by sim.ui.panel.

   A system plugs in what it draws on the map at the point :layer, {:id :at :draw}, and
   (draw frame) gets a map of what there is to draw with:
     :batch :pixel :world :now-ms        now-ms is the world's own time, which stops on pause
     :tile-size :bounds                  the cells in view
   :at says when:
     :land    a part of the land itself: under the zones and all signs
     :ground  on the floor: over the terrain and zones, under everybody
     :air     over the bodies, but it gets dark with the world at night
     :marks   over all of that, the night as well: signs for the player, and what glows"
  (:require
   [sim.app                             :as app]
   [sim.clock                           :as clock]
   [sim.input                           :as input]
   [sim.plug                            :as plug]
   [sim.screens                         :as screens]
   [sim.ui-state                        :as ui]
   [sim.ui.action-row                   :as action-row]
   [sim.ui.pawn-labels                  :as pawn-labels]
   [sim.ui.order-labels                 :as order-labels]
   [sim.reload                          :as reload]
   [sim.ui.scene                        :as scene]
   [sim.ui.side-list                    :as side-list]
   [sim.ui.systems]
   [sim.world                           :as world]
   [sim.gloom                           :as gloom]
   [sim.render.ahead                    :as ahead]
   [sim.render.bodies                   :as bodies]
   [sim.render.contact                  :as contact]
   [sim.render.crowd                    :as crowd]
   [sim.render.cull                     :as cull]
   [sim.render.detail                   :as detail]
   [sim.render.far                      :as far]
   [sim.render.people                   :as people]
   [sim.render.ground                   :as ground]
   [sim.render.rock                     :as rock]
   [sim.render.roof-shade               :as roof-shade]
   [sim.render.sharp                    :as sharp]
   [sim.render.terrain-cache            :as terrain-cache]
   [sim.render.layers.zones             :as zones-layer]
   [sim.render.layers.chop-overlay      :as chop-overlay-layer]
   [sim.render.layers.mine-overlay      :as mine-overlay-layer]
   [sim.render.layers.roof-designation  :as roof-designation-layer]
   [sim.render.layers.goods             :as goods-layer]
   [sim.render.layers.shadows           :as shadows-layer]
   [sim.render.layers.standing          :as standing-layer]
   [sim.render.layers.particles         :as particles-layer]
   [sim.render.layers.blueprints        :as blueprints-layer]
   [sim.render.layers.lighting          :as lighting-layer]
   [sim.render.layers.water             :as water-layer]
   [sim.render.water                    :as water]
   [sim.render.layers.selection         :as selection-layer]
   [sim.render.frames                   :as frames]
   [sim.render.photo                    :as photo]
   [sim.render.layers.debug             :as debug-layer]
   [sim.render.layers.debug-regions     :as debug-regions-layer]
   [sim.render.layers.debug-pathgrid    :as debug-pathgrid-layer]
   [sim.render.layers.debug-rooms       :as debug-rooms-layer]
   [sim.render.layers.debug-hitboxes    :as debug-hitboxes-layer]
   [sim.render.layers.roof              :as roof-layer]
   [sim.render.layers.build-cursor      :as build-cursor-layer])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color OrthographicCamera Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

;; What nearly every layer asks of a world, and what is slow to make when somebody digs or builds.
(ahead/look-at! :people crowd/of)
(ahead/look-at! :land (fn [{:keys [grid] :as world}]
                        (rock/outline grid (ground/ground-seed world))
                        (water/waves grid)
                        (contact/cover world)
                        (gloom/levels world)
                        (roof-shade/levels world)
                        (bodies/standing world)))

;; Tile size lives in sim.render.gdx (the GL ns owns pixels-per-tile); we
;; pull it in here via the ctx map rather than re-requiring gdx (would be a
;; circular dep).

(defn- draw-plugged!
  "Draw what the systems have for `place`, see the namespace docstring."
  [place frame]
  (doseq [{:keys [at draw]} (plug/entries :layer)]
    (when (= place at) (draw frame))))

(defn- density
  "Real pixels for each pixel of the window."
  ^double []
  (let [g Gdx/graphics w (.getWidth g)]
    (if (pos? w) (/ (double (.getBackBufferWidth g)) w) 1.0)))

(defn draw
  "Render :play. ctx provides GL resources + world/app snapshots + tile-size. With :still? true
   another screen lies over this one: the panes are as they were and answer to nothing."
  [{:keys [^SpriteBatch        batch
           ^Texture            pixel
           ^OrthographicCamera world-cam
           ^OrthographicCamera ui-cam
           tile-size
           world
           still?]}]
  (ui/forget-gone! (:entities @world/world))   ; the one there is, not the one that is drawn
  (let [cam    (ui/camera)
        ;; Every picture that moves goes by the world's own time, so a paused world
        ;; stands still, and so do the same pictures on buttons.
        now-ms (clock/world-ms world)
        grid   (:grid world)
        height (long (:height grid))
        vw     (.viewportWidth world-cam)
        vh     (.viewportHeight world-cam)
        ;; Viewport geometry, computed ONCE per frame and shared: `bounds` is the
        ;; clamped tile rect the item and standing passes cull against.
        bounds (cull/visible-bounds cam vw vh tile-size (:width grid) height)
        ;; How finely all of it is drawn.
        {:keys [edges]} (detail/look! (:zoom cam) (density))
        ;; Far away what stands and lies still comes from pictures.
        far?     (far/ensure! world tile-size bounds)
        ;; The frame's depth-sorted bodies, computed ONCE and consumed by the lighting, the
        ;; shadow sub-pass and the body pass. Nobody sees what is in the dark.
        standing (bodies/in-frame world bounds far?)
        frame    {:batch batch :pixel pixel :world world :now-ms now-ms
                  :tile-size tile-size :bounds bounds}
        ;; What of the ground was painted anew: rects, :all or nil.
        painted  (terrain-cache/ensure! world tile-size pixel)]
    ;; Terrain + rock fog come from the FBO cache (sim.render.terrain-cache):
    ;; repainted only where the grid changed (mining), then blitted
    ;; as ONE quad per frame at full fidelity, which retired the per-frame
    ;; cull/LOD computation that used to live here. ensure! must run BEFORE the
    ;; world batch begins (the FBO render pass owns the GL target).
    (sharp/ensure! world tile-size pixel vw vh painted)
    (people/tidy!)                    ; changes textures, so also before any batch
    ;; --- Sync world cam from ui-state data, then draw world layers ---
    (.set (.position world-cam) (float (:x cam)) (float (:y cam)) (float 0.0))
    (set! (.zoom world-cam) (float (:zoom cam)))
    (.update world-cam)
    ;; The light on the screen is added up in a buffer of its own, so before the batch too.
    (lighting-layer/ensure! world (bodies/people standing) world-cam tile-size bounds now-ms (and painted (not= :all painted)))
    (.setProjectionMatrix batch (.combined world-cam))
    (lighting-layer/below!)
    (.begin batch)
    (.setColor batch Color/WHITE)
    (terrain-cache/draw world batch tile-size)
    (sharp/draw world batch tile-size)   ; the same ground, finer, where the camera is close
    ;; The baked water stands still: what moves on it is drawn here.
    (water-layer/draw world batch tile-size bounds (:zoom cam) now-ms)
    (draw-plugged! :land frame)
    ;; Stockpile-zone floor overlay + live drag preview: above terrain, below
    ;; flora/items/pawns so stored items show on top of the zone.
    (zones-layer/draw world batch tile-size bounds pixel)
    ;; Mine-designation tint: a translucent marker on every :mine-cells rock cell.
    (mine-overlay-layer/draw world batch tile-size bounds pixel)
    ;; Roof-area (tan) / no-roof-area (red) designation tints, so painted roof zones
    ;; read before a pawn builds or strips them.
    (roof-designation-layer/draw world batch tile-size bounds pixel)
    (draw-plugged! :ground frame)
    ;; Ground items stay a FLAT layer below the bodies: an item lies on the floor
    ;; and has no silhouette to occlude with (see sim.render.zsort).
    (goods-layer/draw world batch tile-size bounds edges (not far?))
    ;; The depth-sorted bodies: pawns, flora and built structures in ONE pass,
    ;; far-to-near, so a tall plant occludes what stands behind it. The sort runs
    ;; once per frame and feeds two passes: shadows first (so a blob can never
    ;; land on a body already drawn), then the bodies themselves.
    (shadows-layer/draw world batch standing edges tile-size)
    ;; Night, shade and firelight over all that lies flat; from here on the bodies are lit
    ;; one by one, as they do not lie in their own shadow.
    (lighting-layer/over-ground! batch)
    (lighting-layer/on-bodies! batch)
    (when far? (far/draw world batch tile-size bounds))
    (standing-layer/draw world batch standing tile-size height now-ms)
    ;; Ambient life (render-only): butterflies over the flower decals
    ;; and smoke off the fires. ABOVE the bodies, because they are airborne and
    ;; pass over pawns and walls; and lit like them, because they are still objects in the
    ;; world (a puff of smoke should be lit warm by its own fire).
    (particles-layer/draw world batch tile-size bounds now-ms)
    (draw-plugged! :air frame)
    ;; Everything below is a sign for the player, and as easy to read by night as by day.
    (lighting-layer/plain! batch)
    ;; Chop and deconstruct tint: a translucent marker on every tree and building that
    ;; is to come down. ABOVE the bodies, for the blueprint reason: a designation must
    ;; stay readable, and trees and walls draw over their own cells.
    (chop-overlay-layer/draw world batch tile-size bounds pixel)
    ;; Blueprints (unbuilt designations) ghosted ABOVE the bodies: a planned
    ;; wall/door is a UI affordance over the world, not an object in it, so it
    ;; must stay legible under a pawn standing on it. Needs the 1px pixel for the
    ;; progress bar.
    (blueprints-layer/draw world batch tile-size pixel now-ms)
    (draw-plugged! :marks frame)
    ;; Selection box: world-space marker around the selected entity's tile (any
    ;; kind), reusing the 1px texture. Before the debug overlay so a debug path
    ;; still draws on top of the box.
    (selection-layer/draw world batch tile-size pixel)
    (debug-layer/draw world batch tile-size pixel)
    ;; Debug overlays: region tints and pathgrid blocked-cell wash. Drawn after
    ;; the path overlay so region/pathgrid sit above paths visually but below
    ;; the build cursor (which must be on top of everything).
    (debug-regions-layer/draw world batch tile-size pixel)
    (debug-pathgrid-layer/draw world batch tile-size pixel)
    ;; Rooms overlay (F3): per-room tint, enclosed rooms brighter than outdoors.
    (debug-rooms-layer/draw world batch tile-size pixel)
    ;; Roof overlay (F4, and with a roof tool in hand): which cells have a roof.
    (roof-layer/draw world batch tile-size pixel)
    ;; Hitbox overlay (F5): everything one can click on, by its real shape.
    (debug-hitboxes-layer/draw world batch bounds tile-size pixel)
    ;; Build cursor: single-cell indicator on top of all world layers so the
    ;; placement preview is never obscured.
    (build-cursor-layer/draw world batch tile-size pixel)
    (.end batch)
    (photo/look! still?)

    ;; --- The camera of the interface, which ignores pan and zoom ---
    (.setProjectionMatrix batch (.combined ui-cam))
    (.begin batch)
    ;; Names first: they are found from the camera anew in every frame, but drawn under the UI
    ;; cam, so they are sharp at any zoom, and every pane lies over them.
    (pawn-labels/draw batch world tile-size)
    (order-labels/draw batch world tile-size)
    (debug-hitboxes-layer/draw-labels batch world tile-size)
    (frames/draw batch)
    (if still?
      (scene/draw-still! batch :play world tile-size now-ms (System/currentTimeMillis))
      (scene/draw! batch :play world tile-size now-ms (System/currentTimeMillis)))
    (.end batch)))

(defmethod screens/draw-screen :play [_ ctx]
  (draw ctx))

(defn make-processor
  "Build the InputProcessor for the :play screen: sim.input's, told about the panes, the clock
   and the pause menu, none of which it knows."
  [{:keys [camera-fn tile-size world-fn]}]
  (input/make-processor
   {:camera-fn          camera-fn
    :tile-size          tile-size
    :world-fn           world-fn
    :on-pane?           (fn [point] (scene/on-pane? point))
    :on-pane-click      (fn [point button] (scene/click! point button))
    :on-pane-drag       (fn [point] (scene/drag! point))
    :on-release         (fn [] (scene/release!))
    :on-pane-wheel      (fn [point amount] (scene/wheel! point amount))
    :on-next-need       (fn [] (side-list/next-need! tile-size))
    :on-toggle-pause    (fn [] (clock/toggle-pause!))
    :on-reload          (fn [] (reload/now!))
    ;; Choosing a speed lets time go on; set-speed! by itself leaves a pause alone.
    :on-set-speed       (fn [n] (clock/set-speed! n) (clock/resume!))
    :on-letter          (fn [k] (when-not (scene/modal?) (when (action-row/press-key! k tile-size) (scene/stale!) true)))
    :on-open-pause-menu (fn [] (app/enter-pause-menu!))}))
