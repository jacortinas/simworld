(ns sim.screens.play
  "The :play screen. Draws the world under the world cam, then the HUD + panels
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

   UI order (Phase C's overhaul): the HUD bar, then the top-right column
   (overlay toggles, alert stack), the top-center colonist bar, the bottom-left
   column (build menu, detail pane), the top-left Work tab, and the bottom-right
   column (time controls, environment cluster, hover inspect panel). Placement is
   sim.ui.layout's business, not this fn's: every widget asks for its column slot,
   so no widget hardcodes a neighbour's height. Chrome and color are
   sim.ui.panel's business, likewise.

   A system plugs in what it draws at the point :layer, {:id :at :draw :click!}, and
   (draw frame) gets a map of what there is to draw with:
     :batch :pixel :world :now-ms        now-ms is the world's own time, which stops on pause
     :tile-size :bounds                  the cells in view
     :font :font-small :font-title
   :at says when, and under which camera:
     :land    under the world cam, a part of the land itself: under the zones and all signs
     :ground  under the world cam, on the floor: over the terrain and zones, under everybody
     :air     under the world cam, over the bodies, but it gets dark with the world at night
     :marks   under the world cam, over all of that, the night as well: signs for the player
     :screen  under the UI cam: a pane, over the other widgets and under a letter. Its click!
              gets the click before they do

   make-processor wraps sim.input/make-processor with one extra injected
   callback: :on-open-pause-menu (Esc -> app/enter-pause-menu!)."
  (:require
   [sim.app                             :as app]
   [sim.clock                           :as clock]
   [sim.input                           :as input]
   [sim.plug                            :as plug]
   [sim.screens                         :as screens]
   [sim.ui-state                        :as ui]
   [sim.ui.hud                          :as hud]
   [sim.ui.size                         :as size]
   [sim.ui.crash-notice                 :as crash-notice]
   [sim.ui.time-controls                :as time-controls]
   [sim.ui.overlay-toggles              :as overlay-toggles]
   [sim.ui.alert-stack                  :as alert-stack]
   [sim.ui.letter-stack                 :as letter-stack]
   [sim.ui.minimap                      :as minimap]
   [sim.ui.main-tabs                    :as main-tabs]
   [sim.ui.letter-dialog                :as letter-dialog]
   [sim.ui.environment                  :as environment]
   [sim.ui.colonist-bar                 :as colonist-bar]
   [sim.ui.resource-readout             :as resource-readout]
   [sim.ui.colony-plate                 :as colony-plate]
   [sim.ui.pawn-labels                  :as pawn-labels]
   [sim.ui.build-menu                   :as build-menu]
   [sim.ui.work-tab                     :as work-tab]
   [sim.ui.research-tab                 :as research-tab]
   [sim.ui.detail-pane                  :as detail-pane]
   [sim.ui.zone-pane                    :as zone-pane]
   [sim.ui.inspect-panel                :as inspect-panel]
   [sim.ui.systems]
   [sim.render.cull                     :as cull]
   [sim.render.people                   :as people]
   [sim.render.terrain-cache            :as terrain-cache]
   [sim.render.layers.zones             :as zones-layer]
   [sim.render.layers.chop-overlay      :as chop-overlay-layer]
   [sim.render.layers.mine-overlay      :as mine-overlay-layer]
   [sim.render.layers.roof-designation  :as roof-designation-layer]
   [sim.render.layers.items             :as items-layer]
   [sim.render.layers.shadows           :as shadows-layer]
   [sim.render.layers.standing          :as standing-layer]
   [sim.render.layers.particles         :as particles-layer]
   [sim.render.layers.blueprints        :as blueprints-layer]
   [sim.render.layers.lighting          :as lighting-layer]
   [sim.render.layers.water             :as water-layer]
   [sim.render.zsort                    :as zsort]
   [sim.render.layers.selection         :as selection-layer]
   [sim.render.layers.debug             :as debug-layer]
   [sim.render.layers.debug-regions     :as debug-regions-layer]
   [sim.render.layers.debug-pathgrid    :as debug-pathgrid-layer]
   [sim.render.layers.debug-rooms       :as debug-rooms-layer]
   [sim.render.layers.debug-hitboxes    :as debug-hitboxes-layer]
   [sim.render.layers.roof              :as roof-layer]
   [sim.render.layers.build-cursor      :as build-cursor-layer])
  (:import
   (com.badlogic.gdx.graphics Color OrthographicCamera Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

;; Tile size lives in sim.render.gdx (the GL ns owns pixels-per-tile); we
;; pull it in here via the ctx map rather than re-requiring gdx (would be a
;; circular dep).

(defn- draw-plugged!
  "Draw what the systems have for `place`, see the namespace docstring."
  [place frame]
  (doseq [{:keys [at draw]} (plug/entries :layer)]
    (when (= place at) (draw frame))))

(defn draw
  "Render :play. ctx provides GL resources + world/app snapshots + tile-size."
  [{:keys [^SpriteBatch        batch
           ^BitmapFont         font
           ^BitmapFont         font-small
           ^BitmapFont         font-title
           ^Texture            pixel
           ^OrthographicCamera world-cam
           ^OrthographicCamera ui-cam
           tile-size
           world]}]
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
        ;; The frame's depth-sorted bodies, computed ONCE and consumed by the lighting, the
        ;; shadow sub-pass and the body pass. Nobody sees what is in the dark.
        standing (lighting-layer/in-sight world (zsort/standing-entities world bounds tile-size height))
        frame    {:batch batch :pixel pixel :world world :now-ms now-ms
                  :tile-size tile-size :bounds bounds
                  :font font :font-small (or font-small font) :font-title (or font-title font)}]
    ;; Terrain + rock fog come from the FBO cache (sim.render.terrain-cache):
    ;; repainted only where the grid changed (mining), then blitted
    ;; as ONE quad per frame at full fidelity, which retired the per-frame
    ;; cull/LOD computation that used to live here. ensure! must run BEFORE the
    ;; world batch begins (the FBO render pass owns the GL target).
    (terrain-cache/ensure! world tile-size pixel)
    (people/tidy!)                    ; frees textures, so also before any batch
    ;; --- Sync world cam from ui-state data, then draw world layers ---
    (.set (.position world-cam) (float (:x cam)) (float (:y cam)) (float 0.0))
    (set! (.zoom world-cam) (float (:zoom cam)))
    (.update world-cam)
    ;; The light on the screen is added up in a buffer of its own, so before the batch too.
    (lighting-layer/ensure! world standing world-cam tile-size bounds now-ms)
    (.setProjectionMatrix batch (.combined world-cam))
    (.begin batch)
    (.setColor batch Color/WHITE)
    (terrain-cache/draw world batch tile-size)
    ;; The baked water stands still: what moves on it is drawn here.
    (water-layer/draw world batch tile-size (:zoom cam) now-ms)
    (draw-plugged! :land frame)
    ;; Stockpile-zone floor overlay + live drag preview: above terrain, below
    ;; flora/items/pawns so stored items show on top of the zone.
    (zones-layer/draw world batch tile-size pixel)
    ;; Mine-designation tint: a translucent marker on every :mine-cells rock cell.
    (mine-overlay-layer/draw world batch tile-size pixel)
    ;; Roof-area (tan) / no-roof-area (red) designation tints, so painted roof zones
    ;; read before a pawn builds or strips them.
    (roof-designation-layer/draw world batch tile-size pixel)
    (draw-plugged! :ground frame)
    ;; Ground items stay a FLAT layer below the bodies: an item lies on the floor
    ;; and has no silhouette to occlude with (see sim.render.zsort).
    (shadows-layer/draw-under-goods world batch tile-size bounds)
    (items-layer/draw world batch tile-size bounds)
    ;; The depth-sorted bodies: pawns, flora and built structures in ONE pass,
    ;; far-to-near, so a tall plant occludes what stands behind it. The sort runs
    ;; once per frame and feeds two passes: shadows first (so a blob can never
    ;; land on a body already drawn), then the bodies themselves.
    (shadows-layer/draw world batch standing tile-size)
    ;; Night, shade and firelight over all that lies flat; from here on the bodies are lit
    ;; one by one, as they do not lie in their own shadow.
    (lighting-layer/over-ground! batch)
    (lighting-layer/on-bodies! batch)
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
    (chop-overlay-layer/draw world batch tile-size pixel)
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

    ;; --- Fixed UI cam: HUD that ignores pan/zoom ---
    (.setProjectionMatrix batch (.combined ui-cam))
    (.begin batch)
    ;; Colonist name labels FIRST in the UI block: world-anchored (projected
    ;; from the camera each frame) but drawn under the UI cam so the text stays
    ;; crisp at any zoom; everything below draws over them.
    (pawn-labels/draw batch (or font-small font) world tile-size)
    (debug-hitboxes-layer/draw-labels batch (or font-small font) world tile-size)
    (hud/draw batch font pixel world)
    ;; The main-tab row ON the HUD bar (Architect / Work / Menu): the command
    ;; frame. Panes it opens are the widgets below.
    (main-tabs/draw batch font pixel now-ms)
    ;; Top-right overlay toggles, flush with the corner: clickable buttons for the
    ;; path/region/grid/room/roof/hitbox/traffic overlays (also on backtick/F1-F6).
    (overlay-toggles/draw batch font pixel)
    ;; Minimap under the toggles: the terrain FBO blitted small, entity dots,
    ;; and the camera's viewport rectangle. Click warps the camera.
    (minimap/draw batch pixel world tile-size)
    ;; Top-right alert stack, under the toggles: one severity-colored pill per
    ;; firing alert (sim.alerts). Nothing is drawn for a healthy colony;
    ;; critical accent bars breathe by the wall clock, so they do under pause too.
    (alert-stack/draw batch font pixel world (System/currentTimeMillis))
    ;; Right-edge letter stack, below the alert corner: pending event letters
    ;; (sim.letters), newest at the bottom. Quiet when the feed is empty.
    (letter-stack/draw batch font pixel world)
    ;; Top-CENTER colonist bar: one mood-tinted chip per living colonist. Uses the
    ;; small font, since a chip is 58px wide and holds two letters.
    (colonist-bar/draw batch (or font-small font) pixel world)
    ;; Colony name plate, left of the bar's first chip: the settlement's name
    ;; (worldgen's name-pass). Skipped when the top band cannot fit it.
    (colony-plate/draw batch (or font-small font) pixel world)
    (overlay-toggles/draw-tooltip batch (or font-small font) pixel)
    ;; Top-left resource readout, under the Work button: frameless shadowed
    ;; tallies of the colony's item holdings (sim.readout). Quiet when empty.
    (resource-readout/draw batch (or font-small font) world now-ms)
    ;; Bottom-left build menu (RimWorld's Architect): category row + the open
    ;; category's buildables. Arms a tool by setting ui-state/:mode.
    (build-menu/draw batch font (or font-small font) pixel world now-ms)
    ;; Top-left Work tab: a toggle button + (when open) the pawns x work-types
    ;; priority grid (RimWorld's Work tab). Reads per-pawn :work-priorities.
    (work-tab/draw batch font pixel world)
    ;; Bottom-left selection detail pane (RimWorld's inspect pane): tabs (Bio /
    ;; Needs / ...) for the selected PAWN. Drawn after the build menu so it sits on
    ;; top in the shared bottom-left corner; no-op when no pawn is selected.
    (detail-pane/draw batch font pixel world)
    ;; The same corner for a selected ZONE. Only one of the two is ever selected.
    (zone-pane/draw batch (or font-small font) pixel world)
    ;; The bottom-right column, outermost first: the time controls resting on the
    ;; HUD bar, the environment cluster (date / conditions / rates) above them,
    ;; and the hover inspect panel on top of both. All three are right-aligned, so
    ;; the corner reads as one stack (see sim.ui.layout/columns).
    (time-controls/draw batch font pixel)
    (environment/draw batch font font-title pixel world)
    ;; Hover inspect panel: reads (ui/hover). No-op when nothing is hovered.
    (inspect-panel/draw batch font pixel world tile-size)
    (draw-plugged! :screen frame)
    ;; The Research tab, centered: it covers the map, so it draws over every widget
    ;; except a letter.
    (research-tab/draw batch font (or font-small font) pixel world)
    ;; Why time has stopped, when a tick has crashed.
    (crash-notice/draw batch font (or font-small font) pixel (clock/crash))
    ;; The letter dialog LAST: it is modal, so it must draw over every widget
    ;; (its click handler is likewise first in the click chain).
    (letter-dialog/draw batch font (or font-small font) pixel world tile-size)
    (.end batch)))

(defmethod screens/draw-screen :play [_ ctx]
  (draw ctx))

(defn make-processor
  "Build the InputProcessor for the :play screen. Wraps
   sim.input/make-processor with the existing two injected callbacks, plus
   on-open-pause-menu for the Esc key."
  [{:keys [camera-fn tile-size world-fn]}]
  (input/make-processor
   {:camera-fn          camera-fn
    :tile-size          tile-size
    :world-fn           world-fn
    ;; UI eats the click first, in roughly topmost-widget order, and the HUD bar
    ;; is the bottom catch-all: the input-side mirror of the draw z-order.
    :on-ui-click        (fn [px py]
                          (let [[x y] (size/at-px px py)]
                               (or ;; the letter dialog is MODAL: while a
                                      ;; letter is open it consumes everything
                                      (letter-dialog/click! x y tile-size)
                                      (crash-notice/click! x y (clock/crash))
                                      (research-tab/click! x y)
                                      (some (fn [{:keys [click!]}] (when click! (click! x y)))
                                            (rseq (plug/entries :layer)))
                                      (time-controls/click! x y)
                                      ;; The top-right column: overlay toggles at
                                      ;; the corner, then the alert stack under
                                      ;; them. Both sit ON TOP of the world, so
                                      ;; they eat the click before it can become a
                                      ;; world command.
                                      (overlay-toggles/click! x y)
                                      ;; minimap click warps the camera
                                      (minimap/click! x y)
                                      ;; an alert click also centers the camera
                                      ;; on the colonist, hence tile-size
                                      (alert-stack/click! x y tile-size)
                                      ;; a letter click opens the dialog
                                      (letter-stack/click! x y)
                                      ;; top-center: uncontested, so order here is
                                      ;; free; a chip click selects, a double
                                      ;; click also centers the camera.
                                      (colonist-bar/click! x y tile-size)
                                      ;; top-left readout: header clicks fold a
                                      ;; category; any row hit is consumed.
                                      (resource-readout/click! x y)
                                      ;; the detail pane sits on top in the bottom-
                                      ;; left, so it gets first dibs there (over the
                                      ;; build menu) and swallows clicks within it.
                                      (detail-pane/click! x y)
                                      (zone-pane/click! x y)
                                      (build-menu/click! x y)
                                      (work-tab/click! x y)
                                      ;; the tab row sits ON the bar, so it must
                                      ;; run before the bar's catch-all
                                      (main-tabs/click! x y)
                                      (hud/click! x y))))
    :on-toggle-pause    (fn [] (clock/toggle-pause!))
    ;; Selecting a speed un-pauses (RimWorld feel); set-speed! itself is
    ;; pause-orthogonal, the resume! is the UI policy.
    :on-set-speed       (fn [n] (clock/set-speed! n) (clock/resume!))
    :on-open-pause-menu (fn [] (app/enter-pause-menu!))}))
