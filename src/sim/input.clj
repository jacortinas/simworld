(ns sim.input
  "Mouse/keyboard input → ui-state + command dispatch.

   libGDX delivers discrete events (scroll, click, drag) through an
   InputProcessor. We proxy InputAdapter (a no-op base implementing every
   method) and override only the ones we care about. Continuous input
   (held arrow keys for panning) is polled in the render loop instead —
   see sim.render.gdx.

   RimWorld mapping:
     left-click   → UI hit-test first; if nothing caught it, select who or what is
                    under the mouse (people by their drawn body)
                    (in zoning mode: left-DRAG paints a stockpile rectangle;
                     SHIFT+left-DRAG erases cells from existing stockpiles)
     right-click  → disarm the active tool; else order the selected pawn; else
                    step back to the default view (sim.command/right-click!)
     middle-drag  → pan
     wheel        → zoom
     space        → toggle pause
     1 / 2 / 3    → set sim speed (slow / medium / fast)
     Z            → enter stockpile zoning mode
     B            → enter wall build mode
     O            → enter door build mode
     Esc          → cancel the active zoning tool; else open the pause menu
     mouse-move   → record hovered tile (sim.ui-state/set-hover!)

   UI-eats-the-click: on-screen widgets (the pause button) live in fixed
   screen space and sit ON TOP of the world visually. Input mirrors that
   z-order — a left click is offered to the HUD first, and only falls
   through to a world command if the HUD didn't consume it.

   Events fire on the GL thread, same as render, so swap!-ing the atoms is
   safe with no extra coordination."
  (:require
   [sim.command  :as command]
   [sim.tools    :as tools]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx Gdx InputAdapter Input$Buttons Input$Keys)
   (com.badlogic.gdx.graphics OrthographicCamera)
   (com.badlogic.gdx.math Vector3)))

(set! *warn-on-reflection* true)

(def ^:private tool-keys
  "Keycode -> the ui-state :mode it enters. The keyboard half of a tool (libGDX
   keys here, behavior in sim.tools). Now EMPTY: the bottom-left build menu
   (sim.ui.build-menu) is the entry point for placement tools, so the old per-key
   modes (B wall, O door, Z stockpile) were retired. The map + the keyDown lookup
   stay as the seam to re-add an accelerator key later (one entry, no new branch)."
  {})

(defn- shift-down?
  "Is either Shift key currently held? Polled from live libGDX input — used to
   pick the erase variant of a zoning drag at the moment it begins."
  []
  (or (.isKeyPressed Gdx/input (int Input$Keys/SHIFT_LEFT))
      (.isKeyPressed Gdx/input (int Input$Keys/SHIFT_RIGHT))))

(defn- screen->point
  "Unproject a screen click through the world camera to a point [x y] in tiles, y down.
   This is the inverse of rendering: the same camera matrix that placed the
   tile on screen, run backwards, tells us which spot the pixel shows, so it stays
   correct under any pan/zoom. The (height - y) term undoes the Y-flip the layers apply
   when drawing."
  [^OrthographicCamera camera tile-size height screen-x screen-y]
  (let [v (Vector3. (float screen-x) (float screen-y) (float 0))]
    (.unproject camera v)
    (let [ts (double tile-size)]
      [(/ (.x v) ts) (- (double height) (/ (.y v) ts))])))

(defn- point->tile
  "The tile [tx ty] a point lies in."
  [[x y]]
  [(long (Math/floor (double x))) (dec (long (Math/ceil (double y))))])

(defn- screen->tile [camera tile-size height screen-x screen-y]
  (point->tile (screen->point camera tile-size height screen-x screen-y)))

(defn make-processor
  "Build the InputProcessor from an opts map:
     :camera-fn            -> live world OrthographicCamera (to unproject clicks)
     :tile-size            -> tile pixel size
     :world-fn             -> current world value (for grid height)
     :on-ui-click          -> (fn [sx sy] -> consumed?) offered every left click
                              BEFORE it becomes a world command
     :on-toggle-pause      -> (fn []) invoked on the space key
     :on-set-speed         -> (fn [mult]) invoked on the 1/2/3 keys (optional)
     :on-open-pause-menu   -> (fn []) invoked on the Escape key (optional)

   on-ui-click / on-toggle-pause / on-set-speed / on-open-pause-menu are
   injected (rather than required) so this namespace stays decoupled from the
   clock, the HUD, and the game loop: easy to test with stub fns."
  [{:keys [camera-fn tile-size world-fn on-ui-click on-toggle-pause on-set-speed on-open-pause-menu]}]
  (let [drag (atom nil)]            ; {:button b :x sx :y sy}
    (proxy [InputAdapter] []
      (scrolled [_amount-x amount-y]
        (ui/zoom-by! (if (pos? (double amount-y)) 1.1 0.9))
        true)

      ;; Cursor moved with no button down: record the hovered tile so the
      ;; inspect panel can read it. Returns false — hover must NEVER consume
      ;; the event. Calls ui/set-hover! directly (we already depend on
      ;; sim.ui-state), same precedent as backtick->debug. Stores raw,
      ;; possibly off-map coords; sim.inspect bounds-checks.
      (mouseMoved [screen-x screen-y]
        (let [height (long (:height (:grid (world-fn))))
              point  (screen->point (camera-fn) tile-size height screen-x screen-y)]
          (ui/set-hover! (point->tile point) point))
        false)

      (keyDown [keycode]
        (let [kc (int keycode)]
          (if-let [m (tool-keys kc)]
            (do (ui/set-mode! m) true)              ; enter a placement tool (data-driven)
            (condp = kc
              ;; space → pause is INJECTED (on-toggle-pause) to keep this ns from
              ;; importing sim.clock. The debug toggle is called DIRECTLY because
              ;; we already depend on sim.ui-state (zoom/pan) -- no new coupling.
              Input$Keys/SPACE  (do (when on-toggle-pause (on-toggle-pause)) true)
              ;; 1/2/3 set sim speed (1x / 5x / 15x, matching the time-controls
              ;; buttons). Injected (on-set-speed) for the same reason space is:
              ;; keep this proxy from importing sim.clock.
              Input$Keys/NUM_1  (do (when on-set-speed (on-set-speed 1.0))  true)
              Input$Keys/NUM_2  (do (when on-set-speed (on-set-speed 5.0))  true)
              Input$Keys/NUM_3  (do (when on-set-speed (on-set-speed 15.0)) true)
              Input$Keys/GRAVE  (do (ui/toggle-debug!) true)   ; backtick ` : debug overlay
              Input$Keys/F1     (do (ui/toggle-debug-regions?) true)     ; toggle region overlay
              Input$Keys/F2     (do (ui/toggle-debug-pathgrid?) true)    ; toggle pathgrid overlay
              Input$Keys/F3     (do (ui/toggle-debug-rooms?) true)       ; toggle rooms overlay
              Input$Keys/F4     (do (ui/toggle-debug-roof?) true)        ; toggle roof (indoor/outdoor) overlay
              Input$Keys/F5     (do (ui/toggle-debug-hitboxes?) true)    ; toggle hitbox overlay
              Input$Keys/F6     (do (ui/next-traffic-view!) true)        ; traffic: people, ways, off
              ;; Escape is context-sensitive (RimWorld backs out a level at a time):
              ;; close the Research tab (it covers the map), disarm the active tool,
              ;; collapse an open build-menu category, close the Work tab, and only
              ;; with none of those open the pause menu.
              Input$Keys/ESCAPE (do (cond
                                      (ui/research-tab-open?) (ui/toggle-research-tab!)
                                      (tools/tool (ui/mode))  (do (ui/set-mode! :select) (ui/clear-drag!))
                                      (ui/build-menu-open)    (ui/set-build-menu-open! nil)
                                      (ui/work-tab-open?)     (ui/toggle-work-tab!)
                                      :else                   (when on-open-pause-menu (on-open-pause-menu)))
                                    true)
              false))))

      (touchDown [screen-x screen-y _pointer button]
        (reset! drag {:button button :x screen-x :y screen-y})
        (if (and (= (int button) Input$Buttons/LEFT)
                 on-ui-click
                 (on-ui-click screen-x screen-y))
          true                        ; HUD consumed the click — no world cmd
          (do
            (let [height  (long (:height (:grid (world-fn))))
                  point   (screen->point (camera-fn) tile-size height screen-x screen-y)
                  [tx ty] (point->tile point)]
              (condp = (int button)
                ;; Left press: if a placement tool owns this mode, a drag tool
                ;; begins a rectangle and a click tool fires immediately; with no
                ;; tool active it is the default select command. Right press backs
                ;; out of any active tool, else orders the selected pawn.
                Input$Buttons/LEFT
                (if-let [t (tools/tool (ui/mode))]
                  (if (:drag? t)
                    ;; Shift held at drag-start makes this an ERASE drag; the flag
                    ;; sticks for the whole drag (drives preview color + commit).
                    (ui/set-drag! {:start [tx ty] :current [tx ty] :erase? (shift-down?)})
                    ((:on-click t) tx ty (shift-down?)))
                  (command/left-click! tx ty point (ui/click-slack tile-size)))

                Input$Buttons/RIGHT
                (cond
                  ;; The letter dialog is MODAL, and only LEFT clicks flow
                  ;; through on-ui-click, so the right button must honor the
                  ;; modality here: close the dialog, never a move order.
                  (ui/open-letter)        (ui/set-open-letter! nil)
                  ;; so does the Research tab, which covers the middle of the map
                  (ui/research-tab-open?) (ui/toggle-research-tab!)
                  :else                   (command/right-click! tx ty))

                nil))
            true)))

      (touchDragged [screen-x screen-y _pointer]
        (when-let [{:keys [button x y]} @drag]
          (cond
            (= (int button) Input$Buttons/MIDDLE)
            (let [zoom (double (:zoom (ui/camera)))
                  dx   (- (long screen-x) (long x))
                  dy   (- (long screen-y) (long y))]
              ;; grab-and-drag: world follows cursor → camera moves opposite.
              ;; screen Y is down, world Y up → dy not negated.
              (ui/pan! (* (- dx) zoom) (* dy zoom)))

            ;; Left-drag under a rectangle tool grows the preview rect to the
            ;; current tile (commit happens on touchUp).
            (and (= (int button) Input$Buttons/LEFT)
                 (some-> (tools/tool (ui/mode)) :drag?))
            (let [height  (long (:height (:grid (world-fn))))
                  [tx ty] (screen->tile (camera-fn) tile-size height screen-x screen-y)]
              (when-let [d (ui/drag)]
                (ui/set-drag! (assoc d :current [tx ty])))))
          (swap! drag assoc :x screen-x :y screen-y))
        true)

      (touchUp [_screen-x _screen-y _pointer _button]
        (let [button (:button @drag)
              t      (tools/tool (ui/mode))]
          (reset! drag nil)
          (if (and button
                   (= (int button) Input$Buttons/LEFT)
                   (:drag? t)
                   (ui/drag))
            (let [{:keys [start current erase?]} (ui/drag)]
              ((:on-commit t) start current erase?)
              (ui/clear-drag!)
              true)
            false))))))
