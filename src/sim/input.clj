(ns sim.input
  "Mouse/keyboard input → ui-state + command dispatch.

   libGDX delivers discrete events (scroll, click, drag) through an
   InputProcessor. We proxy InputAdapter (a no-op base implementing every
   method) and override only the ones we care about. Continuous input
   (held arrow keys for panning) is polled in the render loop instead —
   see sim.render.gdx.

   RimWorld mapping:
     left-click   → the panes first; if there is none, use the tool in hand; else choose who or
                    what is under the mouse (people by their drawn body), when the button is up
                    again. With Shift they come to those who are chosen, or go. A second click
                    right after it takes all that are like it in view
     left-drag    → a box: choose all of the best kind in it (sim.choosing), with Shift more
     right-click  → the panes first; else disarm the active tool; else order the chosen
                    people, when the button is up again; else step back to the default view
                    (sim.command/right-click!)
     right-drag   → a line along which the chosen people are to stand (sim.formation)
     middle-drag  → pan
     wheel        → scrolls the pane under the mouse, zooms over the map
     space        → toggle pause
     1 / 2 / 3    → set sim speed (slow / medium / fast)
     a letter     → the button with that key, beside what is chosen (sim.ui.action-row)
     N            → go to the next of all that needs the player
     Esc          → one step back to the default view; else open the pause menu
     mouse-move   → record hovered tile (sim.ui-state/set-hover!), none over a pane

   The panes lie ON TOP of the world, so whatever the mouse does is offered to them first
   (injected, see make-processor), and only what they do not take becomes a world command.

   Events fire on the GL thread, same as render, so swap!-ing the atoms is
   safe with no extra coordination."
  (:require
   [sim.command  :as command]
   [sim.keys     :as keys]
   [sim.tools    :as tools]
   [sim.ui-state :as ui]
   [sim.ui.size  :as size])
  (:import
   (com.badlogic.gdx InputAdapter Input$Buttons Input$Keys)
   (com.badlogic.gdx.graphics OrthographicCamera)
   (com.badlogic.gdx.math Vector3)))

(set! *warn-on-reflection* true)

(def ^:private tool-keys
  "Keycode -> the ui-state :mode it enters. The keyboard half of a tool (libGDX
   keys here, behavior in sim.tools). EMPTY: tools are taken from the build menu
   (sim.ui.build-pane). The map and the lookup in keyDown are the seam for giving one a
   key later (one entry, no new branch)."
  {})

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

(defn far-enough?
  "PURE: has the mouse moved so far, [dx dy] pixels, that this is no click any more? From half a cell on
   or 8 units, whichever is less, but never less than 4 units: far away a cell is smaller than the hand
   trembles. `cell` is how many pixels a cell has, `scale` a unit."
  [dx dy cell scale]
  (let [scale (double scale)]
    (<= (max (* 4.0 scale) (min (* 0.5 (double cell)) (* 8.0 scale)))
        (Math/hypot (double dx) (double dy)))))

(def ^:const ^:private double-click-ms 400)

(defn make-processor
  "Build the InputProcessor from an opts map:
     :camera-fn            -> live world OrthographicCamera (to unproject clicks)
     :tile-size            -> tile pixel size
     :world-fn             -> current world value (for grid height)
     :on-pane?             -> (fn [point] -> is there a pane?), point in units
     :on-pane-click        -> (fn [point button] -> consumed?), :left or :right, offered
                              every click BEFORE it becomes a world command
     :on-pane-drag         -> (fn [point] -> consumed?), the left button held
     :on-release           -> (fn []) the button is up again
     :on-pane-wheel        -> (fn [point amount] -> consumed?)
     :on-next-need         -> (fn []) invoked on the N key
     :on-toggle-pause      -> (fn []) invoked on the space key
     :on-reload            -> (fn []) invoked on F8: load the mods again
     :on-set-speed         -> (fn [mult]) invoked on the 1/2/3 keys
     :on-letter            -> (fn [letter] -> consumed?), any other key that is a letter, \"R\"
     :on-open-pause-menu   -> (fn []) invoked on Escape when there is nothing to step back from
     :now-ms               -> (fn []) the time of the player

   They are injected (rather than required) so this namespace stays decoupled from the
   clock, the panes, and the game loop: easy to test with stub fns. Each may be left out."
  [{:keys [camera-fn tile-size world-fn on-pane? on-pane-click on-pane-drag on-release on-pane-wheel
           on-next-need on-toggle-pause on-reload on-set-speed on-letter on-open-pause-menu now-ms]
    :or {now-ms #(System/currentTimeMillis)}}]
  (let [;; {:button b :x sx :y sy}; with the left button on the map and no tool in hand also :press, the
        ;; point where it went down, :from, the same in pixels, and :there, what lay under the mouse then.
        ;; With the right one and people to be sent :press and :from too, and :order? true
        drag       (atom nil)
        last-click (atom nil)       ; {:ms :at [sx sy] :id whom-or-what-it-was-on}
        point-at   (fn [sx sy] (screen->point (camera-fn) tile-size (:height (:grid (world-fn))) sx sy))
        moved?     (fn [[x y] sx sy]
                     (far-enough? (- (long sx) (long x)) (- (long sy) (long y))
                                  (/ (double tile-size) (double (:zoom (ui/camera)))) (:scale @size/now)))
        give-up!   (fn [] (ui/set-box! nil) (ui/set-line! nil) (swap! drag dissoc :press))
        click!     (fn [there [sx sy :as at]]
                     (let [now (long (now-ms))
                           {:keys [ms id] was :at} @last-click]
                       (cond
                         (keys/shift?)
                         (command/shift-click! there)

                         ;; by the first click alone: whoever walks is not there any more for the second
                         (and id (<= 0 (- now (long ms)) (long double-click-ms)) (not (moved? was sx sy)))
                         (let [[w h] (size/window)]
                           (reset! last-click nil)
                           (command/double-click! id (point-at 0 0) (point-at w h)))

                         :else
                         (reset! last-click {:ms now :at at :id (command/choose-next! there)}))))]
    (proxy [InputAdapter] []
      (scrolled [_amount-x amount-y]
        (when-not (and on-pane-wheel (on-pane-wheel (size/mouse) amount-y))
          (ui/zoom-by! (if (pos? (double amount-y)) 1.1 0.9)))
        true)

      ;; Cursor moved with no button down: record the hovered tile so the
      ;; note at the bottom left can tell of it. Returns false — hover must NEVER consume
      ;; the event. Calls ui/set-hover! directly (we already depend on
      ;; sim.ui-state), same precedent as backtick->debug. Stores raw,
      ;; possibly off-map coords; sim.inspect bounds-checks.
      (mouseMoved [screen-x screen-y]
        (let [height (long (:height (:grid (world-fn))))
              point  (screen->point (camera-fn) tile-size height screen-x screen-y)]
          (if (and on-pane? (on-pane? (size/at-px screen-x screen-y)))
            (ui/set-hover! nil nil)
            (ui/set-hover! (point->tile point) point)))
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
              Input$Keys/N      (do (when on-next-need (on-next-need)) true)
              ;; 1/2/3 set sim speed (1x / 5x / 15x, matching the buttons on the bottom bar). Injected (on-set-speed) for the same reason space is:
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
              Input$Keys/F7     (do (ui/toggle-heat-view!) true)         ; how warm it is
              Input$Keys/F8     (do (when on-reload (on-reload)) true)
              ;; Escape goes back one step at a time: a new size on trial, a letter, then
              ;; sim.ui-state/back-out; only with nothing of that open the pause menu.
              Input$Keys/ESCAPE (do (cond
                                      (or (ui/box) (ui/line)) (give-up!)
                                      @size/trial             (size/back!)
                                      (ui/asking)             (ui/ask! nil)
                                      (ui/open-letter)        (ui/set-open-letter! nil)
                                      (ui/back-out @ui/ui-state) (ui/back-out!)
                                      ;; a button that is down now goes up over the menu, unheard here
                                      :else                   (do (reset! drag nil)
                                                                  (when on-open-pause-menu (on-open-pause-menu))))
                                    true)
              (boolean (when (and on-letter (<= Input$Keys/A kc Input$Keys/Z))
                         (on-letter (Input$Keys/toString kc))))))))

      (touchDown [screen-x screen-y _pointer button]
        (cond
          ;; another button while one is choosing: that is called off
          (and (:press @drag) (not= (int button) (int (:button @drag))))
          (give-up!)

          (when-let [side (condp = (int button) Input$Buttons/LEFT :left Input$Buttons/RIGHT :right nil)]
              (and on-pane-click (on-pane-click (size/at-px screen-x screen-y) side)))
          (reset! drag {:button button :pane? true :x screen-x :y screen-y})

          :else
          (do
            (reset! drag {:button button :x screen-x :y screen-y})
            (let [height  (long (:height (:grid (world-fn))))
                  point   (screen->point (camera-fn) tile-size height screen-x screen-y)
                  [tx ty] (point->tile point)]
              (condp = (int button)
                ;; Left press: if a placement tool owns this mode, a drag tool
                ;; begins a rectangle and a click tool fires immediately; with no
                ;; tool active it is the default select command. Right press backs
                ;; out of any active tool; as an order it waits, like a choice, for the button to go up.
                Input$Buttons/LEFT
                (if-let [t (tools/tool (ui/mode))]
                  (if (:drag? t)
                    ;; Shift held at drag-start makes this an ERASE drag; the flag
                    ;; sticks for the whole drag (drives preview color + commit).
                    (ui/set-drag! {:start [tx ty] :current [tx ty] :erase? (keys/shift?)})
                    ((:on-click t) tx ty (keys/shift?)))
                  ;; what this is, a click or more, shows only when the button is up again
                  (swap! drag assoc :press point :from [screen-x screen-y]
                         :there (command/there tx ty point (ui/click-slack tile-size))))

                Input$Buttons/RIGHT
                (if (command/orders?)
                  (swap! drag assoc :press point :from [screen-x screen-y] :order? true)
                  (command/right-click! tx ty))

                nil))))
        true)

      (touchDragged [screen-x screen-y _pointer]
        (when-let [{:keys [button x y pane? press from order?]} @drag]
          (cond
            ;; the box is held on to by the map: it stays where it began if the camera moves
            press (when (or (ui/box) (ui/line) (moved? from screen-x screen-y))
                    ((if order? ui/set-line! ui/set-box!) {:from press :to (point-at screen-x screen-y)}))

            pane? (when (and on-pane-drag (= (int button) Input$Buttons/LEFT))
                    (on-pane-drag (size/at-px screen-x screen-y)))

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
        (let [{:keys [button pane? press from there order?]} @drag
              {to :to :as box} (ui/box)
              line (ui/line)
              t (tools/tool (ui/mode))]
          (reset! drag nil)
          (when on-release (on-release))
          (cond
            (and press order?)
            (do (ui/set-line! nil)
                (cond
                  (not (command/orders?)) nil       ; something else has been chosen meanwhile, or they are dead
                  line  (command/line-up! press (:to line))
                  :else (let [[tx ty] (point->tile press)] (command/right-click! tx ty)))
                true)

            press
            (do (ui/set-box! nil)
                (if box (command/take-box! press to (keys/shift?)) (click! there from))
                true)

            (and button (not pane?)
                 (= (int button) Input$Buttons/LEFT)
                 (:drag? t)
                 (ui/drag))
            (let [{:keys [start current erase?]} (ui/drag)]
              ((:on-commit t) start current erase?)
              (ui/clear-drag!)
              true)

            :else false))))))
