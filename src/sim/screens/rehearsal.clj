(ns sim.screens.rehearsal
  "What is drawn behind the loading screen before a game begins, and seen by nobody.

   The first time anything is drawn it is slow: shaders are translated, pictures made and code
   compiled, the ground of the whole map is painted. All of that came in the first seconds of a
   game, and again when somebody first zoomed out, first lit a torch, first dug. So each of
   those is done once beforehand: every zoom, by day and by night, with a cell dug out, and with a
   fire; and first of all what the layers themselves ask for (:rehearse, point :layer), like all kinds
   of weather.

   The worlds in here are copies, made without a tick and without a new entity, so that a game
   goes on exactly as it would have. The seeds, the ids and the world itself are untouched."
  (:require
   [sim.calendar :as calendar]
   [sim.elements :as elements]
   [sim.entity   :as entity]
   [sim.plug     :as plug]
   [sim.tile     :as tile]
   [sim.ui-state :as ui]))

(set! *warn-on-reflection* true)

(def ^:private zooms "From close by to far away, all levels of detail." [0.25 0.6 0.8 1.2 1.8 2.6 5.0 10.0])

(def ^:private frames "How often each is drawn." 6)

(defn- by-night
  "`world` in the dark, everybody with a torch in their hand."
  [world]
  (let [clock (calendar/tick-of 1 22)]
    (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :torch {:lit? true :lit-until clock}))
            (assoc world :clock clock)
            (entity/pawns world))))

(defn- to-dig
  "The rock nearest to the middle of the map that has open ground beside it, nil for none."
  [{:keys [width height] :as grid}]
  (let [far   (fn [[x y]] (+ (abs (- (long x) (quot (long width) 2))) (abs (- (long y) (quot (long height) 2)))))
        rock? (fn [x y] (and (tile/in-bounds? width height x y) (= :stone (tile/tile-at grid x y))))
        rims  (for [y (range 1 (dec (long height))), x (range 1 (dec (long width)))
                    :when (and (rock? x y) (not (rock? x (inc (long y)))))]
                [x y])]
    (when (seq rims) (apply min-key far rims))))

(def ^:private tile-size 32.0)

(defn- on-fire
  "`world` with fires of every size, burnt ground and hot air round the place `x` `y`."
  [{:keys [grid clock] :as world} x y]
  (let [cell  [(long (/ (double x) (double tile-size))) (- (long (:height grid)) 1 (long (/ (double y) (double tile-size))))]
        cells (elements/round world cell 1)]
    (assoc (elements/pour world cells {:warmth 500})
           :fires (zipmap cells (cycle [0.3 1.0 1.6]))
           :burnt (zipmap cells (repeat (or clock 0))))))

(defn scenes
  "PURE: [{:world :x :y :zoom} ...] to be drawn one after the other, round the place `x` `y`."
  [world x y]
  (let [x (double x) y (double y)
        [cx cy] (to-dig (:grid world))
        dug     (if cx (update world :grid tile/set-tile cx cy :rough-stone) world)
        burning (on-fire world x y)]
    (into (vec (for [{:keys [rehearse]} (plug/entries :layer) :when rehearse
                     w (rehearse world)]
                 {:world w :zoom 0.8 :x x :y y}))
          (for [zoom zooms, i (range frames)
                :let [w (nth [world world dug burning] (rem (long i) 4))
                      w (if (even? (long i)) w (by-night w))]]
            ;; the clock goes on, so that all that asks for it looks again
            {:world (update w :clock (fnil + 0) i) :zoom zoom
             :x (+ x (* 40.0 (double zoom) (long i))) :y y}))))

(defn draw!
  "Draw `scene` with `draw`, a function of a world. The camera is where it was afterwards."
  [{:keys [world x y zoom]} draw]
  (let [{was-x :x was-y :y was-zoom :zoom} (ui/camera)]
    (ui/center-camera! x y zoom)
    (try (draw world)
         (finally (ui/center-camera! was-x was-y was-zoom)))))
