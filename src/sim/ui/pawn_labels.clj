(ns sim.ui.pawn-labels
  "The names under people. Which of them are shown, and why the others are not, is told by
   sim.render.names; here they are found from the camera and drawn.

   They are drawn with the camera of the interface and not on the map, as letters made for the
   pixels of the screen turn to mush under a zoom: the feet of everybody, as drawn, are projected to
   the screen (world->screen), and the name stays sharp and of one size. All panes lie over them.

   Farther out than `max-label-zoom` people are dots, and only those are named whom the player has
   chosen or points at, and who are in trouble."
  (:require
   [sim.alerts        :as alerts]
   [sim.entity        :as entity]
   [sim.gloom         :as gloom]
   [sim.health        :as health]
   [sim.letters       :as letters]
   [sim.render.ahead  :as ahead]
   [sim.render.body   :as body]
   [sim.render.crowd  :as crowd]
   [sim.render.names  :as names]
   [sim.ui-state      :as ui]
   [sim.ui.panel      :as panel]
   [sim.ui.scene      :as scene]
   [sim.ui.size       :as size])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (java.util ArrayList)
   (sim.render.crowd Person)
   (sim.render.names Plate)))

(set! *warn-on-reflection* true)

(ahead/look-at! :names names/of)

(def ^:const max-label-zoom
  "The camera zoom (larger is farther out) up to which everybody is named for whom there is room."
  3.0)

(defn visible-at-zoom?
  "Is everybody named at camera `zoom`?"
  [zoom]
  (<= (double zoom) (double max-label-zoom)))

(defn world->screen
  "Pure: project world-pixel (wx,wy) through camera {:x :y :zoom} onto a
   `vw` x `vh` viewport. Returns UI-cam [sx sy] (origin bottom-left, Y-up,
   the space the UI batch draws in). The inverse of what the world camera
   does each frame, kept in plain math so it is testable without GL."
  [{:keys [x y zoom]} vw vh wx wy]
  (let [z (double zoom)]
    [(+ (/ (- (double wx) (double x)) z) (/ (double vw) 2.0))
     (+ (/ (- (double wy) (double y)) z) (/ (double vh) 2.0))]))

(defn in-trouble
  "PURE: the ids of those who have something under Needs you. To be idle is no trouble: it comes and
   goes all the time, and the names would with it."
  [world]
  (-> #{}
      (into (comp (filter (comp #{:critical :warn} :severity)) (mapcat :pawn-ids)) (alerts/alerts world))
      (into (map :id) (letters/waiting world))))

(defn pointed-at
  "PURE: the id of the one of `people`, an array of sim.render.crowd/Person, whose drawn body is at `point`, in
   cells, or within `slack` of it; or nil."
  [world ^objects people [x y :as point] slack]
  (when point
    (let [x (double x) y (double y)
          near (ArrayList.)]
      (dotimes [i (alength people)]
        (let [^Person p (aget people i)]
          ;; nobody is drawn farther from their cell than this
          (when (and (< (Math/abs (- x 0.5 (.-x p))) 3.0) (< (Math/abs (- y 0.5 (.-y p))) 3.0))
            (.add near (.-e p)))))
      (when (pos? (.size near))
        (:id (first (body/under world near point slack)))))))

(defn plates
  "PURE: the plates of all who could be named, seen through `camera` in a window of [vw vh] pixels.
   why: (fn [id]) as in sim.render.names."
  [world camera [vw vh] tile-size why]
  (let [gh      (:height (:grid world))
        ts      (double tile-size)
        called  (names/of world)
        hides?  (gloom/hides? world)
        people  (crowd/all (crowd/of world))
        near?   (visible-at-zoom? (:zoom camera))
        right   (+ (double vw) 60.0) top (+ (double vh) 40.0)
        out     (ArrayList.)]
    (dotimes [i (alength people)]
      (let [^Person one (aget people i)
            [px py] (crowd/corner one ts gh)
            [sx sy] (world->screen camera vw vh (+ (double px) (* 0.5 ts)) py)]
        ;; a little more than the window, for those of whom only the name is in it
        (when (and (< -60.0 (double sx) right) (< -20.0 (double sy) top))
          (let [p (.-e one) why (why (.-id one))]
            (when (and (or near? why)
                       ;; the name of who is carried would lie on that of who carries them
                       (not (:carried-by p)) (not (health/dead? p)) (not (hides? p)))
              (let [[ux uy] (size/over-map [sx sy])]
                (.add out (names/plate p (.-id one) (called (.-id one)) ux uy why))))))))
    out))

(defonce ^:private state (atom {:shown #{} :waits {} :much {} :ms 0 :trouble nil}))

(defn- troubled
  "`in-trouble` for the world that the list at the right shows."
  [{[was ids] :trouble}]
  (let [world (scene/world-shown)]
    (cond (nil? world)            [nil #{}]
          (identical? was world)  [was ids]
          :else                   [world (in-trouble world)])))

(defn draw
  "Draw the names of the people in sight."
  [^SpriteBatch batch world tile-size]
  (let [wall-ms (System/currentTimeMillis)
        {:keys [shown waits much ms] :as was} @state
        gone-by (max 0 (- wall-ms (long ms)))
        [_ trouble :as troubled] (troubled was)
        picked  (set (ui/chosen))
        pointed (pointed-at world (crowd/all (crowd/of world)) (ui/hover-point) (ui/click-slack tile-size))
        plates  (plates world (ui/camera) (size/window) tile-size
                        (fn [id] (cond (picked id)    :chosen
                                       (= id pointed) :pointed
                                       (trouble id)   :troubled)))
        named   (names/choose plates shown)
        [waits shown] (names/patient waits shown plates named gone-by)
        much    (names/faded much shown gone-by)
        draw!   (fn [^Plate p]
                  (when-let [m (much (.-id p))]
                    (let [chosen? (identical? :chosen (.-why p))]
                      (panel/name-plate! batch (.-text p) [(.-x p) (.-y p) (.-w p) names/plate-h] names/beside
                                         {:fill (if chosen? :pick :veil)
                                          :ink  (cond chosen? :onpick (entity/ours? (.-who p)) :ink :else :stranger)
                                          :under? (some? (:drafted (.-who p)))
                                          :much m}))))]
    (reset! state {:shown shown :waits waits :much much :ms wall-ms :trouble troubled})
    ;; whoever goes lies under those that stay, and who came first lies on top
    (run! #(when-not (shown (.-id ^Plate %)) (draw! %)) plates)
    (run! draw! (rseq named))))
