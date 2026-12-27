(ns sim.screens.worldgen
  "The :worldgen screen, shown while sim.worldgen/generate runs on a future of its own. It looks at
   (:worldgen @app) in every frame: how far that is, or what went wrong; and once there is a
   world it goes over to :play in that very frame. The dots move by the wall clock, for the
   world has no time yet."
  (:require
   [clojure.string :as str]
   [sim.app       :as app]
   [sim.plug      :as plug]
   [sim.screens   :as screens]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(defn- phase-label [phase]
  (case phase
    :terrain "Raising mountains"
    :detail  "Planting trees"
    "Making a world"))

(defn- dots "How many dots there are at `ms`, 1 to 4." ^long [ms] (inc (mod (quot (long ms) 300) 4)))

(defn panes
  "PURE: what to show in `room` of the state `wg` of world generation, with `n` dots."
  [room {:keys [status phase error]} n]
  (let [w 400 p 16 inner (- w p p)
        failed? (= :failed status)
        said    (when failed? (or (some-> ^Throwable error .getMessage) "No reason was given."))
        text    (fn [x y] (kit/flow [x y inner] [(str said)] {:color :dim}))
        body    (if failed? (min 200 (long (:h (text 0 0)))) 0)
        h       (kit/grid (if failed? (+ p 32 body 16 (long kit/button-h) p) (+ p 24 p)))
        [x y :as rect] (layout/middle room w h)
        x (long x) y (long y)]
    (kit/pane :worldgen rect {:modal? true :cover :night}
              (if failed?
                (concat [(kit/sign [(+ x p) (+ y p) 24 24] :alert :bad 24)
                         (kit/text [(+ x p 32) (+ y p) (- inner 32) 24] "No world came of it" {:size 20 :bold? true})]
                        (kit/fitted :worldgen [(+ x p) (+ y p 32) inner (kit/grid body)]
                                    (fn [w] (kit/flow [(+ x p) (+ y p 32) w] [said] {:color :dim})))
                        (let [bw (kit/button-w "Back")]
                          (kit/button [(- (+ x w) p bw) (- (+ y h) p (long kit/button-h)) bw kit/button-h] "Back" {:do #(app/quit-to-menu!)})))
                (let [s (phase-label phase) lw (kit/width-of s 20 true) x0 (kit/grid (+ x (quot (- w lw) 2)))]
                  [(kit/text [x0 (+ y p) lw 24] s {:size 20 :bold? true})
                   (kit/text [(+ x0 lw 2) (+ y p) 32 24] (str/join (repeat n ".")) {:size 20 :bold? true :color :dim})])))))

(plug/add! :pane {:id :worldgen :order 100 :on #{:worldgen}
                  :pane (fn [{:keys [room wall-ms]}] (panes room (:worldgen @app/app) (dots wall-ms)))
                  :also (fn [{:keys [wall-ms]}] [(:worldgen @app/app) (dots wall-ms)])})

(defmethod screens/draw-screen :worldgen [_ {:keys [app tile-size] :as ctx}]
  (screens/draw-panes! ctx :worldgen 0)
  (when (= :done (get-in app [:worldgen :status]))
    (app/enter-play! (get-in app [:worldgen :result]) tile-size)))

(defn make-processor []
  (screens/make-processor #(when (= :failed (get-in @app/app [:worldgen :status])) (app/quit-to-menu!))))
