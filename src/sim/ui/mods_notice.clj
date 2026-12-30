(ns sim.ui.mods-notice
  "Says on the title screen which mods were left out for a fault of theirs, and why (sim.mods): a colony that was played
   with one of them would open without it."
  (:require
   [sim.mods      :as mods]
   [sim.plug      :as plug]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(defn notice
  "PURE: the notice in a `room` about the mods in `left-out`, [{:name :why} ...]."
  [[_ rh :as room] left-out]
  (let [w 480 p (long kit/pad) inner (- w p p)
        told (fn [x y w] (kit/flow [x y w] (cons "The game is played without them, and a colony that had them loses what they brought.\n"
                                                 (mapcat (fn [{:keys [name why]}] [{:s (str name ": ") :bold? true} {:s (str (kit/shortened why) "\n") :color :dim}])
                                                         left-out))))
        most (* 4 (quot (- (long rh) 48 p 28 8 (long kit/button-h) p) 4))
        text-h (min (long most) (long (kit/grid (:h (told 0 0 inner)))))
        h    (kit/grid (+ p 28 text-h 8 (long kit/button-h) p))
        [x y] (layout/middle room w h)
        x (long x) y (long y) bw (kit/button-w "Close")]
    (kit/pane :mods-left-out [x y w h] {:modal? true :cover :night}
              (concat [(kit/mark [x y 4 h] :warn)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :warn)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] "Mods were left out" {:size 20 :bold? true})]
                      (kit/fitted :mods-left-out [(+ x p) (+ y p 28) inner text-h] #(told (+ x p) (+ y p 28) %))
                      (kit/button [(- (+ x w) p bw) (- (+ y h) p (long kit/button-h)) bw kit/button-h] "Close"
                                  {:on? true :do mods/forget-left-out!})))))

(plug/add! :pane {:id :mods-left-out :order 260 :on #{:main-menu}
                  :pane (fn [{:keys [room]}] (some->> (seq (mods/left-out)) (notice room)))
                  :also (fn [_] (mods/left-out))})
