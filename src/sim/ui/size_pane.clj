(ns sim.ui.size-pane
  "How large the interface is (sim.ui.size) and in which scale it writes temperatures
   (sim.temperature), for the player to choose: a page of the menu, and the question whether a new
   size can stay, which goes away by itself together with that size."
  (:require
   [sim.plug      :as plug]
   [sim.settings  :as settings]
   [sim.temperature :as temperature]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.size   :as size]))

(set! *warn-on-reflection* true)

(def screens "All screens there are." #{:main-menu :worldgen :play :pause-menu})

(defn- hint
  "What to know of the `sizes` offered."
  [offered]
  (if (= offered size/sizes)
    "Auto goes by the size of the window. Ctrl 0 brings it back at any time."
    (str (peek offered) "% is the most that fits this window. Make the window larger for more.")))

(defn page
  "PURE: the page in a `room`, for a window of [w h] pixels where `wanted` is chosen and comes to
   `percent`."
  [room [ww wh] wanted percent]
  (let [w 520 p 16 inner (- w p p)
        offered (size/offered ww wh)
        text (fn [x y] (kit/flow [x y inner] [(hint offered)] {:color :dim}))
        h  (kit/grid (+ (long kit/tabs-h) p 32 (long kit/button-h) 12 (long (:h (text 0 0))) p 32 (long kit/button-h) p (long kit/button-h) p))
        [x y :as rect] (layout/middle room w h)
        x (long x) y (long y) top (+ y (long kit/tabs-h) p)
        by (- (+ y h) p (long kit/button-h) p (long kit/button-h))
        back #(ui/open-menu-page! nil)]
    (kit/pane :size rect {:modal? true}
              (concat
               (kit/tabs [x y w] [{:label "Interface" :on? true :do (fn [])}])
               [(kit/text [(+ x p) top inner 24] "Size of the interface" {:size 20 :bold? true})]
               (kit/choice [(+ x p) (+ top 32) inner kit/button-h]
                           (cons {:label "Auto" :on? (= :auto wanted) :do #(size/try! :auto (System/currentTimeMillis))
                                  :tip (str "The size that goes with this window: " (size/automatic ww wh) "%.")}
                                 (for [s size/sizes :let [fits? (some #{s} offered)]]
                                   (cond-> {:label (str s "%") :on? (and (not= :auto wanted) (= s percent))
                                            :do #(size/try! s (System/currentTimeMillis))}
                                     (not fits?) (assoc :cannot? true :tip "This window is too small for that.")))))
               (:parts (text (+ x p) (+ top 32 (long kit/button-h) 12)))
               [(kit/text [(+ x p) (- by 32) inner 24] "Temperatures" {:size 20 :bold? true})]
               (kit/choice [(+ x p) by inner kit/button-h]
                           (for [{:keys [id label]} temperature/scales]
                             {:label label :on? (= id (:id (temperature/scale))) :do #(settings/choose! :scale id)}))
               (kit/button [(+ x p) (- (+ y h) p (long kit/button-h)) (kit/button-w "Back") kit/button-h] "Back" {:do back})))))

(defn question
  "PURE: is the new size to stay? `seconds` are left to say so."
  [room seconds]
  (let [w 360 p 16 h (+ p 24 8 40 12 (long kit/button-h) p)
        [x y :as rect] (layout/middle room w h)
        x (long x) y (long y) by (- (+ y h) p (long kit/button-h))
        bw (quot (- w p p 8) 2)]
    (kit/pane :size-trial rect {:modal? true}
              (concat
               [(kit/text [(+ x p) (+ y p) (- w p p) 24] "Keep this size?" {:size 20 :bold? true})]
               (:parts (kit/flow [(+ x p) (+ y p 32) (- w p p)]
                                 [(str "The old one comes back by itself in " seconds (if (= 1 (long seconds)) " second." " seconds."))]
                                 {:color :dim}))
               (kit/button [(+ x p) by bw kit/button-h] "Keep it" {:on? true :do #(size/keep!)})
               (kit/button [(+ x p bw 8) by bw kit/button-h] "Go back" {:do #(size/back!)})))))

(plug/add-all! :pane
  [{:id :size :order 250 :on #{:main-menu :pause-menu}
    :pane (fn [{:keys [room screen ui]}]
            (when (and (= :interface (:menu-page ui)) (not @size/trial))
              (let [{:keys [window wanted percent]} @size/now]
                (assoc (page room window wanted percent) :cover (if (= :main-menu screen) :night :veil)))))
    :also (fn [_] [(select-keys @size/now [:window :wanted :percent]) (some? @size/trial)])}
   {:id :size-trial :order 300 :on screens
    :pane (fn [{:keys [room screen wall-ms]}]
            (when-let [s (size/seconds-left wall-ms)]
              (assoc (question room s) :cover (if (#{:main-menu :worldgen} screen) :night :veil))))
    :also (fn [{:keys [wall-ms]}] (size/seconds-left wall-ms))}])
