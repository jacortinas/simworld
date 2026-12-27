(ns sim.ui.overlay-row
  "The row of signs under the little map: what else can be shown on the map. Their keys are in
   sim.input, and so are those of two more that only a maker of the game needs, F1 and F5."
  (:require
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:private overlays
  [{:sign :path :shows :debug? :do #(ui/toggle-debug!)
    :tip "The ways people are taking. Key `"}
   {:sign :room :shows :debug-rooms? :do #(ui/toggle-debug-rooms?)
    :tip "Rooms, the closed ones brighter. F3"}
   {:sign :roof :shows :debug-roof? :do #(ui/toggle-debug-roof?)
    :tip "Where there is a roof. F4"}
   {:sign :feet :shows :traffic-view :do #(ui/next-traffic-view!)
    :tip #(case (ui/traffic-view)
            :people "All steps, strolls too: where people are. Click for the ways they take. F6"
            :ways   "Steps that lead somewhere: how they get there. Click to hide. F6"
            "Where your people walk, the brighter the busier. F6")}
   {:sign :warmth :shows :heat-view? :do #(ui/toggle-heat-view!)
    :tip "How warm it is, from blue to orange. F7"}
   {:sign :grid :shows :debug-pathgrid? :do #(ui/toggle-debug-pathgrid?)
    :tip "Where nobody can walk. F2"}])

(defn- pane [{:keys [room ui]}]
  (let [[x y w h :as rect] (layout/overlay-row room)
        widths (kit/split (- (long w) (* 4 (dec (count overlays)))) (count overlays))]
    (kit/pane :overlays rect {:frame kit/bare}
              (first (reduce (fn [[parts x] [bw {:keys [sign shows tip] f :do}]]
                               [(into parts (kit/button [x y bw h] nil {:sign sign :on? (some? (or (shows ui) nil)) :do f :tip tip}))
                                (+ (long x) (long bw) 4)])
                             [[] x] (map vector widths overlays))))))

(plug/add! :pane {:id :overlays :order 50 :pane pane})
