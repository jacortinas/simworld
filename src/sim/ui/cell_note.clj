(ns sim.ui.cell-note
  "What lies under the mouse (sim.inspect), written on the map itself at the bottom left, over
   whatever is open there. It has no surface and the mouse does not see it."
  (:require
   [clojure.string    :as str]
   [sim.inspect       :as inspect]
   [sim.plug          :as plug]
   [sim.ui-state      :as ui]
   [sim.ui.action-row :as action-row]
   [sim.ui.kit        :as kit]
   [sim.ui.layout     :as layout]
   [sim.ui.stock-pane :as stock-pane]))

(set! *warn-on-reflection* true)

(def ^:const ^:private line-h 20)
(def ^:const ^:private most-lines 12)

(defn- pane [{:keys [room world ui tile-size] :as frame}]
  (when-let [cell (ui/hover)]
    (when-let [lines (inspect/describe-tile world cell (ui/hover-point) (ui/click-slack tile-size))]
      (let [lines    (vec (take most-lines lines))
            h        (* (long line-h) (count lines))
            [x y]    (layout/note-corner room (layout/showing frame) (:short? ui) (count (action-row/buttons frame))
                                         (stock-pane/foot room world) h)
            widths   (map #(kit/width-of (str/trim %)) lines)
            w        (kit/grid (+ 12 (long (reduce max 1 widths))))]
        (kit/pane :note [x y w h] {:frame kit/bare :through? true}
                  (map-indexed (fn [i s]
                                 (let [under? (str/starts-with? s " ") s (str/trim s) in (if under? 12 0)]
                                   (kit/text [(+ (long x) in) (+ y (* (long i) (long line-h))) (- w in) line-h] s
                                             {:on-map? true :color (if under? :dim :ink)})))
                               lines))))))

(plug/add! :pane {:id :note :order 10 :pane pane
                  :also (fn [_] [(ui/hover) (ui/hover-point) (:zoom (ui/camera))])})
