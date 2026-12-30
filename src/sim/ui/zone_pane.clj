(ns sim.ui.zone-pane
  "What the player sees and sets of the selected zone: how it does, how full it is, a button that deletes it, and what
   can be set of its kind (the points :zone and :zone-pane)."
  (:require
   [sim.command   :as command]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]
   [sim.zone      :as zone]))

(set! *warn-on-reflection* true)

(defn- pane [{:keys [room world ui] :as frame}]
  (when (= :zone (layout/showing frame))
    (let [{:keys [id] :as z} (zone/zone world (:selected-zone ui))
          {:keys [says full left]} (zone/kind z)
          [x y w h :as rect] (layout/bottom-left room :zone)
          x (long x) y (long y) w (long w) h (long h) p (long kit/pad)
          top (+ y (long kit/tabs-h) p)
          foot (- (+ y h) p (long kit/button-h))
          inner (- w p p)
          {:keys [parts] set-h :h} (when-let [{:keys [settings]} (plug/entry :zone-pane (:kind z))] (settings world z [(+ x p) top inner]))
          [s tone] (when says (says world z))
          dw (kit/button-w "Delete")]
      (kit/pane :zone rect
                (concat
                 (kit/tabs [x y w] [{:label (zone/label z) :on? true :do (fn [])}]
                           {:fold {:open? true :do #(ui/select-zone! nil) :tip "Shut this. Esc does the same."}})
                 parts
                 (when s (:parts (kit/flow [(+ x p) (+ top (long (or set-h 0))) inner] (says/items world s) {:color (or tone :ink)})))
                 (when full [(kit/text [(+ x p) foot (- inner dw 12) kit/button-h] (full world z) {:color :dim})])
                 (kit/button [(- (+ x w) p dw) foot dw kit/button-h] "Delete"
                             {:delete? true :do #(command/delete-zone! id) :tip (or left "What is there stays.")}))))))

(plug/add! :pane {:id :zone :order 80 :pane pane})
