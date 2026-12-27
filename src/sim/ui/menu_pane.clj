(ns sim.ui.menu-pane
  "A menu in the middle of the window: a title and a button for every option. PURE."
  (:require
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private menu-w 280)
(def ^:const ^:private option-h 36)

(defn menu
  "The pane `id` in `room` over the color `cover`, with `options` {:label :do}."
  [id room cover title options]
  (let [p 24 step (+ (long option-h) 8)
        [x y :as rect] (layout/middle room menu-w (+ p 36 (- (* step (count options)) 8) p))
        x (long x) y (long y) w (- (long menu-w) p p)]
    (kit/pane id rect {:modal? true :cover cover}
              (concat [(kit/text [(+ x p) (+ y p -4) w 24] title {:size 20 :bold? true :align :center})]
                      (mapcat (fn [i {:keys [label] :as option}]
                                (kit/button [(+ x p) (+ y p 36 (* step (long i))) w option-h] label (dissoc option :label)))
                              (range) options)))))
