(ns sim.ui.menu-pane
  "A menu in the middle of the window: a title and a button for every option. PURE."
  (:require
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private menu-w 280)
(def ^:const ^:private option-h 36)

(defn menu
  "The pane `id` in `room` over the color `cover`, with `options`: a :label and what else a button can have
   (kit/button), and maybe a :note to stand under it."
  [id room cover title options]
  (let [p 24
        high (fn [{:keys [note]}] (+ (long option-h) 8 (if note 24 0)))
        tops (reductions + 0 (map high options))
        [x y :as rect] (layout/middle room menu-w (+ p 36 (- (long (last tops)) 8) p))
        x (long x) y (long y) w (- (long menu-w) p p)]
    (kit/pane id rect {:modal? true :cover cover}
              (concat [(kit/text [(+ x p) (+ y p -4) w 24] title {:size 20 :bold? true :align :center})]
                      (mapcat (fn [top {:keys [label note] :as option}]
                                (let [by (+ y p 36 (long top))]
                                  (cond-> (kit/button [(+ x p) by w option-h] label (dissoc option :label :note))
                                    note (conj (kit/text [(+ x p) (+ by (long option-h) 4) w 16] note {:size 14 :color :dim :align :center})))))
                              tops options)))))
