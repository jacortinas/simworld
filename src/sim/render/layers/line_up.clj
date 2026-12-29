(ns sim.render.layers.line-up
  "Where the chosen will stand if the right button is let go now: a pale figure in each place. It is asked
   of the very rule that the order goes by (sim.command/lined-up). `planned` is pure but for what it
   keeps; `draw` is the GL edge. Their names are drawn by sim.ui.order-labels."
  (:require
   [sim.command       :as command]
   [sim.entity        :as entity]
   [sim.plug          :as plug]
   [sim.render.people :as people]
   [sim.ui-state      :as ui]))

(set! *warn-on-reflection* true)

(def ^:const ^:private pale 0.6)

(defonce ^:private kept (atom nil))     ; [what-it-was-made-from result]

(defn planned
  "[[pawn cell] ...] of the line being drawn, by id, or nil."
  [world]
  (when-let [{:keys [from to]} (ui/line)]
    (let [now        [world (ui/chosen) from to]
          [was plan] @kept]
      (if (and was (identical? world (first was)) (= (rest now) (rest was)))
        plan
        (second (reset! kept [now (mapv (fn [[id cell]] [(entity/entity world id) cell])
                                        (sort (command/lined-up world (ui/chosen) from to)))]))))))

(defn corner
  "The bottom-left corner of `cell`, in world pixels."
  [world [x y] tile-size]
  (let [ts (double tile-size)]
    [(* (long x) ts) (* (- (long (:height (:grid world))) 1 (long y)) ts)]))

(defn- draw [{:keys [batch world tile-size]}]
  ;; those farther up lie behind the others
  (doseq [[pawn cell] (sort-by (comp second second) (planned world))]
    (people/draw-standing! batch pawn :south (corner world cell tile-size) tile-size pale)))

(plug/add! :layer {:id :line-up :at :marks :order 1500 :draw draw})
