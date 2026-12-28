(ns sim.ui.action-row
  "What can be done with the chosen, as buttons beside their pane: a sign, a word and a key for each
   (sim.actions). They are there when nothing else is open."
  (:require
   [sim.actions   :as actions]
   [sim.command   :as command]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.go     :as go]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]
   [sim.world     :as world]))

(set! *warn-on-reflection* true)

(defn buttons
  "PURE: those in a frame, see actions/row."
  [{:keys [world] view :ui}]
  (if (or (:open view) (empty? (:chosen view))) [] (actions/row world (:chosen view))))

(defn- press! [id ids tile-size]
  (if-let [there (actions/target @world/world id ids)]
    (go/show! tile-size there)
    (command/act! id)))

(defn press-key!
  "Press the button with key `k`, a letter. True if there is one, also when it cannot be pressed now."
  [k tile-size]
  (when-let [{:keys [id ids cannot]} (actions/for-key (buttons {:world @world/world :ui @ui/ui-state}) k)]
    (when-not cannot (press! id ids tile-size))
    true))

(defn- button [world tile-size {:keys [id sign label key tip cannot on? ids]} [x y w h :as rect]]
  (let [x (long x) y (long y)
        color (cond cannot :off on? :onpick :else :ink)]
    [(kit/box rect (cond cannot {:fill :panel :line :line :dashed? true :out? true}
                         on?    {:fill :pick :line :pick :out? true}
                         :else  {:fill :raise :line :line :over? true :out? true}))
     (kit/sign [(+ x 26) (+ y 10) 24 24] sign color 24)
     (kit/text [(+ x 2) (+ y 40) (- (long w) 4) 20] label {:size 14 :align :center :color color})
     (when key (kit/text [(+ x 56) (+ y 2) 16 16] key {:size 14 :align :center :color (if (or cannot on?) color :dim)}))
     (kit/explain rect #(says/told world {:title label :lines (remove nil? [tip cannot])}))
     (kit/press rect (when-not cannot #(press! id ids tile-size)))]))

(defn- pane [{:keys [world room tile-size] view :ui :as frame}]
  (let [all (buttons frame)]
    (first
     (reduce (fn [[panes left] places]
               (let [[x y _ h]   (first places)
                     [lx _ lw]   (peek places)]
                 [(conj panes (kit/pane [:actions (count panes)] [x y (- (+ (long lx) (long lw)) (long x)) h] {:frame kit/bare}
                                        (mapcat #(button world tile-size %1 %2) left places)))
                  (drop (count places) left)]))
             [[] all]
             (layout/actions room (layout/showing frame) (:short? view) (count all))))))

(plug/add! :pane {:id :actions :order 86 :pane pane})
