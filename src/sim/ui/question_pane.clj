(ns sim.ui.question-pane
  "\"Are you sure?\", in the middle of the window, for what an action does not do just so (sim.actions/questions).
   It says what there is to say against it and has the name of the action on its button. Nothing else can be
   clicked on meanwhile, and a click beside it means no."
  (:require
   [sim.actions   :as actions]
   [sim.command   :as command]
   [sim.plug      :as plug]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 400)
(def ^:const ^:private most-lines "What is said of so many, and the rest are counted." 4)

(defn- lines
  "What to say of all of them, a paragraph each."
  [words]
  (let [words (distinct words) more (- (count words) (long most-lines))]
    (cond-> (vec (take most-lines words))
      (pos? more) (conj (str "And so for " more " more.")))))

(defn- pane [{:keys [room world] {:keys [asking]} :ui}]
  (when-let [words (seq (vals (into (sorted-map) (actions/questions world (:action asking) (:ids asking)))))]
    (let [p     16
          inner (- (long pane-w) p p)
          label (:label (plug/entry :action (:action asking)))
          items (interpose "\n" (lines words))
          said  (fn [[x y w]] (kit/flow [x y w] items))
          no    (if (next words) "Leave them" "Leave it")
          bh    (kit/grid (min (- (long (second room)) 200) (long (:h (said [0 0 inner])))))
          [x y _ h :as rect] (layout/middle room pane-w (+ p 32 bh p (long kit/button-h) p))
          x  (long x) y (long y) by (- (+ y (long h)) p (long kit/button-h))
          nw (long (kit/button-w no)) yw (long (kit/button-w label))
          nx (- (+ x p inner) nw)]
      (kit/pane :question rect {:modal? true :outside #(command/answer-question! false)}
                (concat
                 [(kit/text [(+ x p) (+ y p) inner 24] (str label "?") {:size 20 :bold? true})]
                 (kit/fitted :question [(+ x p) (+ y p 32) inner bh] (fn [w] (said [(+ x p) (+ y p 32) w])))
                 (kit/button [(- nx 8 yw) by yw kit/button-h] label {:delete? true :do #(command/answer-question! true)})
                 (kit/button [nx by nw kit/button-h] no {:do #(command/answer-question! false)}))))))

(plug/add! :pane {:id :question :order 215 :pane pane})
