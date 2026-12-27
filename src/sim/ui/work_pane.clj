(ns sim.ui.work-pane
  "Who does which work, and in what order: a row for each of us, a column for each kind of work
   (sim.think/work-types). 1 comes first, 4 last, and an empty cell is never. A click gives the
   next number, a right click the one before, and dragging gives the same to all one passes. The
   line at the foot of a cell is how skilled they are."
  (:require
   [sim.command    :as command]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.health     :as health]
   [sim.plug       :as plug]
   [sim.skill      :as skill]
   [sim.think      :as think]
   [sim.ui-state   :as ui]
   [sim.ui.go      :as go]
   [sim.ui.kit     :as kit]
   [sim.ui.layout  :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private name-w 140)
(def ^:const ^:private head-h 44)
(def ^:const ^:private row-h 28)
(def ^:const ^:private line-h "From one row to the next." 32)

(defn- cell-tip [pawn {:keys [id label]} value]
  (let [sk (skill/governing id) v (long value)]
    {:title (str label ", " (:name pawn))
     :lines (cond-> [[(case v 0 "Never." 1 "Before all else." 4 "When nothing else is left." (str "Number " v " of 4."))]]
              sk (conj [(str (:label (defs/skill sk)) " " (long (get-in pawn [:skills sk :level] 0)) " of 20.")]))}))

(defn- line [pawn types widths [x y] tile-size]
  (let [x (long x) y (long y) id (:id pawn) given (think/pawn-priorities pawn)]
    (into [(kit/face [x y row-h row-h] pawn)
           (kit/text [(+ x 36) y (- (long name-w) 44) row-h] (:name pawn) {:bold? true})
           (kit/press [x y (- (long name-w) 8) row-h] #(go/person! id nil tile-size) {:tip "Go there."})]
          (first
           (reduce (fn [[parts cx] [cw {wt :id :as type}]]
                     (let [v (long (get given wt 0)) sk (skill/governing wt)]
                       [(into parts (kit/cell [cx y (- (long cw) 4) row-h] v (when sk (get-in pawn [:skills sk :level]))
                                              #(command/set-work-priority! id wt %)
                                              {:tip #(cell-tip pawn type v)}))
                        (+ (long cx) (long cw))]))
                   [[] (+ x (long name-w))] (map vector widths types))))))

(defn- pane [{:keys [room world tile-size] :as frame}]
  (when (= :work (layout/showing frame))
    (let [[x y w h :as rect] (layout/bottom-left room :work)
          x (long x) y (long y) w (long w) p (long kit/pad)
          types  (think/work-types)
          widths (kit/split (- w p p (long kit/bar-w) (long name-w)) (count types))
          pawns  (vec (remove health/dead? (entity/colonists world)))
          hy     (+ y (long kit/tabs-h) 4)
          top    (+ hy (long head-h))]
      (kit/pane :work rect
                (concat
                 (kit/tabs [x y w] [{:label "Work" :on? true :do (fn [])}]
                           {:fold {:open? true :do #(ui/open-pane! nil) :tip "Shut this. Esc does the same."}})
                 (:parts (kit/flow [(+ x p) (+ hy 6) (- (long name-w) 12)] ["1 comes first,\ndrag to paint"] {:size 14 :color :dim}))
                 (first (reduce (fn [[parts cx] [cw {:keys [sign label]}]]
                                  (let [cw (long cw)]
                                    [(conj parts
                                           (kit/sign [cx (+ hy 4) (- cw 4) 16] sign :dim)
                                           (kit/text [cx (+ hy 22) (- cw 4) 16] label {:size 14 :align :center}))
                                     (+ (long cx) cw)]))
                                [[] (+ x p (long name-w))] (map vector widths types)))
                 (kit/fitted :work [(+ x p) top (- w p p) (- (+ y (long h)) 4 top)]
                             (fn [_]
                               {:h     (* (long line-h) (count pawns))
                                :parts (into [] (comp (map-indexed (fn [i pawn] (line pawn types widths [(+ x p) (+ top (* (long line-h) (long i)))] tile-size))) cat)
                                             pawns)})))))))

(plug/add! :pane {:id :work :order 80 :pane pane})
