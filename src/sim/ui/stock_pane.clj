(ns sim.ui.stock-pane
  "What we have, at the top left: one line for food and one for every other kind of thing, with
   how that changed in a day (sim.stock). Nothing is folded away, and a line tells where it all
   is."
  (:require
   [sim.plug      :as plug]
   [sim.stock     :as stock]
   [sim.text      :as text]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]))

(set! *warn-on-reflection* true)

(def ^:const ^:private change-w "For a change like \"+940\" or \"+1.3k\"." 40)

(defn- line
  "The parts of one row, `w` units wide at [x y]."
  [world [x y w] {:keys [label graphic count change low? lines]}]
  (let [x (long x) w (long w) h kit/row-h
        n (str count)
        nw (kit/width-of n 16 true)
        cx (- (+ x w) (long change-w))
        nx (- cx 4 nw)]
    [(if graphic
       (kit/picture [x (+ (long y) 4) 16 16] graphic {:count kit/heap})
       (kit/sign [x (+ (long y) 4) 16 16] :food (if low? :bad :ink)))
     (kit/text [(+ x 24) y (- nx x 24 4) h] label {:color (if low? :bad :ink)})
     (kit/text [nx y nw h] n {:bold? true :color (if low? :bad :ink)})
     (when (and change (not (zero? (long change))))
       (kit/text [cx y change-w h] (text/about change)
                 {:size 14 :align :right :color (if (and low? (neg? (long change))) :bad :dim)}))
     (kit/explain [x y w h] #(says/told world {:title label
                                               :lines (concat lines (when change [(if (zero? (long change)) "As much as a day ago."
                                                                                      (str (text/signed change) " in a day."))]))}))]))

(defn- rows-h
  "How high the list is for `n` rows, which may be less than they need."
  ^long [room n]
  (kit/grid (min (- (long (layout/stock-h room)) 8) (* (long kit/row-h) (long n)))))

(defn foot
  "PURE: y where the pane ends."
  ^long [room world]
  (+ (long layout/stock-top) (rows-h room (count (stock/rows world))) 8))

(defn- pane [{:keys [room world]}]
  (let [rows (stock/rows world)
        h    (rows-h room (count rows))
        x    (long layout/edge) y (long layout/stock-top) w (long layout/stock-w)
        make (fn [w]
               {:h     (* (long kit/row-h) (count rows))
                :parts (into [] (comp (map-indexed (fn [i r] (line world [(+ x 8) (+ y 4 (* (long i) (long kit/row-h))) w] r)))
                                      cat (remove nil?))
                             rows)})]
    (kit/pane :stock [x y w (+ h 8)]
              (kit/fitted :stock [(+ x 8) (+ y 4) (- w 16) h] make))))

(plug/add! :pane {:id :stock :order 20 :pane pane :ahead stock/rows})
