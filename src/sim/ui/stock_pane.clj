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

(def ^:private at [(+ (long layout/edge) 8) (+ (long layout/stock-top) 4)])
(def ^:const ^:private inner-w (- (long layout/stock-w) 16))

(defn- list-of
  "All rows and what is noted under them, `w` units wide: {:h :parts}."
  [world w]
  (let [[x y] at x (long x) y (long y)
        {:keys [rows notes]} (stock/shown world)]
    (reduce (fn [{:keys [h parts]} note]
              (let [made (kit/flow [x (+ y (long h) 4) w] [note] {:size 14 :color :dim})]
                {:h (kit/grid (+ (long h) 4 (long (:h made)))) :parts (into parts (:parts made))}))
            {:h     (* (long kit/row-h) (count rows))
             :parts (into [] (comp (map-indexed (fn [i r] (line world [x (+ y (* (long i) (long kit/row-h))) w] r)))
                                   cat (remove nil?))
                          rows)}
            notes)))

(defn- height
  "How high the pane is, where there may be less room than the list needs."
  ^long [room world]
  (+ 8 (kit/grid (min (- (long (layout/stock-h room)) 8) (long (:h (list-of world inner-w)))))))

(defn foot
  "PURE: y where the pane ends."
  ^long [room world]
  (+ (long layout/stock-top) (height room world)))

(defn- pane [{:keys [room world]}]
  (let [h (height room world) [x y] at]
    (kit/pane :stock [layout/edge layout/stock-top layout/stock-w h]
              (kit/fitted :stock [x y inner-w (- h 8)] #(list-of world %)))))

(plug/add! :pane {:id :stock :order 20 :pane pane :ahead stock/shown})
