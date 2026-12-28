(ns sim.ui.people-pane
  "The table of all people (sim.people): what each does and how they are. A click on one goes
   there, one on the head of a column sorts by it and a second one turns it round."
  (:require
   [sim.people    :as people]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.go     :as go]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private head-h 28)
(def ^:const ^:private line-h 32)

(def ^:private columns
  "[id label width], the last one having what is left."
  [[:name "Name" 152] [:doing "Doing" 152] [:mood "Mood" 84] [:food "Food" 84] [:rest "Rest" 84] [:health "Health" 132] [:best "Best at" 0]])

(defn- laid-out
  "`columns` as [id label x width] in `w` units from `x`."
  [x w]
  (first (reduce (fn [[out cx] [id label cw]]
                   (let [cw (if (zero? (long cw)) (- (+ (long x) (long w)) (long cx)) (long cw))]
                     [(conj out [id label cx (- cw 8)]) (+ (long cx) cw)]))
                 [[] x] columns)))

(defn- number [{:keys [n tone]} [x y w]]
  (when n
    (let [x (long x) y (long y)]
      (cons (kit/text [x y 32 line-h] (str n) {:bold? true :align :right :color (or tone :ink)})
            (kit/bar [(+ x 40) (+ y 12) (- (long w) 40) 8] (/ (double n) 100.0) (or tone :calm))))))

(defn- line [{:keys [ui tile-size]} {:keys [id pawn doing health best level] :as r} [x y w] cols]
  (let [y (long y) rect [x y w line-h] chosen? (some #{id} (:chosen ui))
        at (into {} (map (fn [[id _ x w]] [id [x w]])) cols)
        text (fn [col s opts] (let [[cx cw] (at col)] (kit/text [cx y cw line-h] s opts)))]
    (concat
     [(kit/box rect {:fill (when chosen? :raise) :line :line :sides #{:bottom} :over? true})
      (when chosen? (kit/mark [x y 4 line-h] :pick))
      (let [[cx] (at :name)] (kit/face [cx (+ y 4) 24 24] pawn))
      (let [[cx cw] (at :name)] (kit/text [(+ (long cx) 32) y (- (long cw) 32) line-h] (:name r) {:bold? true}))
      (text :doing doing {:color :dim})
      (text :health (:s health) {:color (or (:tone health) (if (= "Well" (:s health)) :dim :ink))})
      (text :best best {:color (if (zero? (long level)) :dim :ink)})]
     (mapcat (fn [k] (let [[cx cw] (at k)] (number (k r) [cx y cw]))) [:mood :food :rest])
     [(kit/press rect #(go/person! id nil tile-size))])))

(defn- heads [{:keys [sort up?]} [x y w] cols]
  (cons (kit/box [x y w head-h] {:fill :sunk :line :line :sides #{:bottom}})
        (mapcat (fn [[id label cx cw]]
                  (let [on? (= id sort) lw (kit/width-of label 14 (boolean on?))]
                    [(kit/text [cx y lw head-h] label {:size 14 :bold? on? :color (if on? :ink :dim)})
                     (when on? (kit/sign [(+ (long cx) lw 4) y 12 head-h] (if up? :rising :unfolded) :ink 12))
                     (kit/press [cx y cw head-h] #(do (ui/set-people! :up? (boolean (and on? (not up?)))) (ui/set-people! :sort id)))]))
                cols)))

(def ^:private nobody
  {:everyone "Nobody is left." :unwell "Everybody is well." :idle "Everybody has something to do."
   :travelers "There is nobody else on the map."})

(defn- pane [{:keys [room world ui] :as frame}]
  (when (= :people (layout/showing frame))
    (let [[x y w h :as rect] (layout/bottom-left room :people)
          x (long x) y (long y) w (long w) p (long kit/pad)
          {:keys [tab] :as shown} (:people ui)
          rows (people/table world shown)
          hy   (+ y (long kit/tabs-h))
          top  (+ hy (long head-h))
          cols (laid-out (+ x p) (- w p p (long kit/bar-w)))]
      (kit/pane :people rect
                (concat
                 (kit/tabs [x y w] (for [{:keys [id label count]} (people/tabs-of world)]
                                     {:label (if (or (= :everyone id) (zero? (long count))) label (str label " " count))
                                      :on? (= id tab) :do #(ui/set-people! :tab id)})
                           {:fold {:open? true :do #(ui/open-pane! nil) :tip "Shut this. Esc does the same."}})
                 (heads shown [x hy w] cols)
                 (if (seq rows)
                   (kit/fitted [:people tab] [x top w (- (+ y (long h)) 4 top)]
                               (fn [w]
                                 {:h     (* (long line-h) (count rows))
                                  :parts (into [] (comp (map-indexed (fn [i r] (line frame r [x (+ top (* (long line-h) (long i))) w] cols))) cat (remove nil?))
                                               rows)}))
                   [(kit/text [(+ x p) top (- w p p) line-h] (nobody tab "Nobody.") {:color :dim})]))))))

(plug/add! :pane {:id :people :order 80 :pane pane})
