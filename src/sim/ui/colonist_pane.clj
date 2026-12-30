(ns sim.ui.colonist-pane
  "What there is to know of whoever is selected: at the left who it is, what they are doing and
   how they are, at the right one of the tabs of sim.detail. Short, it is that left part in one
   line."
  (:require
   [sim.detail    :as detail]
   [sim.doing     :as doing]
   [sim.entity    :as entity]
   [sim.people    :as people]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]))

(set! *warn-on-reflection* true)

(def ^:const ^:private who-w 144)

;; --- rows of sim.detail ------------------------------------------------------------

(defn- dots
  "A dot for each step of passion."
  [n [x y]]
  (for [i (range n)] (kit/sign [(+ (long x) (* 10 (long i))) (+ (long y) 6) 8 12] :dot :ink 12)))

(defn- skill [{:keys [label value passion]} [x y w]]
  (let [none? (zero? (long value)) lw (kit/width-of label)]
    (concat (kit/row [x y w kit/row-h] label value (when none? {:color :dim :value-color :dim}))
            (dots passion [(+ (long x) lw 6) y]))))

(defn- skills
  "Rows in two columns, read down the first and then down the second."
  [rows [x y w]]
  (let [half (quot (inc (count rows)) 2) gap 24 cw (quot (- (long w) gap) 2)]
    {:h     (* (long kit/row-h) half)
     :parts (into [] (comp (map-indexed (fn [i r]
                                          (skill r [(+ (long x) (* (quot (long i) half) (+ cw gap)))
                                                    (+ (long y) (* (long kit/row-h) (rem (long i) half))) cw])))
                           cat)
                  rows)}))

(defn- one-row
  "{:h :parts} of a row that is as wide as there is room."
  [world {:keys [type label value frac tone explain items] :as r} [x y w]]
  (let [x (long x) y (long y) w (long w)]
    (case type
      :text   (update (kit/flow [x y w] items) :h + 8)
      :note   (update (kit/flow [x y w] [(:s r)] {:color :dim}) :h + 4)
      :header {:h 24 :parts [(kit/text [x y w 24] (:s r) {:bold? true :color (or tone :ink)})]}
      :bar    {:h 24 :parts (kit/meter [x (+ y 2) w] label frac (or tone :calm)
                                       (cond-> {:label-w 160 :value-w 40 :value (str (Math/round (* 100.0 (double frac))))}
                                         explain (assoc :say #(says/told world explain))))}
      :line   {:h 24 :parts (kit/row [x y w 24] label value
                                     (cond-> {:value-color (or tone :ink)}
                                       explain (assoc :say #(says/told world explain))))}
      {:h 0 :parts []})))

(defn body
  "PURE: {:h :parts} for the `rows` of a tab, `w` units wide at [x y]."
  [world rows [x y w]]
  (reduce (fn [{:keys [h parts]} group]
            (let [at [x (+ (long y) (long h)) w]
                  made (if (= :skill (:type (first group)))
                         (skills group at)
                         (one-row world (first group) at))]
              {:h (+ (long h) (long (:h made))) :parts (into parts (:parts made))}))
          {:h 0 :parts []}
          (mapcat #(if (= :skill (:type (first %))) [%] (map list %)) (partition-by #(= :skill (:type %)) rows))))

;; --- who it is -----------------------------------------------------------------------

(def ^:const ^:private bars-fit "How many bars there is room for under a name." 5)

(defn- who [world pawn [x y w]]
  (let [x (long x) y (long y) w (long w)
        job (kit/flow [(+ x 56) (+ y 20) (- w 56)] [(doing/says world pawn)] {:size 14 :color :dim})
        job-parts (filter #(< (long (second (:rect %))) (+ y 52)) (:parts job))]       ; two lines at most
    (concat [(kit/face [x y 48 48] pawn)
             (kit/text [(+ x 56) y (- w 56) 20] (people/first-name pawn) {:bold? true})]
            job-parts
            (mapcat (fn [i {:keys [id label] at :mark}]
                      (kit/meter [x (+ y 60 (* 20 (long i))) w] label (people/level world pawn id) (or (people/tone world pawn id) :calm)
                                 (when at {:mark (at pawn)})))
                    (range bars-fit) (people/bars pawn)))))

(defn- in-short [world pawn [x y w h]]
  (let [x (long x) w (long w)
        said (for [{:keys [id label]} (people/bars pawn)]
               [label (str (Math/round (* 100.0 (people/level world pawn id)))) (people/tone world pawn id)])
        wide (fn [[label n]] (+ (kit/width-of label) 4 (kit/width-of n 16 true) 16))
        nm   (people/first-name pawn) nw (min 120 (kit/width-of nm 16 true))
        room (- w nw 24 80)                                  ; what they do has 80 units at least
        said (mapv second (take-while #(<= (long (first %)) room)
                                      (map vector (reductions + (map wide said)) said)))
        x1   (- (+ x w) (long (reduce + 0 (map wide said))))]
    (concat [(kit/text [x y nw h] nm {:bold? true})
             (kit/text [(+ x nw 12) y (- x1 x nw 24) h] (doing/says world pawn) {:color :dim})]
            (first (reduce (fn [[parts cx] [label n tone :as s]]
                             (let [lw (kit/width-of label) cx (+ (long cx) 16)]
                               [(conj parts (kit/text [cx y lw h] label {:color :dim})
                                      (kit/text [(+ cx lw 4) y (kit/width-of n 16 true) h] n {:bold? true :color (or tone :ink)}))
                                (+ cx (- (long (wide s)) 16))]))
                           [[] x1] said)))))

;; --- the pane --------------------------------------------------------------------------

(defn- pane [{:keys [room world] view :ui :as frame}]
  (when (= :colonist (layout/showing frame))
    (let [pawn   (entity/entity world (ui/the-one view))
          short? (:short? view)
          [x y w h :as rect] (layout/bottom-left room :colonist short?)
          x (long x) y (long y) w (long w) h (long h) p (long kit/pad)
          tab    (detail/tab world pawn (:detail-tab view))
          top    (+ y (long kit/tabs-h))
          rx     (+ x p (long who-w) 16)]
      (kit/pane :colonist rect
                (concat
                 (kit/tabs [x y w] (for [{:keys [id label]} (detail/tabs world pawn)]
                                     {:label label :on? (and (not short?) (= id (:id tab)))
                                      :do #(do (ui/set-detail-tab! id) (when short? (ui/toggle-short!)))})
                           {:fold {:open? (not short?) :do #(ui/toggle-short!)
                                   :tip (if short? "Show all of it" "Make this short")}})
                 (if short?
                   (in-short world pawn [(+ x p) (+ top 2) (- w p p) 32])
                   (concat (who world pawn [(+ x p) (+ top p) who-w])
                           [(kit/mark [(- rx 9) (+ top p) 1 (- h (long kit/tabs-h) p p)] :line)]
                           (let [rows ((:rows tab) world pawn)]
                             (kit/fitted [:detail (:id pawn) (:id tab)] [rx (+ top p) (- (+ x w) p rx) (- h (long kit/tabs-h) p 4)]
                                         (fn [w] (body world rows [rx (+ top p) w])))))))))))

(plug/add! :pane {:id :colonist :order 80 :pane pane})
