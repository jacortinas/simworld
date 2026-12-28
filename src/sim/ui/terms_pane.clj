(ns sim.ui.terms-pane
  "Who tells the story, how hard it is, and the rules of the house (sim.terms): one page of the menu, before
   a new game and in the middle of one.

   What is chosen there is only a draft (ui/terms) until it is begun with, or changed to. Of each
   storyteller one sees sixty days, as their own clocks would have them (sim.sixty-days) at the difficulty
   that is chosen. Everything on the page is content: a storyteller, a level or a rule more is there by
   itself."
  (:require
   [clojure.string :as str]
   [sim.app        :as app]
   [sim.command    :as command]
   [sim.defs       :as defs]
   [sim.plug       :as plug]
   [sim.settings   :as settings]
   [sim.sixty-days :as sixty-days]
   [sim.terms      :as terms]
   [sim.ui-state   :as ui]
   [sim.ui.kit     :as kit]
   [sim.ui.layout  :as layout]))

(set! *warn-on-reflection* true)

(defn open!
  "Open the page: with the terms of `world`, whose game goes on, or without one with those that were
   chosen last."
  ([]      (ui/open-terms! (terms/sound (settings/chosen-of :terms))))
  ([world] (ui/open-terms! (terms/sound (terms/choice world)))))

(defn- begin! [choice]
  (settings/choose! :terms choice)
  (app/enter-worldgen!))

(defn- change! [choice]
  (command/change-terms! choice)
  (ui/open-menu-page! nil))

;; --- sixty days ----------------------------------------------------------------

(def ^:const ^:private a-day "Units a day is wide." 8)
(def ^:const ^:private strip-w (* sixty-days/days a-day))
(def ^:const ^:private strip-h 40)

(def ^:private sorts
  "How each sort of event is drawn, and what it is called."
  [{:sort :great   :color :bad  :label "a great danger" :high 24}
   {:sort :lesser  :color :warn :label "a lesser one" :high 20}
   {:sort :good    :color :good :label "a gift or a newcomer" :high 12}
   {:sort :passing :color :line :label "travelers" :high 8}])

(defn- strip
  "`events` from [x y] on: each where it begins, as wide as it lasts and as high as it is hard,
   what is short in front of what is long."
  [[x y] events]
  (let [x (long x) foot (+ (long y) (long strip-h))]
    (concat
     [(kit/mark [x foot strip-w 1] :edge)]
     (for [d (range 0 (inc (long sixty-days/days)) 10)]
       (kit/mark [(min (+ x (* (long d) (long a-day))) (+ x (dec (long strip-w)))) foot 1 4] :edge))
     (for [{:keys [day days hard sort]} (sort-by (comp - :days) events)
           :let [{:keys [color high]} (some #(when (= sort (:sort %)) %) sorts)
                 from (* (double day) (long a-day))
                 wide (min (max 3.0 (* (double days) (long a-day))) (- (long strip-w) from))
                 high (min (double strip-h) (* (long high) (double hard)))]]
       (kit/mark [(+ x from) (- foot high) wide high] color)))))

(defn- told
  "What the strip of `events` says when one asks."
  [events]
  {:title "Sixty days of one colony. Yours will go differently."
   :lines (or (seq (for [{:keys [id day days] :as event} events
                         :when (#{:great :lesser} (:sort event))]
                     [(str "Day " (inc (long day)) ": " (:label (defs/incident id))
                           (when (<= 0.5 (double days)) (format ", %.1f days" (double days))))]))
              [["No danger at all."]])})

;; --- the parts of the page --------------------------------------------------------

(defn- heading [[x y w] s]
  (kit/text [x y w 24] s {:size 20 :bold? true}))

(defn- scale
  "The days, over the strips."
  [[x y]]
  (for [d (range 10 (inc (long sixty-days/days)) 10)]
    (kit/text [(+ (long x) (* (- (long d) 6) (long a-day))) y (* 6 (long a-day)) 16] (if (= 10 d) "day 10" (str d)) {:size 14 :color :dim :align :right})))

(defn- legend [[x y w]]
  (loop [[{:keys [color label]} & more] sorts, x (long x), parts []]
    (if-not label
      parts
      (let [tw (kit/grid (kit/width-of label 14 false))]
        (recur more (+ x 16 tw 16)
               (conj parts (kit/mark [x (+ (long y) 4) 8 8] color) (kit/text [(+ x 16) y tw 16] label {:size 14 :color :dim})))))))

(defn- card
  "{:h :parts} of the storyteller `id`: who they are at the left, their days and the rule they bend at the
   right."
  [[x y w] id choice choose!]
  (let [{:keys [label who rule]} (defs/storyteller id)
        x      (long x) y (long y)
        chosen (assoc choice :storyteller id)
        events (sixty-days/with (dissoc chosen :house))
        sx     (- (+ x (long w)) 12 (long strip-w))
        lw     (- sx x 12 24)
        who    (kit/flow [(+ x 12) (+ y 36) lw] [who] {:size 14 :color :dim})
        rule   (kit/flow [sx (+ y 60) strip-w] [rule] {:size 14})
        h      (kit/grid (+ (max (+ 36 (long (:h who))) (+ 60 (long (:h rule)))) 8))]
    {:h h
     :parts (concat [(kit/box [x y w h] (if (= id (:storyteller choice))
                                          {:fill :raise :line :pick :thick? true}
                                          {:line :line :over? true}))
                     (kit/press [x y w h] #(choose! chosen))
                     (kit/text [(+ x 12) (+ y 8) lw 24] label {:size 20 :bold? true})]
                    (:parts who)
                    (strip [sx (+ y 8)] events)
                    [(kit/explain [sx (+ y 8) strip-w (+ (long strip-h) 4)] #(told events))]
                    (:parts rule))}))

(defn- written
  "The value of a term as the player reads it."
  [shown value]
  (case shown
    :percent (str (Math/round (* 100.0 (double value))) "%")
    :points  (let [n (Math/round (* 100.0 (double value)))] (if (pos? n) (str "+" n) (str n)))))

(defn- numbers
  "What a difficulty comes to, one number beside the other."
  [[x y w] choice]
  (let [settled (terms/settled (dissoc choice :house))
        shown   (terms/shown)
        widths  (kit/split w (count shown))]
    (mapcat (fn [x w {:keys [id label says] how :shown}]
              (kit/row [x y (- (long w) 24) kit/row-h] label (written how (settled id))
                       {:size 14 :color :dim :say {:title label :lines [[says]]}}))
            (reductions + (long x) widths) widths shown)))

(defn- lower-first [s] (str (str/lower-case (subs s 0 1)) (subs s 1)))

(defn- holds
  "What it means that `option` is chosen for rule `id`, in words."
  [{:keys [storyteller] :as choice} id {:keys [says sets]}]
  (let [{:keys [label bends]} (defs/storyteller storyteller)
        in-force (terms/in-force choice id)]
    (cond
      (nil? sets) (str says " With " (lower-first label) ": " (lower-first (:says in-force)))
      (and (get bends id) (not= (get bends id) (:id in-force))) (str says " This goes before the rule of " (lower-first label) ".")
      :else says)))

(defn- house-rule
  "{:h :parts} of one rule of the house."
  [[x y w] {:keys [id label options]} choice choose!]
  (let [chosen (get-in choice [:house id])
        option (some #(when (= chosen (:id %)) %) options)
        x      (long x) y (long y) w (long w)
        said   (kit/flow [x (+ y (long kit/button-h) 8) w] [(holds choice id option)] {:color :dim})]
    {:h     (+ (long kit/button-h) 8 (long (:h said)))
     :parts (concat [(kit/text [x y 80 kit/button-h] label {:bold? true})]
                    (kit/choice [(+ x 88) y (- w 88) kit/button-h]
                                (for [{:keys [says] :as option} options]
                                  {:label (:label option) :on? (= chosen (:id option)) :tip says
                                   :do #(choose! (assoc-in choice [:house id] (:id option)))}))
                    (:parts said))}))

(defn- stacked
  "The parts of what `makes`, functions of y that give {:h :parts}, make one under the other from `y`, `gap`
   apart, with the height of it all."
  [y gap makes]
  (reduce (fn [{:keys [h parts]} make]
            (let [made (make (+ (long y) (long h) (if (seq parts) (long gap) 0)))]
              {:h     (+ (long h) (if (seq parts) (long gap) 0) (long (:h made)))
               :parts (into parts (:parts made))}))
          {:h 0 :parts []} makes))

(defn- body
  "All there is to choose, {:h :parts}."
  [[x y w] choice choose!]
  (let [level (some #(when (= (:difficulty choice) (:id %)) %) (terms/levels))
        strip-x (- (+ (long x) (long w)) 12 (long strip-w))]
    (stacked
     y 8
     (concat
      [(fn [y] {:h 24 :parts (cons (heading [x y 200] "Storyteller") (scale [strip-x (+ (long y) 4)]))})]
      (for [{:keys [id]} (terms/tellers)] (fn [y] (card [x y w] id choice choose!)))
      [(fn [y] {:h 24 :parts (legend [strip-x y strip-w])})
       (fn [y] {:h 24 :parts [(heading [x y w] "Difficulty")]})
       (fn [y] {:h kit/button-h
                :parts (kit/choice [x y w kit/button-h]
                                   (for [{:keys [id label]} (terms/levels)]
                                     {:label label :on? (= id (:difficulty choice)) :do #(choose! (assoc choice :difficulty id))}))})
       (fn [y] (kit/flow [x y w] [(:says level)] {:color :dim}))
       (fn [y] {:h (+ (long kit/row-h) 8) :parts (numbers [x y w] choice)})
       (fn [y] {:h 24 :parts [(heading [x y w] "House rules")]})]
      (for [rule (terms/rules)] (fn [y] (house-rule [x y w] rule choice choose!)))))))

(defn page
  "PURE: the page in `room` with `choice` for what is chosen there. `now` are the terms of the game that is
   being played, nil before a new one."
  [[_ rh :as room] choice now]
  (let [w 880 p 16 inner (- w p p)
        above (+ (long kit/tabs-h) p)
        below (+ p (long kit/button-h) p)
        choose! ui/draft-terms!
        make  (fn [x y] (fn [w] (body [x y w] choice choose!)))
        h     (min (kit/grid (+ above (long (:h ((make 0 0) inner))) below)) (* 4 (quot (- (long rh) 16) 4)))
        [x y :as rect] (layout/middle room w h)
        x (long x) y (long y) by (- (+ y (long h)) p (long kit/button-h))
        same? (= choice now)
        go    (if now "Change to this" "Begin")
        gw    (kit/button-w go)
        bw    (kit/button-w "Back")]
    (kit/pane :terms rect {:modal? true}
              (concat
               (kit/tabs [x y w] [{:label "Storyteller and rules" :on? true :do (fn [])}])
               (kit/fitted :terms [(+ x p) (+ y above) inner (- (long h) above below)] (make (+ x p) (+ y above)))
               (kit/button [(+ x p) by bw kit/button-h] "Back" {:do #(ui/open-menu-page! nil)})
               [(kit/text [(+ x p bw 16) by (- inner bw gw 32) kit/button-h]
                          (if now
                            "What has happened stays. What has begun goes on as it began."
                            "All of this can be changed at any time during the game.")
                          {:color :dim})]
               (kit/button [(- (+ x w) p gw) by gw kit/button-h] go
                           (if same?
                             {:cannot? true :tip "This is how it is now."}
                             {:on? true :do #(if now (change! choice) (begin! choice))}))))))

(plug/add! :pane
  {:id :terms :order 250 :on #{:main-menu :pause-menu}
   :pane (fn [{:keys [room screen world ui]}]
           (when (= :terms (:menu-page ui))
             (let [playing? (= :pause-menu screen)]
               (assoc (page room (:terms ui) (when playing? (terms/choice world)))
                      :cover (if playing? :veil :night)))))})
