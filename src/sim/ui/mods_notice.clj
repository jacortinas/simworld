(ns sim.ui.mods-notice
  "Says on the title screen which mods were left out for a fault of theirs, and why (sim.mods): a colony that was played
   with one of them would open without it. And asks, once, whose word is to hold where two of them disagree."
  (:require
   [clojure.string :as str]
   [sim.defs      :as defs]
   [sim.mods      :as mods]
   [sim.plug      :as plug]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(defn notice
  "PURE: the notice in a `room` about the mods in `left-out`, [{:name :why} ...]."
  [[_ rh :as room] left-out]
  (let [w 480 p (long kit/pad) inner (- w p p)
        told (fn [x y w] (kit/flow [x y w] (cons "The game is played without them, and a colony that had them loses what they brought.\n"
                                                 (mapcat (fn [{:keys [name why]}] [{:s (str name ": ") :bold? true} {:s (str (kit/shortened why) "\n") :color :dim}])
                                                         left-out))))
        most (* 4 (quot (- (long rh) 48 p 28 8 (long kit/button-h) p) 4))
        text-h (min (long most) (long (kit/grid (:h (told 0 0 inner)))))
        h    (kit/grid (+ p 28 text-h 8 (long kit/button-h) p))
        [x y] (layout/middle room w h)
        x (long x) y (long y) bw (kit/button-w "Close")]
    (kit/pane :mods-left-out [x y w h] {:modal? true :cover :night}
              (concat [(kit/mark [x y 4 h] :warn)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :warn)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] "Mods were left out" {:size 20 :bold? true})]
                      (kit/fitted :mods-left-out [(+ x p) (+ y p 28) inner text-h] #(told (+ x p) (+ y p 28) %))
                      (kit/button [(- (+ x w) p bw) (- (+ y h) p (long kit/button-h)) bw kit/button-h] "Close"
                                  {:on? true :do mods/forget-left-out!})))))

(plug/add! :pane {:id :mods-left-out :order 260 :on #{:main-menu}
                  :pane (fn [{:keys [room]}] (some->> (seq (mods/left-out)) (notice room)))
                  :also (fn [_] (mods/left-out))})

;; ---------------------------------------------------------------------------
;; Where they disagree
;; ---------------------------------------------------------------------------

(defn- in-words "`x`, a value out of the content, as short as a player may be asked to read it." [x]
  (cond (nil? x)     "nothing"
        (map? x)     (if (:label x) (:label x) (str/join ", " (map (fn [[k v]] (str (in-words v) " " (in-words k))) x)))
        (coll? x)    (if (seq x) (str/join ", " (map in-words x)) "nothing")
        (keyword? x) (or (:label (defs/entry :thing x)) (str/replace (name x) "-" " "))
        :else        (str x)))

(defn- wants [{:keys [does with]}]
  (case does
    :set    (str "wants it to be " (kit/shortened (in-words with)))
    :remove "takes it away"
    :change "changes it and needs it to be there"
    :alone  "changes it in a way that does not go with the others"))

(defn question
  "PURE: the question in a `room` about the first of `clashes` (sim.mods). A button calls (`decide!` clash who)."
  [room [{:keys [at] all :wants :as clash} & more] decide!]
  (let [w 480 p (long kit/pad) inner (- w p p)
        [category id & place] at
        what   (str/capitalize (str/join ", " (map in-words (cons (or (:label (defs/entry category id)) id) place))))
        now    (get-in (defs/content) at)
        said   (fn [x y w] (kit/flow [x y w] (concat [{:s what :bold? true} (str (when-not (map? now) (str ". Now it is " (kit/shortened (in-words now)))) ".\n")]
                                                     (mapcat (fn [want] [{:s (:by want) :bold? true} {:s (str " " (wants want) ".\n") :color :dim}]) all)
                                                     ["Whose word holds? You are asked only once."])))
        names  (conj (mapv (fn [{:keys [by]}] [by by]) all) ["As it is now" :nobody])
        widest (long (apply max (map (comp kit/button-w first) names)))
        ;; as many beside each other as their names leave room for, as two of them cut short could look the same
        rows   (partition-all (max 1 (min 3 (quot inner (+ widest (long kit/gap))))) names)
        row-h  (+ (long kit/button-h) (long kit/gap))
        below  (* row-h (inc (count rows)))
        most   (* 4 (quot (- (long (second room)) 48 p 28 8 below p) 4))
        text-h (min most (long (kit/grid (:h (said 0 0 inner)))))
        h      (kit/grid (+ p 28 text-h 8 below p))
        [x y]  (layout/middle room w h)
        x (long x) y (long y) by (+ y p 28 text-h 8)]
    (kit/pane :mods-disagree [x y w h] {:modal? true :cover :night}
              (concat [(kit/mark [x y 4 h] :warn)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :warn)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] (str "Mods disagree" (when more (str ", 1 of " (inc (count more))))) {:size 20 :bold? true})]
                      (kit/fitted :mods-disagree [(+ x p) (+ y p 28) inner text-h] #(said (+ x p) (+ y p 28) %))
                      (mapcat (fn [i row] (kit/choice [(+ x p) (+ by (* row-h (long i))) inner kit/button-h]
                                                      (for [[label who] row] {:label label :do #(decide! clash who)})))
                              (range) rows)
                      (let [bw (kit/button-w "Ask me later")]
                        (kit/button [(- (+ x w) p bw) (- (+ y h) p (long kit/button-h)) bw kit/button-h] "Ask me later" {:do #(decide! clash nil)}))))))

(plug/add! :pane {:id :mods-disagree :order 255 :on #{:main-menu}
                  :pane (fn [{:keys [room]}]
                          (when (empty? (mods/left-out))
                            (some-> (seq (mods/clashes)) (as-> clashes (question room clashes mods/decide!)))))
                  :also (fn [_] [(mods/left-out) (mods/clashes)])})
