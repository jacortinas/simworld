(ns sim.ui.mods-notice
  "Says on the title screen which mods were left out for a fault of theirs, and why (sim.mods): a colony that was played
   with one of them would open without it. And asks, once, whose word is to hold where two of them disagree;
   what was said can be changed on the page of mods (sim.ui.mods-pane), which takes its words from here."
  (:require
   [clojure.string :as str]
   [sim.defs      :as defs]
   [sim.mods      :as mods]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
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
                                  {:on? true :do mods/read!})))))

(plug/add! :pane {:id :mods-left-out :order 260 :on #{:main-menu}
                  :pane (fn [{:keys [room]}] (some->> (seq (mods/unread)) (notice room)))
                  :also (fn [_] (mods/unread))})

;; ---------------------------------------------------------------------------
;; Where they disagree
;; ---------------------------------------------------------------------------

(defn- in-words "`x`, a value out of the content, as short as a player may be asked to read it." [x]
  (cond (nil? x)     "nothing"
        (map? x)     (if (:label x) (:label x) (str/join ", " (map (fn [[k v]] (str (in-words v) " " (in-words k))) x)))
        (coll? x)    (if (seq x) (str/join ", " (map in-words x)) "nothing")
        (keyword? x) (or (:label (defs/entry :thing x)) (str/replace (name x) "-" " "))
        :else        (str x)))

(defn- cut [s] (let [s (str s) most 28] (if (< most (count s)) (str (subs s 0 (- most 3)) "...") s)))

(defn- done? "Is it about what something does, and not about content?" [{[category] :at}] (= :plug category))

(defn what "What the mods disagree about in the clash `at`: \"Stone wall, holds out\"." [{label :label [category id & place] :at :as clash}]
  (str/capitalize (if (done? clash)
                    (str "how this works: " label)
                    (str/join ", " (map in-words (cons (or label (:label (defs/entry category id)) id) place))))))

(defn wants "What one of them wants, to be read after its name." [{:keys [does with gives]}]
  (case does
    :instead (str "wants this: " (kit/shortened with))
    :set    (str "wants it to be " (kit/shortened (in-words with))
                 (when (not= with gives) (str ", which with what others add is " (kit/shortened (in-words gives)))))
    :remove "takes it away"
    :change "changes it and needs it to be there"
    :alone  "changes it in a way that does not go with the others"))

(defn briefly "What comes of it, for a button." [{:keys [does with gives]}]
  (case does :instead (cut with), :set (cut (in-words gives)), :remove "gone", :change "there, and changed", :alone "its changes"))

(defn as-it-was "What there is without them in a clash, for a button." [{:keys [was] :as clash}]
  (cond (done? clash) "as usual", (map? was) "its own", :else (cut (in-words was))))

(defn who-could
  "The names of those whose word could hold in a clash, and :nobody. Not that where one mod takes away what another only
   changes: then it is either gone, or there and changed."
  [{:keys [holds] all :wants}]
  (cond-> (mapv :by all) (or (= :nobody holds) (not-any? #(= :change (:does %)) all)) (conj :nobody)))

(defn in-rows
  "`options` (kit/choice) in rows `w` units wide, as many beside each other as their labels leave room for: two of them cut
   short could look the same."
  [w options]
  (let [widest (long (apply max (map (comp kit/button-w :label) options)))]
    (partition-all (max 1 (min 3 (quot (long w) (+ widest (long kit/gap))))) options)))

(defn question
  "PURE: the question in a `room` about the first of `clashes` (sim.mods). A button calls (`decide!` clash who), and one that is
   there if there are more of them (`see-all!`)."
  [room [{:keys [at] all :wants :as clash} & more] decide! see-all!]
  (let [w 480 p (long kit/pad) inner (- w p p)
        now    (if (done? clash) {} (get-in (defs/content) at))
        said   (fn [x y w] (kit/flow [x y w] (concat [{:s (what clash) :bold? true} (str (when-not (map? now) (str ". Now it is " (kit/shortened (in-words now)))) ".\n")]
                                                     (mapcat (fn [want] [{:s (:by want) :bold? true} {:s (str " " (wants want) ".\n") :color :dim}]) all)
                                                     ["Whose word holds? You can change it later, under Mods."])))
        rows   (in-rows inner (for [who (who-could clash)] {:label (if (= :nobody who) "As it is now" who) :do #(decide! clash who)}))
        row-h  (+ (long kit/button-h) (long kit/gap))
        below  (* row-h (inc (count rows)))
        most   (* 4 (quot (- (long (second room)) 48 p 28 8 below p) 4))
        text-h (min most (long (kit/grid (:h (said 0 0 inner)))))
        h      (kit/grid (+ p 28 text-h 8 below p))
        [x y]  (layout/middle room w h)
        x (long x) y (long y) by (+ y p 28 text-h 8)
        foot   (- (+ y h) p (long kit/button-h))]
    (kit/pane :mods-disagree [x y w h] {:modal? true :cover :night}
              (concat [(kit/mark [x y 4 h] :warn)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :warn)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] (str "Mods disagree" (when more (str ", 1 of " (inc (count more))))) {:size 20 :bold? true})]
                      (kit/fitted :mods-disagree [(+ x p) (+ y p 28) inner text-h] #(said (+ x p) (+ y p 28) %))
                      (mapcat (fn [i row] (kit/choice [(+ x p) (+ by (* row-h (long i))) inner kit/button-h] row)) (range) rows)
                      (when more
                        (let [label (str "See all " (inc (count more)))]
                          (kit/button [(+ x p) foot (kit/button-w label) kit/button-h] label {:do see-all!})))
                      (let [bw (kit/button-w "Ask me later")]
                        (kit/button [(- (+ x w) p bw) foot bw kit/button-h] "Ask me later" {:do #(decide! clash nil)}))))))

(defn- see-all! "On the page of mods all of them can be read, so none is asked about any more." []
  (run! #(mods/decide! % nil) (mods/clashes))
  (ui/open-menu-page! :mods))

(plug/add! :pane {:id :mods-disagree :order 255 :on #{:main-menu}
                  :pane (fn [{:keys [room ui]}]
                          (when (and (empty? (mods/unread)) (nil? (:menu-page ui)))
                            (some-> (seq (mods/clashes)) (as-> clashes (question room clashes mods/decide! see-all!)))))
                  :also (fn [_] [(mods/unread) (mods/clashes)])})
