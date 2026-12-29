(ns sim.ui.chosen-pane
  "Several people or things are chosen: who they are and how they do, or how many there are of what.
   A click on a line keeps that one alone, with Shift it goes."
  (:require
   [sim.choosing  :as choosing]
   [sim.command   :as command]
   [sim.defs      :as defs]
   [sim.doing     :as doing]
   [sim.entity    :as entity]
   [sim.keys      :as keys]
   [sim.people    :as people]
   [sim.plug      :as plug]
   [sim.render.names :as names]
   [sim.text      :as text]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private person-h 44)
(def ^:const ^:private sort-h 32)

(def ^:private words
  {:ours ["person" "people"] :others ["stranger" "strangers"] :goods ["stack" "stacks"]
   :buildings ["building" "buildings"] :plants ["plant" "plants"]})

(defn- person [world called {:keys [id] :as pawn} [x y w]]
  (let [x (long x) y (long y) w (long w) rect [x y w person-h]
        ours? (entity/ours? pawn)
        mw    (if ours? 148 0)
        nw    104
        dx    (+ x 48 nw 8)]
    (concat
     [(kit/box rect {:line :line :sides #{:bottom} :over? true})
      (kit/face [(+ x 4) (+ y 4) 36 36] pawn)
      (kit/text [(+ x 48) y nw person-h] (called id) {:bold? true})
      (kit/text [dx y (- (+ x w) dx mw 12) person-h] (doing/says world pawn) {:color :dim})]
     (when ours?
       (kit/meter [(- (+ x w) mw) (+ y 12) (- mw 8)] "Mood" (people/level world pawn :mood) (or (people/tone world pawn :mood) :calm)))
     [(kit/press rect #(if (keys/shift?) (command/add-to-chosen! id) (ui/select! id)))])))

(defn sorts
  "PURE: what there is among `es`, no people: {:label :graphic :ids :value}, the most first."
  [es]
  (->> (group-by (juxt #(:def % (or (:material %) (:kind %))) entity/blueprint?) es)
       (map (fn [[[def-id plan?] es]]
              (let [n (count es) units (long (reduce + (map #(long (:count % 1)) es)))
                    goods? (= :item (:kind (first es)))]
                {:label   (str (defs/thing-label def-id) (when plan? ", planned"))
                 :graphic (:graphic (defs/thing def-id))
                 :ids     (mapv :id es)
                 :count   n
                 :value   (if goods? (str units " in " (text/many n "stack" "stacks")) (str n))})))
       (sort-by (juxt (comp - :count) :label))))

(defn- one-sort [{:keys [label graphic ids value]} [x y w]]
  (let [x (long x) y (long y) w (long w) rect [x y w sort-h]
        vw (kit/width-of value 16 true)]
    [(kit/box rect {:line :line :sides #{:bottom} :over? true})
     (when graphic (kit/picture [(+ x 4) (+ y 4) 24 24] graphic {:count kit/heap}))
     (kit/text [(+ x 40) y (- w 40 vw 16) sort-h] label)
     (kit/text [(- (+ x w) vw 8) y vw sort-h] value {:bold? true})
     (kit/press rect #(ui/choose! ids))]))

(defn- pane [{:keys [room world] view :ui :as frame}]
  (when (= :chosen (layout/showing frame))
    (let [es      (choosing/entities world (:chosen view))
          kind    (choosing/kind-of (first es))
          people? (= :pawn (:kind (first es)))
          more    (long (:left-out view 0))
          [x y w h :as rect] (layout/bottom-left room :chosen)
          x (long x) y (long y) w (long w) h (long h)
          top     (+ y (long kit/tabs-h))
          note-h  (if (pos? more) 28 0)
          rows    (if people? es (sorts es))
          line    (if people? (partial person world (names/called (entity/pawns world))) one-sort)
          row-h   (long (if people? person-h sort-h))
          [one many] (words kind)]
      (kit/pane :chosen rect
                (concat
                 (kit/tabs [x y w] [{:label (text/many (count es) one many) :on? true}])
                 (when (pos? more)
                   [(kit/text [(+ x (long kit/pad)) top (- w 24) note-h]
                              (str "There were " more " more. No more than " choosing/most " can be chosen at once.") {:size 14 :color :warn})])
                 (kit/fitted [:chosen kind] [(+ x 4) (+ top note-h 4) (- w 8) (- h (long kit/tabs-h) note-h 8)]
                             (fn [w]
                               {:h     (* row-h (count rows))
                                :parts (into [] (comp (map-indexed (fn [i r]
                                                                     (line r [(+ x 4) (+ top note-h 4 (* (long i) row-h)) w])))
                                                      cat (remove nil?))
                                             rows)})))))))

(plug/add! :pane {:id :chosen :order 85 :pane pane})
