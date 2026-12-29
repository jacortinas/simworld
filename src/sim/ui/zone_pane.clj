(ns sim.ui.zone-pane
  "What the player sees and sets of the selected zone. A growing zone has its crop chosen here,
   and whether it is sown and what else is cut; a stockpile can only be deleted so far."
  (:require
   [sim.command   :as command]
   [sim.defs      :as defs]
   [sim.entity    :as entity]
   [sim.farming   :as farming]
   [sim.plug      :as plug]
   [sim.text      :as text]
   [sim.think     :as think]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]
   [sim.zone      :as zone]))

(set! *warn-on-reflection* true)

(defn crop-tip
  "PURE: what `crop` would do in the soil of zone `z`."
  [world z crop]
  (let [{:keys [yield sow-min-skill needs-dark?]} (defs/thing crop)]
    {:title (defs/thing-label crop)
     :lines (cond-> [[(str "Ripe in " (text/many (Math/round (farming/days world z crop)) "day" "days")
                           (if needs-dark? " in the dark." " in this soil."))]
                     [(str "One plant gives " (text/in-words (map (fn [[k n]] (str n " " (name k))) yield)) ".")]]
              needs-dark?   (conj ["Light and cold stop it, and do it no harm. A wall keeps the light of a fire off it, and lets the warmth round the corner."])
              sow-min-skill (conj [(str "It takes Plants " sow-min-skill " to sow.")]))}))

(defn state-of-things
  "PURE: how the zone does, as [s tone]."
  [world z]
  (if (= :growing (:kind z))
    (let [{:keys [held-up] :as field} (farming/summary world z)]
      (cond (= :off held-up)                      ["Nothing new is being sown." nil]
            (not (think/sower? world (:crop z)))  ["Nobody here can sow this. It takes [Grow](work) work, and skill." :warn]
            (= :cold held-up)                     ["Too cold to sow." :warn]
            (farming/misplaced field)             [(farming/misplaced field) :warn]
            :else                                 ["Sown and harvested without orders." nil]))
    ["Loose things are brought here, by somebody with [Haul](work) work." nil]))

(defn- how-full [world z]
  (if (= :growing (:kind z))
    (let [{:keys [cells sown growth]} (farming/summary world z)]
      (str sown " of " (text/many cells "cell" "cells") " sown"
           (when (pos? (long sown)) (str ", " (Math/round (* 100.0 (double growth))) "% grown"))))
    (let [taken (into #{} (keep :pos) (entity/items world))]
      (str (count (filter taken (:cells z))) " of " (text/many (count (:cells z)) "cell" "cells") " full"))))

(defn- pane [{:keys [room world ui] :as frame}]
  (when (= :zone (layout/showing frame))
    (let [z  (zone/zone world (:selected-zone ui))
          id (:id z)
          [x y w h :as rect] (layout/bottom-left room :zone)
          x (long x) y (long y) w (long w) h (long h) p (long kit/pad)
          top (+ y (long kit/tabs-h) p)
          foot (- (+ y h) p (long kit/button-h))
          inner (- w p p)
          field? (= :growing (:kind z))
          [s tone] (state-of-things world z)
          crops (when field? (farming/choices world z))
          dw (kit/button-w "Delete")]
      (kit/pane :zone rect
                (concat
                 (kit/tabs [x y w] [{:label (zone/label z) :on? true :do (fn [])}]
                           {:fold {:open? true :do #(ui/select-zone! nil) :tip "Shut this. Esc does the same."}})
                 (when field?
                   (concat
                    [(kit/text [(+ x p) top 72 kit/button-h] "Grow")]
                    (kit/choice [(+ x p 80) top (- inner 80) kit/button-h]
                                (for [crop crops]
                                  {:label (farming/crop-name crop) :on? (= crop (:crop z))
                                   :do #(command/grow! id crop) :tip #(crop-tip world z crop)}))
                    (kit/tick [(+ x p 80) (+ top 36) 160 24] "Sow it" (:sow? z true) #(command/toggle-field! id :sow?)
                              {:tip "Without this the field is harvested once more and then left alone."})
                    (kit/tick [(+ x p 256) (+ top 36) 200 24] "Cut other plants" (:cut? z true) #(command/toggle-field! id :cut?)
                              {:tip "Without this nothing is sown where something else stands."})))
                 (:parts (kit/flow [(+ x p) (if field? (+ top 72) top) inner] (says/items world s) {:color (or tone :ink)}))
                 [(kit/text [(+ x p) foot (- inner dw 12) kit/button-h] (how-full world z) {:color :dim})]
                 (kit/button [(- (+ x w) p dw) foot dw kit/button-h] "Delete"
                             {:delete? true :do #(command/delete-zone! id)
                              :tip (if field? "What grows there stays." "What lies there stays.")}))))))

(plug/add! :pane {:id :zone :order 80 :pane pane})
