(ns farming.pane
  "What the player sets of a field: its crop, whether it is sown and what else is cut there. And the tool that lays one out."
  (:require
   [farming.farming :as farming]
   [sim.command   :as command]
   [sim.defs      :as defs]
   [sim.plug      :as plug]
   [sim.text      :as text]
   [sim.tools     :as tools]
   [sim.ui.kit    :as kit]))

(set! *warn-on-reflection* true)

(defn grow!
  "Have growing zone `id` sown with `crop`, if the colony knows how and it would grow there. What
   else grows there is cleared."
  [id crop]
  (command/change-zone! id (fn [world z] (when (some #{crop} (farming/choices world z)) {:crop crop}))))

(defn toggle!
  "Switch `what` of growing zone `id` off, or on again: :sow?, sowing (what is ripe is
   harvested all the same), or :cut?, cutting the other plants in it."
  [id what]
  (command/change-zone! id (fn [_world z] {what (not (get z what true))})))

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

(defn- settings [world {:keys [id] :as z} [x top w]]
  (let [x (long x) top (long top) w (long w)]
    {:h     72
     :parts (concat
             [(kit/text [x top 72 kit/button-h] "Grow")]
             (kit/choice [(+ x 80) top (- w 80) kit/button-h]
                         (for [crop (farming/choices world z)]
                           {:label (farming/crop-name crop) :on? (= crop (:crop z))
                            :do #(grow! id crop) :tip #(crop-tip world z crop)}))
             (kit/tick [(+ x 80) (+ top 36) 160 24] "Sow it" (:sow? z true) #(toggle! id :sow?)
                       {:tip "Without this the field is harvested once more and then left alone."})
             (kit/tick [(+ x 256) (+ top 36) 200 24] "Cut other plants" (:cut? z true) #(toggle! id :cut?)
                       {:tip "Without this nothing is sown where something else stands."}))}))

(plug/add! :zone-pane {:id :growing :settings settings})

(plug/add! :tool (merge {:id :zone-growing :in :zone :order 20 :label "Growing" :icon :icon/grow-zone
                         :about "A field. It is sown, harvested and sown again without orders. Soil takes Planting first. A fungal floor takes nothing but the dark."
                         :locked-by farming/locked-by}
                        (tools/zoning :growing)))
