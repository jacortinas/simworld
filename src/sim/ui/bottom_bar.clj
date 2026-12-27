(ns sim.ui.bottom-bar
  "The bar along the bottom: a button for every pane that can be opened, and at the right the
   day, the weather and how fast time goes.

   The buttons are plugged in at the point :main-tab, {:id :label :sign}. One opens the pane of
   its :id at the bottom left, or calls its (:do)."
  (:require
   [clojure.string :as str]
   [sim.app       :as app]
   [sim.calendar  :as calendar]
   [sim.clock     :as clock]
   [sim.defs      :as defs]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]
   [sim.weather   :as weather]
   [sim.world     :as world])
  (:import
   (com.badlogic.gdx Gdx)))

(set! *warn-on-reflection* true)

(plug/add-all! :main-tab
  [{:id :build    :label "Build"    :sign :build}
   {:id :people   :label "People"   :sign :people}
   {:id :work     :label "Work"     :sign :work}
   {:id :research :label "Research" :sign :research}
   {:id :menu     :label "Menu"     :sign :menu :order 10000 :do #(app/enter-pause-menu!)}])

;; --- how things are ----------------------------------------------------------

(defn conditions
  "The weather in words, and what else hangs over everybody just now, like a cold snap, which stands alone when
   there is no weather to speak of. What is over may still be in the list for a while."
  ^String [world]
  (let [clock  (long (:clock world 0))
        labels (keep #(when (< clock (long (or (:until %) 0))) (:label (defs/incident (:def %))))
                     (:active-incidents world))
        {:keys [label usual?]} (defs/entry :weather (weather/shown world))]
    (str/join ", " (if (and usual? (seq labels)) labels (cons label labels)))))

(defn- what-weather
  "What the weather does."
  []
  (let [world @world/world
        {:keys [label says]} (defs/entry :weather (weather/shown world))]
    (says/explained world label says)))

(def ^:const ^:private second-ms 1000)

(defn sample-rate
  "PURE: `state` {:ms :tick :rate} with one more look at `clock`. :rate, ticks per second, is known
   once somebody has looked for a second, and counted anew every second."
  [{:keys [ms tick] :as state} now-ms clock]
  (let [now-ms (long now-ms) clock (long clock)
        gone   (- now-ms (long (or ms 0)))]
    (cond
      (or (nil? ms) (< clock (long tick)) (< (* 3 (long second-ms)) gone)) {:ms now-ms :tick clock :rate nil}
      (< gone (long second-ms)) state
      :else {:ms now-ms :tick clock :rate (/ (* 1000.0 (- clock (long tick))) gone)})))

(defonce ^:private rate (atom nil))

(defn- how-fast
  "How fast all of this goes, for who wonders."
  []
  (let [{:keys [rate]} (swap! rate sample-rate (System/currentTimeMillis) (:clock @world/world 0))]
    {:lines [[(str (if-let [g Gdx/graphics] (.getFramesPerSecond g) 0) " pictures a second")]
             [(if rate (str (Math/round (double rate)) " steps of the world a second") "Counting the steps of the world")]]}))

;; --- the pane -------------------------------------------------------------------

(def ^:const ^:private time-w 176)

(def ^:private speeds [[1.0 "1"] [5.0 "5"] [15.0 "15"]])

(defn- time-options
  "Stop, and the speeds. Whatever is chosen lets time go on, but for the first."
  []
  (if (clock/crash)
    (for [label [nil "1" "5" "15"]]
      (cond-> {:label label :cannot? true :tip "The game has stopped."} (nil? label) (assoc :sign :pause)))
    (let [paused? (clock/paused?*) speed (double (clock/speed*))]
      (cons {:sign :pause :on? paused? :do #(clock/toggle-pause!) :tip "Stop time, or let it go on. Space does the same."}
            (map-indexed
             (fn [i [s label]]
               {:label label :on? (and (not paused?) (= speed s))
                :do #(do (clock/set-speed! s) (clock/resume!))
                :tip (str (if (zero? (long i)) "Normal speed" (str label " times as fast")) ". Key " (inc (long i)) ".")})
             speeds)))))

(defn- buttons [open y]
  (reduce (fn [[parts x] {:keys [id label sign] f :do}]
            (let [w (kit/button-w label sign)]
              [(into parts (kit/button [x y w 32] label {:sign sign :on? (= id open) :do (or f #(ui/toggle-pane! id))}))
               (+ (long x) w 4)]))
          [[] layout/edge] (plug/entries :main-tab)))

(defn- words
  "`items`, {:s :bold? :color}, side by side and ending at `right`; those that would begin before
   `left` are left out, the first to go being the first. Gives [parts x], x being where they
   begin."
  [items left right y h]
  (reduce (fn [[parts x] {:keys [s bold?] :as item}]
            (let [w (kit/width-of s 16 bold?) x0 (- (long x) w 8)]
              (if (< x0 (long left)) (reduced [parts x])
                  [(conj parts (kit/text [x0 y w h] s (dissoc item :s))) x0])))
          [[] right] (reverse items)))

(defn- pane [{:keys [room world ui]}]
  (let [[_ y w h :as rect] (layout/bar room)
        by        (+ (long y) 4)
        [parts x] (buttons (:open ui) by)
        tx        (- (long w) (long layout/edge) (long time-w))
        sky       (str (conditions world) "  " (Math/round (weather/degrees world)) "°C")
        [said x0] (words [{:s (str (:colony-name world "")) :color :dim}
                          {:s (calendar/day-label world) :bold? true}
                          {:s (calendar/clock-label world)}
                          {:s sky :color :dim}]
                         (+ (long x) 8) (- tx 8) by 32)
        sky-x     (max (kit/grid x0) (kit/grid (- tx 8 (long (kit/width-of sky 16 false)) 8)))]
    (kit/pane :bar rect {:frame {:fill :sunk :line :edge :sides #{:top} :out? false :bleed? true}}
              (concat parts
                      said
                      (let [px (kit/grid x0)] [(kit/press [px by (- (long sky-x) (long px)) 32] nil {:tip how-fast})
                                                         (kit/press [sky-x by (- tx (long sky-x) 8) 32] nil {:tip what-weather})])
                      (kit/choice [tx by time-w 32] (time-options))))))

(plug/add! :pane {:id :bar :order 70 :pane pane
                  :also (fn [_] [(clock/paused?*) (clock/speed*) (some? (clock/crash))])})
