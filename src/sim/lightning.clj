(ns sim.lightning
  "Lightning. While there is a storm (:strikes of a kind of weather, weather.edn) it strikes now and
   then somewhere under the open sky, all over the map, or round one spot if the storm is over that.
   RimWorld's rules.

   A strike is the event {:type :struck :at cell}. What it does there is for whoever hears it. This
   file only remembers the last few, so that they can be seen (sim.render.sky); so
   anybody else who announces one has the bolt with it.

   World state, saved: (:lightning world), [{:at cell :tick tick} ...]."
  (:require
   [sim.calendar :as calendar]
   [sim.danger   :as danger]
   [sim.defs     :as defs]
   [sim.events   :as events]
   [sim.fog      :as fog]
   [sim.letters  :as letters]
   [sim.pathgrid :as pathgrid]
   [sim.plug     :as plug]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(defn- open-ground?
  "Can lightning come down on `cell`? Not on what stands there, nor where nobody has been."
  [world [x y :as cell]]
  (and (pathgrid/standable? world cell)
       (not (roof/roofed? world x y))
       (not (fog/fogged? (:grid world) x y))))

(defn- near?
  "Is `cell` within the part of the map that a storm is `over`? All of it, if that is nil."
  [{:keys [radius] [ax ay] :at :as over} [x y]]
  (or (nil? over)
      (<= (Math/hypot (- (long x) (long ax)) (- (long y) (long ay))) (double radius))))

(def ^:const ^:private tries "How many cells are drawn before it is given up." 200)

(defn- open-cell
  "A cell under the open sky, drawn from those a storm is `over`, or nil if none was found."
  [world salt over]
  (let [{:keys [width height]} (:grid world)
        draw (fn [[_ s]] (let [[x s] (rng/next-int s width) [y s] (rng/next-int s height)] [[x y] s]))]
    (->> (iterate draw [nil (rng/derive-seed (:rng-seed world 0) (:clock world 0) salt)])
         (take (inc (long tries)))
         (map first)
         (some #(when (and % (near? over %) (open-ground? world %)) %)))))

(defn- strikes?
  "Does it strike in this tick, at `a-day` strikes a day? `n` tells two storms apart."
  [world a-day n]
  (and (pos? (double a-day))
       (< (double (first (rng/next-double (rng/derive-seed (:rng-seed world 0) (:clock world 0) 0xF1A5 n))))
          (/ (double a-day) (double calendar/ticks-per-day)))))

(defn lightning-system
  "Normal band. While one storm turns into another, each strikes where it is."
  [world _due]
  (reduce (fn [w [n {:keys [id share over hard]}]]
            (let [a-day (* (double share) (double (or hard 1.0)) (double (:strikes (defs/entry :weather id) 0)))]
              (if-let [cell (when (strikes? w a-day n) (open-cell w (+ 0xB017 (long n)) over))]
                (events/enqueue w (events/event :struck {:at cell}))
                w)))
          world
          (map-indexed vector (weather/parts world))))

(def ^:const ^:private remembered "Ticks for which a strike is kept: a second, and it is seen for less." 30)

(defn- remember [world {:keys [at]}]
  (let [clock (long (:clock world 0))]
    (update world :lightning
            (fn [strikes] (conj (filterv #(< (- clock (long (:tick %))) (long remembered)) strikes) {:at at :tick clock})))))

(defn- come-over
  "A flashstorm comes up over one part of the map. The greater its `size`, the longer it stays and the
   more often it strikes."
  [world size]
  (let [times #(danger/by-size :flashstorm % size)
        world (-> (weather/put-on world (:weather (defs/incident :flashstorm)) {:hard (times :hard)})
                  (update-in [:weather :lasts] #(long (* (double %) (double (times :lasts))))))]
    (letters/post world {:def :flashstorm :targets [(:at (:over (:weather world)))]})))

;; ---------------------------------------------------------------------------

(plug/add! :state {:id :lightning :fresh (constantly [])})
;; In time for the events of this tick, and by the weather of this tick.
(plug/add! :tick/normal {:id :lightning :order 15 :run lightning-system})
(plug/add! :event {:id :last-strikes :on :struck :hear remember})
(plug/add! :incident {:id :flashstorm :happen come-over})
