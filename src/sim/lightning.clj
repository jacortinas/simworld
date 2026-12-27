(ns sim.lightning
  "Lightning. While there is a storm (:strikes of a kind of weather, weather.edn) it strikes now and
   then somewhere under the open sky, all over the map, or round one spot if the storm is over that.
   RimWorld's rules.

   A strike is the event {:type :struck :at cell}. What it does there is for whoever hears it. This
   file only remembers the last few, so that they can be seen (sim.render.layers.rain); so
   anybody else who announces one has the bolt with it.

   World state, saved: (:lightning world), [{:at cell :tick tick} ...]."
  (:require
   [sim.calendar :as calendar]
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

(defn lightning-system
  "Normal band: does it strike in this tick?"
  [world _due]
  (let [a-day (weather/blend world #(:strikes % 0))]
    (if (and (pos? a-day)
             (< (double (first (rng/next-double (rng/derive-seed (:rng-seed world 0) (:clock world 0) 0xF1A5))))
                (/ a-day (double calendar/ticks-per-day))))
      (if-let [cell (open-cell world 0xB017 (:over (:weather world)))]
        (events/enqueue world (events/event :struck {:at cell}))
        world)
      world)))

(def ^:const ^:private remembered "Ticks for which a strike is kept." 90)

(defn- remember [world {:keys [at]}]
  (let [clock (long (:clock world 0))]
    (update world :lightning
            (fn [strikes] (conj (filterv #(< (- clock (long (:tick %))) (long remembered)) strikes) {:at at :tick clock})))))

(defn- come-over
  "A flashstorm comes up over one part of the map."
  [world]
  (let [{:keys [weather lasts]} (defs/incident :flashstorm)
        [least most]            (:within (defs/entry :weather weather))
        seed                    (rng/derive-seed (:rng-seed world 0) (:clock world 0) 0xF1A6)
        [r s]                   (rng/next-int seed (inc (- (long most) (long least))))
        [n _]                   (rng/next-int s (inc (- (long (second lasts)) (long (first lasts)))))]
    (if-let [cell (open-cell world 0xF1A7 nil)]
      (-> world
          (weather/put-on weather {:lasts (+ (long (first lasts)) (long n))
                                   :over  {:at cell :radius (+ (long least) (long r))}})
          (letters/post {:def :flashstorm :targets [cell]}))
      world)))

;; ---------------------------------------------------------------------------

(plug/add! :state {:id :lightning :fresh (constantly [])})
;; In time for the events of this tick, and by the weather of this tick.
(plug/add! :tick/normal {:id :lightning :order 15 :run lightning-system})
(plug/add! :event {:id :lightning :on :struck :hear remember})
(plug/add! :incident {:id :flashstorm :happen come-over})
