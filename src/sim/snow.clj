(ns sim.snow
  "Snow that lies on the ground, cell by cell. It gathers where there is no roof while it snows
   (sim.weather), and melts by how warm the cell is (sim.heat): in a cold snap it stays, and round
   a campfire it is gone first. Deep snow is slow to walk in. RimWorld's rules and numbers.

   OURS: a step presses it down twenty times as much, so that a busy way stays open and can be
   seen. And a route is planned without a thought for snow, for it lies nearly everywhere.

   World state, saved: (:snow world), the depth as a field (sim.field), or nil when none lies, and
   then this costs nothing. Content is snow.edn; the look is sim.render.layers.snow."
  (:require
   [gridnoise.noise :as noise]
   [sim.defs     :as defs]
   [sim.field    :as field]
   [sim.heat     :as heat]
   [sim.pathgrid :as pathgrid]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(defn- rules [] (defs/entry :snow :ground))

(def ^:const ^:private full "The depth 1 in a field." 1000.0)

(defn depth
  "How deep the snow lies on a cell, 0 to 1."
  ^double [{:keys [grid snow]} [x y]]
  (if (and (field/fits? snow grid) (tile/in-bounds? (:width grid) (:height grid) x y))
    (/ (aget (field/cells snow) (tile/idx (:width grid) x y)) (double full))
    0.0))

(defn stage
  "The entry of :stages for the snow on a cell, or nil if there is none to speak of."
  [world cell]
  (let [d (depth world cell)]
    (when (pos? d)
      (last (take-while #(<= (double (:from %)) d) (:stages (rules)))))))

;; ---------------------------------------------------------------------------
;; It falls and melts
;; ---------------------------------------------------------------------------

(def ^:const ^:private every "Ticks from one round of looks to the next." 5)

(def ^:const ^:private rounds
  "In so many rounds every cell is looked at once: 36 times a day."
  167)

(defn- melting
  "What a look takes away where it is `t` degrees."
  ^double [^double t]
  (let [{:keys [slowly thaws-from quickly]} (:melts (rules))]
    (cond (<= t 0.0)                 0.0
          (< t (double thaws-from)) (* (double slowly) t t)
          :else                     (* (double quickly) t))))

(defn- unevenly
  "Half to all of the snow that falls stays on a cell, so that it lies in drifts."
  ^double [x y]
  (+ 0.5 (* 0.5 (noise/value-noise (* 0.08 (double x)) (* 0.08 (double y)) 0x5170))))

(defn- lay
  "The cells of `depths` after round `n` of looks. The cells of a round lie far apart, or one would see
   it sweep over the map."
  ^ints [{:keys [grid roof-grid] :as world} ^ints depths ^long n]
  (let [{:keys [width height tiles]} grid
        width  (long width)
        out    (aclone depths)
        warmth (field/cells (heat/of-world world))
        ground (pathgrid/for-world world)
        roofs  (:cells roof-grid)
        gain   (* (double (:gain (rules))) (weather/snowing world))]
    (dotimes [y height]
      (loop [x (long (mod (- n (* 23 y)) (long rounds)))]
        (when (< x width)
          (let [i (+ x (* width y))]
            (aset out i
                  (int (if (and (pathgrid/passable? ground x y) (:holds-snow? (tile/terrain-info (nth tiles i)) true))
                         (-> (+ (/ (aget depths i) (double full))
                                (if (nth roofs i nil) 0.0 (* gain (unevenly x y))))
                             (- (melting (/ (aget warmth i) 1000.0)))
                             (max 0.0) (min 1.0) (* (double full)) Math/round)
                         0))))
          (recur (+ x (long rounds))))))
    out))

(defn- none? [^ints depths]
  (loop [i 0]
    (or (= i (alength depths)) (and (zero? (aget depths i)) (recur (inc i))))))

(defn snow-system
  "Normal band. When the last of it is gone there is no field any more."
  [{:keys [grid snow] :as world} _due]
  (let [clock (long (:clock world 0))
        lies? (field/fits? snow grid)]
    (if (and (schedule/due? clock every 3) (or lies? (pos? (weather/snowing world))))
      (let [{:keys [width height]} grid
            n      (long (mod (quot clock (long every)) (long rounds)))
            depths (lay world (if lies? (field/cells snow) (int-array (* (long width) (long height)))) n)]
        (assoc world :snow (when-not (and (zero? n) (zero? (weather/snowing world)) (none? depths))
                             (field/field width height depths))))
      world)))

(defn tread
  "Whoever of `walkers` steps into snow presses it down."
  [{:keys [grid snow] :as world} walkers]
  (let [into-snow (when (field/fits? snow grid) (filter #(pos? (depth world (:pos %))) walkers))]
    (if (empty? into-snow)
      world
      (let [{:keys [width height]} grid
            depths (aclone (field/cells snow))
            less   (Math/round (* (double full) (double (:trodden (rules)))))]
        (doseq [{[x y] :pos} into-snow :let [i (tile/idx width x y)]]
          (aset depths i (int (max 0 (- (aget depths i) less)))))
        (assoc world :snow (field/field width height depths))))))

;; ---------------------------------------------------------------------------

(defs/add-category! :snow map?)
(defs/add-content! "defs/snow.edn")

(plug/add! :state {:id :snow :fresh (constantly nil)})
(plug/add! :underfoot {:id :snow :ticks (fn [world cell] (:ticks (stage world cell) 0))})
(plug/add! :step {:id :snow :run tread})
(plug/add! :tile-note {:id :snow :order 6 :note (fn [world cell] (:label (stage world cell)))})
;; What has melted while nobody was there goes by how warm it is outside now.
(plug/add! :catch-up {:id :snow :order 60
                      :run (fn [{:keys [grid snow] :as world} missed]
                             (if (field/fits? snow grid)
                               (let [looks (/ (double missed) (double (* (long every) (long rounds))))
                                     less  (Math/round (* (double full) looks (melting (weather/degrees world))))
                                     left  (int-array (map #(max 0 (- (long %) less)) (field/cells snow)))]
                                 (assoc world :snow (when-not (none? left) (field/field (:width grid) (:height grid) left))))
                               world))})
;; After the warmth it melts by.
(plug/add! :tick/normal {:id :snow :order 157 :run snow-system})
