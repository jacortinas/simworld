(ns sim.heat
  "How warm it is, cell by cell. Warmth comes from what gives it (the point :heat: fires, and
   people themselves), or is taken by what gives less than nothing. It spreads through the air, a
   little through walls, and is lost through the roof, or much faster where there is none. What it does to people is exposure.exposure.

   RimWorld has one temperature for a whole room. OURS is for each cell, worked out with its
   rates, so that a closed room settles where it does there, within a degree or so. Then it is
   warmest by the fire, a door left open is felt, a fire in the open warms those who sit round
   it, and nothing has to know what a room is.
   Nothing gets through an overhead mountain, so a home in the rock is easy to heat, and is where it
   stays mild when it freezes outside, or in a heat wave: the mountain takes away, slowly, what is
   above its own 15 degrees.

   (:heat world) is the field (sim.field), in thousandths of a degree. It is SAVED: like the
   roofs it is not made from the map, it remembers. Until the first step there is none, and it is
   as warm everywhere as it would be then. What passes between cells is made from the map
   (`shares`), and kept."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.door     :as door]
   [sim.elements :as elements]
   [sim.entity   :as entity]
   [sim.field    :as field]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]
   [sim.temperature :as temperature]
   [sim.tile     :as tile]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(def ^:const every "Ticks from one step to the next." 10)

(defn- thousandths ^long [degrees] (Math/round (* 1000.0 (double degrees))))

;; ---------------------------------------------------------------------------
;; What lets how much through
;; ---------------------------------------------------------------------------

(defn- lay-shares
  "The shares of sim.field: `old` with only `cells` done again, or all if they are nil."
  [tiles standing roofs old cells]
  (let [{:keys [air door wall rock sky roof mountain]} (defs/entry :heat :shares)
        side (if cells (aclone ^ints (:side old)) (int-array (count tiles)))
        up   (if cells (aclone ^ints (:up old)) (int-array (count tiles)))]
    (derived/each-cell cells (count tiles)
                       (fn [i]
                         (aset side (int i) (int (if (tile/holds-roof? (nth tiles i)) rock air)))
                         (aset up (int i) (int (case (nth roofs i) nil sky :thick mountain roof)))))
    (derived/each-standing standing cells
                           (fn [i b]
                             (when (entity/built? b)
                               (cond
                                 (:portal? b)      (aset side (int i) (int door))
                                 (:blocks-path? b) (aset side (int i) (int wall))))))
    {:side side :up up}))

(defonce ^:private cache (atom nil))

(defn shares
  "What passes between the cells of `world`, with every door shut."
  [world]
  (let [{:keys [width tiles]} (:grid world)
        standing (derived/standing world :building)
        roofs    (:cells (:roof-grid world))]
    (derived/kept cache [tiles standing roofs width (defs/content)]
                  (fn [_] (lay-shares tiles standing roofs nil nil))
                  (fn [old cells _] (lay-shares tiles standing roofs old cells)))))

(defn- with-doors-open
  "`shares` as they are while some doors stand open. Which do is not in what is kept: they open
   and shut all day."
  [shares world]
  (let [open (into [] (comp (filter #(pos? (long (:open % 0)))) (mapcat entity/footprint)) (door/doors world))]
    (if (empty? open)
      shares
      (let [{:keys [width height]} (:grid world)
            air  (int (:air (defs/entry :heat :shares)))
            side (aclone ^ints (:side shares))]
        (doseq [[x y] open :when (tile/in-bounds? width height x y)]
          (aset side (tile/idx width x y) air))
        (assoc shares :side side)))))

;; ---------------------------------------------------------------------------
;; What it is now
;; ---------------------------------------------------------------------------

(defn- at-first
  "How warm a cell under this roof is, in thousandths, before anything has warmed or cooled it."
  ^long [world roof]
  (thousandths (if (= :thick roof)
                 (:degrees (defs/entry :heat :underground))
                 (weather/degrees world))))

(defn of-world
  "The field of `world`, also before the first step."
  [world]
  (let [{:keys [width height] :as grid} (:grid world)]
    (if (field/fits? (:heat world) grid)
      (:heat world)
      (let [outside (at-first world nil)
            under   (at-first world :thick)]
        (field/field width height
                     (int-array (map #(if (= :thick %) under outside) (:cells (:roof-grid world)))))))))

(defn degrees
  "How warm it is on a cell."
  ^double [world [x y]]
  (let [{:keys [width height] :as grid} (:grid world)
        now (:heat world)]
    (cond
      (not (tile/in-bounds? width height x y)) (weather/degrees world)
      (field/fits? now grid)                   (/ (aget (field/cells now) (tile/idx width x y)) 1000.0)
      :else                                    (/ (at-first world (nth (:cells (:roof-grid world)) (tile/idx width x y)))
                                                  1000.0))))

;; ---------------------------------------------------------------------------
;; What gives warmth
;; ---------------------------------------------------------------------------

(defn sources
  "Everything that gives warmth, [{:at cell :degrees a step :until degrees} ...]."
  [world]
  (into [] (mapcat #((:gives %) world)) (plug/entries :heat)))

(defn- of-people [world]
  (let [body (defs/entry :heat :body)]
    (keep #(when-let [pos (:pos %)] (assoc body :at pos)) (entity/pawns world))))

(defn- round-it
  "How warm it is on average beside cell `i` of `field`, in thousandths, counting only the cells
   that `counts?` says yes to; on it, if there are none."
  [field i counts?]
  (let [^ints in (field/cells field)
        sum      (volatile! 0)
        many     (volatile! 0)]
    (derived/beside i (:width field) (alength in)
                    (fn [j]
                      (when (counts? j)
                        (vswap! sum + (aget in (int j)))
                        (vswap! many inc))))
    (if (zero? (long @many)) (aget in (int i)) (quot (long @sum) (long @many)))))

(defn beside
  "How warm the air round `cell` is, in degrees: what a fire there has to live on. Walls are as
   warm as they like."
  ^double [world [x y]]
  (let [now  (of-world world)
        side ^ints (:side (shares world))
        air  (long (:air (defs/entry :heat :shares)))]
    (/ (long (round-it now (tile/idx (:width now) x y) #(<= air (aget side (int %))))) 1000.0)))

(defn- held
  "`thousandths`, or as cold and as hot as it can get. RimWorld's."
  ^long [^long thousandths]
  (max -273000 (min 1000000 thousandths)))

(defn- warm!
  "Adds to `out` what `sources` give. One gives only while the cells round it are colder than its
   :until, by what they were `before`, or a small room would become an oven; one that cools, only
   while they are warmer."
  [^ints out before sources]
  (let [width  (long (:width before))
        height (long (:height before))]
    (doseq [{[x y] :at :keys [degrees until]} sources
            :when (tile/in-bounds? width height x y)]
      (let [i    (tile/idx width x y)
            left (- (thousandths until) (long (round-it before i any?)))]
        (when (pos? (* left (double degrees)))
          (aset out i (int (held (+ (aget out i) (thousandths degrees))))))))))

(defn- pour
  "`world` with every one of `cells` so many `degrees` warmer at once."
  [world cells degrees]
  (let [{:keys [width height] :as now} (of-world world)
        out (aclone (field/cells now))]
    (doseq [[x y] cells :let [i (tile/idx width x y)]]
      (aset out i (int (held (+ (aget out i) (thousandths degrees))))))
    (assoc world :heat (field/field width height out))))

(defn- rise!
  "Hot air rises: under the open sky, of what `out` is far warmer than `outside`, a share is gone
   with every step. So a fire in the open can be stood beside, and one under a roof cannot."
  [^ints out ^ints up ^long outside]
  (let [{:keys [from share]} (defs/entry :heat :rising)
        sky   (long (:sky (defs/entry :heat :shares)))
        from  (+ outside (thousandths from))
        share (double share)]
    (dotimes [i (alength out)]
      (let [over (- (aget out i) from)]
        (when (and (pos? over) (= sky (aget up i)))
          (aset out i (int (- (aget out i) (long (* share over))))))))))

(defn- cool-by-rock!
  "Takes from `out` what the mountain does, where one is overhead: there nothing goes `up`."
  [^ints out ^ints up]
  (let [{:keys [degrees share]} (defs/entry :heat :underground)
        own   (thousandths degrees)
        share (long share)]
    (dotimes [i (alength out)]
      (when (zero? (aget up i))
        (let [over (- (aget out i) own)]
          (when (pos? over)
            (aset out i (unchecked-int (- (aget out i) (quot (* over share) field/of-all))))))))))

(defn step
  "The field of `world` one step later."
  [world]
  (let [{:keys [width height] :as now} (of-world world)
        outside (thousandths (weather/degrees world))
        shares  (shares world)
        out     (field/flow now (with-doors-open shares world) outside)]
    (rise! out (:up shares) outside)
    (cool-by-rock! out (:up shares))
    (warm! out now (sources world))
    (field/field width height out)))

(defn heat-system
  "Normal band."
  [world _due]
  (if (schedule/due? (:clock world 0) every 0)
    (assoc world :heat (step world))
    world))

;; ---------------------------------------------------------------------------

(defn- note
  "How warm it is on a cell. Of rock there is nothing to say."
  [world [x y :as cell]]
  (when-not (tile/holds-roof? (tile/tile-at (:grid world) x y))
    (temperature/text (degrees world cell))))

(defs/add-category! :heat map?)
(defs/add-content! "defs/heat.edn")

(plug/add! :state {:id :heat :fresh (constantly nil)})
(plug/add! :heat {:id :buildings :order 10 :gives #(elements/given-by-buildings % :heat)})
(plug/add! :heat {:id :people :order 20 :gives of-people})
(plug/add! :element {:id :warmth :order 10 :pour pour})
(plug/add! :tile-note {:id :heat :order 5 :note note})
;; Two hours without anybody, and it is as warm as outside, or as the mountain is.
(plug/add! :catch-up {:id :heat :order 50 :run (fn [world missed]
                                                 (cond-> world (< (* 2 (long calendar/ticks-per-hour)) (long missed)) (assoc :heat nil)))})
;; Once the doors and roofs are what they are in this tick, and before anybody decides anything.
(plug/add! :tick/normal {:id :heat :order 156 :run heat-system})
