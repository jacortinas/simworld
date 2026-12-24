(ns sim.roof-support
  "What keeps a roof up. RimWorld's two rules:

     - a holder within 6.9 cells: 6 straight ahead, 4 by 5 across. What holds one says so
       in content (:holds-roof?): walls and doors once they are built, rock, and rock that
       has fallen in. Never what merely is in the way: a campfire, deep water.
     - joined to a holder, edge to edge, through other roof. A loose patch falls.

   Pure functions of the world, in two size-1 memos: what the holders reach, by grid and
   building-set identity, and what is joined to them, by that and the roof grid's identity.
   So they rebuild exactly when a holder or a roof comes or goes.

   Three consumers: sim.roof-plan, so that nobody builds a roof that cannot stand,
   sim.roof-collapse, which brings down what `unsupported-roof-cells` finds, and the
   :remove-roof job, by `take-down`."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.roof   :as roof]
   [sim.tile   :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(def ^:private in-reach
  "[dx dy] of every cell within 6.9 cells of a holder."
  (vec (for [dy (range -6 7) dx (range -6 7)
             :when (<= (+ (* dx dx) (* dy dy)) 47)]
         [dx dy])))

(defn- holders
  "For each cell, in tile order: does something there hold up a roof?"
  ^booleans [world]
  (let [{:keys [width height tiles]} (:grid world)
        rock  (into #{} (filter tile/holds-roof?) (distinct tiles))
        holds (boolean-array (map #(contains? rock %) tiles))]
    (doseq [b     (entity/buildings world)
            :when (and (entity/built? b) (:holds-roof? (defs/thing (:def b))))
            [x y] (entity/footprint b)
            :when (tile/in-bounds? width height x y)]
      (aset holds (tile/idx width x y) true))
    holds))

(defn- near-holder
  "For each cell: is a holder in reach?"
  ^booleans [^booleans holds ^long width ^long height]
  (let [near  (aclone holds)
        bare? (fn [x y] (and (tile/in-bounds? width height x y)
                             (not (aget holds (tile/idx width x y)))))]
    (dotimes [i (alength holds)]
      (when (aget holds i)
        (let [x (rem i width) y (quot i width)]
          ;; the nearest holder to any bare cell has a bare cell beside it, so the inside of a
          ;; mountain need not be asked
          (when (or (bare? (dec x) y) (bare? (inc x) y) (bare? x (dec y)) (bare? x (inc y)))
            (doseq [[dx dy] in-reach]
              (let [nx (+ x (long dx)) ny (+ y (long dy))]
                (when (tile/in-bounds? width height nx ny)
                  (aset near (tile/idx width nx ny) true))))))))
    near))

(defonce ^:private cache (atom nil))        ; {:grid :bset :reach {:holds :near}}
(defonce ^:private joined-cache (atom nil)) ; {:reach :roofs :joined}

(defn- reach
  "{:holds :near} of `world`, see holders and near-holder."
  [world]
  (let [grid (:grid world)
        bset (get-in world [:kinds :building])
        c    @cache]
    (if (and c (identical? grid (:grid c)) (identical? bset (:bset c)))
      (:reach c)
      (let [holds (holders world)
            r     {:holds holds :near (near-holder holds (:width grid) (:height grid))}]
        (reset! cache {:grid grid :bset bset :reach r})
        r))))

(defn- joined
  "For each cell: a holder, or roof joined to one."
  ^booleans [world]
  (let [{:keys [holds] :as r} (reach world)
        roofs (:cells (:roof-grid world))
        c     @joined-cache]
    (if (and c (identical? r (:reach c)) (identical? roofs (:roofs c)))
      (:joined c)
      (let [width  (long (:width (:grid world)))
            joined (aclone ^booleans holds)
            n      (alength joined)
            queue  (ArrayDeque.)
            look   (fn [i]
                     (let [i (int i)]
                       (when (and (not (aget joined i)) (some? (nth roofs i nil)))
                         (aset joined i true)
                         (.add queue (long i)))))]
        (dotimes [i n] (when (aget joined i) (.add queue (long i))))
        (loop []
          (when-let [i (.poll queue)]
            (let [i (long i) x (rem i width)]
              (when (pos? x) (look (dec i)))
              (when (< (inc x) width) (look (inc i)))
              (when (>= i width) (look (- i width)))
              (when (< (+ i width) n) (look (+ i width))))
            (recur)))
        (reset! joined-cache {:reach r :roofs roofs :joined joined})
        joined))))

(defn- at
  "Is `cells` true at (x, y)? False off the map."
  [world ^booleans cells x y]
  (let [{:keys [width height]} (:grid world)]
    (and (tile/in-bounds? width height x y)
         (aget cells (tile/idx width x y)))))

(defn holds?
  "Does something at (x, y) hold up a roof?"
  [world x y]
  (at world (:holds (reach world)) x y))

(defn in-reach?
  "Is a holder near enough for a roof at (x, y), once it is joined on?"
  [world x y]
  (at world (:near (reach world)) x y))

(defn supported?
  "Would a roof put up at (x, y) stand?"
  [world x y]
  (let [x (long x) y (long y)
        joined (joined world)]
    (and (in-reach? world x y)
         (or (at world joined x y)
             (at world joined (dec x) y) (at world joined (inc x) y)
             (at world joined x (dec y)) (at world joined x (inc y))))))

(defn unsupported-roof-cells
  "The cells whose roof, thin or thick, has nothing to hold it: what caves in."
  [world]
  (let [^booleans near   (:near (reach world))
        ^booleans joined (joined world)
        width (long (:width (:grid world)))]
    (into #{}
          (keep-indexed (fn [i roof]
                          (when (and roof (not (and (aget near i) (aget joined i))))
                            [(rem (long i) width) (quot (long i) width)])))
          (:cells (:roof-grid world)))))

(defn take-down
  "World with the roof over `cell` taken down by somebody who means to. Whatever thin roof that
   leaves with nothing to hold it comes away with it and hurts nobody, as in RimWorld; an
   overhead mountain still falls."
  [world [x y]]
  (let [loose  (unsupported-roof-cells world)
        world  (roof/set-roof-in world x y nil)
        came   (remove loose (unsupported-roof-cells world))]
    (reduce (fn [w [x y]]
              (if (= :thin (roof/roof-at (:roof-grid w) x y)) (roof/set-roof-in w x y nil) w))
            world came)))
