(ns sim.light
  "How light it is on every cell, for the rules of the game. What the player sees is drawn from
   the same lights by sim.render.lighting, so the two cannot disagree about where they are.

   ANYTHING MAY SHINE. Whoever has lights on the map says so at the point :light, (lights
   world) -> [light ...], and is drawn, throws shadows and is reckoned with here, without a
   word to either. A light is
     {:id        a number of its own: by it, it flickers in its own time
      :pos       [x y]
      :radius    in cells
      :color     [r g b], 0 to 1
      :intensity 0 to 1
      :flame?    it is a fire, so it flickers
      :smoke     how thickly it smokes, 1 for a campfire; none if it does not say
      :at-most   it lights no cell more than that, 0 to 1, however close; for a glow that is there to
                 be seen and not to see by
      :carrier   the id of the pawn who has it in their hand: it moves as they do, and they
                 throw no shadow in it}
   The core's own entry is for buildings whose def says :light, `shining` finds them.

   RimWorld's numbers: a lamp lights a cell to at most 0.5, and full daylight is 1. Under 0.3
   it is DARK. A roof keeps the daylight out.

   OURS, not RimWorld's: light goes in straight lines. There it creeps round corners, but it
   casts no shadows there either; here somebody would stand in a black corner and count as lit."
  (:require
   [sim.calendar     :as calendar]
   [sim.curve        :as curve]
   [sim.defs         :as defs]
   [sim.derived      :as derived]
   [sim.entity       :as entity]
   [sim.fog          :as fog]
   [sim.plug         :as plug]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.tile         :as tile]))

(set! *warn-on-reflection* true)

(def ^:const dark-below "Under this much light it is dark." 0.3)
(def ^:const ^:private most-from-a-lamp 0.5)

;; ---------------------------------------------------------------------------
;; What shines
;; ---------------------------------------------------------------------------

(defonce ^:private lit-ids (atom nil))   ; of each map {kind {:ids :defs :found}}

(defn shining
  "The entities of `kind` whose def says :light. Which they are is worked out again only when
   there are others of that kind, for this is asked many times a tick."
  [world kind]
  (let [ids   (get-in world [:kinds kind])
        defs  (defs/all :thing)
        known (get (derived/latest lit-ids world) kind)
        found (if (and known (identical? ids (:ids known)) (identical? defs (:defs known)))
                (:found known)
                (let [found (filterv #(:light (defs/thing (:def (entity/entity world %)))) ids)]
                  (derived/remember! lit-ids world (assoc (derived/latest lit-ids world) kind {:ids ids :defs defs :found found}))
                  found))]
    (keep #(entity/entity world %) found)))

(defn light-of
  "The light that entity `e` gives by its def, or nil. An unbuilt fire is a plan and not a fire,
   and an opened casket has gone out, as has a fire with no wood left (fuel.fuel)."
  [{:keys [id pos def kind opened? out?] :as e}]
  (when-let [l (and pos (not opened?) (not out?)
                    (or (not= :building kind) (entity/built? e))
                    (:light (defs/thing def)))]
    (merge {:intensity 1.0} l {:id id :pos pos})))

(defn- of-buildings [world]
  (keep light-of (shining world :building)))

(plug/add! :light {:id :buildings :order 10 :lights of-buildings})

(defonce ^:private last-asked (atom nil))    ; of each map {:world :entries :grid :given :lights :standing :carried :hands}

(defn- found
  "The lights of `world`, worked out once for it, but none that shine where nobody has seen
   the land yet: {:lights all, :standing those that stay where
   they are, :carried the others, :hands {cell [those carried there]}}.
   A tick makes many worlds, and in most of them every light is where it was: then what
   each entry gives is `=` to what it gave last time, and the rest is not worked out again."
  [world]
  (let [entries (plug/entries :light)
        c       (derived/latest last-asked world)]
    (if (and c (identical? world (:world c)) (identical? entries (:entries c)))
      c
      (let [grid  (:grid world)
            given (mapv (fn [e] ((:lights e) world)) entries)]
        (derived/remember! last-asked world
                (if (and c (identical? entries (:entries c)) (identical? grid (:grid c))
                         (= given (:given c)))
                  (assoc c :world world)
                  (let [seen?   (fn [{[x y] :pos}] (not (fog/fogged? grid x y)))
                        lights  (into [] (comp cat (filter seen?)) given)
                        carried (filterv :carrier lights)]
                    {:world    world
                     :entries  entries
                     :grid     grid
                     :given    given
                     :lights   lights
                     :standing (filterv (complement :carrier) lights)
                     :carried  carried
                     :hands    (group-by :pos carried)})))))))

(defonce ^:private for-drawing (atom nil))   ; ([world entries lights] ...), of the last few ticks

(defn ready!
  "Have the lights of `world` at hand for whoever draws it, and give it back. For the clock, at the
   end of a tick: `found` then knows nearly all of them, while a frame would come to it in the
   middle of the next tick, and the two would take each other's memory away. Nothing hangs on it."
  [world]
  (let [now [world (plug/entries :light) (:lights (found world))]]
    (swap! for-drawing (fn [before] (cons now (doall (take 3 before))))))
  world)

(defn lights
  "Every light on the map, from all who have some."
  [world]
  (if-let [[_ _ lights] (let [entries (plug/entries :light)]
                          (some (fn [[of by :as one]] (when (and (identical? of world) (identical? by entries)) one))
                                @for-drawing))]
    lights
    (:lights (found world))))

;; ---------------------------------------------------------------------------
;; Where it falls
;; ---------------------------------------------------------------------------

(defn stops?
  "Does light end at (x, y)? At rock, walls and doors, all that holds a roof up."
  [world x y]
  (roof-support/holds? world x y))

(defn sees?
  "Is the straight line between the middles of two cells clear? What stands on either of them
   does not count, so that a wall is lit from in front. Between two walls that touch at a
   corner nothing gets through."
  [world [x0 y0] [x1 y1]]
  (let [x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        nx (Math/abs (- x1 x0)) ny (Math/abs (- y1 y0))
        sx (if (< x0 x1) 1 -1)  sy (if (< y0 y1) 1 -1)
        {:keys [width height]} (:grid world)
        holders (roof-support/holders world)
        stops?  (fn [x y] (and (tile/in-bounds? width height x y)
                               (aget holders (tile/idx width x y))))]
    ;; i and j are the sides crossed so far; the next is whichever the line comes to first
    (loop [x x0, y y0, i 0, j 0]
      (cond
        (and (= x x1) (= y y1))                   true
        (and (< 0 (+ i j)) (stops? x y))          false
        :else
        (let [across (* (inc (* 2 i)) ny) down (* (inc (* 2 j)) nx)]
          (cond
            (= across down) (if (and (stops? (+ x sx) y) (stops? x (+ y sy)))
                              false
                              (recur (+ x sx) (+ y sy) (inc i) (inc j)))
            (< across down) (recur (+ x sx) y (inc i) j)
            :else           (recur x (+ y sy) i (inc j))))))))

(defn strength
  "How much `light` gives a cell `d` cells away that it can see."
  ^double [{:keys [radius color intensity at-most]} d]
  (let [d (double d) r (double radius)]
    (if (< r d)
      0.0
      (min (double (or at-most most-from-a-lamp))
           (* 3.6 (double intensity) (double (reduce max color))
              (+ (* 0.6 (- 1.0 (/ d r))) (/ 0.4 (max 0.01 (* d d)))))))))

(defn- from
  "What `light` gives `cell`."
  ^double [world {:keys [pos] :as light} [x y :as cell]]
  (let [[lx ly] pos
        s (strength light (Math/hypot (- (double x) (double lx)) (- (double y) (double ly))))]
    (if (and (pos? s) (sees? world pos cell)) s 0.0)))

(defn- patch
  "What `light` gives the cells round it: {:x :y :size} of the square it may reach, and :lit
   row by row."
  [world {:keys [pos radius] :as light}]
  (let [r    (long (Math/ceil (double radius)))
        size (inc (* 2 r))
        x    (- (long (first pos)) r)
        y    (- (long (second pos)) r)
        lit  (double-array (* size size))]
    (dotimes [k (alength lit)]
      (let [cell [(+ x (rem k size)) (+ y (quot k size))]]
        (aset lit k (from world light cell))))
    {:x x :y y :size size :lit lit}))

(defn- all-together
  "What the best of `patches` gives each cell of the map."
  ^doubles [patches width height]
  (let [width (long width) height (long height)
        all   (double-array (* width height))]
    (doseq [{:keys [x y size lit]} patches]
      (let [^doubles lit lit x (long x) y (long y) size (long size)]
        (dotimes [k (alength lit)]
          (let [cx (+ x (rem k size)) cy (+ y (quot k size))]
            (when (tile/in-bounds? width height cx cy)
              (let [i (tile/idx width cx cy)]
                (aset all i (max (aget all i) (aget lit k)))))))))
    all))

(defonce ^:private standing (atom nil))     ; of each map {:world :stops [holders width] :lights :patches {light patch} :lit}

(defn- lit-by-standing
  "What the lights that stay where they are give each cell. The patch of a light is kept until
   something that stops light comes or goes within it."
  ^doubles [world]
  (let [c (derived/latest standing world)]
    (if (and c (identical? world (:world c)))
      (:lit c)
      (let [{:keys [width height]} (:grid world)
            width   (long width)
            lights  (:standing (found world))
            stops   [(roof-support/holders world) width]
            changed (when c (derived/changed (:stops c) stops))
            cells   (when changed
                      (let [cells (volatile! [])]
                        (derived/each-cell changed 0 #(vswap! cells conj [(rem (long %) width) (quot (long %) width)]))
                        @cells))
            as-was  (fn [light]
                      (when-let [{:keys [x y size] :as patch} (and cells (get (:patches c) light))]
                        (when-not (some (fn [[cx cy]] (and (< -1 (- (long cx) (long x)) (long size))
                                                           (< -1 (- (long cy) (long y)) (long size))))
                                        cells)
                          patch)))
            next    (if (and cells (empty? cells) (= lights (:lights c)))
                      c
                      (let [patches (into {} (map (fn [l] [l (or (as-was l) (patch world l))])) lights)]
                        {:lights lights :patches patches :lit (all-together (vals patches) width height)}))]
        (derived/remember! standing world (assoc next :world world :stops stops))
        (:lit next)))))

(def ^:private daylight
  "Time of day, 0 is midnight -> how light the sky is. RimWorld's nights are black to whoever
   works in them; ours are drawn lighter, so that the player can see."
  [[0.20 0.0] [0.30 1.0] [0.72 1.0] [0.86 0.0]])

(defn sky
  "How light the sky is now, 0 to 1."
  ^double [world]
  (double (curve/at daylight (calendar/day-fraction world))))

(defn- daylight-at ^double [world [x y]]
  (if (roof/roofed? world x y) 0.0 (sky world)))

(defn standing-glow
  "How light it is at `cell` without the lights that people carry."
  ^double [world [x y :as cell]]
  (let [{:keys [width height]} (:grid world)
        day (daylight-at world cell)]
    (if (or (<= 1.0 day) (not (tile/in-bounds? width height x y)))
      day
      (max day (aget (lit-by-standing world) (tile/idx width x y))))))

(defn- brighter
  "`g`, or what the best of `lights` gives `cell` if that is more. No light gives more than
   `most-from-a-lamp`, so the first that gives as much ends the search."
  ^double [world cell g lights]
  (double (reduce (fn [g l]
                    (let [g (max (double g) (from world l cell))]
                      (if (<= most-from-a-lamp g) (reduced g) g)))
                  (double g) lights)))

(defn glow-at
  "How light it is at `cell`, 0 to 1: the sky or the best of the lights, whichever is more.
   Whoever walks asks this at every step, and most of them in the dark have a torch of their
   own, so those carried on the cell itself come first."
  ^double [world cell]
  (let [g (standing-glow world cell)]
    (if (<= most-from-a-lamp g)
      g
      (let [{:keys [carried hands]} (found world)
            g (brighter world cell g (get hands cell))]
        (if (<= most-from-a-lamp g) g (brighter world cell g carried))))))

(defn dark? "Is it dark at `cell`?" [world cell] (< (glow-at world cell) dark-below))

(defn describe
  "How light it is at `cell`, in words: RimWorld's three."
  [world cell]
  (let [g (glow-at world cell)]
    (str (cond (< g dark-below) "Dark" (< 0.9 g) "Brightly lit" :else "Lit")
         " (" (Math/round (* 100.0 g)) "%)")))
