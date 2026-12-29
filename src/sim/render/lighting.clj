(ns sim.render.lighting
  "What sim.render.layers.lighting draws, worked out without a graphics card: how dim it is
   where, which lights are in sight and where exactly, and who throws a shadow. PURE.

   DIM comes from two things, one over the other: the shade under a roof (sim.render.roof-shade) and
   the night (sim.render.daynight). Light takes it away again, and does nothing where nothing is dim:
   a fire at noon does not show. Nobody has to say which is which.

   INSIDE A MOUNTAIN (sim.gloom) neither counts: there everything is known and painted by the rules
   of sim.render.dark, or unknown and black. Near the mouth it is partly one and partly the other."
  (:require
   [sim.defs              :as defs]
   [sim.entity            :as entity]
   [sim.fog               :as fog]
   [sim.gloom             :as gloom]
   [sim.render.blocks     :as blocks]
   [sim.render.crowd]
   [sim.render.ground     :as ground]
   [sim.render.interp     :as interp]
   [sim.render.light      :as render-light]
   [sim.render.rock       :as rock]
   [sim.render.roof-shade :as roof-shade]
   [sim.roof-support      :as roof-support]
   [sim.tile              :as tile])
  (:import
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Where it is dim
;; ---------------------------------------------------------------------------

(def ^:private unseen
  "How much is black at each level of sim.gloom of what nobody has seen: all of it from where it is hidden
   on, so that of a cave only the mouth shows."
  [0.0 0.38 0.70 1.0 1.0])

(def ^:private seen-once "How much of what somebody has seen is painted as sim.render.dark has it."
  [0.0 0.45 0.80 0.95 1.0])

(defn made-from
  "What the dim is made from. As long as these are the same objects, so is it."
  [world]
  (conj (roof-shade/made-from world) (get-in world [:gloom :seen])))

(defn inside-of-cells
  "How much of every cell is {:unknown :known} for being inside a mountain, each 0 to 1 and in tile
   order; the rest of it is open. Rock that nobody has seen is as unknown as a cave that nobody has,
   or the cave would show in it."
  [world]
  (let [levels  (gloom/levels world)
        fogs    (fog/fogged-cells (:grid world))
        seen    (get-in world [:gloom :seen] #{})
        dark    (float-array unseen)
        read    (float-array seen-once)
        unknown (float-array (alength levels))
        known   (float-array (alength levels))]
    (dotimes [i (alength levels)]
      (let [level (aget levels i)]
        (cond (aget fogs i)       (aset unknown i (float 1.0))
              (zero? level)       nil                    ; both begin with 0
              (contains? seen i)  (aset known i (aget read level))
              :else               (aset unknown i (aget dark level)))))
    {:unknown unknown :known known}))

(defonce ^:private unknown-cache (atom nil))
(defonce ^:private known-cache (atom nil))

(defn- blended
  "`cells` as roof-shade/sampled: a side or a corner has the mean of the cells there."
  [cache world ^floats cells]
  (roof-shade/sampled cache cells [(:width (:grid world)) (:height (:grid world))]
                      (fn [a b c d]
                        (long (* 63.75 (+ (aget cells (int a)) (aget cells (int b))
                                          (aget cells (int c)) (aget cells (int d))))))))

(def ^:const ^:private faded
  "How much of the paint of what is only remembered the little map leaves out: it shows its ground about
   as light as the large one does."
  0.4)

(defn- veil-of-cells
  "How much black the little map has over each cell, 0 to 1."
  ^floats [{:keys [^floats unknown ^floats known]}]
  (let [out (aclone unknown)]
    (dotimes [i (alength out)] (aset out i (float (+ (aget out i) (* (double faded) (aget known i))))))
    out))

(defn dim-map
  "The dim of the whole map as {:width :height :shade :unknown :known :veil}: the shade and
   `inside-of-cells`, each as roof-shade/sampled, and the veil by the cell."
  [world]
  (let [{:keys [width height alpha]} (roof-shade/levels world)
        {:keys [unknown known] :as inside} (inside-of-cells world)]
    {:width   width
     :height  height
     :shade   alpha
     :unknown (blended unknown-cache world unknown)
     :known   (blended known-cache world known)
     :veil    (veil-of-cells inside)}))

(defn obstacles
  "What light ends at, for sim.render.sight/walls: {:width :stops :edges}, in tile order. A
   built wall fills its cell, also where the edge of a mountain would run through it."
  [world]
  (let [{:keys [width height] :as grid}           (:grid world)
        {:keys [^booleans rocks ^objects edges]} (rock/outline grid (ground/ground-seed world))
        w     (long width)
        holds (roof-support/holders world)   ; for all cells what light/stops? asks of one
        stops (boolean-array (* w (long height)))
        edges (aclone edges)]
    (dotimes [i (alength stops)]
      (cond
        (aget rocks i) (aset stops i true)
        (aget holds i) (do (aset stops i true) (aset edges i nil))))
    {:width w :stops stops :edges edges}))

;; ---------------------------------------------------------------------------
;; Lights
;; ---------------------------------------------------------------------------

(defn- flicker
  "How strong a fire burns at `now-ms`, and how far it has moved from its middle, in cells:
   [strength dx dy]. Each has its own time, by `id`."
  [now-ms id]
  (let [t    (+ (/ (double now-ms) 1000.0) (* 7.31 (double (mod (long id) 97))))
        wave (fn ^double [^double hz ^double off] (Math/sin (+ off (* 2.0 Math/PI hz t))))]
    [(+ 0.94 (* 0.035 (double (wave 1.9 0.0))) (* 0.025 (double (wave 4.3 1.0))))
     (* 0.022 (+ (double (wave 1.3 2.0)) (double (wave 3.1 0.5))))
     (* 0.018 (+ (double (wave 1.7 4.0)) (double (wave 2.7 3.0))))]))

(defn- at
  "Where `light` is drawn, in cells with fractions: one that is carried glides along."
  [world {:keys [pos carrier]}]
  (let [[x y] (or (some->> carrier (entity/entity world) interp/interp-cell) pos)]
    [(+ 0.5 (double x)) (+ 0.5 (double y))]))

(defn lights
  "The lights in sight, at most `most` of them, those nearest to the middle of the picture:
   [{:id :at [x y] :radius :rgb :shake [dx dy] :carrier} ...]. :rgb is color and strength in
   one."
  [world [x0 y0 x1 y1 :as bounds] now-ms most]
  (let [mx (/ (+ (double x0) (double x1)) 2.0)
        my (/ (+ (double y0) (double y1)) 2.0)
        found (render-light/lights world bounds)
        found (if (<= (count found) (long most))
                found
                (take most (sort-by (fn [{[x y] :pos}] (Math/hypot (- (double x) mx) (- (double y) my))) found)))]
    (mapv (fn [{:keys [id radius color intensity flame? carrier] :as light}]
            (let [[strength dx dy] (if flame? (flicker now-ms id) [1.0 0.0 0.0])
                  k (* (double intensity) (double strength))]
              {:id id :at (at world light) :radius (double radius) :carrier carrier :shake [dx dy]
               :rgb (mapv #(* k (double %)) color)}))
          found)))

;; ---------------------------------------------------------------------------
;; Bodies
;; ---------------------------------------------------------------------------

(def ^:const ^:private at-the-feet 0.84)       ; of the cell, from its top
(def ^:const ^:private shoulders 0.24)         ; half of them, in cells
(def ^:const ^:private trunk 0.14)

(defn bodies
  "Who of `people`, those of the frame (sim.render.crowd), throws a shadow: whoever is on their feet,
   as [[id x y half-width] ...], in cells."
  [people]
  (into []
        (keep (fn [^Person p]
                (when (= :standing (.-pose p))
                  [(.-id p) (+ 0.5 (.-x p)) (+ (double at-the-feet) (.-y p)) shoulders])))
        people))

(defn trunks-near
  "The trees in the reach of `light` that somebody would have to walk round, which throw a shadow
   too, as `near` has them. They are looked for here and not among the frame's bodies, as those
   have no trees in them far away."
  [world {:keys [radius] [lx ly] :at}]
  (let [lx (double lx) ly (double ly) r (double radius)
        hides? (gloom/hides? world)
        out (volatile! [])]
    (blocks/each-on (blocks/of world) :trees
                    (mapv #(long (Math/floor %)) [(- lx r) (- ly r) (+ lx r) (+ ly r)])
                    (fn [{:keys [def pos] :as e}]
                      (let [x (+ 0.5 (double (nth pos 0))) y (+ (double at-the-feet) (double (nth pos 1)))]
                        (when (and (< (Math/abs (- x lx)) r) (< (Math/abs (- y ly)) r)
                                   (< 0.25 (double (:growth e 1.0)))
                                   (not (:standable? (defs/thing def)))
                                   (not (hides? e)))
                          (vswap! out conj [x y trunk])))))
    @out))

(defn near
  "Those of `bodies` that stand in `light`, as sim.render.sight/with-bodies wants them. Not
   whoever carries it."
  [bodies {:keys [radius carrier] [lx ly] :at}]
  (let [lx (double lx) ly (double ly) r (double radius)]
    (into []
          (keep (fn [[id x y half]]
                  (when (and (not= id carrier)
                             (< (Math/abs (- (double x) lx)) r)
                             (< (Math/abs (- (double y) ly)) r))
                    [x y half])))
          bodies)))

;; ---------------------------------------------------------------------------
;; Eyes
;; ---------------------------------------------------------------------------

(def ^:const ^:private fades-over
  "Cells past the eyesight of somebody over which what they make out fades away."
  0.6)

(def ^:const ^:private plainly "How well people make out what is near them, 0 to 1." 0.6)

(defn- by-the-dark?
  "Is any of the dark inside a mountain within `far` cells of (x, y)? Asked of nine cells: with its
   walls even a tunnel is wide enough to hold one of them."
  [^bytes levels width height x y far]
  (let [far (long far) x (long x) y (long y)]
    (loop [k 0]
      (when (< k 9)
        (let [cx (+ x (* far (dec (rem k 3)))) cy (+ y (* far (dec (quot k 3))))]
          (or (and (tile/in-bounds? width height cx cy) (pos? (aget levels (tile/idx width cx cy))))
              (recur (inc k))))))))

(defn eyes
  "Those of `people`, the ones of the frame, who make something out in the dark round them, at most
   `most`: like `lights`, but they give none, and :sees is how well. Whoever holds a torch sees by that."
  [world people most]
  (let [levels (gloom/levels world)
        {:keys [width height]} (:grid world)]
    (into []
          (comp (keep (fn [^Person p]
                        (let [{[x y] :pos :keys [id torch] :as e} (.-e p)
                              far (gloom/eyesight e)]
                          (when (and (pos? far) (not (:held? torch)) (by-the-dark? levels width height x y far))
                            {:id [:eyes id] :at [(+ 0.5 (.-x p)) (+ 0.5 (.-y p))] :radius (+ far (double fades-over))
                             :shake [0.0 0.0] :rgb [0.0 0.0 0.0] :sees plainly :carrier id}))))
                (take most))
          people)))
