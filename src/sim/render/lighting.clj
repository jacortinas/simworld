(ns sim.render.lighting
  "What sim.render.layers.lighting draws, worked out without a graphics card: how dim it is
   where, which lights are in sight and where exactly, and who throws a shadow. PURE.

   DIM comes from three things, one over the other: the shade under a roof
   (sim.render.roof-shade), the night (sim.render.daynight), and the dark inside a mountain
   (sim.gloom). Light takes it away again, and does nothing where nothing is dim: a fire at
   noon does not show, and one in a cave does. Nobody has to say which is which."
  (:require
   [sim.defs              :as defs]
   [sim.entity            :as entity]
   [sim.fog               :as fog]
   [sim.gloom             :as gloom]
   [sim.render.blocks     :as blocks]
   [sim.render.crowd      :as crowd]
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
  "How much is hidden at each level of sim.gloom of what nobody has seen: at the deepest all of
   it, in the color of rock nobody has seen, so that of a cave only the mouth shows."
  [0.0 0.38 0.70 0.93 1.0])

(def ^:private remembered "The same for what a light has fallen on once."
  [0.0 0.30 0.54 0.72 0.80])

(defn made-from
  "What the dim is made from. As long as these are the same objects, so is it."
  [world]
  (conj (roof-shade/made-from world) (get-in world [:gloom :seen])))

(defn gloom-of-cells
  "How dark every cell is for being inside a mountain, 0 to 1, in tile order. Rock that nobody
   has seen counts as much as a cave that nobody has: they have to look the same at any hour,
   or by night the cave would show in it."
  ^floats [world]
  (let [levels (gloom/levels world)
        fogs   (fog/fogged-cells (:grid world))
        seen   (get-in world [:gloom :seen] #{})
        dark   (float-array unseen)
        known  (float-array remembered)
        out    (float-array (alength levels))]
    (dotimes [i (alength out)]
      (let [level (aget levels i)]
        (cond (aget fogs i)       (aset out i (float 1.0))
              (zero? level)       nil                    ; both begin with 0
              (contains? seen i)  (aset out i (aget known level))
              :else               (aset out i (aget dark level)))))
    out))

(defonce ^:private gloom-cache (atom nil))

(defn dim-map
  "The dim of the whole map as {:width :height :shade :gloom :cells}: `gloom-of-cells`, and the
   shade and the gloom each as roof-shade/sampled. The gloom of a side or a corner is the mean of
   the cells there."
  [world]
  (let [{:keys [width height alpha]} (roof-shade/levels world)
        cells (gloom-of-cells world)]
    {:width  width
     :height height
     :shade  alpha
     :cells  cells
     :gloom  (roof-shade/sampled gloom-cache cells [(:width (:grid world)) (:height (:grid world))]
                                 (fn [a b c d]
                                   (long (* 63.75 (+ (aget cells (int a)) (aget cells (int b))
                                                     (aget cells (int c)) (aget cells (int d)))))))}))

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
  "Who of `standing`, the frame's bodies, throws a shadow: people on their feet, as
   [[id x y half-width] ...], in cells."
  [world standing]
  (let [crowd (crowd/of world)]
    (into []
          (keep (fn [e]
                  (when (= :pawn (:kind e))
                    (let [^Person p (crowd/person crowd e)]
                      (when (= :standing (.-pose p))
                        [(.-id p) (+ 0.5 (.-x p)) (+ (double at-the-feet) (.-y p)) shoulders])))))
          standing)))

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

(defn eyes
  "A faint light of their own for each of ours who is in the gloom, so that nobody is ever
   lost to the player, whom it lights and nothing else: like `lights`, without shadows."
  [world standing]
  (let [^bytes levels (gloom/levels world)
        {:keys [width height]} (:grid world)]
    (into []
          (keep (fn [e]
                  (when (and (= :pawn (:kind e)) (entity/ours? e))
                    (let [[x y] (:pos e)]
                      (when (and (tile/in-bounds? width height x y) (pos? (aget levels (tile/idx width x y))))
                        {:id (:id e) :at (at world {:pos (:pos e) :carrier (:id e)}) :radius 1.6
                         :shake [0.0 0.0] :rgb [0.16 0.17 0.20]})))))
          standing)))
