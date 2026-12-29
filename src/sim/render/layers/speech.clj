(ns sim.render.layers.speech
  "What one sees of people having to do with each other: a speech bubble over whoever just said
   something, with a picture for the kind of talk; the dust and the blows of a brawl; and
   lines from the selected colonist to their friends (warm) and rivals (cold).

   All of it is read from the world: who spoke and who was hit, and at which tick. So it goes
   by the world's time and stands still while the game is paused. Where things go is pure and
   tested; `draw-signs` and `draw-ties` are the GL edge."
  (:require
   [sim.defs           :as defs]
   [sim.derived        :as derived]
   [sim.entity         :as entity]
   [sim.gloom          :as gloom]
   [sim.plug           :as plug]
   [sim.render.ahead   :as ahead]
   [sim.render.body    :as body]
   [sim.render.cull    :as cull]
   [sim.render.sprites :as sprites]
   [sim.render.zsort   :as zsort]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]
   [sim.ui-state       :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Speech bubbles.
;; ---------------------------------------------------------------------------

(def ^:const ^:private shown-for "Ticks a bubble stays, two and a half seconds." 75)
(def ^:const ^:private pop-in    "Ticks it takes to come up." 5)
(def ^:const ^:private fades     "Ticks at the end in which it goes." 12)

(defn said-now
  "What `pawn` has said so recently that it still hangs over their head, or nil: the newest of
   their own talks, as in their log, with its :picture and for how long it is :shown."
  [world pawn]
  (let [clock (long (:clock world 0))]
    (some (fn [{:keys [at by kind picture shown] :as said}]
            (let [shown (long (or shown shown-for))]
              (when (and (< (- clock (long at)) shown) (= by (:id pawn)))
                (when-let [picture (or picture (:picture (defs/entry :talk kind)))]
                  (assoc said :picture picture :shown shown)))))
          (rseq (:log (:social pawn) [])))))

(defn- swell
  "The size of a bubble `age` ticks old, against its full one: it comes up with a little
   bounce."
  ^double [age]
  (let [t (/ (double age) (double pop-in))]
    (cond (< t 1.0) (+ 0.35 (* 0.75 t))
          (< t 2.0) (- 1.1 (* 0.1 (- t 1.0)))
          :else     1.0)))

(defn- opacity ^double [age shown]
  (max 0.0 (min 1.0 (/ (- (double shown) (double age)) (double fades)))))

(defn bubble-size
  "How wide a bubble is, in tiles, for the camera's `zoom`: big enough to be made out from
   further away too."
  ^double [zoom]
  (max 0.85 (min 2.4 (* 0.95 (double zoom)))))

(defn bubble-rect
  "[x y size] of a bubble `size` wide whose tail points at the head of the body [x y w h], and
   which leans to the right, or to the left if `left?`."
  [[x y w h] size left?]
  (let [size (double size)
        head (+ (double x) (* 0.5 (double w)))]
    [(if left? (- (+ head (* 0.10 size)) size) (- head (* 0.10 size)))
     (- (+ (double y) (double h)) (* 0.10 size))
     size]))

(def ^:private ^Color tint (Color. 1.0 1.0 1.0 1.0))

(defn- draw-image!
  "Graphic `id` over the square [x y size]."
  [batch id [x y size] opts]
  (sprites/draw-graphic! batch id [x y] size opts))

(defn- draw-bubble! [{:keys [batch world tile-size now-ms]} pawn {:keys [at to picture shown]} height zoom]
  (let [age   (- (long (:clock world 0)) (long at))
        body  (body/rect world pawn tile-size height)
        other (entity/entity world to)
        left? (boolean (and other (:pos other)
                            (< (double (first (body/rect world other tile-size height))) (double (first body)))))
        size  (* (double tile-size) (bubble-size zoom) (swell age))
        rect  (bubble-rect body size left?)
        color (.set ^Color tint 1.0 1.0 1.0 (float (opacity age shown)))]
    (draw-image! batch :talk-bubble rect {:flip? left? :color color :now-ms now-ms})
    (draw-image! batch picture rect {:color color :now-ms now-ms})))

;; ---------------------------------------------------------------------------
;; A brawl.
;; ---------------------------------------------------------------------------

(def ^:const ^:private hit-shown-for 9)

(defn- foot
  "The middle of where the body [x y w h] stands."
  [[x y w _]]
  [(+ (double x) (* 0.5 (double w))) (double y)])

(defn dust-rect
  "[x y size] of the dust between two people who stand at these points, or nil while they are
   still running at each other. It goes round their feet."
  [[ax ay] [bx by] tile-size]
  (let [ts    (double tile-size)
        apart (Math/hypot (- (double ax) (double bx)) (- (double ay) (double by)))
        size  (+ apart (* 1.1 ts))]
    (when (< apart (* 1.8 ts))
      [(- (* 0.5 (+ (double ax) (double bx))) (* 0.5 size))
       (- (* 0.5 (+ (double ay) (double by))) (* 0.33 size))
       size])))

(defn hits
  "Whoever has just been hit in `brawl`: [[id ticks-ago] ...]."
  [world {:keys [hit]}]
  (for [[id at] (sort hit)
        :let [age (- (long (:clock world 0)) (long at))]
        :when (< age (long hit-shown-for))]
    [id age]))

(defn- draw-brawl! [{:keys [batch world tile-size now-ms]} {:keys [who] :as brawl} height]
  (let [ts     (double tile-size)
        [a b]  (map #(entity/entity world %) who)
        rect   #(body/rect world % ts height)]
    (when (and a b (:pos a) (:pos b))
      (when-let [dust (dust-rect (foot (rect a)) (foot (rect b)) ts)]
        (draw-image! batch :brawl-dust dust {:now-ms now-ms}))
      (doseq [[id age] (hits world brawl)
              :let [[x y w h] (rect (if (= id (:id a)) a b))
                    size (* ts (+ 0.45 (* 0.04 (double age))))]]
        (draw-image! batch :brawl-hit
                     [(- (+ (double x) (* 0.5 (double w))) (* 0.5 size))
                      (- (+ (double y) (* 0.78 (double h))) (* 0.5 size))
                      size]
                     {:color (.set ^Color tint 1.0 1.0 1.0 (float (- 1.0 (/ (double age) (double hit-shown-for)))))})))))

(defonce ^:private kept (atom nil))

(defn- speakers
  "[pawn said] for everybody in sight who has just said something."
  [world]
  (derived/of-world kept world
                    (fn [_ world]
                      (let [hides? (gloom/hides? world)]
                        (into [] (keep (fn [pawn] (when-let [said (said-now world pawn)] (when-not (hides? pawn) [pawn said])))) (entity/pawns world))))))

(ahead/look-at! :speech speakers)

(defn- draw-signs
  "Bubbles over whoever is talking, and every brawl. Over the night, which would hide them."
  [{:keys [world bounds] :as frame}]
  (let [height (:height (:grid world))
        zoom   (:zoom (ui/camera) 1.0)
        near   (zsort/expand-bounds bounds 5)]     ; a bubble hangs over the head, and leans
    (doseq [brawl (brawl/brawls world)] (draw-brawl! frame brawl height))
    (doseq [[pawn said] (speakers world)
            :when (and (:pos pawn) (cull/in-bounds? near (:pos pawn)))]
      (draw-bubble! frame pawn said height zoom))))

(plug/add! :layer {:id :speech :at :marks :draw draw-signs})

;; ---------------------------------------------------------------------------
;; Friends and rivals of whoever is selected.
;; ---------------------------------------------------------------------------

(def ^:private ^Color warm (Color. 1.0 0.78 0.35 1.0))
(def ^:private ^Color cold (Color. 0.45 0.62 1.0 1.0))

(defn ties
  "The people the colonist with this id is a friend or a rival of: [[other word points] ...]."
  [world id]
  (when-let [pawn (entity/entity world id)]
    (when (and (= :pawn (:kind pawn)) (entity/ours? pawn) (:pos pawn))
      (for [other (entity/colonists world)
            :when (and (:pos other) (not= id (:id other)))
            :let  [points (opinion/opinion world pawn other)
                   word   (opinion/standing points)]
            :when (not= :acquaintance word)]
        [other word points]))))

(defn- draw-ties
  "A line on the ground, foot to foot, the stronger the more there is to it."
  [{:keys [^SpriteBatch batch ^Texture pixel world tile-size]}]
  (when-let [id (ui/selected)]
    (when-let [ties (seq (ties world id))]
      (let [height (:height (:grid world))
            at     #(foot (body/rect world % tile-size height))
            [x y]  (at (entity/entity world id))
            thick  (* 0.06 (double tile-size))]
        (doseq [[other word points] ties
                :let [[ox oy]  (at other)
                      dx       (- (double ox) (double x)) dy (- (double oy) (double y))
                      ^Color c (if (= :friend word) warm cold)]]
          (.setColor batch (.r c) (.g c) (.b c) (float (+ 0.35 (* 0.4 (/ (Math/abs (double points)) 100.0)))))
          (.draw batch pixel (float x) (float (- (double y) (* 0.5 thick)))
                 (float 0.0) (float (* 0.5 thick)) (float (Math/hypot dx dy)) (float thick)
                 (float 1.0) (float 1.0) (float (Math/toDegrees (Math/atan2 dy dx)))
                 (int 0) (int 0) (int 1) (int 1) false false))
        (.setColor batch Color/WHITE)))))

(plug/add! :layer {:id :ties :at :ground :draw draw-ties})
