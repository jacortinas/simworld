(ns sim.render.crowd
  "The people of a world as a frame needs them: where each is drawn, in which pose and facing where.
   PURE. A dozen layers ask that about everybody, so it is worked out once for each world and not
   by each layer and frame.

   Those in the picture are among the bodies of the frame (sim.render.bodies)."
  (:require
   [sim.derived        :as derived]
   [sim.entity         :as entity]
   [sim.gloom          :as gloom]
   [sim.letters        :as letters]
   [sim.render.body    :as body]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp])
  (:import
   (java.util ArrayList HashMap)))

(set! *warn-on-reflection* true)

(deftype Person
  [e                ; the pawn itself
   ^long id
   ^double x        ; the cell they are drawn on, with fractions while they glide
   ^double y
   pose             ; see sim.render.body/pose
   facing])         ; see sim.render.graphic/facing-for

(deftype Crowd [^objects all ^HashMap by-id])

(defn- seen [world e]
  (let [[x y] (interp/interp-cell e)]
    (Person. e (long (:id e)) (double x) (double y) (body/pose world e) (graphic/facing-for (:move e)))))

(defonce ^:private kept (atom nil))

(defn- worked-out [^Crowd old world]
  (let [found  (ArrayList.)
        by-id  (HashMap.)
        add!   (fn [e]
                 (when (:pos e)
                   (let [^Person was (when old (.get ^HashMap (.-by_id old) (:id e)))
                         ;; how somebody on their feet looks hangs on nothing but themselves
                         now (if (and was (identical? e (.-e was)) (= :standing (.-pose was))) was (seen world e))]
                     (.add found now)
                     (.put by-id (:id e) now))))]
    (run! add! (entity/pawns world))
    (run! add! (letters/waiting world))
    (Crowd. (.toArray found) by-id)))

(defn of
  "Everybody on the map of `world`, and whoever waits somewhere for an answer to a letter."
  ^Crowd [world]
  (derived/of-world kept world worked-out))

(defn all
  "Every Person, ascending by id, and after them those who wait."
  ^objects [^Crowd crowd]
  (.-all crowd))

(defn shown
  "Those of `all` in `world` who can be seen (sim.gloom/hides?) and of whom `pred` holds, asked of the pawn: for
   whatever is drawn on people and not with them, or a flame would hang in the dark with nobody under it."
  [world pred]
  (let [hides? (gloom/hides? world)]
    (filterv (fn [^Person p] (and (pred (.-e p)) (not (hides? (.-e p))))) (all (of world)))))

(defn corner
  "The bottom-left corner of the cell `p` is drawn on, in world pixels, y up, for tiles of `ts` pixels on
   a map `height` cells high: sim.render.interp/draw-pos."
  [^Person p ts height]
  (let [ts (double ts)]
    [(* (.-x p) ts) (* (- (double height) (.-y p) 1.0) ts)]))

(defn body-rect
  "sim.render.body/rect of `p`, somebody of `world`."
  [world ^Person p ts height]
  (case (.-pose p)
    :standing (body/upright-rect (body/standing-corner (corner p ts height) ts) ts)
    (body/rect world (.-e p) ts height)))
