(ns sim.render.bodies
  "What stands in the picture of a frame, in the order in which it is drawn, for all the layers that
   have to do with it: shadows, light, and the bodies themselves. PURE.

   The rules, who is a body and what lies before what, are those of sim.render.zsort. Here is how a
   frame comes by them without a look at every plant: whatever stands still is kept by blocks of the
   map (sim.render.blocks) with all that a frame wants to know of it, and that holds until
   something in its block is another object, or the dark inside a mountain has changed. What nobody can
   see (sim.gloom) is left out from the start. The people come from sim.render.crowd."
  (:require
   [sim.defs           :as defs]
   [sim.derived        :as derived]
   [sim.entity         :as entity]
   [sim.fog            :as fog]
   [sim.gloom          :as gloom]
   [sim.render.blocks  :as blocks]
   [sim.render.contact :as contact]
   [sim.render.crowd   :as crowd]
   [sim.render.scenery :as scenery]
   [sim.render.zsort   :as zsort])
  (:import
   (java.util ArrayList Arrays)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(deftype Body
  [^long key          ; its place in the order, zsort/sort-key
   e
   ^Person person     ; if it is one
   ^doubles shadow    ; [x y w h] of the round one under it, in cells, y up; nil for none
   box?]              ; has it the soft edge of furniture instead
  Comparable
  (compareTo [_ other] (Long/compare key (.-key ^Body other))))

(defn- still-body [e height]
  (Body. (zsort/sort-key e) e nil
         (when (and (#{:tree :building} (:kind e)) (not (contact/wall? e)) (not (contact/box? e)))
           (double-array (zsort/shadow-rect e 1.0 height)))
         (contact/box? e)))

(defn- of-block
  "[block all restless]: the bodies in `block`, and those of them that no picture can have
   (scenery/still?)."
  [world hidden? block]
  (let [all (ArrayList.) restless (ArrayList.) height (:height (:grid world))
        add!  (fn [e]
                (when-not (hidden? e)
                  (let [b (still-body e height)]
                    (.add all b)
                    (when-not (scenery/still? e) (.add restless b)))))
        each  (fn [on] (reduce-kv (fn [_ _ e] (when (zsort/standing? e) (add! e)) nil) nil (get block on)))]
    (each :trees)
    ;; what lies in a bush is drawn once more over it
    (reduce-kv (fn [_ _ t]
                 (when (:standable? (defs/thing (:def t)))
                   (doseq [e (entity/items-at world (:pos t)) :when (not (hidden? e))]
                     (.add all (still-body e height))))
                 nil)
               nil (:trees block))
    (each :buildings)
    (each :upright)
    [block (.toArray all) (.toArray restless)]))

(defonce ^:private kept (atom nil))

(defn- brought-up [old world]
  (let [index (blocks/of world)
        from  [(gloom/levels world) (get-in world [:gloom :seen]) (fog/fogged-cells (:grid world)) (defs/content) (count (:blocks index))]
        old   (when (and old (every? true? (map identical? (butlast from) (:from old))) (= (peek from) (peek (:from old)))) old)
        hidden? (gloom/hides? world)
        n     (count (:blocks index))
        ^objects were (:blocks old)
        out   (object-array n)]
    (dotimes [i n]
      (let [block (nth (:blocks index) i) was (when were (aget were i))]
        (aset out i (if (and was (identical? block (nth was 0))) was (of-block world hidden? block)))))
    {:from from :blocks out}))

(defn standing
  "What stands still in `world`, by blocks. To be asked ahead."
  [world]
  (derived/of-world kept world brought-up))

(defn in-frame
  "The bodies of a frame, far to near, as an array of Body: those on the cells `bounds` and close
   enough to reach into them. `far?` leaves out what is drawn from pictures of whole blocks."
  ^objects [world bounds far?]
  (let [[x0 y0 x1 y1 :as b] (zsort/expand-bounds bounds blocks/reach)
        x0     (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        in?    (fn [e] (let [pos (:pos e) x (long (nth pos 0)) y (long (nth pos 1))]
                         (and (<= x0 x x1) (<= y0 y y1))))
        hidden? (gloom/hides? world)
        found  (ArrayList.)
        people (crowd/all (crowd/of world))
        ^objects all (:blocks (standing world))]
    (dotimes [i (alength people)]
      (let [^Person p (aget people i) e (.-e p)]
        (when (and (in? e) (not (hidden? e)))
          (.add found (Body. (zsort/key-at (.-y p) 1 (.-id p)) e p nil false)))))
    (run! (fn [n]
            (let [^objects of-block (nth (aget all (int n)) (if far? 2 1))]
              (dotimes [i (alength of-block)]
                (let [^Body b (aget of-block i)] (when (in? (.-e b)) (.add found b))))))
          (blocks/numbers (blocks/of world) b))
    (doto (.toArray found) (Arrays/sort))))

(defn in-order
  "`entities` that stand still, already in the order of drawing, for whoever draws nothing but them."
  ^objects [entities]
  (object-array (map (fn [e] (Body. 0 e nil nil false)) entities)))

(defn people
  "The persons among `bodies`."
  [^objects bodies]
  (let [found (ArrayList.)]
    (dotimes [i (alength bodies)]
      (when-let [p (.-person ^Body (aget bodies i))] (.add found p)))
    (vec found)))
