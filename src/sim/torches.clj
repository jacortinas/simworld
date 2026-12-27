(ns sim.torches
  "Torches: whoever is up and about in the dark lights one, if they have a hand free.

   Darkness is RimWorld's (sim.light says what is dark): people walk and work a fifth slower
   in it, and mind it after a while. There one builds lamps. OURS is the torch in the hand, which costs nothing and is
   lit without an order, because it is what makes a cave worth walking into. It is no
   substitute for a lamp:
     - a hand that holds a torch does not work, so work goes a tenth slower
     - who carries something, or somebody, has no hand for a torch, and walks in the dark
   A torch that stands (the building :torch) lets everybody work at full speed, and burns for
   ever, where RimWorld's needs wood. Of ours only the campfire does (sim.fuel).

   Who goes down with one in hand drops it (:torch-fell).

   On a pawn: (:torch pawn) is {:lit? is it burning, :held? was it in the hand at the last look, :lit-until the last tick it was light
   about them}. Travelers carry torches too, so one sees them come."
  (:require
   [sim.curve    :as curve]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.fog      :as fog]
   [sim.health   :as health]
   [sim.light    :as light]
   [sim.plug     :as plug]
   [sim.rest     :as rest]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(def ^:const ^:private look-every 15)           ; ticks
(def ^:const ^:private lit-enough
  "A burning torch is put out from this much light on: more than makes somebody light one, or
   they would keep doing both at the edge of a fire's light."
  0.4)

(defn- hand-free?
  "Could `pawn` hold up a torch?"
  [pawn]
  (and (:pos pawn)
       (not (:carrying pawn))
       (not (:carried-by pawn))
       (not (health/lying? pawn))
       (< 0.3 (health/capacity pawn :manipulation))))

(defn holds-torch?
  "Has `pawn` a burning torch in their hand?"
  [pawn]
  (boolean (and (:lit? (:torch pawn)) (hand-free? pawn))))

(defn- torch-in-hand
  "The light of the torch `pawn` holds, or nil. `entry` is the :in-hand def."
  [entry {:keys [id pos] :as pawn}]
  (when (holds-torch? pawn)
    (merge entry {:id id :pos pos :carrier id :flame? true})))

(defonce ^:private in-hand (atom nil))    ; {:entry :by-pawn {id [pawn light]} :lights}

(defn- torches
  "The torches in people's hands. sim.light asks for them in every world a tick makes, and in
   each of those nearly everybody is the very same object as in the last, so a torch is worked
   out again only for somebody who is not. A light that comes out equal is the old one, and so
   is the whole list when no light changed: sim.light then knows by `=` at once that nothing did."
  [world]
  (let [entry (defs/entry :torch :in-hand)
        c     @in-hand
        old   (if (identical? entry (:entry c)) (:by-pawn c) {})
        ids   (get-in world [:kinds :pawn])
        ents  (:entities world)]    ; entity/entity, hoisted: this runs for everybody many times a tick
    (loop [s (seq ids), by old, out (transient []), changed? false]
      (if s
        (let [pawn  (get ents (first s))
              memo  (get old (first s))
              same? (identical? pawn (nth memo 0 nil))
              light (nth memo 1 nil)
              now   (if same? light (torch-in-hand entry pawn))
              now   (if (= now light) light now)]
          (recur (next s)
                 (if same? by (assoc by (first s) [pawn now]))
                 (cond-> out now (conj! now))
                 (or changed? (not (identical? now light)))))
        (let [out    (persistent! out)
              lights (if (and c (not changed?) (= (count out) (count (:lights c)))) (:lights c) out)
              ;; who has left the map is forgotten now and then, not looked for every time
              by     (if (< (+ 32 (* 2 (count ids))) (count by)) (select-keys by ids) by)]
          (reset! in-hand {:entry entry :by-pawn by :lights lights})
          lights)))))

(defn- see-to-torch
  "What becomes of `pawn`'s torch. `world` is as it was before anybody lit theirs this tick."
  [world {:keys [pos torch] :as pawn}]
  (let [glow (light/standing-glow world pos)
        lit? (cond (health/downed? pawn) false
                   (:lit? torch)         (< glow lit-enough)
                   :else                 (< glow light/dark-below))
        held? (boolean (and lit? (hand-free? pawn)))
        dark? (and (not held?) (light/dark? world pos))]
    {:lit?      lit?
     :held?     held?
     :lit-until (if dark? (:lit-until torch (:clock world 0)) (:clock world 0))}))

(defn torch-system
  "Normal-band system: everybody looks every half a second whether they need a torch."
  [world _due]
  (let [clock (:clock world 0)]
    (reduce (fn [w {:keys [id torch] :as pawn}]
              (if (and (:pos pawn) (schedule/due? clock look-every id))
                (let [now (see-to-torch world pawn)]
                  (cond-> w
                    (not= now torch)                         (entity/update-entity id assoc :torch now)
                    (and (health/downed? pawn) (:held? torch)) (events/enqueue (events/event :torch-fell {:at (:pos pawn) :name (:name pawn)}))))
                w))
            world
            (entity/pawns world))))

;; ---------------------------------------------------------------------------
;; What the dark does
;; ---------------------------------------------------------------------------

(def ^:private speed-by-light
  "How light it is -> what is left of somebody's speed. RimWorld's."
  [[0.0 0.8] [light/dark-below 1.0]])

(defn- light-enough?
  "Is it plain that `pawn` is not in the dark: by daylight, or by the torch in their own hand?
   False says nothing, only that somebody has to look at the lamps. A light where nobody has
   seen the land does not count (sim.light), and a fall of rock can shut somebody in there."
  [world {[x y] :pos :as pawn}]
  (or (and (holds-torch? pawn) (not (fog/fogged? (:grid world) x y)))
      (and (not (roof/roofed? world x y)) (<= light/dark-below (light/sky world)))))

(defn- in-the-dark
  "What the dark leaves of the speed of `pawn`. Asked for everybody who walks or works, in every
   tick, so the lights are gone through only for those who may really be in the dark."
  ^double [world {:keys [pos] :as pawn}]
  (if (or (nil? pos) (light-enough? world pawn))
    1.0
    (double (curve/at speed-by-light (light/glow-at world pos)))))

(defn- one-handed ^double [_world pawn]
  (if (holds-torch? pawn) (double (defs/rule :one-handed)) 1.0))

(defn- dislikes-the-dark
  "Nobody likes it, but only awake, and after a while."
  [world pawn]
  (when-let [since (:lit-until (:torch pawn))]
    (when (and (< (long (defs/rule :dark-bothers-after)) (- (long (:clock world 0)) (long since)))
               (not (rest/asleep? pawn)))
      [{:id :darkness :label "In the dark" :offset -0.05}])))

;; ---------------------------------------------------------------------------

(defs/add-category! :torch map?)
(defs/add-content! "defs/torches.edn")

(plug/add! :light {:id :torches :lights torches})
;; Once everybody has gone where they go in this tick, and before what is lit is looked at.
(plug/add! :tick/normal {:id :torches :order 152 :run torch-system})
(plug/add! :stat {:id :darkness :stats #{:move-speed :work-speed-global} :factor in-the-dark})
(plug/add! :stat {:id :one-handed :stats #{:work-speed-global} :factor one-handed})
(plug/add! :mood {:id :darkness :thoughts dislikes-the-dark})
