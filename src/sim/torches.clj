(ns sim.torches
  "Torches: who lights one, and what the dark does to those without.

   Darkness is RimWorld's (sim.light says what is dark): people walk and work a fifth slower
   in it, and mind it after a while. There one builds lamps. OURS is the torch in the hand, which costs
   nothing. It is there to find out what is in a cave (sim.gloom), and no substitute for a lamp:
     - a hand that holds a torch does not work, so work goes a tenth slower
     - who carries something, or somebody, has no hand for a torch, and walks in the dark
   A torch that stands (the building :torch) lets everybody work at full speed, and burns for
   ever, where RimWorld's needs wood. Of ours only the campfire does (sim.fuel).

   WHO LIGHTS ONE is for the player to say, with a rule of the house, the term :torches:
     :unknown   whoever is in the dark, and whose way leads on to a cell that nobody knows. So known
                ground is walked in the dark, and dug in the dark: rock is no reason
     :always    whoever is in the dark
     :never     nobody
   Above that stands what somebody was told (the action Torch), and strangers always carry theirs,
   so one sees them come. Who goes down with one in hand drops it (:torch-fell).

   On a pawn: (:torch pawn) is
     {:lit?      is it burning
      :held?     was it in the hand at the last look
      :lit-until the last tick it was light about them
      :needed    the tick until which they need one for what they do not know, absent when that is over
      :told      :lit or :out, absent if they were told nothing
      :gloomy    how much of their work of late was in the dark, 0 to 1, absent if hardly any was}"
  (:require
   [sim.actions  :as actions]
   [sim.curve    :as curve]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.fog      :as fog]
   [sim.gloom    :as gloom]
   [sim.health   :as health]
   [sim.light    :as light]
   [sim.plug     :as plug]
   [sim.rest     :as rest]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.terms    :as terms]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private look-every 15)           ; ticks
(def ^:const ^:private lit-enough
  "A burning torch is put out from this much light on: more than makes somebody light one, or
   they would keep doing both at the edge of a fire's light."
  0.4)

(defn- able-hand? "Are the hands of `pawn` good enough for a torch?" [pawn]
  (< 0.3 (health/capacity pawn :manipulation)))

(defn- hand-free?
  "Could `pawn` hold up a torch?"
  [pawn]
  (and (:pos pawn)
       (not (:carrying pawn))
       (not (:carried-by pawn))
       (not (health/lying? pawn))
       (able-hand? pawn)))

(defn holds-torch?
  "Has `pawn` a burning torch in their hand?"
  [pawn]
  (boolean (and (:lit? (:torch pawn)) (hand-free? pawn))))

(defn- torch-in-hand
  "The light of the torch `pawn` holds, or nil. `entry` is the :in-hand def."
  [entry {:keys [id pos] :as pawn}]
  (when (holds-torch? pawn)
    (merge entry {:id id :pos pos :carrier id :flame? true})))

(defonce ^:private in-hand (atom nil))    ; of each map {:entry :by-pawn {id [pawn light]} :lights}

(defn- torches
  "The torches in people's hands. sim.light asks for them in every world a tick makes, and in
   each of those nearly everybody is the very same object as in the last, so a torch is worked
   out again only for somebody who is not. A light that comes out equal is the old one, and so
   is the whole list when no light changed: sim.light then knows by `=` at once that nothing did."
  [world]
  (let [entry (defs/entry :torch :in-hand)
        c     (derived/latest in-hand world)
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
          (derived/remember! in-hand world {:entry entry :by-pawn by :lights lights})
          lights)))))

(def ^:const ^:private kept-for
  "Ticks a torch burns on after the last cell that nobody knows was on their way, or it would go on and
   off between one such cell and the next."
  250)

(defn- into-the-unknown?
  "Does the way of `pawn` lead on over, or to, a cell that is `hidden?`? Not one that they will make out by
   themselves in a moment, or everybody who digs would light a torch at every stone."
  [world hidden? {:keys [pos job] :as pawn}]
  (let [{:keys [path path-index]} job
        [px py] pos
        far     (gloom/eyesight pawn)
        width   (:width (:grid world))]
    (boolean (and path
                  (some (fn [[x y]] (and (hidden? (tile/idx width x y))
                                         (< far (Math/hypot (- (double x) (double px)) (- (double y) (double py))))))
                        (subvec path (min (count path) (long (or path-index 0)))))))))

(defn- wants-one?
  "Does `pawn`, who is in the dark, want a torch? By the `rule` of the house, unless they were told."
  [world rule {:keys [torch] :as pawn} needed]
  (case (:told torch)
    :lit true
    :out false
    (or (not (entity/ours? pawn))
        (= :always rule)
        (and (= :unknown rule) (some? needed) (<= (long (:clock world 0)) (long needed))))))

;; ---------------------------------------------------------------------------
;; Whether a lamp would help
;; ---------------------------------------------------------------------------

(def ^:const ^:private of-late
  "Ticks of work that `:gloomy` looks back over: a good third of a waking day."
  8000)

(def ^:const ^:private forgotten-in "Ticks in which it wears off for whoever has no such work any more." 30000)

(defn- workplace
  "Where `pawn` is at work with their hands right now: :dark, if a lamp that stands would help there, :light, or
   nil if they are not. Out of doors none would, for long, and in a field of what grows in the dark it
   would do harm."
  [world {:keys [pos job]} dark?]
  (let [skilled (when job (plug/entry :work/skilled (:type job)))]
    (when (and skilled (= (:phase job) (:phase skilled)))
      (let [[x y] pos
            plant (defs/thing (or (:crop job) (:def (entity/entity world (:tree-id job)))))]
        (if (and dark? (roof/roofed? world x y) (not (:needs-dark? plant)) (not (:cave plant)))
          :dark
          :light)))))

(defn- gloomier
  "`gloomy` one look later."
  [gloomy workplace]
  (let [gloomy (double (or gloomy 0.0))
        to     (if (= :dark workplace) 1.0 0.0)
        over   (double (if workplace of-late forgotten-in))]
    (+ gloomy (* (/ (double look-every) over) (- to gloomy)))))

(def ^:const ^:private too-gloomy "So much work in the dark is worth a word to the player." 0.6)

(defn lamp-advice
  "Those who have worked in the dark for much of the day, where a lamp would help."
  [_world pawns]
  (let [ids (into [] (comp (filter #(< (double too-gloomy) (double (:gloomy (:torch %) 0.0)))) (map :id)) pawns)]
    (when (seq ids)
      {:count (count ids) :pawn-id (first ids) :pawn-ids ids :label "Light a workplace"})))

(defn- see-to-torch
  "What becomes of `pawn`'s torch. `world` is as it was before anybody lit theirs this tick."
  [world rule hidden? {:keys [pos torch] :as pawn}]
  (let [clock  (long (:clock world 0))
        dark?  (< (light/standing-glow world pos) (double (if (:lit? torch) lit-enough light/dark-below)))
        down?  (health/downed? pawn)
        ;; whoever was told to have none has forgotten it once it is light, and in their sleep all is forgotten
        told   (when-not (or down? (rest/asleep? pawn) (and (not dark?) (= :out (:told torch)))) (:told torch))
        torch  (if told (assoc torch :told told) (dissoc torch :told))
        pawn   (assoc pawn :torch torch)
        needed (if (and dark? (= :unknown rule) (not down?) (entity/ours? pawn) (into-the-unknown? world @hidden? pawn))
                 (+ clock (long kept-for))
                 (:needed torch))
        lit?   (and dark? (not down?) (wants-one? world rule pawn needed))
        held?  (boolean (and lit? (hand-free? pawn)))
        gloomy (when (entity/ours? pawn) (gloomier (:gloomy torch) (workplace world pawn dark?)))]
    (cond-> (assoc (dissoc torch :gloomy :needed)
                   :lit?      lit?
                   :held?     held?
                   :lit-until (if (and (not held?) (light/dark? world pos)) (:lit-until torch clock) clock))
      (and needed (<= clock (long needed)))    (assoc :needed needed)
      (and gloomy (< 0.001 (double gloomy)))   (assoc :gloomy gloomy))))

(defn torch-system
  "Normal-band system: everybody looks every half a second whether they need a torch."
  [world _due]
  (let [clock   (:clock world 0)
        rule    (terms/value world :torches)
        hidden? (delay (gloom/hider world))]
    (reduce (fn [w {:keys [id torch] :as pawn}]
              (if (and (:pos pawn) (schedule/due? clock look-every id))
                (let [now (see-to-torch world rule hidden? pawn)]
                  (cond-> w
                    (not= now torch)                         (entity/update-entity id assoc :torch now)
                    (and (health/downed? pawn) (:held? torch)) (events/enqueue (events/event :torch-fell {:at (:pos pawn) :name (:name pawn)}))))
                w))
            world
            (entity/pawns world))))

;; ---------------------------------------------------------------------------
;; The button
;; ---------------------------------------------------------------------------

(defn- tell
  "The :do of an action that tells people what to do with their torch, :lit or :out."
  [what]
  (actions/each (fn [world {:keys [id]}] (entity/update-entity world id assoc-in [:torch :told] what))))

(defn- has-one?
  "Has `pawn` one burning, or will they light one as soon as it is dark?"
  [_world {:keys [torch] :as pawn}]
  (case (:told torch) :lit true, :out false, (holds-torch? pawn)))

(defn- cannot-hold-one [world pawn]
  (or (actions/refuses world pawn)
      (when-not (able-hand? pawn) "Has no hand that could hold one.")))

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

(plug/add! :person {:id :torch :what "The torch in their hand, and who wants it there"})
(plug/add! :light {:id :torches :lights torches})
;; Once everybody has gone where they go in this tick, and before what is lit is looked at.
(plug/add! :tick/normal {:id :torches :order 152 :run torch-system})
(plug/add! :stat {:id :darkness :stats #{:move-speed :work-speed-global} :factor in-the-dark})
(plug/add! :stat {:id :one-handed :stats #{:work-speed-global} :factor one-handed})
(plug/add! :alert
           {:id :lamp :order 200 :severity :advice :sign :torch :go :build/torch :detect lamp-advice
            :says "They have worked in the dark for much of the day. That is slower, and nobody likes it. A [standing torch](build/torch) where they work puts it right. Do not light a field of cellar caps: it only grows in the dark."})
(plug/add! :action
           {:id :torch :order 15 :sign :torch :label "Torch" :key "T"
            :tip    "Carry a [torch](torch-in-hand) wherever it is dark, until you say otherwise or they sleep."
            :for    actions/one-of-ours?
            :on?    has-one?
            :cannot cannot-hold-one
            :do     (tell :lit)
            :off    (tell :out)})
(plug/add! :mood {:id :darkness :thoughts dislikes-the-dark})
