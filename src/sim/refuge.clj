(ns sim.refuge
  "Where people go when it is too cold, or too hot, where they are.

   Whoever has got badly cold drops what they do, goes to the nearest place where it is
   comfortable, or to the best there is, and stays until they are over it. While it does harm to be
   outside, one who is not over it stays in. At bedtime nobody lies down where they would
   freeze if they can lie warm, if need be on the ground by the fire. And when it is chilly
   out, those with nothing to do spend their time by a fire and not on a walk, or under a roof when
   they would get wet.

   The very hungry eat before they warm up, or they would sit by a poor fire until they starve; but not
   those so far gone that they would hardly come back.

   RimWorld's people look for a safe place only once it is serious, at 35%. OURS do from 20%, as
   nobody can be sent to put on something warmer yet. Strangers are left to their party, which goes
   home for the cold (sim.travelers).

   Only a player's own order comes before this, and what others depend on: a patient, or
   whatever is being carried."
  (:require
   [sim.defs       :as defs]
   [sim.derived    :as derived]
   [sim.entity     :as entity]
   [sim.exposure   :as exposure]
   [sim.fog        :as fog]
   [sim.gloom      :as gloom]
   [sim.health     :as health]
   [sim.heat       :as heat]
   [sim.field      :as field]
   [sim.fire       :as fire]
   [sim.job        :as job]
   [sim.movement   :as movement]
   [sim.pathgrid   :as pathgrid]
   [sim.plug       :as plug]
   [sim.regions    :as regions]
   [sim.reservation :as reservation]
   [sim.rest       :as rest]
   [sim.rng        :as rng]
   [sim.roof       :as roof]
   [sim.rooms      :as rooms]
   [sim.schedule   :as schedule]
   [sim.think      :as think]
   [sim.tick-delta :as td]
   [sim.trigger    :as trigger]
   [sim.weather    :as weather]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Where it is better than outside
;; ---------------------------------------------------------------------------

(defn- off
  "How many degrees it is from being comfortable on `cell`."
  ^double [world cell]
  (Math/abs (exposure/discomfort (heat/degrees world cell))))

(def ^:const ^:private worth-it
  "So many degrees better a place has to be for somebody to go there."
  2.0)

(defn- outside
  "The temperature outside to half a degree. The exact one is another on every tick, and all that
   is kept by it would be made anew as often."
  ^double [world]
  (/ (double (Math/round (* 2.0 (weather/degrees world)))) 2.0))

(defn- look-for-havens [world]
  (let [outside (Math/abs (exposure/discomfort (outside world)))]
    (if (< outside (double worth-it))
      []
      (let [[least most]                  (:comfortable (exposure/rules))
            enough                        (- outside (double worth-it))
            ;; in thousandths, as the field has them: no cell is asked twice
            low                           (long (* 1000.0 (- (double least) enough)))
            high                          (long (* 1000.0 (+ (double most) enough)))
            {:keys [width] :as now}       (heat/of-world world)
            ^ints cells                   (field/cells now)
            width                         (long width)]
        (loop [i 0 out (transient [])]
          (if (< i (alength cells))
            (recur (inc i)
                   (if (<= low (aget cells i) high)
                     (let [cell [(rem i width) (quot i width)]]
                       (if (pathgrid/standable? world cell) (conj! out cell) out))
                     out))
            (persistent! out)))))))

(defonce ^:private cache (atom nil))

(defn havens
  "The cells somebody could stand on where it is clearly better than outside, in tile order;
   none while it is fine outside. Kept for as long as nothing they are made from is another."
  [world]
  (let [from    [(:heat world) (pathgrid/for-walking world) (defs/content)]
        degrees (outside world)
        had     (derived/latest cache world)]
    (if (and had (= degrees (:outside had)) (every? true? (map identical? from (:from had))))
      (:cells had)
      (:cells (derived/remember! cache world {:from from :outside degrees :cells (look-for-havens world)})))))

(defn- standing-room
  "What is claimed of a cell by whoever stays there. Goods may be brought to it all the same."
  [cell]
  [:standing-room cell])

(defn- open-to?
  "Can `pawn` go to `cell`, and would they: known, safe, not on fire, and nobody else's place?"
  [world pawn ctx cell]
  (and (regions/goes-to? world (:pos pawn) cell)
       (reservation/reservable? (:claims ctx) (standing-room cell) (:id pawn))
       (or (= cell (:pos pawn))
           (not (or (contains? @(:taken ctx) cell) (contains? (:new-goals ctx) cell) (fire/burning-room? world cell))))
       (not (gloom/hidden? world cell))
       (not (trigger/unsafe? world cell))
       (not (pathgrid/portal? (pathgrid/for-world world) (first cell) (second cell)))))

(def ^:const ^:private cells-a-degree
  "How many cells further somebody goes for one degree more."
  10.0)

(defn- best-haven
  "The best place for `pawn` to be, or nil if none is better than here: the nearest of those
   where it is comfortable, or else the one that comes closest to that."
  [world {:keys [pos] :as pawn} ctx]
  (let [here (off world pos)]
    (when-let [cell (think/cheapest @(:havens ctx)
                                    #(+ (think/manhattan pos %) (long (* (double cells-a-degree) (off world %))))
                                    #(open-to? world pawn ctx %))]
      (when (>= (- here (off world cell)) (double worth-it))
        cell))))

;; ---------------------------------------------------------------------------
;; Going there, and staying
;; ---------------------------------------------------------------------------

(defn- worst
  "How far gone `pawn` is with cold or heat, whichever is worse."
  ^double [pawn]
  (if (:conditions pawn)
    (let [{:keys [cold heat]} (exposure/rules)]
      (max (health/condition pawn (:condition cold)) (health/condition pawn (:condition heat))))
    0.0))

(defn- badly? [_world pawn] (>= (worst pawn) (double (:seeks (exposure/rules)))))

(defn- eats-first?
  "Is `pawn` so hungry that food comes before warmth, and still well enough to go for it?"
  [pawn]
  (and (think/very-hungry? pawn)
       (< (worst pawn) (double (:eats-first-below (exposure/rules))))))

(def ^:const ^:private a-while
  "Ticks somebody stays before they think again: RimWorld's 500 of its shorter ones."
  250)

(defn shelter
  "A job that goes to `cell` and stays there: until they are over it, where it is comfortable,
   and else for a while, to think again."
  [cell]
  {:type       :shelter
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :cell       cell
   :phase      :go-to-cell    ; :go-to-cell | :stay
   :path       nil
   :path-index 0})

(defmethod reservation/reserved-targets :shelter [{:keys [cell]}] [(standing-room cell)])

(defmethod job/advance-delta :shelter
  [world pawn]
  (let [{:keys [cell phase until] :as job} (:job pawn)
        pid   (:id pawn)
        clock (long (:clock world))]
    (cond
      (job/done? job) td/empty-delta

      (= :go-to-cell phase)
      (let [[result d] (movement/walk-toward world pawn cell)]
        (case result
          :arrived (td/cat-delta d (td/delta [(td/assoc-in-op pid [:job :until] (+ clock (long a-while)))])
                                 (job/next-phase-delta pid :stay))
          :failed  (td/cat-delta d (job/mark-state-delta pawn :failed))
          :walking (td/cat-delta d (job/mark-in-progress-delta pawn))))

      (or (< (worst pawn) (double (:stays-above (exposure/rules))))
          (health/bleeding-out? pawn)
          (and (>= clock (long until))
               (or (pos? (off world (:pos pawn))) (eats-first? pawn))))
      (job/mark-state-delta pawn :complete)

      :else
      (job/mark-in-progress-delta pawn))))

(defn- give-shelter
  "To the best place there is; and whoever is in a good one already stays."
  [world {:keys [pos] :as pawn} ctx]
  (if (zero? (off world pos))
    (shelter pos)
    (some-> (best-haven world pawn ctx) shelter)))

(defn- lies-badly?
  "Would it do `pawn` harm to sleep where they would lie down now?"
  [world pawn ctx]
  (exposure/harmful? (heat/degrees world (:pos (or (think/bed-for world pawn ctx) pawn)))))

(defn- give-warm-sleep
  "Lie down on the ground where it is better, rather than freeze in bed."
  [world pawn ctx]
  (when (lies-badly? world pawn ctx)
    (if-let [cell (best-haven world pawn ctx)]
      (shelter cell)
      (when-not (exposure/harmful? (heat/degrees world (:pos pawn)))
        (job/sleep nil)))))

(defn- out-is-harmful? [world] (exposure/harmful? (weather/degrees world)))

(defn- stays-in?
  "Should `pawn` not go out again yet?"
  [world pawn]
  (and (badly? world pawn)
       (out-is-harmful? world)
       (not (exposure/harmful? (heat/degrees world (:pos pawn))))))

;; ---------------------------------------------------------------------------
;; Nothing to do
;; ---------------------------------------------------------------------------

(defonce ^:private roofed (atom nil))

(defn- under-roofs
  "The cells with a roof over them that somebody could stand on, as far as anybody knows them, in tile order."
  [world]
  (let [{:keys [grid roof-grid gloom]} world
        roofs (:cells roof-grid)
        ways  (pathgrid/for-walking world)]
    (derived/kept roofed [roofs ways (:seen gloom) (gloom/levels world) (fog/fogged-cells grid)]
                  (fn [_]
                    (let [^booleans stand (:stand ways)
                          hidden? (gloom/hider world)
                          width   (long (:width grid))]
                      (into [] (comp (filter #(and (aget stand (int %)) (nth roofs % nil) (not (hidden? %))))
                                     (map (fn [i] [(rem (long i) width) (quot (long i) width)])))
                            (range (alength stand))))))))

(def ^:const ^:private a-walk "Cells from here to the fire that are not too far for a chat." 40)

(defn- give-warm-stroll
  "From one good place to another, while it is not comfortable outside, or wet."
  [world {:keys [id pos strolled?] :as pawn} ctx]
  (when-not strolled?
    (let [wet?   (weather/unpleasant world)
          chilly (seq @(:havens ctx))
          cells  (or chilly (when wet? @(:under-roofs ctx)))]
      (when (seq cells)
        (->> (iterate (fn [[_ state]] (rng/pick state cells))
                      (rng/pick (rng/derive-seed (:rng-seed world 0) (:clock world 0) id 0x5EA7) cells))
             (map first)
             (take 40)
             (filter #(and (<= (think/manhattan pos %) (long a-walk))
                           (or (not chilly) (zero? (off world %)))
                           (or chilly (not wet?) (roof/roofed? world (first %) (second %)))
                           (open-to? world pawn ctx %)))
             first
             (#(some-> % job/stroll)))))))

;; ---------------------------------------------------------------------------
;; Getting them away from what they are at
;; ---------------------------------------------------------------------------

(defn- tied?
  "Does somebody else depend on what `pawn` does, or have they been told to do it?"
  [{:keys [job carrying] :as pawn}]
  (or (nil? job)
      carrying
      (= :forced (:priority job))
      (#{:shelter :tend :feed :rescue :refuel} (:type job))
      (and (= :eat (:type job)) (eats-first? pawn))
      (health/downed? pawn)
      (and (rest/asleep? pawn) (health/needs-tending? pawn))))

(defn call-away-system
  "Normal band, each of ours on their rare tick: a sleeper who is getting badly cold wakes up, and
   so does whoever works on although it is serious, if there is a better place for them."
  [world _due]
  (let [clock    (long (:clock world))
        interval (long (:rare schedule/bands))
        ctx      (delay (think/context world))]
    (reduce (fn [w id]
              (let [pawn (when (schedule/due? clock interval id) (entity/entity w id))]
                (if (and (:conditions pawn)
                         (entity/ours? pawn)
                         (>= (worst pawn) (double ((if (rest/asleep? pawn) :seeks :drops-all) (exposure/rules))))
                         (not (tied? pawn))
                         (nil? (think/state-of w pawn))
                         (exposure/harmful? (heat/degrees w (:pos pawn)))
                         (best-haven w pawn @ctx))
                  (entity/update-entity w id assoc :job nil :idle-until nil)
                  w)))
            world
            (get-in world [:kinds :pawn]))))

;; ---------------------------------------------------------------------------
;; What the player is told
;; ---------------------------------------------------------------------------

(defn- first-name [pawn] (re-find #"\S+" (str (:name pawn "Somebody"))))

(defn- suffering-alert [side one many]
  (fn [world pawns]
    (let [id   (:condition (side (exposure/rules)))
          hits (filterv #(and (>= (health/condition % id) (double (:seeks (exposure/rules))))
                              (:pos %)
                              (exposure/harmful? (heat/degrees world (:pos %))))
                        pawns)]
      (when (seq hits)
        {:count    (count hits)
         :pawn-id  (:id (first hits))
         :pawn-ids (mapv :id hits)
         :label    (if (next hits) (str (count hits) many) (str (first-name (first hits)) one))}))))

(defn- in-reach?
  "Is `cell` in a closed room that `pawns` can get to?"
  [world pawns [x y :as cell]]
  (and (rooms/indoors? world x y) (regions/reachable? world (some :pos pawns) cell)))

(defn- mild-room?
  "Is there a closed room where it stays mild as it is?"
  [world pawns]
  (some #(and (zero? (off world %)) (in-reach? world pawns %) (not (gloom/hidden? world %))) (havens world)))

(defn- heated-room?
  "Is there a closed room with a fire burning in it? Somebody's own warmth is none."
  [world pawns]
  (some #(and (<= 1.0 (double (:degrees %))) (in-reach? world pawns (:at %))) (heat/sources world)))

(defn- no-warm-place-alert
  "A cold snap, and nowhere to go."
  [world pawns]
  (when (and (weather/cold-snap world) (some :pos pawns)
             (not (or (heated-room? world pawns) (mild-room? world pawns))))
    {:count 1 :label "No warm place"}))

(defn- no-cool-place-alert
  "Too hot outside, and nowhere to go."
  [world pawns]
  (when (and (<= (double worth-it) (exposure/discomfort (weather/degrees world))) (some :pos pawns)
             (not (mild-room? world pawns)))
    {:count 1 :label "No cool place"}))

;; ---------------------------------------------------------------------------

(plug/add! :think/view {:id :havens :view havens})
(plug/add! :think/view {:id :under-roofs :view under-roofs})
;; After those who bleed to death and their doctors, before food, unless they are very hungry; then food; then to sleep where it is warm,
;; before going to sleep anywhere; and before all work, unless it is safe outside.
(plug/add-all! :think/reflex
  [{:id :eat-first  :order 24 :when (fn [world pawn] (and (badly? world pawn) (eats-first? pawn))) :give think/give-eat}
   {:id :shelter    :order 25 :when badly? :give give-shelter}
   {:id :warm-sleep :order 35 :when (fn [world pawn] (and (out-is-harmful? world) (rest/tired? world pawn)))
    :give give-warm-sleep}
   {:id :stay-in    :order 45 :when stays-in? :give (fn [_world pawn _ctx] (shelter (:pos pawn)))}])
(plug/add! :think/idle {:id :by-the-fire :order 100 :give give-warm-stroll})
(plug/add! :unfit-bed {:id :too-cold :unfit? (fn [world cell] (exposure/harmful? (heat/degrees world cell)))})
;; Between what their body is like and what they do about it.
(plug/add! :tick/normal {:id :call-away :order 95 :run call-away-system})
(plug/add! :doing {:id :shelter :says (fn [_ pawn _]
                                        (if (pos? (health/condition pawn (:condition (:heat (exposure/rules)))))
                                          "Cooling off" "Warming up"))})
(plug/add-all! :alert
  [{:id :freezing :severity :critical :sign :warmth :tab :health
    :detect (suffering-alert :cold " is freezing" " are freezing")
    :says "It is so cold where they are that it kills within a day or so. They go somewhere [warm](warmth) by themselves, if there is such a place."}
   {:id :overheating :severity :critical :sign :warmth :tab :health
    :detect (suffering-alert :heat " has heatstroke" " have heatstroke")
    :says "It is so hot where they are that it kills within a day or two. They go somewhere cooler by themselves, if there is such a place."}
   {:id :no-warm-place :severity :warn :sign :warmth :go :build/campfire :detect no-warm-place-alert
    :says "The cold will last for days, and there is no closed room with a fire in it. [Warmth](warmth) is what keeps people alive through the nights."}
   {:id :no-cool-place :severity :advice :sign :warmth :go :mine :detect no-cool-place-alert
    :says "It is too hot everywhere, and that wears on people. Inside a mountain it stays cool: [dig out](mine) a room there and put the beds in it."}])
