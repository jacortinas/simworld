(ns sim.burning
  "What fire does to people. A fire on their cell sets them alight, and so does a flame that comes
   down on them. Then they drop everything and roll about until it is out, which takes some
   seconds and leaves a burn or two. Whoever cannot, because they are down, burns until somebody
   beats it out (sim.firefighting) or it kills them. The fire on somebody follows the same
   rule as any other (`fire/grown`). RimWorld's numbers.

   Air over 176 degrees burns as well, from outside, with no flame. Below that it is a matter of
   heatstroke (sim.exposure).

   OURS: people keep their heads. There they run about for a while before they think of it. And
   whoever finds themselves in a fire or in burning air makes for the nearest place that is
   neither, through the flames if there is no other way.

   (:burning pawn) is the size of the fire on them, 0.1 to 1.75; absent if there is none."
  (:require
   [sim.curve        :as curve]
   [sim.defs         :as defs]
   [sim.elements     :as elements]
   [sim.entity       :as entity]
   [sim.exposure     :as exposure]
   [sim.fire         :as fire]
   [sim.firefighting :as firefighting]
   [sim.health       :as health]
   [sim.heat         :as heat]
   [sim.job          :as job]
   [sim.pathgrid     :as pathgrid]
   [sim.plug         :as plug]
   [sim.record       :as record]
   [sim.regions      :as regions]
   [sim.rng          :as rng]
   [sim.schedule     :as schedule]
   [sim.think        :as think]
   [sim.tick-delta   :as td]
   [sim.wet          :as wet]))

(set! *warn-on-reflection* true)

(def ^:const ^:private reaches-people "The size from which a fire takes hold of who is in it." 0.4)
(def ^:const ^:private flame-on-them "The size of the fire on somebody whom a flame hits." 0.2)
(def ^:const ^:private air-every "Ticks from one burn by hot air to the next." 210)
(def ^:const ^:private rolling "Ticks it takes to roll it out." 75)
(def ^:const ^:private notices "Ticks until somebody notices that they stand in a fire." 15)

;; ---------------------------------------------------------------------------
;; Being on fire
;; ---------------------------------------------------------------------------

(defn- catches ^double [pawn] (double (:catches (elements/reacts pawn) 0)))

(defn- lit
  "`world` with it in the record that `pawn` has caught fire. If the one on their cell is near what is
   ours, that is where it came from, and it begins there with this if nobody has seen it yet."
  [world {:keys [id pos]}]
  (let [blaze? (some #{pos} (firefighting/to-fight world))
        world  (cond-> world blaze? (record/begin {:kind :blaze :cell pos}))]
    (record/noted world {:kind :caught-fire :who id :cell pos :because (when blaze? [(record/now world [:blaze])])})))

(defn catch-fire
  "`world` with a fire of `size` on `pawn`, who drops what they have and are at. One who is down
   stays where they lie."
  [world {:keys [id] :as pawn} size]
  (if (or (:burning pawn) (:carried-by pawn) (zero? (catches pawn)))
    world
    (-> (lit world pawn)
        (entity/drop-carried id)
        (entity/update-entity id merge {:burning (double size)}
                              (when-not (health/downed? pawn) {:job nil :idle-until nil})))))

(defn with-fire
  "`pawn` with a fire of `size` on them; out, if that is none."
  [pawn size]
  (if (< (double size) (double fire/smallest)) (dissoc pawn :burning) (assoc pawn :burning (double size))))

(defn- grown [world {:keys [pos burning] :as pawn}]
  (fire/grown burning (catches pawn) (heat/degrees world pos) (wet/share world pos)))

(defn- burn
  "A burn of so much on `pawn`, somewhere on the outside, that came from the fact with the id `cause`."
  [world {:keys [id]} amount salt cause]
  (health/apply-damage world id {:kind :burn :amount amount :because [cause]}
                       (rng/derive-seed (:rng-seed world 0) (:clock world 0) id (hash salt))
                       (complement :inside)))

(defn- burn-on
  "One look at the fire on `pawn`: it harms them, and one that has grown tall lights what they are
   on."
  [world {:keys [id pos burning] :as pawn}]
  (let [world (-> (entity/update-entity world id with-fire (grown world pawn))
                  (burn pawn (fire/harm burning) :flame (record/latest world :caught-fire id)))]
    (cond-> world
      (< 1.0 (double burning)) (elements/pour [pos] {:flame fire/smallest}))))

(defn- air-burn
  "How bad a burn air of so many `degrees` gives, or nil."
  [degrees]
  (let [over (- (double degrees) (double (defs/rule :air-burns-from)))]
    (when (pos? over)
      (max 3.0 (* 0.06 (double (curve/at (:counts (:heat (exposure/rules))) over)))))))

(defn- burn-by-air
  "A burn of so much that the air gives `pawn`, from the fire near what is ours if they are there."
  [world {:keys [id pos] :as pawn} amount]
  (let [blaze      (when (firefighting/near-ours? world pos) (record/now world [:blaze]))
        [world id] (record/note world {:kind :hot-air :who id :because [blaze]})]
    (burn world pawn amount :air id)))

(defn- suffer
  "What fire and burning air do to `pawn` in this tick."
  [world {:keys [id pos] :as pawn}]
  (let [clock (long (:clock world 0))
        here  (fire/size world pos)
        air   (when (schedule/due? clock air-every id) (air-burn (heat/degrees world pos)))
        world (if-not (schedule/due? clock fire/every id)
                world
                (cond
                  (:burning pawn)                 (burn-on world pawn)
                  (< (double reaches-people) here) (catch-fire world pawn (* 0.2 here))
                  :else                           world))]
    (cond-> world
      (and air (entity/entity world id)) (burn-by-air pawn air))))

;; ---------------------------------------------------------------------------
;; What they do about it
;; ---------------------------------------------------------------------------

(defn- roll-about
  "The job of somebody who is on fire."
  [_world _pawn _ctx]
  {:type :roll-about :state :pending :priority :normal :source :auto-assigned :ticks 0})

(defmethod job/advance-delta :roll-about
  [_world {:keys [id job burning] :as pawn}]
  (cond
    (job/done? job)                           td/empty-delta
    (nil? burning)                            (job/mark-state-delta pawn :complete)
    (< (long (:ticks job)) (long rolling))    (td/delta [(td/assoc-in-op id [:job :ticks] (inc (long (:ticks job))))])
    :else                                     (td/cat-delta (td/delta [(td/update-op id {:burning nil})])
                                                            (job/mark-state-delta pawn :complete))))

(defn- in-it?
  "Is `pawn` where nobody would go of their own accord?"
  [world {:keys [pos]}]
  (and pos (pathgrid/shuns? world pos)))

(defn- way-out
  "To the nearest cell that is neither hot nor beside a fire."
  [world {:keys [pos]} _ctx]
  (some-> (think/cheapest (elements/round world pos 25)
                          #(think/manhattan pos %)
                          #(and (zero? (pathgrid/shunned-ticks world %)) (pathgrid/standable? world %) (regions/reachable? world pos %)))
          job/go-to
          (assoc :type :get-out :dares? true)))

(defmethod job/advance-delta :get-out
  [world {:keys [job pos move] :as pawn}]
  (cond
    (job/done? job)                                                td/empty-delta
    (and (nil? move) (zero? (pathgrid/shunned-ticks world pos))) (job/mark-state-delta pawn :complete)
    :else (job/walk-delta world pawn (:target job) (job/mark-state-delta pawn :complete))))

(defn- startled?
  "Has `pawn` just found out that they are in a fire, and nobody has told them to be?"
  [world {:keys [id job] :as pawn}]
  (and (or job (:idle-until pawn))
       (schedule/due? (:clock world 0) notices id)
       (not (:dares? job))
       (not= :forced (:priority job))
       (not (:carried-by pawn))
       (in-it? world pawn)
       (think/obeys? world pawn)))

(defn- leave-it
  "`world` with `pawn` free to do something about where they are."
  [world {:keys [id]}]
  (-> (entity/drop-carried world id)
      (entity/update-entity id merge {:job nil :idle-until nil})))

(defn burning-system
  "Normal band. Where nobody is on fire and there is no place to shun, nothing can happen to anybody."
  [world _due]
  (if (or (pathgrid/shunned world) (some :burning (entity/pawns world)))
    (reduce (fn [w id]
              (let [pawn (entity/entity w id)]
                (if (:pos pawn)
                  (suffer (cond-> w (startled? w pawn) (leave-it pawn)) pawn)
                  w)))
            world
            (get-in world [:kinds :pawn]))
    world))

(defn- flames-on
  "A flame that comes down on people sets them alight. Wet or frost may put them out, and so may
   blows."
  [world cells {:keys [flame]}]
  (let [here? (set cells)]
    (reduce (fn [w {:keys [id burning] :as pawn}]
              (cond
                burning                         (entity/update-entity w id with-fire (min (+ (double burning) (min 0.0 (double (or flame 0))))
                                                                                          (grown w pawn)))
                (and flame (pos? (double flame))) (catch-fire w pawn flame-on-them)
                :else   w))
            world
            (filter (comp here? :pos) (entity/pawns world)))))

;; ---------------------------------------------------------------------------

(plug/add! :reaction {:id :people :order 20 :react flames-on})
;; By the fires of this tick.
(plug/add! :tick/normal {:id :burning :order 159 :run burning-system})
(plug/add! :think/state {:id :on-fire :order 15 :minds :all :stays-drafted? true :when (fn [_ pawn] (some? (:burning pawn))) :give roll-about})
(plug/add! :think/reflex {:id :get-out :order 5 :minds :all :even-drafted? true :when in-it? :give way-out})
(plug/add! :doing {:id :on-fire :says "On fire"})
(plug/add! :doing {:id :get-out :says "Getting out of the fire"})
