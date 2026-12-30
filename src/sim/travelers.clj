(ns sim.travelers
  "People from elsewhere, who are not ours and want nothing of ours. Two incidents bring them,
   each a party (sim.party) of one of the :peaceful? peoples (:faction defs):
     :travelers-pass  they cross the map, from one edge to the other, and are gone
     :visitors        they come to the colony, stay for some hours and go home, and sometimes
                      leave a present behind
   They have a mind of their own, :traveler, so they never work and take no orders. They eat
   what they brought, sleep on the ground, and touch neither our food nor our beds. Doors
   they open like anybody, as RimWorld's visitors do.

   OURS, not RimWorld's: where there is a fire (any building with :gather-spot?) visitors sit
   down with the colony there, and one of them tells a tale. It does everybody of ours good who
   is awake and near, and now and then there is an idea for research in it. So it pays to
   have a fire, and somebody with an evening to spare. That it was told is an event, :tale.

   What we remember, under :travelers: {:next-id n :parties {id party}}, and in a party
     :errand  :pass or :visit
     :stage   :coming to :spot, then (a visit only) :staying around it, then :leaving, by :out
     :way     the stops that are left on the way to the :spot; nil while nobody can get there, for
              fire lies across it, say
     :halt    then, where they wait and look again
     :since   when the stage began, and :until, when it is over at the latest
     :fire    the building they sit at, if any
     :letter  the letter that says they are here. It goes when they do
     :shut-in the letter that says they cannot get out, while that is so
     :told?   they have told their tale
   and on a pawn, under :travel, {:party id :meals n}: whose plan they follow, and how often
   they can still eat. One system looks after each party in turn, some ten times an hour;
   what each of them does meanwhile they choose as everybody does (sim.think).

   There is no goodwill, no trade and no wealth yet, so nothing of theirs hangs on it."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string  :as str]
   [sim.calendar    :as calendar]
   [sim.cargo       :as cargo]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.text :as text]
   [sim.log         :as log]
   [sim.mood        :as mood]
   [sim.party       :as party]
   [sim.pathgrid    :as pathgrid]
   [sim.person      :as person]
   [sim.plug        :as plug]
   [sim.record      :as record]
   [sim.regions     :as regions]
   [sim.research    :as research]
   [sim.rest        :as rest]
   [sim.rng         :as rng]
   [sim.rooms       :as rooms]
   [sim.schedule    :as schedule]
   [sim.think       :as think]
   [sim.travel-plans :as plans]
   [sim.weather     :as weather]))

(set! *warn-on-reflection* true)

(def ^:const ^:private look-in 100)    ; ticks between two looks at a party
(def ^:const ^:private together 10)    ; cells from a stop within which they have arrived
(def ^:const ^:private earshot 6)      ; cells from the fire within which one hears what is told
(def ^:const ^:private meals 3)        ; packed for the way: enough for some two days
(def ^:const ^:private hungry 0.3)     ; how empty before they open their pack
(def ^:const ^:private a-meal 0.9)
(def ^:const ^:private lost-after      ; ticks on the way to somewhere before they give it up
  (quot (long calendar/ticks-per-day) 2))

(defn- party-of
  "The party `id`, or nil."
  [world id]
  (get-in world [:travelers :parties id]))

(defn- change [world id & kvs]
  (apply update-in world [:travelers :parties id] assoc kvs))

(defn- clock ^long [world] (long (:clock world 0)))

(def ^:private salt {:who 8101 :stay 8102 :gift 8103 :tale 8104 :seat 8105})

(defn- seed
  "The seed for one roll about `id` at this tick."
  [world salt-key id]
  (rng/for-map world (clock world) (salt salt-key) id))

(defn- chance?
  [seed p]
  (< (double (first (rng/next-double seed))) (double p)))

;; ---------------------------------------------------------------------------
;; Coming
;; ---------------------------------------------------------------------------

(defn- peoples []
  (sort (keep (fn [[id {:keys [peaceful?]}]] (when peaceful? id)) (defs/all :faction))))

(defn- tell
  "Post a letter about party `id`, and keep it under `k` there, so that it can go when it is
   no longer true."
  [world id k letter]
  (-> (letters/post world letter)
      (change id k (:next-letter-id world 1))))

(defn- untell
  "Take back the letter that party `id` has under `k`."
  [world id k]
  (if-let [letter (get (party-of world id) k)]
    (change (letters/dismiss world letter) id k nil)
    world))

(defn- route
  "What a party keeps of the way to `spot` that `leader` would take: the :way, or their :halt."
  [world leader spot]
  (if-let [way (party/way world leader spot)]
    {:way way}
    {:way nil :halt (:pos leader)}))

(defn- names [people] (text/in-words (map :name people)))

(defn- set-out
  "A new party of `incident` comes in at `at` with the `plan`, and `letter` says so."
  [world incident at plan letter]
  (let [id           (long (get-in world [:travelers :next-id] 1))
        [people s]   (rng/pick (seed world :who id) (peoples))
        [least most] (:size (defs/incident incident))
        [more s]     (rng/next-int s (inc (- (long most) (long least))))
        [w ids]      (party/come-in world s {:faction people :at at :n (+ (long least) (long more))
                                             :also    {:mind :traveler :travel {:party id :meals meals}}})
        {:keys [plural about]} (defs/entry :faction people)]
    (-> w
        (assoc-in [:travelers :next-id] (inc id))
        (assoc-in [:travelers :parties id]
                  (merge {:faction people :members ids :stage :coming
                          :since (clock world) :until (+ (clock world) (long lost-after))}
                         (route w (entity/entity w (first ids)) (:spot plan))
                         plan))
        (tell id :letter {:def     letter
                          :subject plural
                          :targets ids
                          :params  {:names (names (map #(entity/entity w %) ids))
                                    :count (count ids) :people plural :about about}})
        (record/noted {:kind :guests :people people :party id})
        (log/append {:type :travelers/came :party id :faction people :members ids :at at}))))

(defn- pass [world _size]
  (if-let [[from plan] (plans/pass world)]
    (set-out world :travelers-pass from plan :travelers-pass)
    world))

(defn- visit [world _size]
  (if-let [[from plan] (plans/visit world)]
    (set-out world :visitors from plan (if (:fire plan) :visitors-to-the-fire :visitors))
    world))

;; ---------------------------------------------------------------------------
;; Going
;; ---------------------------------------------------------------------------

(defn- go-home
  "Party `id` breaks up and leaves the map. Whoever is asleep wakes up for it."
  [world id]
  (let [party (party-of world id)
        first-up (first (party/able world party))]
    (-> (change world id :stage :leaving :since (clock world) :fire nil
                :out (or (:out party) (some->> first-up :pos (party/way-out world))))
        (party/call-off party))))

(defn- give-present
  "`giver` puts down something their people have a lot of. OURS: the chance and the worth
   hang on the colony's wealth and their goodwill in RimWorld; we have neither, so it is the
   chance a small colony has there with people who feel nothing about it either way."
  [world {:keys [faction]} {:keys [name pos]} seed]
  (let [{:keys [plural goods]} (defs/entry :faction faction)
        [item sizes _] (cargo/roll seed (assoc (defs/incident :visitors) :contents goods))
        n              (long (reduce + 0 sizes))]
    (if (zero? n)
      world
      (let [what (str n " " (str/lower-case (defs/thing-label item)))]
        (-> (reduce (fn [w size] (entity/place w (entity/make-item item pos size) pos)) world sizes)
            (letters/post {:def     :present
                           :subject what
                           :targets [pos]
                           :params  {:name name :people plural :what what}})
            (log/append {:type :travelers/present :item item :count n :at pos}))))))

(defn- say-goodbye
  "The visit of party `id` is over in the way it was meant to be: nobody was hurt, and it did
   not turn cold."
  [world id]
  (let [party (party-of world id)
        seed  (seed world :gift id)
        giver (first (party/able world party))]
    (go-home (if (chance? seed (defs/rule :present-chance))
               (give-present world party giver (rng/derive-seed seed 1))
               world)
             id)))

(defn- gone
  "Nobody of party `id` is on the map any more."
  [world id]
  (-> (untell world id :letter)
      (untell id :shut-in)
      (update-in [:travelers :parties] dissoc id)
      (log/append {:type :travelers/gone :party id})))

(defn- say-if-shut-in
  "Tell the player when somebody of party `id` cannot get off the map, for as long as that is
   so: one of them opens a wall sooner than they do."
  [world id]
  (let [{:keys [out shut-in faction] :as party} (party-of world id)
        stuck (seq (remove #(or (and out (regions/reachable? world (:pos %) out))
                                (party/way-out world (:pos %)))
                           (party/able world party)))]
    (cond
      (and stuck (not shut-in))
      (tell world id :shut-in {:def     :visitors-shut-in
                               :subject (:plural (defs/entry :faction faction))
                               :targets (map :id stuck)
                               :params  {:names (names stuck)}})

      (and shut-in (not stuck)) (untell world id :shut-in)
      :else world)))

;; ---------------------------------------------------------------------------
;; Being here
;; ---------------------------------------------------------------------------

(defn- eat-from-packs
  "Whoever of party `id` is hungry eats something they brought, or a friend on their feet
   gives it to them. Nobody lives on it for ever."
  [world id]
  (let [party (party-of world id)]
    (if (empty? (party/able world party))
      world
      (reduce (fn [w {pid :id :keys [needs travel]}]
                (let [food (double (:food needs 1.0))]
                  (if (and (< food (double hungry)) (pos? (long (:meals travel 0))))
                    (entity/update-entity w pid #(-> %
                                                     (person/refresh :food a-meal)
                                                     (update-in [:travel :meals] dec)))
                    w)))
              world
              (party/members world party)))))

(defn- settle-in
  "Party `id` is where it was going. Those who only pass through go on, off the map."
  [world id]
  (if (= :pass (:errand (party-of world id)))
    (go-home world id)
    (let [[least most] (:lasts (defs/incident :visitors))
          [more _]     (rng/next-int (seed world :stay id) (inc (- (long most) (long least))))]
      (change world id :stage :staying :since (clock world)
              :until (+ (clock world) (long least) (long more))))))

(defn- head-for
  "Party `id` goes to the `place` {:fire :spot} from where it is."
  [world id {:keys [fire spot]}]
  (let [party (party-of world id)]
    (-> (update-in world [:travelers :parties id] merge
                   {:fire fire :spot spot}
                   (route world (first (party/able world party)) spot))
        (party/call-off party))))

(defn- on-the-way-again
  "Party `id` knows no way to where it is going: it sets out as soon as there is one."
  [world id]
  (let [{:keys [spot] :as party} (party-of world id)]
    (if-let [way (party/way world (first (party/able world party)) spot)]
      (party/call-off (change world id :way way) party)
      world)))

(defn- another-place
  "Party `id` goes somewhere else: the fire they were at is out, there is one now, or what
   they were heading for cannot be got to. With nowhere to go they go home."
  [world id]
  (let [party (party-of world id)
        place (when (= :visit (:errand party))
                (plans/where-to-stay world (:pos (first (party/able world party)))))]
    (if place
      (head-for world id place)
      (go-home (change world id :out nil) id))))

(defn- next-stop
  "Everybody of party `id` has come to a stop on the way."
  [world id]
  (let [{:keys [way] :as party} (party-of world id)]
    (if (next way)
      (party/call-off (change world id :way (subvec way 1)) party)
      (settle-in world id))))

(defn- place-gone?
  "Is there a better place for `party` to be than where it is, or was going to?"
  [world {:keys [errand fire spot] :as party}]
  (let [from (:pos (first (party/able world party)))]
    (or (not (regions/reachable? world from spot))
        (and (= :visit errand)
             (if fire
               (not-any? #(= fire (:id %)) (plans/fires world from))
               (boolean (seq (plans/fires world from))))))))

(defn- same-room?
  "Is there no wall between the two cells, nor is one of them a doorway?"
  [world [ax ay] [bx by]]
  (let [rooms (rooms/for-world world)
        room  (rooms/room-at rooms ax ay)]
    (and (not= -1 room) (= room (rooms/room-at rooms bx by)))))

(defn- listeners
  "Those of ours who are awake, near the fire and have an ear for it, the nearest first."
  [world spot]
  (->> (entity/colonists world)
       (filter #(and (:pos %)
                     (<= (party/distance spot (:pos %)) (double earshot))
                     (not (health/lying? %))
                     (nil? (think/state-of world %))
                     (same-room? world spot (:pos %))))
       (sort-by (juxt #(party/distance spot (:pos %)) :id))))

(defn- tell-a-tale
  "Party `id` has sat at our fire for an hour: if some of ours are there to hear it, one of them
   tells a tale, once. All who hear it like to think of it, and there may be an idea in it for
   the one who sits nearest."
  [world id]
  (let [{:keys [fire spot since told? faction] :as party} (party-of world id)]
    (if (or told? (not fire) (< (- (clock world) (long since)) (long calendar/ticks-per-hour)))
      world
      (let [teller (first (filter #(and (not (health/lying? %)) (<= (party/distance spot (:pos %)) (double earshot)))
                                  (party/able world party)))
            hear   (when teller (listeners world spot))]
        (if (empty? hear)
          world
          (let [s         (seed world :tale id)
                [node s'] (rng/pick (rng/derive-seed s 1) (research/open-questions world))
                [tale s'] (rng/pick s' (:tales (defs/incident :visitors)))
                people    (defs/entry :faction faction)
                [story _] (rng/pick s' (:stories people))
                world     (reduce (fn [w {pid :id}]
                                    (entity/update-entity w pid update :thoughts mood/add-thought :tale-at-the-fire))
                                  (change world id :told? true)
                                  hear)
                world     (cond-> world
                            story (events/enqueue
                                   (events/event :tale {:pawn (:id teller) :hear (mapv :id hear)
                                                        :says (str (:name teller) " of the " (:plural people)
                                                                   " told of " story ".")})))]
            (if (and node (chance? s (defs/rule :tale-chance)))
              (research/told world (:id (first hear)) node
                             (letters/fill tale {:teller (:name teller)
                                                 :people (:plural people)}))
              world)))))))

(defn- look-after
  "One look at party `id`: is it time for something else?"
  [world id]
  (let [{:keys [errand stage until way] :as party} (party-of world id)
        here (party/members world party)
        up   (party/able world party)]
    (cond
      (empty? here)                    (gone world id)
      (= :leaving stage)               (say-if-shut-in world id)
      (empty? up)                      world
      ;; one of them is down: they carry them home
      (not= (count here) (count up))   (go-home world id)
      (and (= :visit errand)
           (weather/cold-snap world))  (go-home world id)
      (>= (clock world) (long until))  (if (= :staying stage) (say-goodbye world id) (go-home world id))
      (place-gone? world party)        (another-place world id)
      (= :staying stage)               (tell-a-tale world id)
      (empty? way)                     (on-the-way-again world id)
      ;; the way is shut, but there is another
      (not (regions/reachable? world (:pos (first up)) (first way))) (head-for world id party)
      (party/gathered? world party (first way) together) (next-stop world id)
      :else                            world)))

(defn- travelers-system
  "Normal band: each party on its own turn."
  [world _due]
  (if-let [ids (keys (get-in world [:travelers :parties]))]
    (reduce (fn [w id]
              (if (schedule/due? (clock w) look-in id)
                (-> (eat-from-packs w id) (look-after id))
                w))
            world
            (sort ids))
    world))

(defn- died
  "One of theirs has died here. The others will not stay, and leave no present. The party
   itself may be gone by now, if this was the last of them."
  [world {:keys [name faction person]}]
  (if-let [id (:party (:travel person))]
    (let [{:keys [stage] :as party} (party-of world id)
          others? (boolean (some #(entity/entity world %) (:members party)))]
      (cond-> (letters/post world {:def     (if others? :traveler-died :last-traveler-died)
                                   :subject name
                                   :params  {:name name :people (:plural (defs/entry :faction faction))}})
        (and others? (not= :leaving stage)) (go-home id)))
    world))

;; ---------------------------------------------------------------------------
;; What each of them does
;; ---------------------------------------------------------------------------

(def ^:private seats
  "[dx dy] to the cells around a fire that are close enough to be warm."
  (vec (for [dy (range -3 4) dx (range -3 4)
             :when (<= 1.0 (party/distance [0 0] [dx dy]) 3.2)]
         [dx dy])))

(def ^:const ^:private restless 0.15)   ; the chance that somebody who sits looks for another seat

(defn- give-seat
  "A place by the fire at `spot`; nil for whoever has one, but for now and then. It is on the
   same side of the walls, not in the door, and not where the colony wants to build."
  [world pawn ctx [x y :as spot]]
  (let [seed  (seed world :seat (:id pawn))
        taken @(:taken ctx)
        here  (:pos pawn)
        sites (:sites @(:ground ctx))
        fine? (fn [cell] (and (not (contains? sites cell)) (same-room? world cell spot)))
        seat? (fn [cell] (and (fine? cell)
                              (pathgrid/standable? world cell)
                              (regions/reachable? world here cell)
                              (not (contains? taken cell))
                              (not (contains? (:new-goals ctx) cell))))]
    (when (or (< 3.2 (party/distance spot here))
              (not (fine? here))
              (< 1 (long (get taken here 0)))
              (chance? seed restless))
      (let [cells (map (fn [[dx dy]] [(+ (long x) (long dx)) (+ (long y) (long dy))]) seats)]
        (if-let [cell (first (rng/pick (rng/derive-seed seed 1) (filterv seat? cells)))]
          (job/stroll cell)
          (think/give-wander world pawn ctx spot))))))

(defn- lie-down
  "Sleep on the ground, but not where the colony wants to build, nor on top of its things."
  [world pawn ctx]
  (if (or (contains? (:sites @(:ground ctx)) (:pos pawn))
          (seq (entity/items-at world (:pos pawn))))
    (think/give-wander world pawn ctx (:pos pawn))
    (job/sleep nil)))

(defn- plan-of [world pawn] (party-of world (:party (:travel pawn))))

(defn- follow-the-plan
  "What the plan of `pawn`'s party wants of them now. Whoever cannot get out waits, and tries
   again as soon as they look for something to do, as RimWorld's do. So does somebody whose
   party is not known any more."
  [world pawn ctx]
  (let [{:keys [stage way halt spot fire] :as party} (plan-of world pawn)
        wait (fn [spot] (if (rest/tired? world pawn)
                          (lie-down world pawn ctx)
                          (think/give-wander world pawn ctx spot)))]
    (case stage
      :coming  (if (seq way) (party/give-walk world pawn (first way)) (wait halt))
      :staying (if (and fire (not (rest/tired? world pawn)))
                 (give-seat world pawn ctx spot)
                 (wait spot))
      (or (party/give-depart world pawn ctx party)
          (wait (:pos pawn))))))

(defn- bandage
  "They see to their own hurt, but on the way home only for somebody who cannot go on, or not
   for long."
  [world pawn ctx]
  (let [party (plan-of world pawn)]
    (when (or (not= :leaving (:stage party))
              (some #(or (health/downed? %) (health/emergency? %)) (party/members world party)))
      (party/give-bandage world pawn ctx party))))

;; ---------------------------------------------------------------------------

(defs/add-keys! [:incident] {:size (s/tuple pos-int? pos-int?) :tales (s/coll-of string? :kind vector? :min-count 1)})
(defs/add-keys! [:faction] {:stories (s/coll-of string? :kind vector? :min-count 1)})
(defs/add-content! "defs/travelers.edn")

(plug/add! :person {:id :travel :what "Which party they are of, and the meals they brought"})
(plug/add! :state {:id :travelers :fresh (constantly {:next-id 1 :parties {}})
                    :going-on? #(seq (:parties (:travelers %)))})

(plug/add-all! :incident
  [{:id :travelers-pass :happen pass  :room? plans/pass}
   {:id :visitors       :happen visit :room? plans/visit}])

;; After the jobs and before anybody chooses what to do, so that a new plan is followed at once.
(plug/add! :tick/normal {:id :travelers :order 165 :run travelers-system})
(plug/add! :event {:id :travelers :on :pawn-died :hear died})

(plug/add! :think/reflex {:id :travelers-bandage :minds #{:traveler} :when (constantly true) :give bandage})
(plug/add! :think/idle   {:id :travelers :minds #{:traveler} :give follow-the-plan})
