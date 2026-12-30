(ns sim.storyteller
  "The event director (RimWorld's AI Storyteller): decides WHEN a story beat
   fires and WHAT it is, then ENQUEUES it; it happens when the events are heard, so the
   decision and the effect stay separately testable and every incident logs
   through the existing pipeline.

   Who tells the story is CONTENT (storytellers.edn): some clocks, which say when; a taste, which says
   what of; how many people they want; and maybe a rule of the house they bend (sim.terms). A new
   storyteller is an entry there, as long as their clocks are of a kind there is. A new KIND of clock
   is a method in sim.rhythm. No storyteller has a name in any code.
   The incident POOL is content too (:incident defs), and there it also says which of them are
   dangers (sim.danger); what happens is code, plugged in at the point :incident under the same id.

   RimWorld's rules: each beat first rolls whether it brings a newcomer, which gets rarer the more
   people there are and just after somebody joined; otherwise it is drawn from the rest
   by weight, and what came lately is unlikely to come again. OURS: nobody begins with a danger in
   their first two days, and a death is followed by a rest from all dangers, as long as the storyteller
   and the difficulty (:mercy) have it. RimWorld makes its raids smaller instead.

   An incident whose def has an :own-rate is not in that draw. It comes by a clock of its
   own, so that a new kind of event does not make the others rarer.

   These are here, the rest with the systems they belong to:
     :wanderer-joins  somebody (sim.pawngen) asks to join, in a letter that waits a day.
                      They exist only in that letter until the player says yes; then they
                      walk in at the map edge.
     :resource-drop   cargo pods: stacks of one material come down around a spot under
                      the open sky, where people will find them (point :place).
     :cold-snap       lingers in :active-incidents; while it lasts, it is far colder outside
     :heat-wave       (sim.weather), or hotter. How long and how :hard is settled as it begins.

   Determinism: every roll derives from the game's seed + clock + a salt via
   rng/derive-seed, so a same-seed run replays the same incident timeline.
   World state, plain data, saves for free:
     :storyteller      {:def         storyteller-id
                        :since       tick          ; when they began, 0 if not said
                        :losses      [tick ...]    ; when one of ours died, the last few
                        :last-joined tick          ; when somebody last joined
                        :fired       {incident tick}
                        :recent      [incident ...]}  ; the last five drawn, newest first
     :active-incidents [{:def :since :until :hard} ...]
   Another storyteller can take over at any time (`change`). What has happened is the world's and
   stays; what the last one had planned was only ever worked out from their clocks, and goes.
   The system is normal-band + self-throttled (the roof-collapse pattern), one cheap
   mod check per tick."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as str]
   [sim.cargo   :as cargo]
   [sim.curve   :as curve]
   [sim.danger  :as danger]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.events  :as events]
   [sim.fog     :as fog]
   [sim.health  :as health]
   [sim.letters :as letters]
   [sim.first-names :as first-names]
   [sim.log     :as log]
   [sim.maps    :as maps]
   [sim.mood    :as mood]
   [sim.pathgrid :as pathgrid]
   [sim.pawngen :as pawngen]
   [sim.plug    :as plug]
   [sim.record  :as record]
   [sim.record.hands :as hands]
   [sim.regions :as regions]
   [sim.research :as research]
   [sim.rhythm  :as rhythm]
   [sim.rng     :as rng]
   [sim.roof    :as roof]
   [sim.terms   :as terms]
   [sim.tile    :as tile]
   [sim.weather :as weather]))

(set! *warn-on-reflection* true)

(def ^:const check-interval
  "Ticks between director checks (~20 s at 30 Hz): the pacing quantum. The clocks are told of it, so
   how much happens does not depend on it."
  600)

(def ^:const ^:private settles-in
  "For so many ticks after they began, no storyteller brings a danger."
  60000)

(def ^:const ^:private losses-kept
  "How many of the last deaths are remembered. More at once than that make no longer rest."
  5)

;; Distinct salts so each decision draws an independent seeded stream
;; (rng/derive-seed coords are numbers).
(def ^:private ^:const clock-salt    1)
(def ^:private ^:const pick-salt     2)
(def ^:private ^:const fire-salt     3)
(def ^:private ^:const newcomer-salt 4)
(def ^:private ^:const entry-salt    5)
(def ^:private ^:const own-salt      6)

(defn- seed-for
  "The seed of this tick's roll for `salt`."
  ^long [world salt]
  (rng/for-game world (:clock world 0) salt))

(defn- teller
  "The def of whoever tells the story; nil if nobody does, and then nothing comes."
  [world]
  (defs/storyteller (get-in world [:storyteller :def])))

(defn- at-it
  "How many ticks the storyteller has been at it."
  ^long [world]
  (- (long (:clock world 0)) (long (get-in world [:storyteller :since] 0))))

(defn active?
  "Is lingering incident `id` currently active (an unexpired :active-incidents
   entry)? Readers check :until themselves, so pruning is pure hygiene."
  [world id]
  (let [clock (long (:clock world 0))]
    (boolean (some (fn [{:keys [def until]}]
                     (and (= def id) (< clock (long until))))
                   (:active-incidents world)))))

;; ---------------------------------------------------------------------------
;; Places: where somebody can walk in, and where cargo can come down.
;; ---------------------------------------------------------------------------

(defn open-edge
  "The walkable cells along the edge of the map."
  [world]
  (let [{:keys [width height]} (:grid world)
        w  (long width) h (long height)
        pg (pathgrid/for-world world)]
    (filterv (fn [[x y]] (pathgrid/passable? pg x y))
             (-> []
                 (into (mapcat (fn [x] [[x 0] [x (dec h)]])) (range w))
                 (into (mapcat (fn [y] [[0 y] [(dec w) y]])) (range 1 (dec h)))))))

(defn entry-cells
  "The edge cells from which somebody can walk to a colonist; all the walkable ones when
   there is no colonist left to walk to."
  [world]
  (let [edge   (open-edge world)
        people (keep :pos (entity/colonists world))]
    (if (seq people)
      (filterv (fn [cell] (some #(regions/reachable? world cell %) people)) edge)
      edge)))

(defn- drop-cells
  "Every cell cargo could lie on: walkable and dry, with no building or other item on it,
   and no mountain overhead, which nothing falls through. Not in a cave nobody has found."
  [world]
  (let [{:keys [width height] :as grid} (:grid world)
        pg    (pathgrid/for-world world)
        taken (-> #{}
                  (into (keep :pos) (entity/items world))
                  (into (mapcat entity/footprint) (entity/buildings world)))]
    (for [y (range height), x (range width)
          :when (and (pathgrid/passable? pg x y)
                     (not= :water (tile/tile-at grid x y))
                     (not (taken [x y]))
                     (not (fog/fogged? grid x y))
                     (not= :thick (some-> (:roof-grid world) (roof/roof-at x y))))]
      [x y])))

(defn- advised
  "Those of `cells` that are good for something meant as `purpose`, by the first who has any to
   name (point :place); nil when nobody can say."
  [world purpose cells]
  (some (fn [entry]
          (when (= purpose (:for entry))
            (not-empty (filterv (set ((:cells entry) world)) cells))))
        (plug/entries :place)))

;; ---------------------------------------------------------------------------
;; When, and which.
;; ---------------------------------------------------------------------------

(defn- fired-lately?
  "Is it too soon for incident `id` to come again (its :min-refire, and the storyteller's :patience)?"
  [world id]
  (let [wait  (:min-refire (defs/incident id))
        fired (get-in world [:storyteller :fired id])]
    (boolean (and wait fired
                  (< (- (long (:clock world 0)) (long fired))
                     (* (double wait) (double (:patience (teller world) 1.0))))))))

(defn rests-until
  "Until which tick there is no danger, for those who died: a rest for each of them, one after the other."
  ^double [world]
  (let [rest (* (double (:rest-after-loss (teller world) 0)) (double (terms/value world :mercy)))]
    (reduce (fn [until died] (+ (max (double until) (double died)) rest))
            0.0 (get-in world [:storyteller :losses]))))

(defn- spared?
  "Does no danger come now, because the storyteller has only just begun, or for somebody's death?"
  [world]
  (or (< (at-it world) (long settles-in))
      (< (double (:clock world 0)) (rests-until world))))

(defn- coming?
  "Has incident `id` been called in this very tick?"
  [world id]
  (some #(and (= :incident (:type %)) (= id (:incident %))) (:events world)))

(defn- has-room?
  "Does anything stand behind incident `id`, and is there a place for it on the map?"
  [world id]
  (when-let [{:keys [room?]} (plug/entry :incident id)]
    (or (nil? room?) (boolean (room? world)))))

(defn- possible?
  "Can incident `id` happen NOW?"
  [world id]
  (and (not-any? #(or (active? world %) (coming? world %)) (conj (:not-during (defs/incident id)) id))
       (not (fired-lately? world id))
       (not (and (danger/grade id) (spared? world)))
       (has-room? world id)))

(defn- possible-incidents
  "The incidents of the common draw that can happen NOW, sorted for a deterministic pick."
  [world]
  (filterv (fn [id] (and (not (:own-rate (defs/incident id))) (possible? world id)))
           (sort (defs/ids :incident))))

(defn- taste
  "How many times as often as others this storyteller brings incident `id`."
  ^double [world id]
  (double (get-in (teller world) [:taste id] 1.0)))

(defn- own-due?
  "Does incident `id`, if it has a rate of its own, come at this check? A roll of its own for
   each of them."
  [world id]
  (when-let [{:keys [from mtb-ticks]} (:own-rate (defs/incident id))]
    (and (>= (long (:clock world 0)) (long from))
         (< (double (first (rng/next-double (rng/derive-seed (seed-for world own-salt) (hash id)))))
            (/ (* (taste world id) (double check-interval)) (double mtb-ticks))))))

(defn- quiet-for
  "How many ticks there has been no danger, or how long the storyteller has been at it, if that is less."
  ^long [world]
  (transduce (comp (filter #(danger/grade (key %)))
                   (map #(- (long (:clock world 0)) (long (val %)))))
             min (at-it world) (get-in world [:storyteller :fired])))

(defn beats
  "What the storyteller's clocks say at this check, for each clock that has a beat."
  [world]
  (let [{:keys [since]} (:storyteller world)
        now {:tick (at-it world) :step check-interval :quiet (quiet-for world)}]
    (keep-indexed (fn [i clock]
                    (rhythm/due clock (assoc now :seed (rng/for-game world (or since 0) clock-salt i))))
                  (:clocks (teller world)))))

(defn- wanted
  "How much the storyteller wants more people in the colony; below zero, fewer."
  ^double [world]
  (let [{:keys [wanted-by-colonists settle-ticks]} (teller world)
        want  (curve/at wanted-by-colonists (count (entity/colonists world)))
        since (- (long (:clock world 0)) (long (get-in world [:storyteller :last-joined] 0)))]
    (if (pos? want)
      (* want (min 1.0 (/ (double since) (double settle-ticks))))
      want)))

(defn newcomer-chance
  "The chance that an incident coming now brings a newcomer."
  ^double [world]
  (curve/at (:newcomer-share (teller world)) (wanted world)))

(def ^:private repeat-factors
  "What the weight of an incident is multiplied by for being the last one that came, the
   one before that, and so on."
  [0.01 0.3 0.5 0.7 0.9])

(defn- weight
  "How likely incident `id` is to be drawn from a mixed pool."
  ^double [world id]
  (let [{:keys [weight newcomer?]} (defs/incident id)]
    (cond-> (reduce * (* (double weight) (taste world id))
                    (map (fn [past factor] (if (= id past) factor 1.0))
                         (get-in world [:storyteller :recent]) repeat-factors))
      newcomer? (* (max (double (:newcomer-least (teller world) 0.05)) (- (wanted world) 0.4))))))

(defn- draw
  "Seeded pick from incidents `ids` by weight; nil when there are none, or none that is wanted at all."
  [world ids]
  (let [weight (memoize #(weight world %))]
    (first (rng/pick-weighted (seed-for world pick-salt) (filterv #(pos? (double (weight %))) ids) weight))))

(defn- fits?
  "Is incident `id` of the sort that a beat is `of`?"
  [of id]
  (case of
    :danger (some? (danger/grade id))
    :calm   (nil? (danger/grade id))
    true))

(defn pick-incident
  "The incident that comes with a `beat` of a clock, or nil when none can. A danger is one of the grade
   the beat would :rather have, if there is one. Else it is a newcomer as often as the colony's
   size asks for, and one of the others by weight if not; when the side that was rolled has
   nothing to offer, anything goes."
  ([world] (pick-incident world nil))
  ([world {:keys [of rather]}]
   (let [ids       (filterv #(fits? of %) (possible-incidents world))
         newcomer? #(boolean (:newcomer? (defs/incident %)))
         [r _]     (rng/next-double (seed-for world newcomer-salt))
         side      (< (double r) (newcomer-chance world))]
     (or (when rather (draw world (filterv #(= rather (danger/grade %)) ids)))
         (draw world (filterv #(= side (newcomer? %)) ids))
         (draw world ids)))))

;; ---------------------------------------------------------------------------
;; What happens. Each is (world size) -> world; a world with no valid site logs
;; :incident/fizzled rather than forcing one.
;; ---------------------------------------------------------------------------

(defn- best-skill
  "[skill-id level] of what `pawn` does best."
  [pawn]
  (->> (:skills pawn)
       (map (fn [[id {:keys [level]}]] [id level]))
       (sort-by (fn [[id level]] [(- (long level)) id]))
       first))

(defn- trade
  "What `pawn` was before they came: their grown-up past, or their childhood."
  [pawn]
  (some #(:title (defs/backstory (get-in pawn [:backstory %]))) [:adulthood :childhood]))

(defn ask-to-join
  "`pawn`, who is nowhere on the map until they are let in, asks to join by `letter`, a
   map with the :def and whatever else it needs. They wait in it, so what it says about them
   is true."
  [world pawn letter]
  (let [[skill level] (best-skill pawn)]
    (-> world
        (letters/post (merge {:subject (:name pawn)
                              :joiner  (dissoc pawn :pos)
                              :expires (+ (long (:clock world 0))
                                          (long (:answer-within (defs/incident :wanderer-joins))))
                              :params  {:name   (:name pawn)
                                        :gender (name (:gender pawn))
                                        :age    (:age pawn)
                                        :trade  (trade pawn)
                                        :skill  (:label (defs/skill skill))
                                        :level  level}}
                             letter))
        (log/append {:type :incident/wanderer-asks :name (:name pawn)}))))

(defn- fire-wanderer
  "Somebody who has come to the edge of the map asks to join."
  [world _size]
  (ask-to-join world (first (pawngen/pawn (seed-for world fire-salt) nil (first-names/taken world))) {:def :wanderer-joins}))

(defn- where-they-lay
  "The cell nearest to `at` where somebody can be: `at` itself, unless there is a wall now, or
   the mountain has come down on it. As a list, empty if there is none."
  [world at]
  (let [open (pathgrid/for-world world)]
    (take 1 (filter (fn [[x y]] (pathgrid/passable? open x y)) (entity/outward world at)))))

(defn- leave-to-die
  "Whoever was :hurt? in `letter` and not taken in dies where they lay."
  [world {:keys [joiner at hurt?]}]
  (let [[cell] (when (and joiner at hurt?) (where-they-lay world at))]
    (if cell
      (entity/place world (health/corpse joiner cell (long (:clock world 0))) cell)
      world)))

(defn welcome
  "The person asking in letter `letter-id` joins, and the letter is answered. They walk in at
   the map edge, or, where the colony has shut itself in, as near as they can come; or they
   are at the cell the letter says."
  [world letter-id]
  (let [{:keys [joiner at]} (letters/by-id world letter-id)
        seed   (rng/derive-seed (seed-for world entry-salt) letter-id)
        cells  (cond (nil? joiner) nil
                     at            (where-they-lay world at)
                     :else         (or (seq (entry-cells world)) (open-edge world)))
        [cell] (rng/pick seed cells)]
    (if-not cell
      world
      (let [[w {:keys [id name]}] (entity/spawn world (assoc joiner :pos cell))]
        (-> (letters/dismiss w letter-id)
            (assoc-in [:storyteller :last-joined] (long (:clock world 0)))
            (cond-> (not at) (letters/post {:def :newcomer :subject name :targets [id] :params {:name name}}))
            (research/bring-ideas id)
            (events/enqueue (events/event :joined {:pawn id}))
            (log/append {:type :incident/wanderer-joins :name name :at cell}))))))

(defn turn-away
  "The person asking in letter `letter-id` is sent off, or left to die, and every colonist
   remembers it. (Letting the letter lapse costs nothing.)"
  [world letter-id]
  (let [letter (letters/by-id world letter-id)]
    (if (:joiner letter)
      (reduce (fn [w p]
                (entity/update-entity w (:id p) update :thoughts mood/add-thought :turned-away))
              (leave-to-die (letters/dismiss world letter-id) letter)
              (entity/colonists world))
      world)))

(plug/add! :letter-answer
  {:id :joiner :order 10
   :answers (fn [_world letter]
              (when (:joiner letter)
                [{:label "Let them join" :do welcome} {:label "Turn them away" :do turn-away}]))})

(def ^:const ^:private scatter 5)       ; cells from the spot within which pods come down
(def ^:const ^:private max-scatter 16)  ; and how far they may go when it is crowded there

(defn- cells-around
  "The `cells` that pods meant for `spot` come down on, in seeded order: near it first, then
   further out, and through a roof only when there is nothing else."
  [world seed cells [sx sy :as spot]]
  (let [roofed? (fn [[x y]] (roof/roofed? world x y))
        far     (fn [[x y]] (max (Math/abs (- (long x) (long sx)))
                                 (Math/abs (- (long y) (long sy)))))
        near    (filterv #(and (<= (long (far %)) max-scatter)
                               (regions/reachable? world spot %))
                         cells)]
    (sort-by (fn [cell] [(roofed? cell) (max scatter (long (far cell)))])
             (first (rng/shuffle seed near)))))

(defn- land-stack
  "`n` units of `item` come down on `cell`, through the roof if there is one."
  [world item [x y :as cell] n]
  (cond-> (entity/add-entity world (entity/make-item item cell n))
    (roof/roofed? world x y) (-> (roof/set-roof-in x y nil) (hands/took [:roof x y] :nobody))))

(defn- fire-resource-drop
  "Cargo pods: stacks of one material come down around a seeded spot under the open sky, if
   possible one that is good for a present; or, where there is no such spot, through a roof."
  [world _size]
  (let [cells     (drop-cells world)
        open      (remove (fn [[x y]] (roof/roofed? world x y)) cells)
        [spot s0] (rng/pick (seed-for world fire-salt)
                            (or (advised world :present open) (seq open) cells))]
    (if-not spot
      (log/append world {:type :incident/fizzled :incident :resource-drop})
      (let [[item sizes s1] (cargo/roll s0 (defs/incident :resource-drop))
            stacks (map vector (cells-around world s1 cells spot) sizes)
            total  (reduce + (map second stacks))
            world' (reduce (fn [w [cell n]] (land-stack w item cell n)) world stacks)]
        (-> world'
            (letters/post {:def     :resource-drop
                           :subject (str total " " (str/lower-case (defs/thing-label item)))
                           :targets (range (:next-entity-id world) (:next-entity-id world'))})
            (record/noted {:kind :pods :thing item :count total :cell spot})
            (log/append {:type :incident/resource-drop :material item :count total :at spot}))))))

(defn- linger
  "Incident `id` begins and goes on until a seeded tick, as an entry of :active-incidents, with the
   letter of its name, or its :mildly one if it is not that bad. The `size` says how long and how hard,
   now, so whatever is settled later does not change it."
  [world id size]
  (let [clock           (long (:clock world 0))
        {[least longest] :lasts :keys [warmer mildly]} (defs/incident id)
        [n _]           (rng/next-int (seed-for world fire-salt)
                                      (inc (- (long longest) (long least))))
        hard            (danger/by-size id :hard size)
        until           (+ clock (long (* (danger/by-size id :lasts size) (+ (long least) (long n)))))
        letter          (if (and mildly (< hard (double (:below mildly)))) (:letter mildly) id)]
    (-> world
        (record/begin {:kind id})
        (update :active-incidents (fnil conj []) {:def id :since clock :until until :hard hard})
        (letters/post (cond-> {:def letter}
                        warmer (assoc :params {:worst (str "{" (/ (Math/round (* 10.0 (weather/worst (* hard (double warmer))))) 10.0) "°}")})))
        (log/append {:type :incident/lingers :incident id :until until}))))

(plug/add-all! :incident
  [{:id :wanderer-joins :happen fire-wanderer      :room? #(seq (entry-cells %))}
   {:id :resource-drop  :happen fire-resource-drop :room? #(seq (drop-cells %))}
   {:id :cold-snap      :happen #(linger %1 :cold-snap %2)}
   {:id :heat-wave      :happen #(linger %1 :heat-wave %2)}])

(defn- happen
  "The incident of the event happens, a danger in the size it has here and now."
  [world {:keys [incident times]}]
  (if-let [{:keys [happen]} (plug/entry :incident incident)]
    (happen world (danger/size world incident (or times 1.0)))
    (log/append world {:type :incident/unknown :incident incident})))

(plug/add! :event {:id :incidents :on :incident :hear happen})

;; ---------------------------------------------------------------------------
;; The band system.
;; ---------------------------------------------------------------------------

(defn- end-incidents
  "Drop the :active-incidents that have run their time, each with a letter if its def has
   an :end-letter. (Readers check :until themselves.)"
  [world]
  (let [clock  (long (:clock world 0))
        active (:active-incidents world)
        over?  (fn [{:keys [until]}] (<= (long until) clock))]
    (if (some over? active)
      (reduce (fn [w {:keys [def]}]
                (let [letter (:end-letter (defs/incident def))]
                  (cond-> w
                    letter                (letters/post {:def letter})
                    (not (active? w def)) (record/over [def]))))
              (assoc world :active-incidents (filterv (complement over?) active))
              (filter over? active))
      world)))

(defn- forget-what-is-over
  "`world` without the incidents that ran their time while nobody was there to see. They are not told of."
  [world _missed]
  (let [over? (fn [{:keys [until]}] (<= (long until) (long (:clock world 0))))
        gone  (filter over? (:active-incidents world))]
    (reduce (fn [w {:keys [def]}] (cond-> w (not (active? w def)) (record/over [def])))
            (cond-> world (seq gone) (update :active-incidents #(filterv (complement over?) %)))
            gone)))

(plug/add! :catch-up {:id :incidents :order 30 :run forget-what-is-over})

(defn- begin
  "Incident `id` comes now, a danger at so many `times` its size: it is heard on the next process-events
   pass, and remembered."
  [world id times]
  (-> world
      (events/enqueue (events/event :incident {:incident id :times times}))
      (assoc-in [:storyteller :fired id] (long (:clock world 0)))))

(defn- note-recent
  "Remember incident `id` as the last one that was drawn, which makes it unlikely to be drawn
   again."
  [world id]
  (update-in world [:storyteller :recent] #(vec (take (count repeat-factors) (cons id %)))))

(defn- own-beats
  "The incidents with a rate of their own that come at this check."
  [world]
  (when (teller world)
    (filterv #(and (own-due? world %) (possible? world %)) (sort (defs/ids :incident)))))

(defn storyteller-system
  "Normal-band, self-throttled to every check-interval ticks (the roof-collapse
   pattern; ignores the due list, it is world-scope). Clears away what has run out, then
   lets an incident from the common draw begin for each clock that has a beat, and with it whatever
   comes by a rate of its own. In a game with several maps the last two are only for the home map."
  [world _due]
  (if (zero? (mod (long (:clock world 0)) (long check-interval)))
    (let [w (end-incidents world)
          w (reduce leave-to-die (letters/lapse w) (letters/overdue w))]
      (if (maps/home? w)
        (reduce #(begin %1 %2 1.0)
                (reduce (fn [w beat]
                          (if-let [id (pick-incident w beat)]
                            (-> w (begin id (:times beat)) (note-recent id))
                            w))
                        w (beats w))
                (own-beats w))
        w))
    world))

;; ---------------------------------------------------------------------------
;; Somebody else takes over.
;; ---------------------------------------------------------------------------

(defn- headcount
  "How many of us there are, in words for a letter."
  [world]
  (let [n (count (maps/colonists world))]
    (case n 0 "nobody" 1 "1 person" (str n " people"))))

(defn- introduced
  "`world` with a letter of who told the story until now, `before`, and who does from now on."
  [world before]
  (let [{:keys [label arrives]} (teller world)
        said (keep identity [(:leaves (defs/storyteller before)) arrives])]
    (letters/post world {:def     :new-storyteller
                         :subject label
                         :params  {:said (letters/fill (str/join "\n\n" said) {:people (headcount world)})
                                   :name label}})))

(defn change
  "The game goes on by `choice` (sim.terms). What has happened stays as it is: who came and when, what is
   still under way and in what size, who waits for an answer. If somebody else tells the story from now
   on, their clocks start now, and a letter says so."
  [world choice]
  (let [before (get-in world [:storyteller :def])
        world  (terms/played-by world choice)
        clock  (long (:clock world 0))]
    (if (= before (get-in world [:storyteller :def]))
      world
      (-> world
          (assoc-in [:storyteller :since] clock)
          (introduced before)
          (log/append {:type :storyteller/changed :from before :to (get-in world [:storyteller :def])})))))

(defn- remember-loss
  "One of ours has died."
  [world {:keys [faction]}]
  (cond-> world
    (nil? faction) (update-in [:storyteller :losses]
                              #(vec (take-last losses-kept (conj (vec %) (long (:clock world 0))))))))

(plug/add! :event {:id :storyteller :on :pawn-died :hear remember-loss})

;; What the clocks of sim.rhythm go by. One of somebody else says so for itself.
(defs/add-keys! [:storyteller :clocks]
  {:at nat-int? :from nat-int? :mtb pos-int? :drought pos-int? :on pos-int? :off nat-int? :apart nat-int?
   :count (s/tuple pos-int? pos-int?)})
