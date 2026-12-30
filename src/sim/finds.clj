(ns sim.finds
  "What is in the containers that were here before the colony, and what happens when one is
   opened (job :open, which enqueues :opened).

   A sealed container (entity/sealed?) carries it as :holds, rolled when the map was made:
     {:goods [[item-def units] ...]      ; a crate, and
      :notes place}                      ; the place whose notes are in it, worth an idea
     {:sleeper :well :seed n}            ; a casket: nobody (:empty), or somebody
                                         ; :well, badly :hurt or long :dead
   The caskets of one vault share a :group and open together, as RimWorld's do.

   RimWorld has hostile sleepers too. Ours have nobody to fight for, so they are all friends."
  (:require
   [clojure.string  :as str]
   [sim.calendar    :as calendar]
   [sim.cargo       :as cargo]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.letters     :as letters]
   [sim.first-names :as first-names]
   [sim.text :as text]
   [sim.pawngen     :as pawngen]
   [sim.plug        :as plug]
   [sim.research    :as research]
   [sim.rng         :as rng]
   [sim.storyteller :as storyteller]))

(set! *warn-on-reflection* true)

(def ^:const ^:private hurt-wait-hours 8)   ; how long somebody badly hurt waits for a yes

(defn roll-goods
  "[[item-def units] ...] for a crate with the content `spec` (places.edn), and seed'."
  [seed {:keys [rolls] :as spec}]
  (loop [goods [], seed seed, n (long rolls)]
    (if (zero? n)
      [goods seed]
      (let [[item sizes seed] (cargo/roll seed spec)]
        (recur (into goods (map #(vector item %)) sizes) seed (dec n))))))

(defn roll-sleepers
  "What `n` caskets hold, by the weights in `odds`, and seed'. At least one of them is
   somebody alive: nobody digs into a mountain for a row of empty boxes."
  [seed n odds]
  (let [kinds   (sort odds)
        alive   (filter (comp #{:well :hurt} key) kinds)
        draw    (fn [[found seed] from]
                  (let [[[kind] seed] (rng/pick-weighted seed from val)]
                    [(conj found kind) seed]))
        [found seed] (reduce draw [[] seed] (cons alive (repeat (dec (long n)) kinds)))]
    (rng/shuffle seed found)))

;; --- opening ---------------------------------------------------------------

(defn- empty-out
  "World with container `id` open, and nothing in it."
  [world id]
  (entity/update-entity world id #(-> % (dissoc :holds :open?) (assoc :opened? true))))

(defn- read-notes
  "Whoever opened the crate reads what somebody of `place` wrote: an idea for research, for
   something the colony does not know yet."
  [world {:keys [id]} place pawn-id]
  (let [seed     (rng/for-game world (:clock world 0) id)
        [node _] (rng/pick seed (research/open-questions world))]
    (if node
      (research/told world pawn-id node (:notes (:crate (defs/place place)) ""))
      world)))

(defn- goods-in
  "[[item-def units] ...] in `crate`. The save may be older than the content."
  [crate]
  (filter (comp defs/thing first) (:goods (:holds crate))))

(defn- spill
  "What was in `crate` lies where it stood."
  [world {:keys [pos] :as crate}]
  (reduce (fn [w [item n]] (entity/place w (entity/make-item item pos n) pos))
          world (goods-in crate)))

(defn- open-crate [world {:keys [id holds] :as crate} pawn-id]
  (let [{:keys [notes]} holds
        goods (goods-in crate)
        units (reduce (fn [m [item n]] (update m item (fnil + 0) n)) (sorted-map) goods)
        what  (concat (for [[item n] units] (str (str/lower-case (defs/thing-label item)) " x" n))
                      (when notes ["a bundle of notes"]))
        world (spill (empty-out world id) crate)]
    (cond-> (letters/post world {:def     :crate-opened
                                 :targets [id]
                                 :params  {:name (:name (entity/entity world pawn-id) "Somebody")
                                           :what (if (seq what) (text/in-words what) "nothing but dust")}})
      notes (read-notes crate notes pawn-id))))

(defn- beside
  "The nearest cell to casket `c` where somebody can lie or stand, that is not in `taken`."
  [world c taken]
  (let [sites (:sites (entity/ground world))]
    (or (first (remove #(or (sites %) (taken %)) (entity/outward world (:pos c))))
        (:pos c))))

(defn- badly-hurt
  "`who`, dying of the wounds they were put to sleep with. A world of its own takes the blows: the
   real one has not met them yet."
  [world who at seed]
  (let [[w {:keys [id]}] (entity/spawn world (assoc who :pos at))]
    (dissoc (entity/entity (health/hurt-until-dying w id seed) id) :id)))

(defn- wake
  "Casket `c` lets out whoever is in it. Returns [world' line], the line for the letter that
   tells of all the caskets, or nil when they were empty."
  [world {:keys [holds] :as c} at]
  (let [{:keys [sleeper seed]} holds
        [who seed] (pawngen/pawn seed at (first-names/taken world))
        clock      (long (:clock world 0))]
    (case sleeper
      :well [(storyteller/ask-to-join world who {:def :sleeper-asks :at at :targets [at]})
             (str (:name who) " sits up and blinks at the light.")]
      :hurt [(storyteller/ask-to-join
              world (badly-hurt world who at seed)
              {:def :sleeper-hurt :at at :hurt? true :targets [at]
               :expires (+ clock (* (long hurt-wait-hours) (long calendar/ticks-per-hour)))})
             (str (:name who) " is alive, but not for long.")]
      :dead [(entity/place world (health/corpse who at) at)
             (str (:name who) " has been dead for a very long time.")]
      [world nil])))

(defn- open-caskets
  "Every casket of the group that `casket` belongs to opens."
  [world {:keys [group] :as casket}]
  (let [row (if group
              (filter #(and (entity/sealed? %) (= group (:group %))) (entity/buildings world))
              [casket])
        [world lines] (reduce (fn [[w lines taken] c]
                                (let [at       (beside w c taken)
                                      [w line] (wake (empty-out w (:id c)) c at)]
                                  [w (conj lines line) (conj taken at)]))
                              [world [] #{}] row)
        empties (count (filter nil? lines))
        told    (cond-> (vec (remove nil? lines))
                  (pos? empties) (conj (if (= 1 empties) "One is empty." (str empties " are empty."))))]
    (letters/post world {:def     :caskets-opened
                         :targets [(:id casket)]
                         :params  {:what (str/join "\n" told)}})))

(defn let-out
  "`world` once the sealed `container` is open without anybody's doing: whoever slept in it wakes, and goods lie where
   it stood. Nobody is there to read notes."
  [world {:keys [id holds] :as container}]
  (if (:sleeper holds)
    (open-caskets world container)
    (spill (empty-out world id) container)))

(defn- opened
  "What happens when somebody has opened a container."
  [world {:keys [id pawn]}]
  (let [c (entity/entity world id)]
    (cond
      (not (entity/sealed? c)) world
      (:sleeper (:holds c))    (open-caskets world c)
      :else                    (open-crate world c pawn))))

(plug/add! :event {:id :containers :on :opened :hear opened})
;; Of one that is broken open nobody reads the notes.
(plug/add! :event {:id :spill :on :destroyed :hear (fn [world {:keys [thing]}] (spill world thing))})
