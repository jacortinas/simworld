(ns sim.record
  "THE RECORD: who did what to whom, where, when, and BECAUSE OF WHAT. PURE, plain saved data.

     {:next   43
      :facts  {17 {:id 17 :kind :brawl :at 161200 :who 1653 :to 1652 :because [16]}}   ; sorted by id
      :now    {[:cold-snap] 21}                 ; what is going on, by its key
      :open   {[:tended 1651 1653] 19}          ; where the next one alike is counted, by its key
      :people {1653 \"Mateo Drake\"}              ; names, for they may be gone
      :stood  {[1651 1652] {:is :friends}}      ; how people last stood to each other (sim.record.system)
      :gone   {1 {[:holder 10 10] 1653}}}       ; what roofs have lost on each map, and to whom (sim.record.hands)

   A FACT has an :id, a :kind (facts.edn), the tick :at which it was, and what there is of :who, :to
   whom (both the id of a person), the :cell and :because, the ids of the facts it came from. Any
   other key is a detail of that kind; :by is always a person too. If it was not on the first map of the
   game it says on which, :map. One that was counted has :times
   and the tick of the :last, one that went on for a while the tick :until which it did.

   THE RULES
     1. The world never lies. Only the code that knows something writes it down, and what nobody
        knows for certain is left out.
     2. A cause is older than what came of it, so every chain ends.
     3. What is small becomes a fact only when something comes of it.
     4. Many alike are one fact with a count.
     5. NO RULE OF THE GAME ASKS THE RECORD. With it and without it a seed plays the same game.
     6. Only what concerns one of ours is written.

   THREE WAYS TO WRITE, and there are no others:
     `note`   what happens once; and what is counted, if its kind says :one-for
     `begin`  what goes on from now
     `over`   and what does no longer
   and `add`, for what somebody else knows of a fact that is written already.
   Whoever finds the id of a fact that is not there any more goes on as if there were none.

   A kind of fact is content, and so is all that is said of it (sim.record.words). This requires
   nothing but sim.defs and sim.maps, so that whoever knows something can write it."
  (:require
   [clojure.spec.alpha :as s]
   [sim.defs           :as defs]
   [sim.maps           :as maps]))

(set! *warn-on-reflection* true)

(s/def ::weight  (s/and number? #(<= 0 (double %) 100)))
(s/def ::one-for (s/coll-of keyword? :kind vector? :min-count 1))

;; What is said of it, for sim.record.words.
(s/def ::line    (s/map-of #{:who :to} string?))
(s/def ::more    string?)
(s/def ::in      string?)
(s/def ::told    string?)
(s/def ::hurts?  boolean?)
(s/def ::known?  boolean?)
(s/def ::goes-on? boolean?)
(s/def ::alike-within pos-int?)
(s/def ::says    (s/map-of keyword? (s/or :one string? :one-or-several (s/tuple string? string?))))
(s/def ::died    (s/map-of keyword? string?))
(s/def ::fact    (s/keys :req-un [::weight]
                         :opt-un [::one-for ::goes-on? ::alike-within ::line ::more ::in ::hurts? ::told ::known? ::says ::died]))

(defs/add-category! :fact ::fact)
(defs/add-content! "defs/facts.edn")

(def blank "The record of a colony that has just begun."
  {:next 1 :facts (sorted-map) :now {} :open {} :people {} :stood {} :gone {}})

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(defn all "The whole record of `world`." [world] (:record world blank))

(defn by-id "The fact `id`, or nil if there is none, or none any more."
  [world id]
  (get-in (all world) [:facts id]))

(defn- of-this-map
  "`key` as it stands in :now. What goes on for nobody in particular, like a cold snap, does so on one map,
   and may on another at the same time."
  [world [_ whom :as key]]
  (if (or whom (= 1 (maps/here world))) key (conj key [:map (maps/here world)])))

(defn now
  "The id of what is going on under `key`, [kind & what its kind is :one-for], or nil."
  [world key]
  (get-in (all world) [:now (of-this-map world key)]))

(defn since
  "The tick at which `fact` was, or was for the last time."
  ^long [{:keys [at] latest :last}]
  (long (or latest at)))

(defn of
  "All facts that the person `id` is in, the oldest first."
  [world id]
  (filter #(or (= id (:who %)) (= id (:to %))) (vals (:facts (all world)))))

(defn latest
  "The id of the last fact of this `kind` that the person `id` did or suffered, their :who, or nil."
  [world kind id]
  (some (fn [[fact-id f]] (when (and (= kind (:kind f)) (= id (:who f))) fact-id))
        (rseq (:facts (all world)))))

(defn causes
  "The facts that the fact `id` came from, as far back as so many `steps`: each of its causes, and right
   after it what that one came from in its turn, as one would tell it, the latest cause first. Each
   fact once."
  [world id steps]
  (letfn [(back [id steps]
            (when (pos? (long steps))
              (mapcat #(when-let [cause (by-id world %)] (cons cause (back % (dec (long steps)))))
                      (rseq (:because (by-id world id) [])))))]
    (distinct (back id steps))))

;; ---------------------------------------------------------------------------
;; Writing
;; ---------------------------------------------------------------------------

(defn- ours?
  "Is, or was, the person `id` one of the colony?"
  [world id]
  (if-let [{:keys [kind faction]} (get-in world [:entities id])]
    (and (= :pawn kind) (nil? faction))
    (contains? (:people (all world)) id)))

(defn- concerns-us?
  "Is a fact with these people ours to write down? One with nobody in it is the colony's."
  [world {:keys [who to]}]
  (let [people (remove nil? [who to])]
    (or (empty? people) (boolean (some #(ours? world %) people)))))

(defn- known
  "`record` with the names of those in `fact`."
  [record world {:keys [who to by]}]
  (reduce (fn [r id]
            (let [name (get-in world [:entities id :name])]
              (cond-> r (and name (not (contains? (:people r) id))) (assoc-in [:people id] name))))
          record (remove nil? [who to by])))

(defn- resting-on
  "`fact` with those of its causes that there are, the oldest first."
  [{:keys [facts]} {:keys [because] :as fact}]
  (let [causes (vec (sort (distinct (filter #(contains? facts %) because))))]
    (cond-> (dissoc fact :because) (seq causes) (assoc :because causes))))

(defn- key-of
  "What a `fact` of its kind goes by: [kind & what that is :one-for]."
  [{:keys [kind] :as fact}]
  (into [kind] (map fact) (:one-for (defs/entry :fact kind))))

(defn- counted-on
  "The id of the fact on which one more under `key` is counted at `clock`, or nil: there is none, or
   the last one is too long ago, for most kinds more than a day."
  [{:keys [facts open]} [kind :as key] clock]
  (let [id (get open key)]
    (when-let [old (get facts id)]
      (when (<= (- (long clock) (since old)) (long (:alike-within (defs/entry :fact kind) (defs/rule :alike-within))))
        id))))

(defn note
  "[world id]: `world` with `fact` written down, a map of its :kind and what else there is to it, and
   the id it has. If its kind says :one-for, those alike in these keys and in their causes are one
   fact that is counted. It is [world nil] if none of ours is in it."
  [world {:keys [kind] :as fact}]
  (if-not (concerns-us? world fact)
    [world nil]
    (let [clock  (:clock world 0)
          record (known (all world) world fact)
          fact   (resting-on record fact)
          {:keys [one-for goes-on?]} (defs/entry :fact kind)
          key    (when (and one-for (not goes-on?))
                   (into (key-of fact) (when-let [causes (:because fact)] [causes])))
          old    (when key (counted-on record key clock))
          id     (or old (:next record))]
      [(assoc world :record
              (if old
                (update-in record [:facts id] #(assoc % :times (inc (long (:times % 1))) :last clock))
                (cond-> (-> (assoc record :next (inc (long id)))
                            (assoc-in [:facts id] (cond-> (assoc fact :id id :at clock)
                                                    (not= 1 (maps/here world)) (assoc :map (maps/here world)))))
                  key (assoc-in [:open key] id))))
       id])))

(defn noted
  "`world` with `fact` written down, see `note`, for whoever has no use for its id."
  [world fact]
  (first (note world fact)))

(defn add
  "`world` with these `details`, a map, added to the fact `id`."
  [world id details]
  (cond-> world (by-id world id) (update-in [:record :facts id] merge details)))

(defn over
  "What goes on under `key`, [kind & what its kind is :one-for], does so no longer."
  [world key]
  (if-let [id (now world key)]
    (cond-> (update-in world [:record :now] dissoc (of-this-map world key))
      (by-id world id) (assoc-in [:record :facts id :until] (:clock world 0)))
    world))

(defn over-for
  "Nothing goes on any more for the person `id`."
  [world id]
  (reduce (fn [w [key at]] (cond-> w (= id (:who (by-id w at))) (over key)))
          world (:now (all world))))

(defn begin
  "`fact` goes on from now, until it is `over`; `now` has its id. There is one at a time for each key: if
   it goes on already and comes from the same, nothing changes, and if it comes from something else,
   the old one ends here."
  [world fact]
  (let [key   (key-of fact)
        going (now world key)
        from  #(:because (resting-on (all world) %))]
    (if (and going (= (from fact) (from (by-id world going))))
      world
      (let [[world id] (note (over world key) fact)]
        (cond-> world id (assoc-in [:record :now (of-this-map world key)] id))))))

;; ---------------------------------------------------------------------------
;; How much is kept
;; ---------------------------------------------------------------------------

(defn weight
  "How much of a life `fact` is: what its kind weighs, and a little more for every time."
  ^double [{:keys [kind times]}]
  (+ (double (:weight (defs/entry :fact kind) 0)) (min 10.0 (Math/log (double (or times 1))))))

(defn- heaviest
  "The ids of the `n` facts among `facts` that weigh most, the newest of those that weigh the same."
  [n facts]
  (map :id (take n (sort-by (juxt #(- (weight %)) #(- (long (:id %)))) facts))))

(defn- pointed-at
  "The facts that somebody outside of the record still asks for: letters that are not put away,
   wounds that are not healed, and what weighs on somebody, on any map."
  [world]
  (concat (keep :fact (:letters world))
          (mapcat #(keep :from (concat (:health %) (:thoughts %))) (mapcat (comp vals :entities) (maps/all world)))))

(defn- with-causes
  "The set of `ids` and of all that these facts rest on."
  [facts ids]
  (loop [[id & more :as left] (seq ids), kept #{}]
    (cond (empty? left)  kept
          (kept id)      (recur more kept)
          :else          (recur (into more (:because (get facts id))) (conj kept id)))))

(defn tidied
  "`world` without what weighs least. Each person's heaviest facts stay, as many of the colony's own,
   what goes on, what somebody still asks for, and all that these rest on. What nothing can be
   counted on any more is forgotten too."
  [world]
  (let [{:keys [facts now open] :as record} (all world)
        clock    (long (:clock world 0))
        theirs   (reduce (fn [by {:keys [who to] :as f}]
                           (reduce #(update %1 %2 (fnil conj []) f) by (distinct [(or who to) (or to who)])))
                         {} (vals facts))
        each     (long (defs/rule :facts-each))
        crowded? (some (fn [[id fs]] (< (if id each (long (defs/rule :facts-of-the-colony))) (count fs))) theirs)
        keep?    (if crowded?
                   (with-causes facts
                     (concat (vals now) (pointed-at world)
                             (mapcat (fn [[id fs]] (heaviest (if id each (long (defs/rule :facts-of-the-colony))) fs)) theirs)))
                   (constantly true))
        facts    (if crowded? (into (sorted-map) (filter (comp keep? key)) facts) facts)]
    (assoc world :record
           (assoc record
                  :facts facts
                  :open  (into {} (filter (fn [[key id]] (= id (counted-on {:facts facts :open open} key clock)))) open)))))
