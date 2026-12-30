(ns sim.pastime
  "Ways to spend free time that need no code: who goes to which building, for how long, and what comes of it. Each is an
   entry {id ...} of the category :pastime:

     {:drum/play {:says       \"Playing the drum\"                 ; what the player reads
                  :at         :drum/drum                         ; the building it is done at, by one at a time
                  :ticks      600
                  :odds       3.0                                ; beside the others, a stroll being 1.0
                  :less-after {:drum/heard 0.2}                  ; the odds for whoever still has that memory
                  :near       {:cells 8 :remember :drum/heard}   ; for all who are that near once it is over
                  :kind       :music}}                           ; what they get bored of; else each is its own

   Where a value is not enough there can be the name of a function, as my-mod.code/odds:
     :ticks, :odds  (f world pawn) -> a number
     :each-tick     (f world pawn) -> operations (sim.tick-delta), about the pawn itself and nobody else
     :then          (f world {:keys [pawn at]}) -> world, once it is over
   What this cannot do is a job written out in full, which plugs in at the same points."
  (:require
   [clojure.spec.alpha :as s]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.job         :as job]
   [sim.mood        :as mood]
   [sim.plug        :as plug]
   [sim.reservation :as reservation]
   [sim.text        :as text]
   [sim.think       :as think]
   [sim.tick-delta  :as td])
  (:import
   (clojure.lang MultiFn)))

(set! *warn-on-reflection* true)

(s/def ::says       string?)
(s/def ::at         keyword?)
(s/def ::function   qualified-symbol?)
(s/def ::ticks      (s/or :ticks pos-int? :function ::function))
(s/def ::odds       (s/or :odds (s/and number? (complement neg?)) :function ::function))
(s/def ::less-after (s/map-of keyword? (s/and number? (complement neg?))))
(s/def ::cells      pos-int?)
(s/def ::remember   keyword?)
(s/def ::near       (s/keys :req-un [::cells ::remember]))
(s/def ::kind       keyword?)
(s/def ::each-tick  ::function)
(s/def ::then       ::function)

(defs/add-category! :pastime (s/keys :req-un [::says ::at ::ticks] :opt-un [::odds ::less-after ::near ::kind ::each-tick ::then]))
(defs/add-leads! {[:pastime :at]              :thing
                  [:pastime :less-after :key] :thought
                  [:pastime :near :remember]  :thought})

(defn- look [id] (defs/entry :pastime id))

(defn- value
  "`x`, or what the function of that name says."
  [x world pawn]
  (if (symbol? x) (@(resolve x) world pawn) x))

(defn- within? [cells [x y] [px py]]
  (<= (max (abs (- (long px) (long x))) (abs (- (long py) (long y)))) (long cells)))

(defn- give
  "The job `id` for `pawn` at the first building of its kind that nobody has claimed, or nil."
  [id places world pawn ctx]
  (some (fn [{place :id :as building}]
          (when (reservation/reservable? (:claims ctx) place (:id pawn))
            (when-let [stand (think/nearest-stand world pawn ctx (think/adjacent-stand-cells world building))]
              {:type id :state :pending :priority :normal :source :auto-assigned :phase :go :path nil :path-index 0
               :place place :stand stand :left (long (value (:ticks (look id)) world pawn))})))
        @(places ctx)))

(defn- advance [id over world pawn]
  (let [{:keys [place stand phase left] :as job} (:job pawn), me (:id pawn), {:keys [each-tick]} (look id)]
    (cond
      (job/done? job)                    td/empty-delta
      (nil? (entity/entity world place)) (job/mark-state-delta pawn :failed)
      (= :go phase)                      (job/walk-delta world pawn stand (job/next-phase-delta me :there))
      (pos? (long left))                 (td/delta (into [(td/assoc-in-op me [:job :left] (dec (long left)))]
                                                         (when each-tick (value each-tick world pawn))))
      :else                              (td/cat-delta (td/delta [(td/event-op {:type over :pawn me :at stand})])
                                                       (job/mark-state-delta pawn :complete)))))

(defn- ended [id world {:keys [at] :as event}]
  (let [{:keys [near then]} (look id)
        world (if near
                (reduce (fn [w {:keys [id pos]}]
                          (cond-> w
                            (within? (:cells near) at pos) (entity/update-entity id update :thoughts mood/add-thought (:remember near))))
                        world (entity/colonists world))
                world)]
    (if then (@(resolve then) world event) world)))

(defn- odds [id world pawn]
  (let [{:keys [odds less-after] :or {odds 1.0}} (look id)]
    (or (when less-after (some #(less-after (:def %)) (:thoughts pawn)))
        (value odds world pawn))))

(defn- check! [id {:keys [at] :as entry}]
  (when-not (defs/entry :thing at)
    (throw (ex-info (str ":pastime " id " is done at " at ", and there is no such thing" "." (text/did-you-mean at (defs/ids :thing))) {})))
  (doseq [k [:ticks :odds :each-tick :then], :let [f (k entry)], :when (and (symbol? f) (nil? (try (resolve f) (catch ClassNotFoundException _))))]
    (throw (ex-info (str ":pastime " id " names the function " f " for " k ", and there is none") {}))))

(defn- plug-one! [id]
  (check! id (look id))
  (let [named  (fn [end] (keyword (namespace id) (str (name id) end)))
        places (named "-places"), over (named "-over")]
    (.addMethod ^MultiFn reservation/reserved-targets id (fn [job] [(:place job)]))
    (.addMethod ^MultiFn job/advance-delta id (partial advance id over))
    (plug/add! :think/view {:id places :view (fn [world] (let [at (:at (look id))] (filterv #(= at (:def %)) (entity/buildings world))))})
    (plug/add! :pastime    {:id id :kind (:kind (look id) id) :odds (partial odds id) :give (partial give id places)})
    (plug/add! :event      {:id over :on over :hear (partial ended id)})
    (plug/add! :doing      {:id id :says (fn [_ _ _] (:says (look id)))})))

(defn plug-in!
  "Plug in every entry of the category that is not yet, or only those whose id is `mine?`: for whoever has loaded all
   content and all code. They belong to the namespace *ns*."
  ([] (plug-in! any?))
  ([mine?]
   (doseq [id (sort (filter mine? (defs/ids :pastime))) :when (nil? (plug/entry :pastime id))]
     (plug-one! id))))
