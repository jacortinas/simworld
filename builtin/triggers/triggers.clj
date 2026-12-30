(ns triggers.triggers
  "Areas on the map that set something off: RimWorld's triggers and signal actions.

   A trigger is plain saved data in (:triggers world):
     {:script  kw                 ; what it does and when
      :place   [x y w h]          ; the ruin or the vault it belongs to
      :area    [x y w h]          ; where a colonist has to be
      :targets [cell ...]         ; where its letters jump to
      :params  {kw str}           ; words of its own for its letters
      :bring   [entity ...]}      ; what is not on the map before it fires
   It fires once and is gone. WHEN is one of a few things code can look at (`fires?`,
   `gone?`); WHAT is a list of actions, each an entry of the point :scripted, so a new event on
   the map is a :script def, and only a new KIND of action is code.

   A SCRIPT, {:script {id {...}}} in the content of any part or mod:
     :fires       :entered  a colonist is in the area, looked for once a second
                  :seen     the middle of the place has come to light, looked for every tick
     :gone-when   it goes without firing once the middle of the place is :seen, or once no
                  roof is left anywhere over it (:roofless)
     :under-roof? only those count who stand under a roof there, and not whoever is taking
                  that roof down: they know what they are doing
     :fact        what it is for the record of whoever is in the area: a :kind of facts.edn, and
                  the details that one has
     :does        the actions, in order. Each is a map with :do and what that one needs:
       :letter    post the :letter (letters.edn); {name} is the colonist, and the place adds
                  words of its own
       :think     the colonist gets the memory :thought (thoughts.edn)
       :bring     what waited in the trigger is on the map from now on
       :cave-in   the roof over the place comes down, told in :letter if it hits anybody

   All of it is shown in the Hitbox view, F5 (triggers.areas)."
  (:require
   [clojure.spec.alpha :as s]
   [sim.area          :as area]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.fog           :as fog]
   [sim.letters       :as letters]
   [sim.log           :as log]
   [sim.mood          :as mood]
   [sim.plug          :as plug]
   [sim.record        :as record]
   [sim.record.hands  :as hands]
   [sim.roof          :as roof]
   [sim.roof-collapse :as roof-collapse]))

(set! *warn-on-reflection* true)

(def ^:const ^:private check-interval 30)   ; ticks between two looks at who is where

;; --- when ------------------------------------------------------------------

(defn- script-of [id] (defs/entry :script id))

(defn- seen? [world {:keys [place]}]
  (let [[x y] (area/middle place)]
    (not (fog/fogged? (:grid world) x y))))

(defn- roofless?
  "Is there no roof left inside the walls of the place? What still lies on the walls hurts
   nobody."
  [world {:keys [place]}]
  (not-any? (fn [[x y]] (roof/roofed? world x y)) (area/cells (area/grow place -1))))

(defn- gone?
  "Is there no more point in `trigger`?"
  [world {:keys [script] :as trigger}]
  (case (:gone-when (script-of script))
    :seen     (seen? world trigger)
    :roofless (roofless? world trigger)
    false))

(defn unsafe?
  "Is `cell` under a roof that is about to come down on whoever walks in? Nobody strolls
   there of their own accord."
  [world cell]
  (boolean (some (fn [{:keys [script area]}]
                   (and (:under-roof? (script-of script)) (area/inside? area cell)))
                 (:triggers world))))

(defn- careful?
  "Does `pawn` know better than to bring down the roof they stand under? Whoever is taking it
   down does, and so does everybody else once the player has ordered it off (No Roof), on
   their way in, out, or between two pieces of the work. Not so whoever the player sends in by
   hand, or whoever goes to a container under a part that nobody has ordered off."
  [world {:keys [place]} {:keys [pos job]}]
  (let [ordered (:no-roof-cells world)]
    (or (= :remove-roof (:type job))
        (and (not= :forced (:priority job))
             (or (contains? ordered pos)
                 (and (not= :open (:type job))
                      (seq ordered)
                      (some ordered (area/cells place))))))))

(defn- entered-by
  "The colonist who sets off `trigger`: the first, by id, who is on their own feet in its
   area, or nil."
  [world {:keys [script area] :as trigger}]
  (let [{:keys [under-roof?]} (script-of script)]
    (first (filter (fn [{:keys [pos carried-by] :as pawn}]
                     (and pos
                          (nil? carried-by)
                          (area/inside? area pos)
                          (or (not under-roof?)
                              (and (roof/roofed? world (first pos) (second pos))
                                   (not (careful? world trigger pawn))))))
                   (entity/colonists world)))))

;; --- what ------------------------------------------------------------------

(defn- post-letter [world {:keys [letter]} {:keys [targets params]} pawn-id]
  (letters/post world {:def     letter
                       :targets (concat targets (when pawn-id [pawn-id]))
                       :params  (cond-> (or params {})
                                  pawn-id (assoc :name (:name (entity/entity world pawn-id))))}))

(defn- remember [world {:keys [thought]} _ pawn-id]
  (entity/update-entity world pawn-id update :thoughts mood/add-thought thought))

(defn- bring [world _ {:keys [bring]} _]
  (reduce entity/add-entity world bring))

(defn- cave-in [world {:keys [letter]} {:keys [place fact]} _]
  (roof-collapse/cave-in (hands/took world :set-off {:fact fact})
                         (sort (filter (fn [[x y]] (roof/roofed? world x y)) (area/cells place)))
                         letter))

(defn act
  "World after one `action` of a script. `trigger` is the one that fired, with the id of the :fact
   that this was, if it is one; `pawn-id` is whoever set it off, nil when nobody did."
  [world {:keys [do] :as action} trigger pawn-id]
  (if-let [{:keys [act]} (plug/entry :scripted do)]
    (act world action trigger pawn-id)
    (log/append world {:type :trigger/unknown-action :do do})))

(defn- fire
  "Somebody, or nobody, has set off `trigger`: it is written down, if the script says as what, and all
   that it :does is done."
  [world {:keys [script] :as trigger} pawn-id]
  (let [{:keys [fact does]} (script-of script)
        [world id] (if (and fact pawn-id) (record/note world (assoc fact :who pawn-id)) [world nil])]
    (reduce #(act %1 %2 (assoc trigger :fact id) pawn-id)
            (log/append world {:type :trigger/fired :script script :pawn pawn-id})
            does)))

;; --- the system ------------------------------------------------------------

(defn- look-at
  "[world' keep?] after a look at `trigger`. `people?`: is it time to see who is where?"
  [world {:keys [script] :as trigger} people?]
  (let [{:keys [fires]} (script-of script)
        pawn (when (and people? (= :entered fires)) (entered-by world trigger))]
    (cond
      ;; before who is where: whoever breaks into a vault does not get the warning as well
      (gone? world trigger)                           [world false]
      pawn                                            [(fire world trigger (:id pawn)) false]
      (and (= :seen fires) (seen? world trigger))     [(fire world trigger nil) false]
      :else                                           [world true])))

(defn trigger-system
  "Normal band, right after the jobs, so that what somebody dug open in this tick has its
   contents before anybody can look. Who is where is looked at once a second."
  [world _due]
  (if-let [triggers (seq (:triggers world))]
    (let [people? (zero? (mod (long (:clock world 0)) (long check-interval)))
          [w kept] (reduce (fn [[w kept] t]
                             (let [[w keep?] (look-at w t people?)]
                               [w (if keep? (conj kept t) kept)]))
                           [world []] triggers)]
      (if (= (count kept) (count triggers))
        w
        (assoc w :triggers kept)))
    world))

(defn- mended
  "What waits to be brought on to the map, without what the game has lost since."
  [{:keys [triggers]}]
  (let [left (mapv #(cond-> % (:bring %) (update :bring (partial filterv (comp defs/thing :def)))) triggers)]
    (when (not= left (vec triggers))
      [left "something that nobody has found yet"])))

(plug/add! :state {:id :triggers :fresh (constantly []) :mended mended})
(plug/add! :tick/normal {:id :triggers :order 160 :run trigger-system})
(plug/add! :unsafe {:id :falling-roof :unsafe? unsafe?})

(plug/add-all! :scripted
  [{:id :letter  :act post-letter}
   {:id :think   :act remember}
   {:id :bring   :act bring}
   {:id :cave-in :act cave-in}])

;; --- its content -------------------------------------------------------------

(s/def ::do        keyword?)
(s/def ::does      (s/coll-of (s/keys :req-un [::do]) :kind vector? :min-count 1))
(s/def ::fires     #{:entered :seen})
(s/def ::gone-when #{:seen :roofless})
(s/def ::under-roof? boolean?)
(s/def ::kind      keyword?)
(s/def ::fact      (s/keys :req-un [::kind]))
(s/def ::script    (s/keys :req-un [::fires ::does] :opt-un [::gone-when ::under-roof? ::fact]))

(defs/add-category! :script ::script)
;; What the actions here read. An action of somebody else says so for itself.
(defs/add-keys! [:script :does] {:letter keyword? :thought keyword?})
(defs/add-keys! [:script :fact] {:what string?})
(defs/add-leads! {[:script :does :letter]  :letter
                  [:script :does :thought] :thought
                  [:script :does :do]      #(map :id (plug/entries :scripted))
                  [:script :fact :kind]    :fact})
