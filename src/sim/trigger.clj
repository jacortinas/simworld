(ns sim.trigger
  "Areas on the map that set something off: RimWorld's triggers and signal actions.

   A trigger is plain saved data in (:triggers world):
     {:script  kw                 ; what it does and when, scripts.edn
      :place   [x y w h]          ; the ruin or the vault it belongs to
      :area    [x y w h]          ; where a colonist has to be
      :targets [cell ...]         ; where its letters jump to
      :params  {kw str}           ; words of its own for its letters
      :bring   [entity ...]}      ; what is not on the map before it fires
   It fires once and is gone. WHEN is one of a few things code can look at (`fires?`,
   `gone?`); WHAT is a list of actions, each a method of `act`, so a new event on the map is
   an entry in scripts.edn, and only a new KIND of action is code.

   All of it is shown in the Hitbox view (sim.render.layers.debug-hitboxes)."
  (:require
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.fog           :as fog]
   [sim.letters       :as letters]
   [sim.log           :as log]
   [sim.mood          :as mood]
   [sim.record        :as record]
   [sim.record.hands  :as hands]
   [sim.research      :as research]
   [sim.roof          :as roof]
   [sim.roof-collapse :as roof-collapse]))

(set! *warn-on-reflection* true)

(def ^:const ^:private check-interval 30)   ; ticks between two looks at who is where

;; --- areas -----------------------------------------------------------------

(defn grow
  "Rectangle `area` with `n` cells more on every side."
  [[x y w h] n]
  (let [n (long n)]
    [(- (long x) n) (- (long y) n) (+ (long w) (* 2 n)) (+ (long h) (* 2 n))]))

(defn inside?
  "Is `cell` in rectangle `area`?"
  [[x y w h] [cx cy]]
  (and (<= (long x) (long cx)) (< (long cx) (+ (long x) (long w)))
       (<= (long y) (long cy)) (< (long cy) (+ (long y) (long h)))))

(defn middle
  "The cell in the middle of `area`."
  [[x y w h]]
  [(+ (long x) (quot (long w) 2)) (+ (long y) (quot (long h) 2))])

(defn cells
  "Every cell of `area`, row by row."
  [[x y w h]]
  (for [dy (range h) dx (range w)] [(+ (long x) (long dx)) (+ (long y) (long dy))]))

;; --- when ------------------------------------------------------------------

(defn- seen? [world {:keys [place]}]
  (let [[x y] (middle place)]
    (not (fog/fogged? (:grid world) x y))))

(defn- roofless?
  "Is there no roof left inside the walls of the place? What still lies on the walls hurts
   nobody."
  [world {:keys [place]}]
  (not-any? (fn [[x y]] (roof/roofed? world x y)) (cells (grow place -1))))

(defn- gone?
  "Is there no more point in `trigger`?"
  [world {:keys [script] :as trigger}]
  (case (:gone-when (defs/script script))
    :seen     (seen? world trigger)
    :roofless (roofless? world trigger)
    false))

(defn unsafe?
  "Is `cell` under a roof that is about to come down on whoever walks in? Nobody strolls
   there of their own accord."
  [world cell]
  (boolean (some (fn [{:keys [script area]}]
                   (and (:under-roof? (defs/script script)) (inside? area cell)))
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
                      (some ordered (cells place))))))))

(defn- entered-by
  "The colonist who sets off `trigger`: the first, by id, who is on their own feet in its
   area, or nil."
  [world {:keys [script area] :as trigger}]
  (let [{:keys [under-roof?]} (defs/script script)]
    (first (filter (fn [{:keys [pos carried-by] :as pawn}]
                     (and pos
                          (nil? carried-by)
                          (inside? area pos)
                          (or (not under-roof?)
                              (and (roof/roofed? world (first pos) (second pos))
                                   (not (careful? world trigger pawn))))))
                   (entity/colonists world)))))

;; --- what ------------------------------------------------------------------

(defmulti act
  "World after one `action` of a script. `trigger` is the one that fired, with the id of the :fact
   that this was, if it is one; `pawn-id` is whoever set it off, nil when nobody did."
  (fn [_world action _trigger _pawn-id] (:do action)))

(defmethod act :default [world action _ _]
  (log/append world {:type :trigger/unknown-action :do (:do action)}))

(defmethod act :letter [world {:keys [letter]} {:keys [targets params]} pawn-id]
  (letters/post world {:def     letter
                       :targets (concat targets (when pawn-id [pawn-id]))
                       :params  (cond-> (or params {})
                                  pawn-id (assoc :name (:name (entity/entity world pawn-id))))}))

(defmethod act :think [world {:keys [thought]} _ pawn-id]
  (entity/update-entity world pawn-id update :thoughts mood/add-thought thought))

(defmethod act :idea [world {:keys [node story]} _ pawn-id]
  (research/told world pawn-id node story))

(defmethod act :bring [world _ {:keys [bring]} _]
  (reduce entity/add-entity world bring))

(defmethod act :cave-in [world {:keys [letter]} {:keys [place fact]} _]
  (roof-collapse/cave-in (hands/took world :set-off {:fact fact})
                         (sort (filter (fn [[x y]] (roof/roofed? world x y)) (cells place)))
                         letter))

(defn- fire
  "Somebody, or nobody, has set off `trigger`: it is written down, if the script says as what, and all
   that it :does is done."
  [world {:keys [script] :as trigger} pawn-id]
  (let [{:keys [fact does]} (defs/script script)
        [world id] (if (and fact pawn-id) (record/note world (assoc fact :who pawn-id)) [world nil])]
    (reduce #(act %1 %2 (assoc trigger :fact id) pawn-id)
            (log/append world {:type :trigger/fired :script script :pawn pawn-id})
            does)))

;; --- the system ------------------------------------------------------------

(defn- look-at
  "[world' keep?] after a look at `trigger`. `people?`: is it time to see who is where?"
  [world {:keys [script] :as trigger} people?]
  (let [{:keys [fires]} (defs/script script)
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

;; What the actions here read. An action of somebody else says so for itself.
(defs/add-keys! [:script :does] {:letter keyword? :thought keyword? :node keyword? :story string?})
(defs/add-keys! [:script :fact] {:what string?})
(defs/add-leads! {[:script :does :letter] :letter, [:script :does :thought] :thought, [:script :does :node] :research})
