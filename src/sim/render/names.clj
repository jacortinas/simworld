(ns sim.render.names
  "Which names stand under people, and where. PURE.

   A name is the first name on a plate right under the feet, and it never moves away from its person.
   Where two would lie on each other, one of them is left out until there is room again. In this
   order they get their place:

     :chosen    whoever the player has chosen          always named, on top of all others
     :pointed   the one under the mouse                always named
     :troubled  whoever has something under Needs you
     nil        everybody else

   and among those alike whoever is named already comes first, then the lower id. One who is named
   stays until another name really touches theirs; one who is not needs `spare` units of room to
   come back. So nobody comes and goes while people stand still, and few do while they walk.

   Everything is in units of the interface (sim.ui.size), y UP."
  (:require
   [clojure.string    :as str]
   [sim.derived       :as derived]
   [sim.entity        :as entity]
   [sim.render.crowd  :as crowd]
   [sim.text          :as text])
  (:import
   (java.util ArrayList Arrays Comparator HashMap)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(def ^:const plate-h "How high a plate is." 18)
(def ^:const beside  "How much of it there is at each side of the name." 4)
(def ^:const below   "How far under the feet it begins." 2)
(def ^:const spare   "How much room one needs around the plate to come back." 8)
(def ^:const fade-ms "How long a name takes to come or to go." 200)

;; ---------------------------------------------------------------------------
;; What everybody is called.
;; ---------------------------------------------------------------------------

(defn- parts [pawn]
  (str/split (str (:name pawn "Somebody")) #" "))

(defn called
  "{id name}: the first names of `people`. Where two of the colony share one, both have the first
   letter of their family name behind it."
  [people]
  (let [split  (mapv (juxt identity parts) people)
        shared (into #{} (keep (fn [[nm n]] (when (< 1 (long n)) nm)))
                     (frequencies (for [[p [nm]] split :when (entity/ours? p)] nm)))]
    (into {} (for [[p [nm & more]] split]
               [(:id p) (if (and more (entity/ours? p) (shared nm))
                          (str nm " " (first (last more)) ".")
                          nm)]))))

(defonce ^:private kept (atom nil))

(defn- called-now
  "[names what-they-hang-on]; the same names as before if nobody came, went or changed theirs."
  [[_ was-from :as was] world]
  (let [people (mapv #(.-e ^Person %) (crowd/all (crowd/of world)))
        from   (mapv (juxt :id :name :faction) people)]
    (if (= from was-from) was [(called people) from])))

(defn of
  "`called` for everybody on the map of `world`."
  [world]
  (first (derived/of-world kept world called-now)))

;; ---------------------------------------------------------------------------
;; Who is named.
;; ---------------------------------------------------------------------------

(deftype Plate
  [who            ; whatever the caller wants to know it by
   ^long id
   ^String text
   ^double x      ; the bottom-left corner
   ^double y
   ^double w
   why])          ; :chosen, :pointed, :troubled or nil

(defn plate
  "The plate of `who`, called `text`, whose feet are at [x y]."
  ^Plate [who id text x y why]
  (let [w (+ (text/width text 14 false) (* 2.0 (double beside)))]
    (Plate. who (long id) text (- (double x) (* 0.5 w)) (- (double y) (double below) (double plate-h)) w why)))

(defn always?
  "Is this one named whatever is in the way?"
  [^Plate p]
  (let [why (.-why p)] (or (identical? :chosen why) (identical? :pointed why))))

(defn touch?
  "Is there less than `room` units between the two?"
  [^Plate a ^Plate b room]
  (let [room (double room) h (double plate-h)]
    (and (< (- (.-x a) room) (+ (.-x b) (.-w b)))
         (< (- (.-x b) room) (+ (.-x a) (.-w a)))
         (< (- (.-y a) room) (+ (.-y b) h))
         (< (- (.-y b) room) (+ (.-y a) h)))))

(defn- turn
  "When its turn comes: the smaller, the earlier."
  ^long [^Plate p named?]
  (+ (case (.-why p) :chosen 0 :pointed 2 :troubled 4 6)
     (if (named? (.-id p)) 0 1)))

(def ^:const ^:private band "So high that whatever touches a plate lies in its band or one beside it." 26.0)

(defn choose
  "Those of `plates` that are shown, in the order in which they got their place. `named?` is the set of
   the ids that were shown until now. The order of `plates` does not matter."
  [plates named?]
  (let [^objects in-turn (to-array plates)
        n      (alength in-turn)
        turns  (HashMap. (* 2 n))
        bands  (HashMap.)
        out    (ArrayList.)]
    (dotimes [i n]
      (let [p (aget in-turn i)] (.put turns p (turn p named?))))
    (Arrays/sort in-turn
                 (reify Comparator
                   (compare [_ a b]
                     (let [c (Long/compare (long (.get turns a)) (long (.get turns b)))]
                       (if (zero? c) (Long/compare (.-id ^Plate a) (.-id ^Plate b)) c)))))
    (dotimes [i n]
      (let [^Plate p (aget in-turn i)
            at    (long (Math/floor (/ (.-y p) (double band))))
            room  (if (named? (.-id p)) 0 spare)
            free? (fn [^long b]
                    (let [^ArrayList there (.get bands b)]
                      (or (nil? there)
                          (loop [j (dec (.size there))]
                            (cond (neg? j)                        true
                                  (touch? p (.get there j) room)  false
                                  :else                           (recur (dec j)))))))]
        (when (or (always? p) (and (free? at) (free? (dec at)) (free? (inc at))))
          (.add out p)
          (when-not (.get bands at) (.put bands at (ArrayList.)))
          (.add ^ArrayList (.get bands at) p))))
    (vec out)))

(def ^:const ^:private wait-ms
  "How long there has to be room for a name that was covered before it comes back. In a room where many
   walk about, a third fewer come and go for it."
  300.0)

(defn patient
  "[waits shown] `ms` later: which of `named`, the plates that `choose` gave a place, are shown now, and
   {id ms}, how long those that were covered still have to wait. `plates` are all there are, `was` the ids
   shown until now. Whoever has just come into sight is named at once."
  [waits was plates named ms]
  (let [placed (into #{} (map #(.-id ^Plate %)) named)
        always (into #{} (comp (filter always?) (map #(.-id ^Plate %))) named)
        waits  (reduce (fn [m ^Plate p]
                         (let [id (.-id p) left (get waits id)]
                           (cond
                             (not (placed id))                         (assoc! m id wait-ms)
                             (or (nil? left) (was id) (always id))     m
                             (< (double ms) (double left))             (assoc! m id (- (double left) (double ms)))
                             :else                                     m)))
                       (transient {}) plates)
        waits  (persistent! waits)]
    [waits (into #{} (remove waits) placed)]))

(defn faded
  "{id how-much}, from 0 to 1, `ms` later: the ids of `shown` come, all others go."
  [much shown ms]
  (let [step (/ (double ms) (double fade-ms))
        here (reduce (fn [m id] (assoc! m id (min 1.0 (+ step (double (get much id 0.0))))))
                     (transient {}) shown)
        here (persistent! here)]
    (reduce-kv (fn [m id v]
                 (let [v (- (double v) step)]
                   (if (or (contains? here id) (<= v 0.0)) m (assoc m id v))))
               here much)))
