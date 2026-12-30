(ns sim.gone
  "PURE. What a colony has that the game no longer knows: things whose def is gone, because a mod was taken out or
   an older version had it. Nobody can say how fast such a plant grows, and the first tick that asked would stop the
   clock for good. So they go when the save is opened (sim.save), and one letter says what went.

   What was in them or with them stays:
     - goods in a container and what was brought to a building site lie where it stood; sleepers wake up
     - what one could not walk through is a plain wall now, and a door a plain door. It may have held up a roof, and
       a house must not come down on its people because a mod is missing.
     - whoever carried it, or was about to do something with it, thinks again.
     - a zone that was for it is for something else, if its kind knows what (:mended of the point :zone), or a zone no more.
     - one of ours is a person, whatever they were made from, and stays.

   OURS: RimWorld takes such things out too, and says so in its log only."
  (:require
   [clojure.string  :as str]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.plug        :as plug]
   [sim.reservation :as reservation]
   [sim.text        :as text]
   [sim.zone        :as zone]))

(set! *warn-on-reflection* true)

(defn- known? [{:keys [def]}] (some? (defs/thing def)))

(defn- person-of-ours? [e] (and (= :pawn (:kind e)) (entity/ours? e) (nil? (:mind e))))

(defn- hands-off
  "`world` in which nobody holds one of `ids`, or is on their way to one."
  [world ids]
  (reduce (fn [w {:keys [id carrying job]}]
            (cond
              ;; not put down first: it would join a stack, or lie there under an id that nobody looks for
              (ids carrying)                                           (-> (entity/update-entity w id assoc :carrying nil)
                                                                           (job/interrupt id))
              (some ids (when job (reservation/reserved-targets job))) (job/interrupt w id)
              :else                                                    w))
          world (entity/pawns world)))

(defn- in-its-place
  "What stands from now on where the building `e` stood."
  [e]
  (let [plain (cond (:portal? e) :door (:blocks-path? e) :wall)]
    (when (and (entity/built? e) (defs/thing plain))
      (map #(entity/make-built plain %) (entity/footprint e)))))

(defn- taken-out
  "`world` without the thing `e`."
  [world {:keys [id pos delivered] :as e}]
  (as-> world w
    (events/handle w (events/event :unknown {:thing e}))
    (cond-> w (= :pawn (:kind e)) (entity/drop-carried id))
    (entity/remove-entity w id)
    (reduce entity/add-entity w (in-its-place e))
    (reduce (fn [w [item n]] (entity/place w (entity/make-item item pos n) pos))
            w (filter (fn [[item n]] (and (defs/thing item) (pos? (long n)))) delivered))))

(defn- counted
  "[\"moon rice x12\" ...] for `things`."
  [things]
  (for [[label n] (reduce (fn [m e] (update m (str/lower-case (defs/thing-label (:def e))) (fnil + 0) (:count e 1)))
                          (sorted-map) things)]
    (str label " x" n)))

(defn- other-state
  "[[key what it is now, what to say of it] ...] for what systems remember of things that are gone (:mended of the point :state)."
  [world]
  (for [{:keys [id mended]} (plug/entries :state)
        :let  [[v says] (when mended (mended world))]
        :when says]
    [id v says]))

(defn- mended
  "[`world` with all its zones for something that there is, what to say of those that were not]. Of a kind that is gone
   nobody knows any more what it was called."
  [world]
  (reduce (fn [[w said :as as-it-was] {:keys [id] :as z}]
            (let [{:keys [mended] :as kind} (zone/kind z)
                  [z' says :as better] (if kind (when mended (mended w z)) [nil ::zone])]
              (cond (nil? better) as-it-was
                    z'            [(zone/change w id z') (conj said says)]
                    :else         [(zone/remove-zone w id) (conj said says)])))
          [world []] (:zones world)))

(defn cleared
  "`world`, with the map in view rid of all things whose def is gone, and a letter about it. The same if there is none."
  [world]
  (let [gone    (sort-by :id (remove known? (entity/all-entities world)))
        people  (filter person-of-ours? gone)
        things  (remove person-of-ours? gone)
        others  (other-state world)
        [_ lost] (mended world)
        zones   (count (filter #{::zone} lost))
        what    (-> (cond-> (vec (counted things)) (pos? zones) (conj (str "zone x" zones)))
                    (into (remove #{::zone}) lost) (into (map peek) others))]
    (as-> world w
      (reduce #(entity/update-entity %1 (:id %2) assoc :def :colonist) w people)
      (cond-> w (seq things) (hands-off (into #{} (map :id) things)))
      (reduce taken-out w things)
      (first (mended w))
      (cond-> w (seq what) (-> (as-> w (reduce (fn [w [k v _]] (assoc w k v)) w others))
                               (letters/post {:def :things-gone :params {:what (text/in-words what)}}))))))
