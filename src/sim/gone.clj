(ns sim.gone
  "PURE. What a colony has that the game no longer knows: things whose def is gone, because a mod was taken out or
   an older version had it. Nobody can say how fast such a plant grows, and the first tick that asked would stop the
   clock for good. So they go when the save is opened (sim.save), and one letter says what went.

   What was in them or with them stays:
     - goods in a container and what was brought to a building site lie where it stood; sleepers wake up
     - what one could not walk through is a plain wall now, and a door a plain door. It may have held up a roof, and
       a house must not come down on its people because a mod is missing.
     - whoever carried it, or was about to do something with it, thinks again.
     - a field on which it was to grow gets another crop that grows in such ground. If there is none, it is a field no more.
     - one of ours is a person, whatever they were made from, and stays.

   OURS: RimWorld takes such things out too, and says so in its log only."
  (:require
   [clojure.string  :as str]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.farming     :as farming]
   [sim.finds       :as finds]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.reservation :as reservation]
   [sim.text        :as text]
   [sim.tile        :as tile]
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
    (cond-> w (entity/sealed? e) (finds/let-out e))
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

(defn- still-hidden
  "`triggers` without what is gone of the things they would bring on to the map (sim.trigger)."
  [triggers]
  (mapv #(cond-> % (:bring %) (update :bring (partial filterv known?))) triggers))

(defn- lost-fields
  "The zones of `world` whose crop is gone."
  [world]
  (filterv #(and (:crop %) (nil? (defs/thing (:crop %)))) (:zones world)))

(defn- crop-instead
  "What can grow on the ground of `zone` in place of what is gone, or nil."
  [world zone]
  (let [beds (into #{} (map (fn [[x y]] (:bed (tile/terrain-info (tile/tile-at (:grid world) x y))))) (:cells zone))]
    (first (filter #(contains? beds (:bed (defs/thing %))) (farming/first-crops world)))))

(defn- sown-anew
  "`world` in which something else grows on `zone`."
  [world {:keys [id] :as zone}]
  (if-let [crop (crop-instead world zone)]
    (zone/change world id {:crop crop})
    (zone/remove-zone world id)))

(defn- of-field
  "What the letter says of `zone`."
  [world zone]
  (str "what was sown in " (str/lower-case (zone/label zone))
       (if-let [crop (crop-instead world zone)]
         (str " (now " (str/lower-case (farming/crop-name crop)) ")")
         ", and the zone with it")))

(defn cleared
  "`world`, with the map in view rid of all things whose def is gone, and a letter about it. The same if there is none."
  [world]
  (let [gone    (sort-by :id (remove known? (entity/all-entities world)))
        people  (filter person-of-ours? gone)
        things  (remove person-of-ours? gone)
        hidden  (still-hidden (:triggers world))
        fields  (lost-fields world)
        what    (cond-> (into (vec (counted things)) (map (partial of-field world)) fields)
                  (not= hidden (vec (:triggers world))) (conj "something that nobody has found yet"))]
    (as-> world w
      (reduce #(entity/update-entity %1 (:id %2) assoc :def :colonist) w people)
      (cond-> w (seq things) (hands-off (into #{} (map :id) things)))
      (reduce taken-out w things)
      (reduce sown-anew w fields)
      (cond-> w (seq what) (-> (assoc :triggers hidden)
                               (letters/post {:def :things-gone :params {:what (text/in-words what)}}))))))
