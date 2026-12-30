(ns sim.groundwork
  "Work that turns one ground into another: rock into a smooth wall or floor, and whatever else
   groundwork.edn has. The player marks cells for one kind of it, and builders see to them once
   everything else there is to build is done. It takes time and skill, and no material.

   Nothing here knows any kind by name. What becomes of a cell is said by the content (`maker`), and
   how long that takes by the ground that comes of it (:lay-work).

   (:groundwork world) is {:orders {cell kind} :done {[kind cell] work}}. The work done stays with
   the cell, whoever did it, also when the order is taken back. Which orders can be carried out is
   worked out from the world (`open-orders`), and that is what is drawn, told and done. One that no
   longer can is forgotten: the cell was dug out, built over, buried, or lost the roof it needs.

   Rock takes a mark only from its open side: some cell beside it, a corner is enough, can be walked on and
   has been seen. So no mark says anything about what is inside a mountain."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string  :as str]
   [sim.defs        :as defs]
   [sim.derived     :as derived]
   [sim.entity      :as entity]
   [sim.gloom       :as gloom]
   [sim.job         :as job]
   [sim.mood        :as mood]
   [sim.pathgrid    :as pathgrid]
   [sim.plug        :as plug]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.roof        :as roof]
   [sim.rooms       :as rooms]
   [sim.schedule    :as schedule]
   [sim.skill       :as skill]
   [sim.think       :as think]
   [sim.tick-delta  :as td]
   [sim.tile        :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Content
;; ---------------------------------------------------------------------------

(s/def ::label string?)
(s/def ::doing string?)
(s/def ::about string?)
(s/def ::in keyword?)
(s/def ::order number?)
(s/def ::icon keyword?)
(s/def ::color (s/tuple number? number? number?))
(s/def ::needs-roof? boolean?)
(s/def ::makes (s/map-of keyword? keyword?))
(s/def ::makes-any keyword?)
(s/def ::waking keyword?)
(s/def ::kind (s/and (s/keys :req-un [::label ::doing ::about ::in ::order ::icon ::color]
                             :opt-un [::needs-roof? ::makes ::makes-any ::waking])
                     #(or (:makes %) (:makes-any %))))

(defs/add-category! :groundwork ::kind)
(defs/add-content! "defs/groundwork.edn")
(defs/add-leads! {[:groundwork :icon] :graphic, [:groundwork :makes :key] :terrain, [:groundwork :makes :val] :terrain
                  [:groundwork :makes-any] :terrain, [:groundwork :waking] :thought})

(defn kind "The content of a kind of groundwork, or nil." [id] (defs/entry :groundwork id))

(defn becomes
  "What groundwork `id` makes of `terrain`, a terrain, or nil when it leaves that as it is."
  [id terrain]
  (let [{:keys [makes makes-any]} (kind id)
        {:keys [passable? soaked?]} (tile/terrain-info terrain)]
    (or (get makes terrain)
        (when (and makes-any passable? (not soaked?)
                   (not= terrain makes-any)
                   (not-any? #{terrain} (vals makes)))
          makes-any))))

;; ---------------------------------------------------------------------------
;; Where it can be done
;; ---------------------------------------------------------------------------

(defn- built-over
  "The cells of buildings that stop whoever comes, those still to be built too."
  [world]
  (into #{} (comp (filter #(:blocks-path? (defs/thing (:def %)))) (mapcat entity/footprint))
        (entity/buildings world)))

(defn maker
  "(fn [id cell]): the terrain that groundwork `id` would make of `cell` as things are, or nil when it cannot be
   done there. To be asked about many cells: what it hangs on is looked up once, here."
  [world]
  (let [{:keys [width height] :as grid} (:grid world)
        hidden? (gloom/hider world)
        seen?   (fn [[x y]] (not (hidden? (tile/idx width x y))))
        taken   (built-over world)
        open?   (fn [[x y :as cell]] (and (tile/passable? (tile/tile-at grid x y)) (seen? cell)))]
    (fn [id [x y :as cell]]
      (when (tile/in-bounds? width height x y)
        (let [terrain (tile/tile-at grid x y)]
          (when-let [made (becomes id terrain)]
            (when (and (not (contains? (:mine-cells world) cell))
                       (not (taken cell))
                       (or (not (:needs-roof? (kind id))) (roof/roofed? world x y))
                       (if (tile/passable? terrain)
                         (seen? cell)
                         (some open? (tile/neighbors-8 grid x y))))
              made)))))))

(defonce ^:private cache (atom nil))

(defn open-orders
  "The orders that can be carried out as things are, {cell [kind terrain]}, sorted by cell."
  [world]
  (let [orders (:orders (:groundwork world))]
    (if (empty? orders)
      {}
      (derived/kept cache
                    [orders (:tiles (:grid world)) (:cells (:roof-grid world)) (derived/standing world :building)
                     (:seen (:gloom world)) (:mine-cells world) (defs/content)]
                    (fn [_]
                      (let [made (maker world)]
                        (into (sorted-map)
                              (keep (fn [[cell id]] (when-let [terrain (made id cell)] [cell [id terrain]])))
                              orders)))))))

;; ---------------------------------------------------------------------------
;; Orders
;; ---------------------------------------------------------------------------

(defn mark
  "Order groundwork `id` for those of `cells` where it can be done, in place of any other."
  [world id cells]
  (let [made (maker world)]
    (update-in world [:groundwork :orders] (fnil into {}) (keep #(when (made id %) [% id])) cells)))

(defn unmark
  "Take the orders for `cells` back, those of kind `id`, or of any kind."
  ([world cells] (update-in world [:groundwork :orders] #(reduce dissoc % cells)))
  ([world id cells]
   (unmark world (filter #(= id (get-in world [:groundwork :orders %])) cells))))

(def ^:const ^:private tidy-every 60)   ; ticks

(defn- tidy
  "Normal-band system: forget the orders that can no longer be carried out, and work that was
   done on what is gone."
  [world _due]
  (let [{:keys [orders done]} (:groundwork world)]
    (if (or (not (schedule/due? (:clock world 0) tidy-every 0)) (and (empty? orders) (empty? done)))
      world
      (let [open   (open-orders world)
            stale  (remove #(contains? open %) (keys orders))
            undone (remove (fn [[id [x y]]] (becomes id (tile/tile-at (:grid world) x y))) (keys done))]
        (cond-> world
          (seq stale)  (unmark stale)
          (seq undone) (update-in [:groundwork :done] #(reduce dissoc % undone)))))))

;; ---------------------------------------------------------------------------
;; The job
;; ---------------------------------------------------------------------------

(defn groundwork
  "A job to do groundwork `id` on `cell`, standing on `stand`, beside it or on it. Reserves the cell."
  [id cell stand]
  {:type       :groundwork
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :id         id
   :cell       cell
   :stand      stand
   :phase      :go-to-ground    ; :go-to-ground | :lay
   :path       nil
   :path-index 0})

(defmethod reservation/reserved-targets :groundwork [job]
  [(:cell job)])

(defn progress
  "How much of groundwork `id` on `cell` is done, 0 to 1, when it makes `terrain` of it."
  ^double [world id cell terrain]
  (/ (double (get-in world [:groundwork :done [id cell]] 0.0))
     (double (:lay-work (tile/terrain-info terrain) 1))))

(defmethod job/advance-delta :groundwork
  [world pawn]
  (let [{:keys [id cell stand phase] :as job} (:job pawn)
        [ordered terrain] (get (open-orders world) cell)]
    (cond
      (job/done? job)      td/empty-delta
      (not= id ordered)    (job/mark-state-delta pawn :failed)

      (= :go-to-ground phase)
      (job/walk-delta world pawn stand (job/next-phase-delta (:id pawn) :lay))

      :else
      (let [speed (skill/work-speed world pawn :build)
            need  (double (:lay-work (tile/terrain-info terrain) 1))
            done  [:groundwork :done]]
        (td/cat-delta
         (job/work-xp-delta pawn :build)
         (if (< (+ (double (get-in world (conj done [id cell]) 0.0)) speed) need)
           (td/delta [(td/tally-world-op (conj done [id cell]) speed)])
           (td/cat-delta
            (td/delta [(td/set-terrain-op cell terrain)
                       (td/dissoc-world-op [:groundwork :orders] cell)
                       (td/dissoc-world-op done [id cell])])
            (job/mark-state-delta pawn :complete))))))))

(defn- stands
  "Where one can stand to work on `cell`: beside it, or on it if it is a floor."
  [world [x y :as cell]]
  (cond-> (think/adjacent-passable world cell)
    (tile/passable? (tile/tile-at (:grid world) x y)) (conj cell)))

(defonce ^:private parts-cache (atom nil))

(defn- parts
  "The open orders by the parts of the map they are worked on from, as [[a cell there, {cell order}] ...], so
   that somebody who can get to none of them knows it at once. One between two parts is in both."
  [world]
  (let [orders (open-orders world)]
    (derived/kept parts-cache [orders (pathgrid/for-world world)]
                  (fn [_]
                    (reduce (fn [found [cell order]]
                              (reduce (fn [found stand]
                                        (if-let [i (first (keep-indexed (fn [i [there _]] (when (regions/reachable? world there stand) i)) found))]
                                          (assoc-in found [i 1 cell] order)
                                          (cond-> found
                                            (regions/reachable? world stand stand) (conj [stand {cell order}]))))
                                      found (stands world cell)))
                            [] orders)))))

(defn- give-groundwork
  "The nearest cell that wants work done on it."
  [world pawn ctx]
  (->> (parts world)
       (some (fn [[there orders]] (when (regions/reachable? world (:pos pawn) there) orders)))
       (filter (fn [[cell _]] (reservation/reservable? (:claims ctx) cell (:id pawn))))
       (sort-by (fn [[cell _]] [(think/manhattan (:pos pawn) cell) cell]))
       (some (fn [[cell [id _]]]
               (when-let [stand (think/nearest-stand world pawn ctx (stands world cell))]
                 (groundwork id cell stand))))))

;; ---------------------------------------------------------------------------
;; Waking up in a room that is done
;; ---------------------------------------------------------------------------

(defn finished?
  "Is [x y] in a room, one that is indoors, with a wall made by groundwork `id`, and with no rock and nothing
   that `id` would make something of on its floor or round it?"
  [world id [x y]]
  (let [{:keys [grid]} world
        {:keys [width height tiles]} grid
        index (rooms/for-world world)
        room  (rooms/room index (rooms/room-at index x y))]
    (boolean
     (when (and room (rooms/indoors? world x y))
       (let [cells (java.util.BitSet.)]
         (rooms/each-cell index room #(.set cells (int %)))
         (let [ground (into #{} (map #(nth tiles %)) (.toArray (.stream ^java.util.BitSet (derived/round cells width height))))
               walls  (set (remove tile/passable? (vals (:makes (kind id)))))]
           (and (some walls ground)
                (not-any? #(or (tile/opaque? %) (becomes id %)) ground))))))))

(defn- remember-waking
  "Whoever has slept in a finished room remembers it."
  [world {:keys [pawn at]}]
  (if-not (some-> (entity/entity world pawn) entity/ours?)
    world
    (transduce (comp (filter #(when (:waking (kind %)) (finished? world % at))) (map (comp :waking kind)))
               (completing (fn [w thought] (entity/update-entity w pawn update :thoughts mood/add-thought thought)))
               world
               (sort (defs/ids :groundwork)))))

;; ---------------------------------------------------------------------------
;; What the player is told
;; ---------------------------------------------------------------------------

(defn- note
  "What there is to do on `cell`, and how far it is."
  [world [x y :as cell]]
  (let [part (fn [id terrain] (let [p (progress world id cell terrain)]
                                (when (pos? p) (str ", " (Math/round (* 100.0 p)) "% done"))))]
    (if-let [[id terrain] (get (open-orders world) cell)]
      (str "Marked: " (str/lower-case (:label (kind id))) (part id terrain))
      ;; begun, and the order taken back
      (some (fn [[[id at]]]
              (when (= at cell)
                (when-let [terrain (becomes id (tile/tile-at (:grid world) x y))]
                  (str (:label (kind id)) (part id terrain)))))
            (:done (:groundwork world))))))

(plug/add! :state        {:id :groundwork :fresh (constantly {:orders {} :done {}})})
(plug/add! :tick/normal  {:id :groundwork :order 165 :run tidy})
(plug/add! :event        {:id :woke-in-finished-room :on :slept :hear remember-waking})
(plug/add! :work/giver   {:id :groundwork :work {:build 75} :give give-groundwork})
(plug/add! :work/skilled {:id :groundwork :phase :lay :work :build})
(plug/add! :tile-note    {:id :groundwork :order 30 :note note})
(plug/add! :doing        {:id :groundwork :says (fn [_ _ job] (:doing (kind (:id job))))})
