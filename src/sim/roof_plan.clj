(ns sim.roof-plan
  "Which cells should have a roof and have none yet. RimWorld's rules:

     (closed rooms  UNION  :roof-cells)  MINUS  :no-roof-cells  MINUS  roofed

   A finished house gets its roof by itself: a room that is closed all round, of at most 320
   cells, with at least one wall or door of ours, is covered whole, its walls and doors
   included. So a valley ringed by rock stays open, and so does a walled field. The manual
   :roof-cells area has no such limits; the :no-roof-cells area keeps cells open and has the
   thin roof that is there taken down (`removal-cells`).

   PURE. The expensive half, finding the closed rooms, is memoized by ROOMS-INDEX identity
   (a new one for any change of terrain or buildings)."
  (:require
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.rooms        :as rooms]
   [sim.tile         :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private largest-room
  "The most cells a room may have to get a roof by itself."
  320)

(def ^:private sides   [[-1 0] [1 0] [0 -1] [0 1]])
(def ^:private corners [[-1 -1] [1 -1] [-1 1] [1 1]])

(defn- beside [[x y] offsets]
  (map (fn [[dx dy]] [(+ (long x) (long dx)) (+ (long y) (long dy))]) offsets))

(defonce ^:private enclosed-cache (atom nil))   ; {:rooms ri :cells set}

(defn- find-enclosed [world rooms-index]
  (let [{:keys [width height] :as grid} (:grid world)
        small (into #{} (comp (filter #(and (:enclosed? %) (<= (long (:cell-count %)) largest-room)))
                              (map :id))
                    (vals (:rooms rooms-index)))
        cells (when (seq small)
                (group-by (fn [[x y]] (rooms/room-at rooms-index x y))
                          (for [y (range height) x (range width)
                                :when (small (rooms/room-at rooms-index x y))]
                            [x y])))]
    (reduce (fn [found cells]
              (let [border (into #{}
                                 (comp (mapcat #(beside % (concat sides corners)))
                                       (filter (fn [[x y]] (roof-support/holds? world x y))))
                                 cells)]
                (if (some (fn [[x y]] (not (tile/holds-roof? (tile/tile-at grid x y)))) border)
                  (-> found (into cells) (into border))
                  found)))
            #{}
            (vals cells))))

(defn enclosed-cells
  "Every cell that gets a roof by itself: the closed rooms of the colony and what they are
   closed with."
  [world]
  (let [ri (rooms/for-world world)
        c  @enclosed-cache]
    (if (and c (identical? ri (:rooms c)))
      (:cells c)
      (let [cells (find-enclosed world ri)]
        (reset! enclosed-cache {:rooms ri :cells cells})
        cells))))

(defn wants-roof?
  "Should there be a roof at `cell`, and is there none yet? Only where a holder is near
   enough: the middle of a hall too wide for its walls stays open."
  [world [x y :as cell]]
  (and (not (roof/roofed? world x y))
       (or (contains? (enclosed-cells world) cell) (contains? (:roof-cells world) cell))
       (not (contains? (:no-roof-cells world) cell))
       (roof-support/in-reach? world x y)))

(defn pending-cells
  "Every cell that wants a roof (`wants-roof?`)."
  [world]
  (into (into #{} (filter #(wants-roof? world %)) (enclosed-cells world))
        (filter #(wants-roof? world %))
        (:roof-cells world)))

(defn ready-cells
  "The pending cells whose roof would hold up now. Work goes outward from the walls."
  [world]
  (filterv (fn [[x y]] (roof-support/supported? world x y)) (pending-cells world)))

(defn blocked-by-trees
  "Cell -> the tree on it that has to go before the cell can be roofed."
  [world]
  (into {}
        (comp (filter #(:blocks-roof? (defs/thing (:def %)))) (map (juxt :pos identity)))
        (entity/trees world)))

(defn patch
  "What gets its roof along with `cell`: of the 3x3 around it, all that wants one and will
   be joined on. Not the cells in `blocked` (blocked-by-trees)."
  [world cell blocked]
  (let [wants?  #(and (not (contains? blocked %)) (wants-roof? world %))
        crossed (into #{cell} (filter wants?) (beside cell sides))]
    (into crossed
          (filter (fn [[x y :as corner]]
                    (and (wants? corner)
                         (or (roof-support/supported? world x y)
                             (some crossed (beside corner sides))))))
          (beside cell corners))))

(defn to-come-down?
  "Is there thin roof over `cell` that the player wants gone?"
  [world [x y :as cell]]
  (and (contains? (:no-roof-cells world) cell)
       (= :thin (roof/roof-at (:roof-grid world) x y))))

(defn removal-cells
  "Cells whose existing :thin roof the player marked for teardown: a thin-roofed
   cell inside the :no-roof-cells area. Pawns strip these back to open sky. An overhead
   mountain is never removed this way (only by mining out its support), so
   it is excluded by the :thin check. The set `give-unroof` works from."
  [world]
  (into #{} (filter #(to-come-down? world %)) (:no-roof-cells world)))

(defn removal-order
  "Which of `removal-cells` to take down first, lowest first: from the open edge inward, and
   what lies against a wall last, so that no loose piece comes down on anybody."
  ^long [world cell]
  (let [around (beside cell (concat sides corners))]
    (if (some (fn [[x y]] (roof-support/holds? world x y)) around)
      60
      (min 3 (count (filter (fn [[x y]] (roof/roofed? world x y)) around))))))
