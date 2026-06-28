(ns sim.roof-plan
  "Auto-roof planning: WHICH cells should be roofed but are not yet. The to-roof
   set a roofing pawn consumes is

     (enclosed-room cells  UNION  :roof-cells)  MINUS  :no-roof-cells  MINUS  roofed

   Auto-roofs enclosed rooms (RimWorld's default): when walls seal a room, its
   cells want a roof, so a finished house becomes indoors on its own. The manual
   :roof-cells area forces a roof beyond the enclosed set (open or pillar builds);
   the :no-roof-cells area (RimWorld's Remove-Roof) SUPPRESSES auto-roof and marks
   existing thin roof for teardown (see `removal-cells`).

   PURE. The expensive half -- enumerating enclosed-room cells -- is memoized by
   ROOMS-INDEX identity (it changes only when a building changes), mirroring how
   sim.rooms memoizes one layer down. Subtracting already-roofed cells is cheap
   (O(want)), so `pending-cells` itself recomputes freely each call. Depends on
   sim.rooms + sim.roof; NOT in the world, NOT saved.

   Deferred: subtract a :no-roof area (increment 3); intersect with roof-support
   distance so a too-large room is not fully roofed (increment 4)."
  (:require
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.rooms        :as rooms]))

(set! *warn-on-reflection* true)

;; Size-1 memo: the enclosed-room cell set keyed by rooms-index identity. A new
;; rooms index (any building change) recomputes; a roof being built does NOT (the
;; enclosed set is independent of the roof grid), so active roofing stays cheap.
(defonce ^:private enclosed-cache (atom nil))   ; {:rooms ri :cells set}

(defn enclosed-cells
  "Set of every cell that lies in an ENCLOSED room (sealed off from the map edge).
   Memoized by rooms-index identity. Empty when nothing is enclosed."
  [world]
  (let [ri (rooms/for-world world)
        c  @enclosed-cache]
    (if (and c (identical? ri (:rooms c)))
      (:cells c)
      (let [{:keys [width height]} (:grid world)
            width  (long width)
            height (long height)
            cells  (into #{}
                         (for [y (range height) x (range width)
                               :let  [rid (rooms/room-at ri x y)]
                               :when (and (>= rid 0)
                                          (:enclosed? (rooms/room ri rid)))]
                           [x y]))]
        (reset! enclosed-cache {:rooms ri :cells cells})
        cells))))

(defn pending-cells
  "Cells that WANT a roof but do not have one: the enclosed-room cells (memoized)
   plus the manual :roof-cells area, minus the :no-roof-cells area, minus any cell
   already roofed, minus any cell with no support within range (a pawn never builds
   roof that would immediately cave in, so a too-large room's center stays an open
   courtyard). The set the `give-roof` WorkGiver picks the nearest reachable,
   reservable cell from."
  [world]
  (let [no-roof (:no-roof-cells world)
        want    (into (enclosed-cells world) (:roof-cells world))]
    (into #{}
          (remove (fn [[x y :as c]]
                    (or (contains? no-roof c)
                        (roof/roofed? world x y)
                        (not (roof-support/supported? world x y)))))
          want)))

(defn removal-cells
  "Cells whose existing :thin roof the player marked for teardown: a thin-roofed
   cell inside the :no-roof-cells area. Pawns strip these back to open sky. THICK
   (mountain) roof is never removed this way (only by mining out its support), so
   it is excluded by the :thin check. The set `give-unroof` works from."
  [world]
  (let [rg (:roof-grid world)]
    (into #{}
          (filter (fn [[x y]] (= :thin (roof/roof-at rg x y))))
          (:no-roof-cells world))))

(defn wants-roof?
  "True iff cell [x y] should be roofed and is not yet (single-cell query, e.g. a
   job re-checking its target is still pending)."
  [world x y]
  (contains? (pending-cells world) [x y]))
