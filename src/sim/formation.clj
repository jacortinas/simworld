(ns sim.formation
  "Several people sent off together: a cell of their own for each, and who takes which. PURE.

   One asks for cells: the same one for all, and they gather round it, or a line of them. For each cell
   asked for there is the nearest one where somebody may stop: open and with nothing in it, known, nothing
   there that people shun, not given to another, and not where somebody drafted stands or is going. Near is
   not reachable, so from the first such cell on the search goes only where one can walk.

   Nobody is given a place in the dark that nobody has seen, or the figures of a line would show the cave.
   But whoever is sent to one such cell goes in and looks (`gather`).

   Then the nearest pair of a person and a place is made, then the next, and at last two change places
   wherever that is shorter for them both together, or a row that steps aside would turn itself round.
   RimWorld goes by the order in which they were chosen."
  (:require
   [sim.entity   :as entity]
   [sim.gloom    :as gloom]
   [sim.job      :as job]
   [sim.pathgrid :as pathgrid]
   [sim.regions  :as regions]
   [sim.tile     :as tile])
  (:import
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(def ^:const ^:private within
  "How many cells off, as the crow flies, a place may be found for a cell nobody can get to."
  8)

(defn- far
  "The square of the distance between two cells."
  ^long [[ax ay] [bx by]]
  (let [dx (- (long ax) (long bx)) dy (- (long ay) (long by))]
    (+ (* dx dx) (* dy dy))))

(def ^:private nearby
  "The steps to all cells within that distance, the nearest first."
  (let [r (long within) side (range (- r) (inc r))]
    (->> (for [dy side dx side :when (<= (far [0 0] [dx dy]) (* r r))] [(far [0 0] [dx dy]) dy dx])
         sort
         (mapv (fn [[_ dy dx]] [dx dy])))))

(defn- outward
  "The cells `open?` says one can walk through from `start`, by straight steps, those nearest to `cell`
   first. Lazy."
  [open? cell start]
  (let [entry (fn [[x y :as c]] [(far cell c) y x])]
    ((fn walk [edge seen]
       (lazy-seq
        (when-let [[_ y x :as now] (first edge)]
          (let [more (for [[dx dy] [[0 -1] [-1 0] [1 0] [0 1]]
                           :let  [c [(+ (long x) (long dx)) (+ (long y) (long dy))]]
                           :when (and (not (seen c)) (open? c))]
                       c)]
            (cons [x y] (walk (into (disj edge now) (map entry) more) (into seen more)))))))
     (sorted-set (entry start)) #{start})))

(defn bound-for
  "The cell where `pawn` will be standing: where they were sent, or where they are."
  [{:keys [job pos]}]
  (or (when-not (or (nil? job) (job/done? job)) (or (:target job) (:stand job)))
      pos))

(defn- guarded
  "The cells of all who are drafted, but for `sent`."
  [world sent]
  (let [sent (into #{} (map :id) sent)]
    (into #{} (comp (filter :drafted) (remove (comp sent :id)) (keep bound-for)) (entity/pawns world))))

(defn- places
  "A cell for each of `asked`, as far as there are any, that one of `sent` can get to and that is not `taken`.
   `into-dark?`: may the very cell that was asked for be one that nobody has seen?"
  [world sent asked taken into-dark?]
  (let [{:keys [width height]} (:grid world)
        ways    (pathgrid/for-world world)
        hidden? (gloom/hider world)
        dark?   (fn [[x y]] (hidden? (tile/idx width x y)))
        open?   (fn [[x y :as cell]]
                  (and (tile/in-bounds? width height x y)
                       (pathgrid/passable? ways x y)
                       (not (dark? cell))))
        ;; one from each part of the map is enough to know where all can get to
        from    (reduce (fn [from pos] (if (some #(regions/reachable? world % pos) from) from (conj from pos)))
                        [] (map :pos sent))
        to?     (fn [cell] (some #(regions/reachable? world % cell) from))
        stops?  (fn [cell] (and (pathgrid/standable? world cell) (not (pathgrid/shuns? world cell))))
        known   (fn [[x y :as cell]]
                  (when-let [start (->> nearby
                                        (map (fn [[dx dy]] [(+ (long x) (long dx)) (+ (long y) (long dy))]))
                                        (filter #(and (open? %) (to? %)))
                                        first)]
                    (filter stops? (outward open? cell start))))
        search  (fn [cell]
                  ;; whatever stands there: to be refused would tell the player that something does
                  (cond->> (known cell)
                    (and into-dark? (to? cell) (dark? cell)) (cons cell)))]
    (loop [asked asked, left {}, taken taken, out []]
      (if-let [cell (first asked)]
        ;; what was looked at for a cell is not looked at again when the next one asks for the same
        (let [there (drop-while taken (if (contains? left cell) (left cell) (search cell)))
              place (first there)]
          (recur (next asked) (assoc left cell there)
                 (if place (conj taken place) taken)
                 (if place (conj out place) out)))
        out))))

(defn- uncrossed
  "`places`, {id cell}, after any two have changed places who are better off for it, the squares of both
   ways added up. That sum only gets smaller, so it comes to an end."
  [world sent places]
  (let [who   (filterv (comp places :id) sent)
        n     (count who)
        from  (mapv :pos who)
        cells (object-array (map (comp places :id) who))
        can?  (fn [i cell] (regions/reachable? world (nth from i) cell))
        round (fn []
                (let [better? (volatile! false)]
                  (dotimes [i n]
                    (dotimes [j i]
                      (let [a (nth from i) b (nth from j) to-a (aget cells i) to-b (aget cells j)]
                        (when (and (< (+ (far a to-b) (far b to-a)) (+ (far a to-a) (far b to-b)))
                                   (can? i to-b) (can? j to-a))
                          (aset cells i to-b)
                          (aset cells j to-a)
                          (vreset! better? true)))))
                  @better?))]
    (while (round))
    (zipmap (map :id who) cells)))

(defn- pairs
  "{id cell}: each of `sent`, who come by id, with one of `places`, the nearest pair first. Alike, the lower id and the
   earlier place."
  [world sent places]
  (let [sent   (vec sent)
        n      (count sent)
        m      (count places)
        packed (long-array (* n m))]
    (dotimes [i n]
      (let [pos (:pos (nth sent i))]
        (dotimes [j m]
          (aset packed (+ (* i m) j)
                (bit-or (bit-shift-left (far pos (nth places j)) 32) (bit-shift-left i 16) j)))))
    (Arrays/sort packed)
    (loop [k 0, out {}, gone #{}]
      (if (or (= k (alength packed)) (= (count out) (min n m)))
        out
        (let [v     (aget packed k)
              pawn  (nth sent (bit-and (bit-shift-right v 16) 0xFFFF))
              place (nth places (bit-and v 0xFFFF))]
          (if (or (out (:id pawn)) (gone place) (not (regions/reachable? world (:pos pawn) place)))
            (recur (inc k) out gone)
            (recur (inc k) (assoc out (:id pawn) place) (conj gone place))))))))

(defn- placed [world sent asked taken into-dark?]
  (let [sent   (sort-by :id (filter :pos sent))
        taken  (into (guarded world sent) taken)
        places (places world sent (take (count sent) asked) taken into-dark?)]
    (uncrossed world sent (pairs world sent places))))

(defn spread
  "{id cell}: where each of the people `sent` goes when these cells are `asked` for, one for each of them.
   Who is not in it finds no place. `taken`: cells that are gone already."
  ([world sent asked] (spread world sent asked #{}))
  ([world sent asked taken] (placed world sent asked taken false)))

(defn gather
  "`spread` for people who are all sent to `cell`, which one of them goes to even if it is in the dark."
  ([world sent cell] (gather world sent cell #{}))
  ([world sent cell taken] (placed world sent (repeat (count sent) cell) taken true)))

(defn line
  "`n` cells evenly along the line between two points; the end, if it is only one."
  [[ax ay] [bx by] n]
  (let [n    (long n)
        from (fn [a b part] (long (Math/floor (+ (double a) (* (double part) (- (double b) (double a)))))))]
    (mapv (fn [i] (let [part (if (= 1 n) 1.0 (/ (double i) (dec n)))] [(from ax bx part) (from ay by part)]))
          (range n))))
