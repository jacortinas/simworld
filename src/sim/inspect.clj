(ns sim.inspect
  "PURE tile-inspection logic — no GL, no atoms. Turns (world, [x y]) into the
   concept-line strings sim.ui.cell-note shows, and into the sorted list of
   selectable entities the cursor can cycle through.

   Mirrors the debug-layer discipline: this is the headless-tested core; the
   GL renderers (sim.ui.cell-note, sim.render.layers.selection) are dumb
   views over it. Bounds-checks here so callers (sim.input) can hand us raw,
   possibly off-map coords without taking a sim.tile dependency."
  (:require
   [clojure.string :as str]
   [sim.calendar :as calendar]
   [sim.damage :as damage]
   [sim.defs   :as defs]
   [sim.flora  :as flora]
   [sim.letters :as letters]
   [sim.light  :as light]
   [sim.mood   :as mood]
   [sim.movement :as movement]
   [sim.fog    :as fog]
   [sim.gloom  :as gloom]
   [sim.plug   :as plug]
   [sim.roof   :as roof]
   [sim.rooms  :as rooms]
   [sim.render.body :as body]
   [sim.tile   :as tile]
   [sim.zone   :as zone]
   [sim.entity :as entity]))

(set! *warn-on-reflection* true)

;; Things worth selecting/labelling. Base terrain is NEVER here. Future kinds
;; (:animal :monster) append for free: describe-tile/selectable-at pick them up.
;; :building is selectable so a wall/door can be inspected and selected.
(def selectable-kinds #{:pawn :item :tree :building})

;; Char cap per concept line. Default font isn't monospace, so this is a rough
;; visual cap, not pixel-accurate — tune live in the REPL. A cut line is padded
;; out to exactly this length by the trailing "..." (so the cap is the cut).
(def ^:const max-line-len 28)

(defn selectable-at
  "What a click takes, in the order repeated clicks go through it: first the people whose
   drawn BODY is at `point`, or within `slack` tiles of it, the nearest first
   (sim.render.body/under); then what else is on tile [x y], by :id. A building is on every
   cell of its footprint. Carried items (:pos nil) are on none. What nobody can see for the
   dark is not to be had (sim.gloom).
   `point` is [x y] in tiles with fractions; without one it is the middle of the tile."
  ([world [x y :as tile]]
   (selectable-at world tile [(+ 0.5 (double x)) (+ 0.5 (double y))] 0.0))
  ([world tile point slack]
   (concat (remove #(gloom/out-of-sight? world %) (body/under world point slack))
           (->> (entity/all-entities world)
                (filter (fn [e]
                          (case (:kind e)
                            :pawn     false
                            :building (entity/building-covers? e tile)
                            (and (selectable-kinds (:kind e)) (= tile (:pos e))))))
                (remove #(gloom/out-of-sight? world %))
                (sort-by :id)))))

(defn asker-at
  "The letter of whoever waits for an answer and is drawn at `point`, or within `slack` tiles
   of it; nil when there is nobody."
  [world point slack]
  (when-let [{:keys [id]} (first (body/under world (letters/waiting world) point slack))]
    (letters/by-id world (- (long id)))))

(defn- truncate
  "Cap `s` at max-line-len chars; if cut, the last 3 chars become '...' so the
   result is exactly max-line-len long."
  [s]
  (if (> (count s) max-line-len)
    (str (subs s 0 (- max-line-len 3)) "...")
    s))

(defn- terrain-line
  "Concept line for the terrain of a cell: '<Type> <speed>%' when passable, else
   '<Type> (impassable)'. speed% is an ordinary colonist's, against a bare floor, with what lies
   on the ground."
  [{:keys [grid] :as world} [x y :as cell]]
  (let [terrain-key (tile/tile-at grid x y)
        ticks (double (:move-ticks (defs/thing :colonist)))
        more  (max (double (tile/path-cost terrain-key)) (movement/footing world cell))
        nm    (or (:label (tile/terrain-info terrain-key)) (str/capitalize (str/replace (name terrain-key) "-" " ")))]
    (if (tile/passable? terrain-key)
      (str nm " " (Math/round (/ (* 100.0 ticks) (+ ticks more))) "%")
      (str nm " (impassable)"))))

(defn- entity-label
  "Short label for a selectable entity."
  [ent]
  (case (:kind ent)
    :pawn (:name ent)
    :item (let [nm (defs/thing-label (:def ent (:material ent)))
                c  (long (:count ent 1))]
            (if (> c 1) (str nm " x" c) nm))   ; show the stack size
    :tree (defs/thing-label (:def ent :tree))
    :building (let [base (defs/thing-label (:def ent :building))]   ; "Stone wall" / "Research bench"
                (if (entity/blueprint? ent) (str base " (blueprint)") base))
    (str/capitalize (name (:kind ent)))))

(defn- blueprint-progress-line
  "A second concept line for a blueprint: its delivered/needed material tallies
   and construction work percent, e.g. 'stone 2/5, built 40%'. Reads :cost and
   :work-to-build from the def. Indented two spaces to read as a sub-line."
  [ent]
  (let [d         (defs/thing (:def ent))
        cost      (:cost d {})
        delivered (:delivered ent {})
        wt        (max 1 (long (:work-to-build d 1)))
        wpct      (long (Math/round (* 100.0 (/ (double (:work-done ent 0)) (double wt)))))
        mats      (->> (sort cost)
                       (map (fn [[m n]] (str (name m) " " (get delivered m 0) "/" n)))
                       (str/join ", "))]
    (str "  " (if (seq mats) (str mats ", ") "") "built " wpct "%")))

(defn- pawn-identity-lines
  "Identity sub-lines for a generated pawn, indented two spaces to read under the
   name: 'gender, age', then 'Childhood / Adulthood', then the trait labels. Each
   is skipped when its field is absent, so a bare (un-generated) pawn yields none
   and shows just its name."
  [ent]
  (let [g   (some-> (:gender ent) name)
        age (:age ent)
        cb  (some-> (defs/backstory (get-in ent [:backstory :childhood])) :title)
        ab  (some-> (defs/backstory (get-in ent [:backstory :adulthood])) :title)
        trs (->> (:traits ent) (keep #(:label (defs/trait %))) sort (str/join ", "))]
    (cond-> []
      (entity/side ent) (conj (str "  " (entity/side ent)))
      (and g age) (conj (str "  " g ", " age))
      (or cb ab)  (conj (str "  " (str/join " / " (remove nil? [cb ab]))))
      (seq trs)   (conj (str "  " trs)))))

(defn- pawn-mood-line
  "Mood sub-line for one of ours: 'Mood NN%' plus the worst that weighs on them right now
   (e.g. 'Mood 38% (Hungry)'), indented like the identity lines. Nobody tells us how a
   stranger feels."
  [world ent]
  (let [pct (long (Math/round (* 100.0 (mood/mood world ent))))
        bad (filter #(neg? (double (:offset %))) (mood/active-thoughts world ent))]
    (str "  Mood " pct "%" (when (seq bad)
                             (str " (" (:label (apply min-key :offset bad)) ")")))))

(defn- tree-info-lines
  "Sub-line(s) for a plant: its growth ('Mature' or 'Growing N%') when it carries a
   :growth, what keeps it from growing, whether it is ready to be harvested, then 'Marked:
   chop' or 'Marked: harvest'. Indented two spaces like the pawn/blueprint sub-lines; a bare
   (growth-less) tree yields none, so only real plants show the status."
  [world ent]
  (let [g (:growth ent)]
    (cond-> []
      (some? g)    (conj (str "  " (if (>= (double g) 1.0)
                                     "Mature"
                                     (str "Growing " (long (Math/round (* 100.0 (double g)))) "%"))))
      (some? g)    (into (case (flora/held-up world ent)
                           :dark ["  Too dark to grow"]
                           :cold ["  Too cold to grow"]
                           :roof ["  Grows only in the dark"]
                           :light ["  Too light to grow"]
                           nil))
      (and (= :harvest (flora/order ent)) (flora/mature? ent)) (conj "  Ready to harvest")
      (:chop? ent) (conj (str "  Marked: " (name (flora/order ent)))))))

(defn- spoil-line
  "How long `item` keeps, 'Spoils in 3 days'; nil for what never spoils."
  [world item]
  (when-let [left (some-> (:spoils-at item) (- (long (:clock world 0))) (max 0))]
    (let [n (fn [per unit]
              (let [k (max 1 (quot (long left) (long per)))]
                (str "  Spoils in " k " " unit (when (< 1 k) "s"))))]
      (if (< (long left) (long calendar/ticks-per-day))
        (n calendar/ticks-per-hour "hour")
        (n calendar/ticks-per-day "day")))))

(defn- lines-of-kind
  "Concept line(s) for one selectable entity: its label, plus sub-lines for a
   blueprint (build progress), a building to be taken down, a container (sealed or not), a
   gravestone (whose), a pawn (its generated
   identity + mood), a plant (growth + mark), a bed (its owner), or food that spoils. Most
   other entities yield one line. Takes `world`
   because a pawn's mood line is a pure read over (world, pawn)."
  [world ent]
  (let [label (truncate (entity-label ent))]
    (cond
      (and (= :building (:kind ent)) (entity/blueprint? ent))
      [label (truncate (blueprint-progress-line ent))]

      (:deconstruct? ent)
      [label "  Marked: deconstruct"]

      (entity/sealed? ent)
      [label (if (:open? ent) "  Marked: open" "  Sealed")]

      (:epitaph ent)
      [label (truncate (str "  " (:dead (:epitaph ent)))) (truncate (str "  " (:line (:epitaph ent))))]

      (= :pawn (:kind ent))
      (into [label] (map truncate) (cond-> (pawn-identity-lines ent)
                                     (entity/ours? ent) (conj (pawn-mood-line world ent))))

      (= :tree (:kind ent))
      (into [label] (map truncate) (tree-info-lines world ent))

      (:spoils-at ent)
      [label (spoil-line world ent)]

      ;; a bed belongs to whoever lay down in it
      (= :building (:kind ent))
      (into [label] (keep #(when (= (:id ent) (:own-bed %))
                             (truncate (str "  Owner: " (:name %)))))
            (entity/pawns world))

      :else [label])))

(defn- entity-lines
  "`lines-of-kind`, and how much of it is broken or burnt."
  [world ent]
  (let [gone (Math/round (* 100.0 (damage/share ent)))]
    (cond-> (lines-of-kind world ent)
      (pos? gone) (conj (str "  Damaged: " gone "%")))))

(defn describe-tile
  "Vector of concept-line strings for tile [x y]: the terrain line first (with
   an Indoors/Outdoors shelter tag, the roof if there is one, how light it is, and what the
   systems have to say about it), or that
   nobody has seen it yet, then the label line(s)
   per entity a click there would take (see selectable-at) -- a blueprint adds a progress
   sub-line -- and whoever is there and waits for an answer. nil if [x y] is off-map."
  ([world [x y :as tile]]
   (describe-tile world tile [(+ 0.5 (double x)) (+ 0.5 (double y))] 0.0))
  ([world [x y :as tile] point slack]
   (let [{:keys [width height] :as grid} (:grid world)
         zone (zone/zone-at world [x y])
         roof (some-> (:roof-grid world) (roof/roof-at x y))]
     ;; guard: off-map -> nil; also keeps tile-at from handing terrain-line a nil
     (when (tile/in-bounds? width height x y)
       (into (cond-> (cond
                       (fog/fogged? grid x y)        ["Undiscovered"]
                       (gloom/hidden? world [x y])   ["Too dark to see"]
                       :else
                       (cond-> [(truncate (terrain-line world tile))
                                ;; is it a room? What it is good for is told by the lines after
                                (if (rooms/indoors? world x y) "  Indoors" "  Outdoors")]
                         roof (conj (if (= :thick roof) "  Overhead mountain" "  Roofed"))
                         (tile/passable? (tile/tile-at grid x y)) (conj (str "  " (light/describe world tile)))
                         true (into (keep (fn [{:keys [note]}] (some->> (note world tile) (str "  ") truncate))) (plug/entries :tile-note))))
               ;; player designations on the cell, sub-lines like a chop mark
               zone (conj (str "  " (zone/label zone)
                               (when-let [note (:note (zone/kind zone))] (some->> (note world zone) (str ": ")))))
               (and (contains? (:mine-cells world) [x y]) (gloom/diggable? world x y)) (conj "  Marked: mine"))
             (concat (mapcat #(entity-lines world %) (selectable-at world tile point slack))
                     (when-let [letter (asker-at world point slack)]
                       [(truncate (:subject letter)) "  Waits for an answer"])))))))
