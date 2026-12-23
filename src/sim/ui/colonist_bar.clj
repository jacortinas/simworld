(ns sim.ui.colonist-bar
  "Top-center colonist bar: one chip per living colonist, tinted by mood, with a
   corner pip for the states that need acting on. RimWorld's colonist bar, and
   the fastest read in the whole UI: how many colonists are there, and is any of
   them in trouble.

   Chips first, PORTRAITS later. Everything except the face is portrait-agnostic
   (geometry, wrapping, hit-testing, tinting, click routing), and the face is one
   private fn: `draw-face!` writes initials today and blits a head-crop region
   tomorrow, with nothing else changing. That is the whole seam.

   Reads, all of them already defined elsewhere so the bar can never disagree
   with the sim: (mental/mood-band (mood/mood ...)) for the tint,
   health/downed?, mental/break-label and health/needs-tending? for the pips
   (the same predicates sim.alerts uses), health/dead? for exclusion.

   Order is entity/pawns order, i.e. ascending by id, which is stable frame to
   frame (that is why the :kinds index uses sorted sets). Wrapping, not
   scrolling: past ~12 colonists a row would run off the edge, so chip-rects
   wraps to another row. Cheap, deterministic, no state. The bar stops at the top
   third of the screen: a colony too big to fit ends in a \"+N\" chip.

   A click selects; a DOUBLE click also centers the camera on the colonist, like
   RimWorld's bar."
  (:require
   [clojure.string :as str]
   [sim.entity     :as entity]
   [sim.health     :as health]
   [sim.mental     :as mental]
   [sim.mood       :as mood]
   [sim.render.portraits :as portraits]
   [sim.screens    :as screens]
   [sim.ui-state   :as ui]
   [sim.ui.alert-stack :as alert-stack]
   [sim.ui.layout  :as layout]
   [sim.ui.panel   :as panel]
   [sim.world      :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont GlyphLayout TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:const chip-w 58)
(def ^:const chip-h 34)
(def ^:const ^:private pip 6)         ; state marker, top-right corner of a chip
(def ^:const ^:private meter-h 3)     ; mood fraction bar along the chip bottom

(defn initials
  "Display initials for a pawn name: \"Jane Doe\" -> \"JD\", \"pawn-3\" -> \"P3\",
   \"\" -> \"?\". Splits on whitespace AND hyphens so the bare spawn names the
   REPL produces still read as something, and takes the FIRST and LAST part (not
   the first two), so a middle name does not push the family name out."
  ^String [name]
  (let [parts (remove str/blank? (str/split (str name) #"[\s-]+"))]
    (if (empty? parts)
      "?"
      (->> (if (= 1 (count parts)) parts [(first parts) (last parts)])
           (map #(str/upper-case (subs % 0 1)))
           (apply str)))))

(defn- chips-per-row
  "How many chips fit side by side in the top band of a `vw`-wide viewport."
  ^long [vw]
  (max 1 (long (quot (+ (long (layout/top-band-width vw)) (long layout/gap))
                     (+ (long chip-w) (long layout/gap))))))

(defn capacity
  "Pure: the most chips the bar shows on a `vw` x `vh` viewport, namely the full
   rows that fit in the top third of the screen (always at least one)."
  ^long [vw vh]
  (* (chips-per-row vw)
     (max 1 (long (quot (- (quot (long vh) 3) (long layout/pad))
                        (+ (long chip-h) (long layout/gap)))))))

(defn visible-ids
  "Pure: the chip ids to lay out for `pawn-ids`. All of them when they fit
   `capacity`; otherwise the first capacity-1 followed by ::more, the \"+N\" chip."
  [pawn-ids capacity]
  (let [ids (vec pawn-ids)
        cap (long capacity)]
    (if (<= (count ids) cap)
      ids
      (conj (subvec ids 0 (dec cap)) ::more))))

(defn chip-rects
  "Pure: [{:pawn-id id :rect [x y w h]} ...] for `pawn-ids`, centered along the
   TOP edge of a `vw` x `vh` viewport and wrapping to further rows when a row
   would exceed the usable width. UI-cam coords (Y-up); each row is centered
   independently, and rects never overlap.

   'Usable width' is sim.ui.layout's top band, not the whole viewport: the Work
   button and the overlay toggles own the top corners, and a row centered on the
   raw viewport width sits right on top of them at 800px (which is exactly what
   the first layout snapshot showed)."
  [vw vh pawn-ids]
  (let [ids     (vec pawn-ids)
        step    (+ (long chip-w) (long layout/gap))
        per-row (chips-per-row vw)
        top     (- (long vh) (long layout/pad) (long chip-h))]
    (vec
     (map-indexed
      (fn [i id]
        (let [row     (quot (long i) per-row)
              col     (rem (long i) per-row)
              in-row  (min per-row (- (count ids) (* row per-row)))
              row-w   (- (* in-row step) (long layout/gap))
              x0      (layout/center-x vw row-w)]
          {:pawn-id id
           :rect    [(+ x0 (* col step))
                     (- top (* row (+ (long chip-h) (long layout/gap))))
                     (long chip-w) (long chip-h)]}))
      ids))))

(defn hit-id
  "Pure hit-test: the pawn id of the chip under screen click (sx,sy), or nil.
   Screen coords are libGDX touch coords (Y-DOWN), so each Y-up rect is flipped
   against `vh` first."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [pawn-id rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                pawn-id)))
          rects)))

(defn colonists
  "Living colonists, in id order. A corpse is an item, not a colonist, so the
   dead drop off the bar."
  [world]
  (remove health/dead? (entity/pawns world)))

(defn pip-color
  "Corner-pip Color for a colonist's most urgent state, or nil when nothing
   needs acting on: downed (critical), breaking (warn), untended wound (white).
   Reuses sim.alerts' predicates rather than re-detecting anything."
  ^Color [pawn]
  (cond
    (health/downed? pawn)          panel/sev-critical
    (mental/break-label pawn)      panel/sev-warn
    (health/needs-tending? pawn)   panel/label
    :else                          nil))

;; --- GL edge ---------------------------------------------------------------

(defn- draw-face!
  "The portrait seam, now FILLED: a generated head (sim.render.portraits,
   deterministic from the pawn's identity) blitted at 2x, centered. The
   initials remain as the fallback for a pawn the generator cannot face (it
   cannot happen today, but a face seam that can crash the bar is worse than
   two letters)."
  [^SpriteBatch batch ^BitmapFont font [x y w h] pawn]
  (if-let [^TextureRegion region (try (portraits/region-for pawn) (catch Exception _ nil))]
    (let [s  28.0                                  ; 14px sprite at a crisp 2x
          ix (+ (double x) (/ (- (double w) s) 2.0))
          iy (+ (double y) (/ (- (double h) s) 2.0))]
      (.setColor batch Color/WHITE)
      (.draw batch region (float ix) (float iy) (float s) (float s)))
    (let [s   (initials (:name pawn))
          cap (.getCapHeight font)
          tw  (.width (GlyphLayout. font s))]
      (.setColor font panel/label)
      (.draw font batch s
             (float (+ (double x) (/ (- (double w) tw) 2.0)))
             (float (+ (double y) (/ (+ (double h) cap) 2.0) 1.0))))))

(defn- draw-chip!
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world pawn [x y w h]]
  (let [m    (mood/mood world pawn)
        band (mental/mood-band m)]
    (panel/draw! batch pixel [x y w h] {:fill (panel/mood-fill band)})
    (draw-face! batch font [x y w h] pawn)
    ;; mood FRACTION along the bottom edge: the categorical tint says which
    ;; bucket, this says how far into it
    (.setColor batch (panel/bar-color m))
    (.draw batch pixel (float (+ (double x) 1.0)) (float (+ (double y) 1.0))
           (float (* (- (double w) 2.0) (double m))) (float meter-h))
    (when-let [c (pip-color pawn)]
      (.setColor batch c)
      (.draw batch pixel (float (- (+ (double x) (double w)) pip 1.0))
             (float (- (+ (double y) (double h)) pip 1.0))
             (float pip) (float pip)))
    (.setColor batch Color/WHITE)))

(defn- draw-more!
  "The \"+N\" chip: how many colonists did not fit."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel hidden [x y w h]]
  (let [s   (str "+" hidden)
        cap (.getCapHeight font)
        tw  (.width (GlyphLayout. font s))]
    (panel/draw! batch pixel [x y w h])
    (.setColor font panel/label)
    (.draw font batch s
           (float (+ (double x) (/ (- (double w) tw) 2.0)))
           (float (+ (double y) (/ (+ (double h) cap) 2.0))))))

(defn draw
  "Draw the colonist bar. No-op for an empty colony. `font` is the small font
   (chip initials); the caller passes whichever size it wants the faces in."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (let [pawns (vec (colonists world))]
    (when (seq pawns)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            ids   (visible-ids (map :id pawns) (capacity vw vh))
            rects (chip-rects vw vh ids)]
        (doseq [[i {:keys [pawn-id rect]}] (map-indexed vector rects)]
          (if (= ::more pawn-id)
            (draw-more! batch font pixel (- (count pawns) (long i)) rect)
            (draw-chip! batch font pixel world (nth pawns i) rect)))
        (screens/hover-cursor! (mapv :rect rects))))))

;; {:id <chip> :ms <when>} of the last chip press, or nil. Input plumbing, not
;; view state: nothing draws it. GL thread only.
(defonce ^:private last-click (atom nil))

(def ^:const ^:private double-click-ms 400)

(defn double-click?
  "Pure: does a press on chip `id` at `now-ms` complete a double click, given the
   `prev` press {:id :ms}? The same chip, soon enough."
  [prev id now-ms]
  (boolean (and prev
                (= id (:id prev))
                (<= 0 (- (long now-ms) (long (:ms prev))) double-click-ms))))

(defn click!
  "Offer screen click (sx,sy) to the bar. A hit SELECTS that colonist, which is
   all it takes to open the detail pane (the pane is selection-driven); a second
   hit in quick succession centers the camera on them (`tile-size` converts tile
   to world pixels). Returns true if consumed."
  [sx sy tile-size]
  (let [world @world/world
        ids   (mapv :id (colonists world))]
    (when (seq ids)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (chip-rects vw vh (visible-ids ids (capacity vw vh)))]
        (when-let [id (hit-id rects vh sx sy)]
          ;; the "+N" chip selects nobody but still eats the click
          (when-not (= ::more id)
            (ui/select! id)
            ;; wall-clock, so it works while paused
            (let [now (System/currentTimeMillis)]
              (if (double-click? @last-click id now)
                (do (reset! last-click nil)     ; a third press starts over
                    (when-let [[wx wy] (alert-stack/jump-target world id tile-size)]
                      (ui/center-camera! wx wy)))
                (reset! last-click {:id id :ms now}))))
          true)))))
