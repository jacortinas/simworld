(ns sim.ui.layout
  "Screen-anchor convention: the reusable information hierarchy for HUD widgets.

   Two axes decide where a widget lives, so placement is a RULE, not a per-widget
   guess:
     VERTICAL   top    = global / sim-wide info & controls (always relevant)
                bottom = contextual info (driven by selection or the active tool)
     HORIZONTAL left   = passive readout (you READ it)
                right  = interactive controls (you CLICK it to ACT)

   The four standard slots that fall out of the axes:
     :top-right     alerts (what needs you NOW)               [global   + act]
     :top-left      colony-wide tabs (Work, and later more)   [global   + read]
     :bottom-left   selection / inspection detail             [context  + read]
     :bottom-right  world state + time controls               [context  + act]

   (Phase C moved the time controls out of :top-right and down into the
   bottom-right environment cluster, consolidating date/speed/conditions the way
   RimWorld does, which freed the whole top-right corner for the alert stack.
   The convention above is the code's, not an aspiration.)

   `anchor` is PURE (it takes the viewport dims explicitly) so it is headless-
   testable; a widget reads the live Gdx dims and passes them in. Coordinates
   are UI-cam space: origin bottom-left, Y-up, the same space SpriteBatch draws
   in under the UI camera. `pad` is the standard margin every anchored widget
   leaves from the screen edge.

   COLUMNS are the second half of the convention. A corner holds more than one
   widget, and before this each occupant hardcoded its neighbour's height (the
   overlay toggles knew the time row was 22px, the detail pane and the hover
   panel each kept their own copy of the HUD bar's 30px). `columns` declares the
   stacking order once; `slot` computes a widget's corner offset from it. Adding
   a widget to a corner is ONE entry here, and nobody hardcodes a neighbour
   again.")

(set! *warn-on-reflection* true)

(def ^:const pad 8)
(def ^:const gap 4)
(def ^:const pill-w
  "Width of the pills in the right column, alerts and letters: the longest name fits, after
   \"Extreme break risk: \" or before the hours left to answer."
  252)

(def ^:const hud-bar-h
  "Height of the full-width bottom status bar (sim.ui.hud). It lives HERE rather
   than in sim.ui.hud because three widgets need it to stay off the bar and only
   one of them draws it."
  30)

(defn anchor
  "Bottom-left [x y] (UI-cam, Y-up) for a `w` x `h` box placed at `corner` of a
   `vw` x `vh` viewport, inset by `pad` from the edges. `corner` is one of
   :top-left :top-right :bottom-left :bottom-right."
  [corner vw vh w h]
  (let [vw (double vw) vh (double vh) w (double w) h (double h) p (double pad)
        left   p
        right  (- vw p w)
        bottom p
        top    (- vh p h)]
    (case corner
      :top-left     [left  top]
      :top-right    [right top]
      :bottom-left  [left  bottom]
      :bottom-right [right bottom])))

(def columns
  "Ordered occupants of each screen edge, OUTERMOST FIRST (nearest the corner).
   `:h` is the occupant's stacking height; `:grow` marks a terminal occupant
   whose height varies with its content, so it contributes nothing to anything
   after it (and nothing may follow it in practice)."
  {:top-right    [{:id :overlays    :h 22}
                  {:id :minimap     :h 164}
                  {:id :alerts      :h :grow}]
   :top-left     [{:id :resources   :h :grow}]
   :bottom-left  [{:id :build       :h 22}
                  {:id :detail      :h :grow}]   ; one fixed height, but nothing stacks on it
   :bottom-right [{:id :time        :h 22}
                  {:id :environment :h 70}
                  {:id :inspect     :h :grow}]})

(def ^:private column-base
  "Extra offset pushed in from the corner BEFORE the first occupant, per corner.
   Only the bottom-right column has one: it must float above the full-width HUD
   bar. The bottom-LEFT column deliberately does not, because the build menu's
   category row is meant to sit on the bar strip."
  {:bottom-right (- hud-bar-h pad)})

(def reserved-top
  "Width kept clear at each end of the TOP edge for the corner clusters, so a
   CENTERED top widget (the colonist bar) can never sit on top of one. The
   numbers are those clusters' declared footprints plus the standard pad: the
   resource readout on the left (the Work button moved into the bottom
   main-tab bar in Wave 4), the five overlay toggles on the right. This is the
   reserved-corners half of the layout convention; the columns above handle
   widgets that share a corner, this handles a widget that shares an EDGE."
  {:left 140 :right 320})

(defn center-x
  "Pure: left x for a `w`-wide row centered on the top edge of a `vw` viewport,
   CLAMPED into the band between the reserved corners. Centered when it fits
   (the common case on a wide window), nudged aside rather than overlapping a
   corner cluster when it does not."
  ^long [vw w]
  (let [vw    (long vw) w (long w)
        left  (long (:left reserved-top))
        right (- vw (long (:right reserved-top)))
        x     (quot (- vw w) 2)]
    (max left (min x (- right w)))))

(defn top-band-width
  "Pure: usable width on the top edge between the reserved corners. What a
   centered top widget wraps against."
  ^long [vw]
  (max 1 (- (long vw) (long (:left reserved-top)) (long (:right reserved-top)))))

(defn column-offset
  "Pure: pixels from `corner` to the near edge of widget `id` in that corner's
   column, summing the heights (+ gap) of every occupant outside it, plus the
   corner's base offset. An UNREGISTERED id (or corner) returns the base only,
   so a widget that forgot to declare itself renders AT the corner rather than
   summing the whole column and vanishing off-screen."
  ^long [corner id]
  (let [entries (get columns corner [])
        base    (long (get column-base corner 0))]
    (if-not (some #(= id (:id %)) entries)
      base
      (reduce (fn [acc {eid :id h :h}]
                (if (= eid id)
                  (reduced acc)
                  (if (= :grow h) acc (+ acc (long h) (long gap)))))
              base
              entries))))

(defn slot
  "Bottom-left [x y] (UI-cam, Y-up) for a `w` x `h` widget in its declared column
   slot at `corner` of a `vw` x `vh` viewport. Same as `anchor` for the first
   occupant; later occupants are pushed inward (down from a top corner, up from
   a bottom one) past their outer neighbours."
  [corner id vw vh w h]
  (let [[x y] (anchor corner vw vh w h)
        off   (double (column-offset corner id))]
    (case corner
      (:top-left :top-right)       [x (- (double y) off)]
      (:bottom-left :bottom-right) [x (+ (double y) off)])))
