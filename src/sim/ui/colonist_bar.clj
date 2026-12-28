(ns sim.ui.colonist-bar
  "Our people, at the top middle: a chip for each with their face, what they are called, and how
   their mood is. Who has a trouble has ONE color and its sign, that of the worst
   (sim.alerts/trouble).

   A click chooses, and a second one right after it takes the camera there at the usual
   distance. With Shift they come to those who are chosen, or go. The chips go on in further rows; what does not fit in the upper third of the window
   is counted in a last one, which opens the table of all."
  (:require
   [sim.alerts    :as alerts]
   [sim.command   :as command]
   [sim.entity    :as entity]
   [sim.health    :as health]
   [sim.keys      :as keys]
   [sim.mood      :as mood]
   [sim.people    :as people]
   [sim.plug      :as plug]
   [sim.ui-state  :as ui]
   [sim.ui.go     :as go]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.world     :as world]))

(set! *warn-on-reflection* true)

(def ^:const ^:private chip-w 92)
(def ^:const ^:private chip-h 40)
(def ^:const ^:private gap 4)

(defn colonists "Those who have a chip." [world] (remove health/dead? (entity/colonists world)))

(def ^:private tones {:critical :bad :warn :warn})

(def ^:const ^:private double-click-ms 400)

;; {:id :ms} of the last click on a chip: nothing shows it, so it is no view state.
(defonce ^:private last-click (atom nil))

(defn double-click?
  "PURE: is a click on chip `id` at `now-ms` the second of two, after `was` {:id :ms}?"
  [was id now-ms]
  (boolean (and was (= id (:id was)) (<= 0 (- (long now-ms) (long (:ms was))) (long double-click-ms)))))

(defn- click! [id tile-size]
  (if (keys/shift?)
    (command/add-to-chosen! id)
    (let [now (System/currentTimeMillis)]
      (ui/select! id)
      (if (double-click? @last-click id now)
        (do (reset! last-click nil)
            (when-let [[wx wy] (go/jump-target @world/world id tile-size)]
              (ui/center-camera! wx wy ui/standard-zoom)))
        (reset! last-click {:id id :ms now})))))

(defn places
  "PURE: where `n` chips go: [[x y] ...], centered in the band at the top, row by row, as many as
   have room in the upper third."
  [[_ rh :as room] n]
  (let [[bx bw] (layout/top-band room)
        step    (+ (long chip-w) (long gap))
        per-row (max 1 (quot (+ (long bw) (long gap)) step))
        rows    (max 1 (quot (- (quot (long rh) 3) (long layout/edge)) (+ (long chip-h) (long gap))))
        n       (min (long n) (* per-row rows))]
    (vec (for [i (range n)
               :let [row (quot (long i) per-row)
                     in  (min per-row (- n (* row per-row)))
                     x0  (* 4 (quot (+ (long bx) (quot (- (long bw) (- (* in step) (long gap))) 2)) 4))]]
           [(+ x0 (* step (rem (long i) per-row))) (+ (long layout/edge) (* row (+ (long chip-h) (long gap))))]))))

(defn- chip [{:keys [world ui tile-size]} pawn [x y]]
  (let [x (long x) y (long y) id (:id pawn)
        {:keys [severity sign says]} (alerts/trouble world pawn)
        tone (tones severity)
        on?  (boolean (some #{id} (:chosen ui)))
        rect [x y chip-w chip-h]]
    (kit/pane [:chip id] rect
              {:frame {:line (if on? :pick :edge) :thick? on? :over? true}}
              (concat [(kit/face [(+ x 4) (+ y 4) 28 28] pawn)
                       (when tone (kit/box [(+ x 20) (+ y 20) 12 12] {:fill :sunk}))
                       (when tone (kit/sign [(+ x 20) (+ y 20) 12 12] sign tone 12))
                       (when (:drafted pawn) (kit/box [(+ x 4) (+ y 4) 12 12] {:fill :sunk}))
                       (when (:drafted pawn) (kit/sign [(+ x 4) (+ y 4) 12 12] :guard :ink 12))
                       (kit/text [(+ x 40) (+ y 4) (- (long chip-w) 44) 28] (people/first-name pawn) {:size 14 :bold? true})]
                      (kit/bar [(+ x 4) (+ y 34) (- (long chip-w) 8) 4] (mood/mood world pawn) (or tone :calm))
                      [(kit/press rect #(click! id tile-size)
                                  (when says {:tip (str (people/first-name pawn) " " says ".")}))]))))

(defn- more [n [x y]]
  (let [rect [x y chip-w chip-h]]
    (kit/pane [:chip :more] rect
              [(kit/text rect (str n " more") {:size 14 :bold? true :align :center :color :dim})
               (kit/press rect #(ui/open-pane! :people) {:tip "All of them, in a table."})])))

(defn- panes [{:keys [room world] :as frame}]
  (let [who    (vec (colonists world))
        places (places room (count who))
        room?  (= (count places) (count who))]
    (concat (map #(chip frame %1 %2) who (if room? places (butlast places)))
            (when-not room? [(more (- (count who) (dec (count places))) (peek places))]))))

(plug/add! :pane {:id :colonists :order 30 :pane panes})
