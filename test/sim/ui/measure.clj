(ns sim.ui.measure
  "Looks for what is wrong with where panes and their parts lie, without a window. Every test
   of a pane goes through `faults`, which gives one line for each thing it finds:
     - a pane that leaves the room, or covers another one that is no explanation or question
     - a part that leaves its pane, or the inside of what it is scrolled in
     - a surface, button or picture whose edges are not on whole pixels at some size
     - text on text, a button on a button
     - text cut short, but for what is in `:may-cut?`"
  (:require
   [clojure.string :as str]
   [sim.text       :as text]
   [sim.ui.kit     :as kit]
   [sim.ui.size    :as size]))

(def rooms
  "[room size] for many windows at every size that fits them, the room in units."
  (vec (for [[w h] [[800 600] [1024 768] [1280 720] [1280 800] [1440 900] [1920 1080] [2560 1440] [3840 2160]]
             size  (size/offered w h)]
         [(:room (size/measure w h 1.0 size)) size])))

(defn at-real-pixels
  "Call `f` with letters as wide as they are drawn at `percent`: each takes whole pixels, so a
   line is a little longer or shorter than it is by the table."
  [percent f]
  (let [fine (/ (double percent) 100.0)]
    (text/go-by! (into {} (for [[size bold? :as style] text/styles
                                :let [wide (into {} (for [c text/letters] [c (text/width (str c) size bold?)]))]]
                            [style #(some-> (wide %) (* fine) Math/round (/ fine))])))
    (try (f) (finally (text/go-by!)))))

(defn- within? [[ax ay aw ah] [bx by bw bh] slack]
  (let [s (double slack)]
    (and (<= (- (double bx) s) (double ax)) (<= (- (double by) s) (double ay))
         (<= (+ (double ax) (double aw)) (+ (double bx) (double bw) s))
         (<= (+ (double ay) (double ah)) (+ (double by) (double bh) s)))))

(defn- whole? [rect]
  (every? #(zero? (rem (double %) 4.0)) rect))

(defn- pairs [xs]
  (let [xs (vec xs)] (for [i (range (count xs)) j (range (inc i) (count xs))] [(xs i) (xs j)])))

(defn- name-of [p]
  (str (name (:part p)) " " (pr-str (or (:s p) (:sign p) (:graphic p) "")) " " (pr-str (:rect p))))

(defn- on-each-other [what parts]
  (for [[a b] (pairs parts)
        :let [[x y w h] (:rect a)]
        :when (kit/meet? [(inc (double x)) y (- (double w) 2) h] (:rect b))]    ; words end between units
    (str what " on " what ": " (name-of a) " and " (name-of b))))

(defn- parts-faults [parts around may-cut?]
  (let [of (group-by :part parts)]
    (concat
     (for [p parts :when (not (within? (:rect p) around 1.0))] (str "outside: " (name-of p)))
     (for [p (mapcat of [:box :press :face :scroll :paint]) :when (and (not (whole? (:rect p))) (not (:word? p)))]
       (str "no whole pixels: " (name-of p)))
     (on-each-other "text" (:text of))
     (on-each-other "press" (:press of))
     (for [{:keys [s] :as p} (:text of) :when (and (str/ends-with? s "…") (not (may-cut? s)))]
       (str "cut: " (name-of p)))
     (mapcat (fn [{[x y w _] :rect h :h inner :parts}]
               (parts-faults inner [x y (- (long w) (long kit/bar-w)) h] may-cut?))
             (:scroll of)))))

(defn faults
  "What is wrong with `panes` in `room`. opts: :may-cut? (fn [text]) for what may end in dots."
  [[rw rh] panes & [{:keys [may-cut?] :or {may-cut? (constantly false)}}]]
  (let [still (remove #(or (:modal? %) (:over? %)) panes)]
    (vec
     (concat
      (for [{:keys [id rect]} panes :when (not (within? rect [0 0 rw rh] 0))] (str "pane " id " leaves the room: " rect))
      (for [[a b] (pairs still) :when (kit/meet? (:rect a) (:rect b))]
        (str "pane " (:id a) " covers " (:id b) ": " (:rect a) " " (:rect b)))
      (mapcat (fn [{:keys [id rect parts]}]
                (map #(str id ": " %) (parts-faults parts rect may-cut?)))
              panes)))))
