(ns sim.ui.kit
  "The parts that every pane of the interface is made of. PURE: a pane is DATA, a list of parts
   with their places, and this file makes them. sim.ui.panel draws them, sim.ui.scene finds
   the one under the mouse, and a test measures all of them (sim.ui.kit-test), so what is
   seen, what is clicked and what is checked is one and the same thing.

   Places are [x y w h] in units (sim.ui.size), y DOWN from the top of the room. Sizes and gaps
   are multiples of 4 units, which are whole pixels at every size; what is thinner, the marks
   and lines, is put on whole pixels when it is drawn.

   THE RULES
     1. Quiet until wrong. What is fine is grey. Color means good news, a warning or danger,
        and a sign or a word always says the same.
     2. What is chosen or open is light with dark text.
     3. Say it before the click: what it costs, what is left out, and why something cannot be
        done. A button that cannot be pressed has a dashed edge and a :tip with the reason.
     4. Text does not shrink. What does not fit is scrolled, folded, or cut with three dots.
     5. No part knows how large the window is; whoever makes a pane is told (sim.ui.scene).

   THE SIMPLE PARTS, which is all that is ever drawn:
     :box     :fill :line, names of colors; :sides of the line (all); :dashed?; :out? a dark line
              around it; :over? it lights up under the mouse; :bleed? it goes on to the right edge
              of the window
     :mark    a strip of plain color, as thin as one likes
     :text    :s :size :bold? :color :align :under? ; :on-map? with a shadow, for no pane is there
     :sign    :sign :color :size
     :picture :graphic, a picture out of the game; :dim? :count
     :face    :pawn
     :press   a click there calls (:do) ; :back a right click ; :paint, see `cell`
     :explain an explanation opens there, see `flow` for what it may :say
     :scroll  :parts in a window onto something :h high
     :paint   (:draw part tools), for what is no part, such as the little map
   A color is a name, one of those in sim.ui.panel."
  (:require
   [clojure.string :as str]
   [sim.text       :as text]))

(set! *warn-on-reflection* true)

;; --- measures ---------------------------------------------------------------

(def ^:const tabs-h 32)
(def ^:const button-h 28)
(def ^:const row-h 24)
(def ^:const pad "Between the edge of a pane and what is in it." 12)
(def ^:const gap 8)
(def ^:const pane-h "Every pane at the bottom left is this high." 228)
(def ^:const tile-w 108)
(def ^:const tile-h 88)

(def ^:private line-h "The height of a line of text by its size." {14 16, 16 20, 20 24})

(defn grid
  "`n` units, made larger to the next multiple of 4."
  ^long [n]
  (* 4 (long (Math/ceil (- (/ (double n) 4.0) 1e-9)))))

(defn split
  "`total` units in `n` widths that are multiples of 4 and as equal as can be."
  [total n]
  (let [total (quot (long total) 4) n (long n)
        at    (fn [i] (* 4 (quot (* total (long i)) n)))]
    (mapv #(- (long (at (inc (long %)))) (long (at %))) (range n))))

(defn inside?
  "Is the point [px py] in the rectangle?"
  [[x y w h] [px py]]
  (let [px (double px) py (double py) x (double x) y (double y)]
    (and (<= x px) (< px (+ x (double w))) (<= y py) (< py (+ y (double h))))))

(defn meet?
  "Do two rectangles share any room?"
  [[ax ay aw ah] [bx by bw bh]]
  (let [ax (double ax) ay (double ay) bx (double bx) by (double by) e 1e-6]
    (and (< (+ ax e) (+ bx (double bw))) (< (+ bx e) (+ ax (double aw)))
         (< (+ ay e) (+ by (double bh))) (< (+ by e) (+ ay (double ah))))))

(defn moved
  "`part` somewhere else."
  [part dx dy]
  (update part :rect (fn [[x y w h]] [(+ (double x) (double dx)) (+ (double y) (double dy)) w h])))

(defn shortened
  "`s`, what the machine says of an error, no longer than a player may be asked to read."
  [s]
  (let [s (str s) most 160]
    (if (< most (count s)) (str (subs s 0 most) "...") s)))

;; --- the simple parts --------------------------------------------------------

(defn box [rect opts] (assoc opts :part :box :rect rect))
(defn mark [rect color] {:part :mark :rect rect :color color})

(defn text
  "A line of text in the middle of the height of `rect`, cut off where that ends."
  ([rect s] (text rect s nil))
  ([[_ _ w _ :as rect] s {:keys [size bold?] :or {size 16} :as opts}]
   (merge {:part :text :color :ink :align :left} opts
          {:rect rect :size size :bold? (boolean bold?) :s (text/cut (str s) w size (boolean bold?))})))

(defn sign
  "The sign called `id` in the middle of `rect`."
  ([rect id] (sign rect id :ink))
  ([rect id color] (sign rect id color 16))
  ([rect id color size] {:part :sign :rect rect :sign id :color color :size size}))

(def ^:const heap "The :count at which goods are drawn as a heap, which is easier to tell apart when small." 1000)

(defn picture [rect graphic opts] (assoc opts :part :picture :rect rect :graphic graphic))
(defn face [rect pawn] {:part :face :rect rect :pawn pawn})

(defn press
  "Where a click calls `f`. opts: :tip, what it says while the mouse is there; :back, what a
   right click calls."
  ([rect f] (press rect f nil))
  ([rect f opts] (assoc opts :part :press :rect rect :do f)))

(defn explain
  "Where the explanation `say` opens: {:title :lines [line ...]}, a line being what `flow` takes,
   or a function without arguments that makes one."
  [rect say]
  {:part :explain :rect rect :say say})

(defn scroll
  "`parts`, laid out as if there were room for them all, which is `h` units, seen through the
   window `rect`. When they fit there is nothing to scroll. The bar takes 12 units at the
   right, so lay out for that much less when `h` is more than the window has."
  [id [_ _ _ rh :as rect] h parts]
  (if (<= (long h) (long rh))
    (vec parts)
    [{:part :scroll :id id :rect rect :h (long h) :parts (vec parts)}]))

(def ^:const bar-w "What the bar of a scroll takes at its right." 12)

(defn fitted
  "What (make w) gives, {:h :parts} for so many units of width with its corner at that of `rect`,
   in `rect`: scrolled when it is too high, and then laid out for what the bar leaves."
  [id [_ _ w h :as rect] make]
  (let [{mh :h :as made} (make w)]
    (if (<= (long mh) (long h))
      (:parts made)
      (let [{:keys [h parts]} (make (- (long w) (long bar-w)))]
        (scroll id rect (grid h) parts)))))

(def bare "The :frame of a pane that shows nothing of itself." {:fill nil :line nil :out? false})

(defn pane
  "A pane: a framed surface that catches what is clicked on it."
  ([id rect parts] (pane id rect nil parts))
  ([id rect opts parts]
   (merge {:id id :rect rect
           :parts (into [(box rect (merge {:fill :panel :line :edge :out? true} (:frame opts)))]
                        (remove nil?) parts)}
          (dissoc opts :frame))))

;; --- parts made of them ------------------------------------------------------

(defn width-of
  "The units a line of text takes, whole."
  (^long [s] (width-of s 16 false))
  (^long [s size bold?] (long (Math/ceil (text/width s size bold?)))))

(defn button-w
  "How wide a button has to be."
  ([label] (button-w label nil))
  ([label sign] (grid (+ 24 (width-of label 16 true) (if sign 24 0)))))

(defn- button-look [{:keys [on? cannot? delete?]}]
  (cond cannot? [{:line :line :dashed? true} :off]
        on?     [{:fill :pick :line :pick} :onpick]
        :else   [{:fill :raise :line :line :over? true} (if delete? :bad :ink)]))

(defn button
  "A button with a :sign, a `label`, or both. opts:
     :do      what a click calls
     :on?     it is chosen, or open
     :cannot? it does nothing now; :tip says why
     :delete? it takes something away for good
     :size    of the text; :sides of its line that are drawn"
  [[x y w h :as rect] label {:keys [cannot? tip back sides size] f :do s :sign :or {size 16} :as opts}]
  (let [[look color] (button-look opts)
        x     (long x)
        label (when (seq label) (text/cut label (- (long w) (if s 32 8)) size true))
        lw    (if label (width-of label size true) 0)
        all   (+ lw (if s 16 0) (if (and s label) 8 0))
        x0    (+ x (quot (- (long w) all) 2))]
    (cond-> [(box rect (cond-> look sides (assoc :sides sides)))]
      s                      (conj (sign [x0 (+ (long y) (quot (- (long h) 16) 2)) 16 16] s color))
      label                  (conj (text [(+ x0 (if s 24 0)) y lw h] label {:bold? true :size size :color color}))
      (or tip (not cannot?)) (conj (cond-> (press rect (when-not cannot? f)) tip (assoc :tip tip) back (assoc :back back))))))

(defn choice
  "One of several, as buttons in one row that touch: `options` are {:label :sign :on? :cannot? :do
   :tip}."
  [[x y w h] options]
  (let [n (count options)]
    (first
     (reduce (fn [[parts x i] [cw option]]
               [(into parts (button [x y cw h] (:label option)
                                    (cond-> (dissoc option :label)
                                      (and (pos? (long i)) (not (:cannot? option)))
                                      (assoc :sides #{:top :right :bottom}))))
                (+ (long x) (long cw)) (inc (long i))])
             [[] x 0]
             (map vector (split w n) options)))))

(defn tab-w ^long [label] (grid (+ 24 (width-of label 16 true))))

(defn tabs
  "The strip at the top of a pane: `options` are {:label :on? :do :tip}. With :fold {:open? :do
   :tip} there is a button at its right end that makes the pane short and long again, or shuts it. Tabs that
   would not fit become narrower."
  [[x y w] options & [{:keys [fold]}]]
  (let [x      (long x) y (long y) w (long w)
        room   (- w (if fold tabs-h 0))
        wants  (mapv #(tab-w (:label %)) options)
        widths (if (<= (long (reduce + 0 wants)) room) wants (split room (count options)))]
    (into [(box [x y w tabs-h] {:fill :sunk :line :line :sides #{:bottom}})]
          (concat
           (first
            (reduce (fn [[parts x] [tw {:keys [label on? tip] f :do}]]
                      (let [rect [x y tw tabs-h]
                            lw   (min (- (long tw) 8) (width-of label 16 true))]
                        [(into parts
                               (remove nil?)
                               [(when on? (box rect {:fill :panel}))
                                (box rect {:line :line :sides (if on? #{:right} #{:right :bottom}) :over? (not on?)})
                                (when on? (mark [x y tw 3] :pick))
                                (text [(+ (long x) (quot (- (long tw) lw) 2)) y lw tabs-h] label
                                      {:bold? true :color (if on? :ink :dim)})
                                (cond-> (press rect f) tip (assoc :tip tip))])
                         (+ (long x) (long tw))]))
                    [[] x]
                    (map vector widths options)))
           (when fold
             (let [rect [(+ x (- w tabs-h)) y tabs-h tabs-h]]
               [(box rect {:line :line :sides #{:left :bottom} :over? true})
                (sign rect (if (:open? fold) :down :up) :dim)
                (press rect (:do fold) {:tip (:tip fold)})]))))))

(defn tick
  "A box to tick, with its label."
  [[x y w h] label on? f & [{:keys [tip]}]]
  (let [x (long x) b [x (+ (long y) (quot (- (long h) 16) 2)) 16 16]]
    (cond-> [(box b (if on? {:fill :pick :line :pick} {:fill :sunk :line :edge :over? true}))]
      on?  (conj (sign b :ok :onpick 12))
      true (conj (text [(+ x 24) y (- (long w) 24) h] label)
                 (cond-> (press [x y w h] f) tip (assoc :tip tip))))))

(defn row
  "A line with something at its left and a value at its right. opts: :color of the left,
   :value-color, :size, :say (the left is underlined and explains itself)."
  [[x y w h] label value & [{:keys [color value-color size say] :or {color :ink value-color :ink size 16}}]]
  (let [value (str value)
        x     (long x) w (long w)
        vw    (if (seq value) (min w (width-of value size true)) 0)
        room  (- w vw (if (pos? vw) gap 0))
        lw    (min room (width-of label size false))]
    (cond-> [(text [x y (if say lw room) h] label {:color color :size size :under? (some? say)})]
      (pos? vw) (conj (text [(+ x (- w vw)) y vw h] value {:bold? true :color value-color :size size}))
      say       (conj (explain [x y lw h] say)))))

(defn bar
  "How full something is, `value` from 0 to 1, with a :mark where it becomes serious."
  [[x y w h] value color & [threshold]]
  (let [x (double x) w (double w)
        v (-> (double value) (max 0.0) (min 1.0))]
    (cond-> [(mark [x y w h] :sunk)]
      (pos? v)  (conj (mark [x y (* w v) h] color))
      threshold (conj (mark [(+ x (* w (double threshold)) -1.0) (- (double y) 4) 2 (+ (double h) 8)] :ink)))))

(defn meter
  "A bar with its label BESIDE it, 20 units high. opts: :mark, :label-w, :value to write behind,
   :say (the label is underlined and explains itself)."
  [[x y w] label value color & [{:keys [label-w value-w say] threshold :mark written :value :or {label-w 48 value-w 32}}]]
  (let [x (long x) label-w (long label-w)
        bx (+ x label-w gap)
        bw (- (long w) label-w gap (if written (long value-w) 0))]
    (cond-> (into [(text [x y label-w 20] label (cond-> {:under? (some? say)} (= :bad color) (assoc :color :bad)))] (bar [bx (+ (long y) 6) bw 8] value color threshold))
      say     (conj (explain [x y (min label-w (width-of label)) 20] say))
      written (conj (text [(+ bx bw 4) y (- (long value-w) 4) 20] written {:bold? true :align :right :color (if (= :calm color) :ink color)})))))

(defn tile
  "Something to build or to do: its picture, its name, and what it costs, {:graphic :s} or nil.
   opts: :on? :locked? :do :tip."
  [[x y w h :as rect] graphic label costs {:keys [on? locked? tip] f :do}]
  (let [x (long x) y (long y) w (long w)
        items (if locked?
                [{:sign :lock :s "locked"}]
                costs)
        size  (fn [{:keys [s]}] (+ 20 (width-of s 14 false)))
        all   (+ (long (reduce + 0 (map size items))) (* 4 (max 0 (dec (count items)))))]
    (into (cond-> [(box rect (cond locked? {:line :line :dashed? true}
                                   on?     {:fill :raise :line :pick :thick? true}
                                   :else   {:fill :raise :line :line :over? true}))
                   (picture [(+ x (quot (- w 40) 2)) (+ y 8) 40 40] graphic {:dim? locked?})
                   (text [x (+ y 48) w 16] label {:size 14 :bold? true :align :center :color (if locked? :off :ink)})
                   (cond-> (press rect (when-not locked? f)) tip (assoc :tip tip))])
          (first
           (reduce (fn [[parts cx] {:keys [graphic s] sg :sign :as item}]
                     (let [tw (- (long (size item)) 20)]
                       [(conj parts
                              (if sg (sign [cx (+ y 66) 16 16] sg :off) (picture [cx (+ y 66) 16 16] graphic {:count heap}))
                              (text [(+ (long cx) 20) (+ y 66) tw 16] s {:size 14 :color (if locked? :off :dim)}))
                        (+ (long cx) (long (size item)) 4)]))
                   [[] (+ x (quot (- w all) 2))]
                   items)))))

(defn cell
  "A cell of a table to paint: `value` 1 (comes first) to 4, or 0 for never. A press with the left
   button calls (`change` the next value), holding it and moving on gives the same to the cells
   one passes; the right button goes the other way. A thin line at the foot shows `skill`, 0 to
   20."
  [[x y w h :as rect] value skill change & [{:keys [tip]}]]
  (let [v     (long value)
        next  (mod (inc v) 5)
        prev  (mod (+ v 4) 5)
        skill (long (or skill 0))]
    (cond-> [(box rect (cond (= 1 v)  {:fill :pick :line :pick}
                             (zero? v) {:line :line :over? true}
                             :else     {:fill :raise :line :line :over? true}))]
      (pos? v)     (conj (text rect (str v) {:bold? true :align :center
                                             :color (cond (= 1 v) :onpick (< 2 v) :dim :else :ink)}))
      (pos? skill) (conj (mark [(+ (long x) 4) (- (+ (long y) (long h)) 5) (* (- (long w) 8) (/ (min 20 skill) 20.0)) 3] :good))
      true         (conj (cond-> (press rect #(change next) {:back #(change prev) :paint {:value v :gives next :set! change}})
                           tip (assoc :tip tip))))))

(defn notice
  "A line of news with a strip of color at its left: :bad, :warn, :good, or :off when it is just
   so."
  [[x y w h :as rect] color sign-id s]
  [(box rect {:fill :raise :line :line})
   (mark [x y 4 h] color)
   (sign [(+ (long x) 12) (+ (long y) (quot (- (long h) 16) 2)) 16 16] sign-id (if (= :off color) :dim color))
   (text [(+ (long x) 36) y (- (long w) 44) h] s)])

(defn key-cap
  "The key that does the same."
  [[x y] letter]
  [(box [x y 16 16] {:line :edge})
   (text [x y 16 16] letter {:size 14 :bold? true :align :center :color :dim})])

;; --- running text ------------------------------------------------------------

(defn- pieces
  "The words of `items` with their looks: [{:s :item i ...}], and :break where a line ends."
  [items]
  (mapcat (fn [i item]
            (let [{:keys [s] :as item} (if (string? item) {:s item} item)]
              (->> (str/split (str s) #"\n" -1)
                   (map (fn [line] (map #(assoc item :s % :item i) (re-seq #" +|[^ ]+" line))))
                   (interpose [:break])
                   (apply concat))))
          (range) items))

(defn flow
  "Running text from [x y], `w` units wide: {:parts :h}. `items` are strings and maps {:s :bold? :color}
   which can also have :say, an explanation that opens there, or :do, for a word to click on. Both
   are underlined. A \\newline ends a line."
  [[x y w] items & [{:keys [size color] :or {size 16 color :ink}}]]
  (let [lh     (long (line-h size))
        x      (long x) y (long y)
        wide   (fn [{:keys [s bold?]}] (text/width s size (boolean bold?)))
        lines  (reduce (fn [lines p]
                         (let [line (peek lines)
                               used (double (reduce + 0.0 (map wide line)))]
                           (cond (= :break p)                       (conj lines [])
                                 (and (str/blank? (:s p)) (empty? line)) lines
                                 (or (empty? line) (str/blank? (:s p))
                                     (<= (+ used (double (wide p))) (double w)))
                                 (conj (pop lines) (conj line p))
                                 :else (conj lines [p]))))
                       [[]] (pieces items))
        runs   (fn [line]
                 ;; what belongs to one item and stands side by side is one piece of text
                 (let [line (loop [l line] (if (and (seq l) (str/blank? (:s (peek l)))) (recur (pop l)) l))]
                   (map (fn [ps] (assoc (first ps) :s (str/join (map :s ps)))) (partition-by :item line))))]
    {:h     (* lh (count lines))
     :parts (into []
                  (comp
                   (map-indexed
                    (fn [i line]
                      (let [ly (+ y (* lh (long i)))]
                        (first
                         (reduce (fn [[parts cx] {:keys [s bold? say] f :do c :color :as run}]
                                   (let [rw   (double (wide run))
                                         lead (text/width (re-find #"^ *" s) size (boolean bold?))
                                         rect [(+ (double cx) lead) ly (min (+ 0.5 (- rw lead)) (- (+ x (double w)) (double cx) lead)) lh]]
                                     [(cond-> (conj parts (text rect (str/triml s)
                                                                {:size size :bold? bold? :color (or c color)
                                                                 :under? (boolean (or say f))}))
                                        say (conj (explain rect say))
                                        f   (conj (press rect f {:word? true})))
                                      (+ (double cx) rw)]))
                                 [[] (double x)] (runs line))))))
                   cat)
                  lines)}))

;; --- explanations ------------------------------------------------------------

(def ^:const ^:private tip-w "How wide an explanation may be." 264)

(defn- say-of
  "What a :tip or a :say holds, as {:title :lines}."
  [say]
  (let [say (if (fn? say) (say) say)]
    (if (string? say) {:lines [[say]]} say)))

(defn- tip-parts
  "{:w :h :parts} of an explanation with its corner at [x y]."
  [say [x y]]
  (let [{:keys [title lines]} (say-of say)
        x      (long x) y (long y)
        most   (- (long tip-w) 24)
        plain  (fn [line] (reduce + 0.0 (map #(if (string? %) (text/width %) (text/width (:s %) 16 (boolean (:bold? %)))) line)))
        inner  (min most (grid (inc (long (Math/ceil (reduce max (if title (text/width title 16 true) 0.0)
                                                              (map plain lines)))))))
        [h parts] (reduce (fn [[h parts] line]
                            (let [f (flow [(+ x 12) (+ y (long h)) inner] line)]
                              [(+ (long h) (long (:h f))) (into parts (:parts f))]))
                          [8 []]
                          (cond->> lines title (cons [{:s title :bold? true}])))]
    {:w (+ inner 24) :h (grid (+ (long h) 8)) :parts parts}))

(defn- free-place
  "Where in `room` a rectangle of w x h goes beside `by`, clear of `others`, at the height of
   `anchor` where that can be. Over or under `by` is looked for first if `over?`."
  [[rw rh] [w h] [ax ay aw ah] [bx by bw bh] others over?]
  (let [rw (long rw) rh (long rh) w (long w) h (long h)
        ax (long ax) ay (long ay) bx (long bx) by (long by) bw (long bw) bh (long bh)
        fit   (fn [v most] (max 4 (min (long v) (- (long most) 4))))
        beside-y (grid (fit (- (+ ay (quot (long ah) 2)) (quot h 2)) (- rh h)))
        over-x   (grid (fit (- (+ ax (quot (long aw) 2)) (quot w 2)) (- rw w)))
        beside [[(+ bx bw 4) beside-y] [(- bx w 4) beside-y]]
        above  [[over-x (- by h 4)] [over-x (+ by bh 4)]]
        places (if over? (concat above beside) (concat beside above))
        ok?    (fn [[x y]] (let [r [x y w h]]
                             (and (<= 0 (long x)) (<= 0 (long y)) (<= (+ (long x) w) rw) (<= (+ (long y) h) rh)
                                  (not-any? #(meet? r %) others))))]
    (or (first (filter ok? places))
        [(max 0 (min (- rw w) (long (ffirst places)))) (max 0 (min (- rh h) beside-y))])))

(defn tip
  "The pane of the explanation `say`, for the part at `anchor`: beside the pane at `by`, clear of
   the rectangles `others`. `over?`: rather over or under that pane, for what a button says."
  [id room say anchor by others over?]
  (let [{:keys [w h]} (tip-parts say [0 0])
        whole (fn [[x y w h]] (let [x0 (long (Math/floor (double x))) y0 (long (Math/floor (double y)))]
                                [x0 y0
                                 (- (long (Math/ceil (+ (double x) (double w)))) x0)
                                 (- (long (Math/ceil (+ (double y) (double h)))) y0)]))
        [x y] (free-place room [w h] (whole anchor) (whole by) others over?)
        rect  [x y w h]]
    (pane id rect {:frame {:fill :sunk}} (:parts (tip-parts say [x y])))))
