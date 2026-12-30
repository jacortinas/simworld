(ns sim.ui.letter-pane
  "The letter that is open, in the middle of the window. It has to be answered or shut before
   anything else can be clicked on; a click beside it shuts it. One that is gone from the feed,
   for its time ran out, is no longer shown."
  (:require
   [sim.calendar         :as calendar]
   [sim.command          :as command]
   [sim.letters          :as letters]
   [sim.maps             :as maps]
   [sim.plug             :as plug]
   [sim.record.words     :as words]
   [sim.ui-state         :as ui]
   [sim.ui.colonist-pane :as colonist-pane]
   [sim.ui.go            :as go]
   [sim.ui.kit           :as kit]
   [sim.ui.layout        :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 480)

(defn- shut! [] (ui/set-open-letter! nil))

(defn- go-there! [{:keys [at targets] :as letter} tile-size]
  (go/to-map! (:map letter 1))
  (apply go/show! tile-size (cond->> targets at (cons at)))
  (shut!))

(defn- buttons
  "What one can do with `letter`, left to right, [label opts] for each. `somewhere?`: is there a place to go
   to?"
  [world {:keys [id] :as letter} somewhere? tile-size]
  (let [answers (letters/answers world letter)]
    (concat (when somewhere? [["Go there" {:do #(go-there! letter tile-size)}]])
            (for [{f :do :keys [label] :as answer} answers]
              [label (assoc (select-keys answer [:tip :cannot? :delete?]) :do #(command/answer-letter! f id))])
            (if (seq answers)
              [["Later" {:do shut!}]]
              [["Put away" {:do #(command/dismiss-letter! id)}] ["Close" {:do shut!}]]))))

(defn- in-rows
  "`buttons` in rows of at most `w` units, the lowest first and full: {:row :right :w :button} for each,
   :right being how far its right edge is from that of the row."
  [w buttons]
  (first
   (reduce (fn [[placed row right] [label :as button]]
             (let [bw   (min (long w) (long (kit/button-w label)))
                   on?  (or (zero? (long right)) (<= (+ (long right) bw) (long w)))
                   [row right] (if on? [row right] [(inc (long row)) 0])]
               [(conj placed {:row row :right right :w bw :button button}) row (+ (long right) bw 8)]))
           [[] 0 0] (reverse buttons))))

(defn- pane [{:keys [room world ui tile-size]}]
  (when-let [{:keys [tick expires at targets] :as l} (some->> (:open-letter ui) (letters/by-id world))]
    (let [p      16
          inner  (- (long pane-w) p p)
          spots  (cond->> targets at (cons at))
          from   (maps/view world (:map l 1))                  ; where it came from
          placed (in-rows inner (buttons world l (some #(go/jump-target from % tile-size) spots) tile-size))
          row-h  (+ (long kit/button-h) 8)
          more-h (* row-h (long (:row (peek placed))))         ; for all rows but the lowest
          most   (- (long (second room)) 200 more-h)
          rows   (cons {:type :text :items [(words/said world l)]} (words/life-in world l))
          said   (fn [[x y w]] (colonist-pane/body world rows [x y w]))
          bh     (kit/grid (min most (long (:h (said [0 0 inner])))))
          [x y w h :as rect] (layout/middle room pane-w (+ p 48 bh p more-h (long kit/button-h) p))
          x (long x) y (long y)
          kind   (letters/envelope l)
          then   {:clock tick}
          when-s (str (calendar/day-label then) ", " (calendar/clock-label then)
                      (when-not (letters/from-here? world l) (str ", from " (:colony-name from)))
                      (when expires (str ". They wait " (calendar/span (- (long expires) (long (:clock world 0)))) " more.")))
          by     (- (+ y (long h)) p (long kit/button-h))]
      (kit/pane :letter rect {:modal? true :outside shut!}
                (concat
                 [(kit/sign [(+ x p) (+ y p) 24 24] :letter (case kind :good :good :threat :bad :dim) 24)
                  (kit/text [(+ x p 32) (+ y p) (- inner 32) 24] (letters/title l) {:size 20 :bold? true})
                  (kit/text [(+ x p) (+ y p 24) inner 20] when-s {:size 14 :color :dim})]
                 (kit/fitted [:letter (:id l)] [(+ x p) (+ y p 48) inner bh] (fn [w] (said [(+ x p) (+ y p 48) w])))
                 (mapcat (fn [{[label opts] :button :keys [row right w]}]
                           (kit/button [(- (+ x p inner) (long right) (long w)) (- by (* row-h (long row))) w kit/button-h] label opts))
                         placed))))))

(plug/add! :pane {:id :letter :order 210 :pane pane})
