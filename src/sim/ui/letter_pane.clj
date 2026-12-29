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

(defn verbs
  "PURE: what one can do with `letter`, left to right. `somewhere?`: is there a place to go to?"
  [letter somewhere?]
  (concat (when somewhere? [:go])
          (if (:joiner letter) [:accept :reject :close] [:put-away :close])))

(defn- shut! [] (ui/set-open-letter! nil))

(defn- button [verb {:keys [id joiner at targets] :as letter} tile-size]
  (case verb
    :go       ["Go there" {:do #(do (go/to-map! (:map letter 1)) (apply go/show! tile-size (cond->> targets at (cons at))) (shut!))}]
    :accept   ["Let them join" {:do #(command/accept-joiner! id)}]
    :reject   ["Turn them away" {:do #(command/reject-joiner! id)}]
    :put-away ["Put away" {:do #(command/dismiss-letter! id)}]
    :close    [(if joiner "Later" "Close") {:do shut!}]))

(defn- pane [{:keys [room world ui tile-size]}]
  (when-let [{:keys [tick expires at targets] :as l} (some->> (:open-letter ui) (letters/by-id world))]
    (let [p      16
          inner  (- (long pane-w) p p)
          most   (- (long (second room)) 200)
          rows   (cons {:type :text :items [(words/said world l)]} (words/life-in world l))
          said   (fn [[x y w]] (colonist-pane/body world rows [x y w]))
          bh     (kit/grid (min most (long (:h (said [0 0 inner])))))
          [x y w h :as rect] (layout/middle room pane-w (+ p 48 bh p (long kit/button-h) p))
          x (long x) y (long y)
          kind   (letters/envelope l)
          then   {:clock tick}
          from   (maps/view world (:map l 1))                  ; where it came from
          when-s (str (calendar/day-label then) ", " (calendar/clock-label then)
                      (when-not (letters/from-here? world l) (str ", from " (:colony-name from)))
                      (when expires (str ". They wait " (calendar/span (- (long expires) (long (:clock world 0)))) " more.")))
          spot?  (some #(go/jump-target from % tile-size) (cond->> targets at (cons at)))
          by     (- (+ y (long h)) p (long kit/button-h))]
      (kit/pane :letter rect {:modal? true :outside shut!}
                (concat
                 [(kit/sign [(+ x p) (+ y p) 24 24] :letter (case kind :good :good :threat :bad :dim) 24)
                  (kit/text [(+ x p 32) (+ y p) (- inner 32) 24] (letters/title l) {:size 20 :bold? true})
                  (kit/text [(+ x p) (+ y p 24) inner 20] when-s {:size 14 :color :dim})]
                 (kit/fitted [:letter (:id l)] [(+ x p) (+ y p 48) inner bh] (fn [w] (said [(+ x p) (+ y p 48) w])))
                 (first
                  (reduce (fn [[parts right] verb]
                            (let [[label opts] (button verb l tile-size) bw (kit/button-w label) bx (- (long right) bw)]
                              [(into parts (kit/button [bx by bw kit/button-h] label opts)) (- bx 8)]))
                          [[] (+ x p inner)] (reverse (verbs l spot?)))))))))

(plug/add! :pane {:id :letter :order 210 :pane pane})
