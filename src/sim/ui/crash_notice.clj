(ns sim.ui.crash-notice
  "Says why time stands still when a tick has crashed (sim.clock/crash): what went wrong, and
   where the colony as it was just before is kept. It stays for as long as the clock is down,
   near the top, so that the colony can still be looked at."
  (:require
   [sim.clock     :as clock]
   [sim.plug      :as plug]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private notice-w 456)
(def ^:const ^:private from-top 100)      ; clear of the first rows of the colonists
(def ^:const ^:private longest-error 160)

(defn lines
  "PURE: what it says of `crash`, line by line."
  [{:keys [tick error file]}]
  (let [error (str error)]
    [(str "Something went wrong after tick " tick ", and time cannot go on.")
     (if file
       (str "The colony as it was just before is saved in " file ".")
       "The colony could not be saved.")
     (if (> (count error) longest-error) (str (subs error 0 longest-error) "…") error)]))

(defn panes
  "PURE: the notice of `crash` in a `room`."
  [room crash]
  (let [[x] (layout/middle room notice-w 0)
        x (long x) y (long from-top) p (long kit/pad) inner (- (long notice-w) p p)
        [a b error] (lines crash)
        text (kit/flow [(+ x p) (+ y p 28) inner] [(str a "\n" b "\n") {:s error :color :dim}])]
    (kit/pane :crash [x y notice-w (kit/grid (+ p 28 (long (:h text)) p))]
              (concat [(kit/mark [x y 4 (kit/grid (+ p 28 (long (:h text)) p))] :bad)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :bad)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] "The game has stopped" {:size 20 :bold? true})]
                      (:parts text)))))

(plug/add! :pane {:id :crash :order 200
                  :pane (fn [{:keys [room]}] (some->> (clock/crash) (panes room)))
                  :also (fn [_] (clock/crash))})
