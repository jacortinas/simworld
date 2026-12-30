(ns sim.ui.crash-notice
  "Says why time stands still when a tick has crashed (sim.clock/crash): what went wrong, whose
   code that was, and where the colony as it was just before is kept. It stays for as long as the clock is down,
   near the top, so that the colony can still be looked at."
  (:require
   [sim.blame     :as blame]
   [sim.clock     :as clock]
   [sim.mods      :as mods]
   [sim.plug      :as plug]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private notice-w 456)
(def ^:const ^:private from-top 100)      ; clear of the first rows of the colonists

(defn lines
  "What it says of `crash`, line by line."
  [{:keys [tick error file who]}]
  [(str "Something went wrong after tick " tick ", and time cannot go on."
        (when who (str " It was in " (blame/in-words who) ".")))
   (if file
     (str "The colony as it was just before is saved in " file ".")
     "The colony could not be saved.")
   (when (some-> who :owner mods/whose) "Once the mod is mended, F8 loads it again, and time goes on.")
   (kit/shortened error)])

(defn panes
  "PURE: the notice of `crash` in a `room`."
  [room crash]
  (let [[x] (layout/middle room notice-w 0)
        x (long x) y (long from-top) p (long kit/pad) inner (- (long notice-w) p p)
        [a b mend error] (lines crash)
        text (kit/flow [(+ x p) (+ y p 28) inner] [(str a "\n" b "\n" (when mend (str mend "\n"))) {:s error :color :dim}])]
    (kit/pane :crash [x y notice-w (kit/grid (+ p 28 (long (:h text)) p))]
              (concat [(kit/mark [x y 4 (kit/grid (+ p 28 (long (:h text)) p))] :bad)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :bad)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] "The game has stopped" {:size 20 :bold? true})]
                      (:parts text)))))

(plug/add! :pane {:id :crash :order 200
                  :pane (fn [{:keys [room]}] (some->> (clock/crash) (panes room)))
                  :also (fn [_] (clock/crash))})
