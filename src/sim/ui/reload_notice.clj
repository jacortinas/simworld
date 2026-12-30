(ns sim.ui.reload-notice
  "Says what came of loading the mods again (sim.reload): in a few words for some seconds if all went well, and else which mod,
   what is wrong with it and where, until it is closed or they are loaded again."
  (:require
   [clojure.string :as str]
   [sim.plug       :as plug]
   [sim.reload     :as reload]
   [sim.ui.kit     :as kit]
   [sim.ui.layout  :as layout]))

(set! *warn-on-reflection* true)

(def ^:const ^:private notice-w 456)
(def ^:const ^:private from-top 100)      ; as the notice of a crash, which this one lies over
(def ^:const ^:private stays-ms 4000)

(defn- seconds [ms] (str (/ (Math/round (/ (double ms) 100.0)) 10.0) " s"))

(defn lines
  "PURE: [title told] of what `said` (sim.reload) has, `told` for kit/flow."
  [{:keys [names out ms]}]
  (let [faults (mapcat (fn [{:keys [name why]}] [{:s (str name ": ") :bold? true} {:s (str (kit/shortened why) "\n") :color :dim}]) out)]
    (cond (nil? names) ["Nothing has changed" (cons "What you have now goes on as it was.\n" faults)]
          (seq out)    ["Some mods were left out" (cons (str "Loaded: " (if (seq names) (str/join ", " names) "none") ".\n") faults)]
          :else        ["Mods loaded again" [(str (if (seq names) (str/join ", " names) "There are none now") ", in " (seconds ms) ".")]])))

(defn notice
  "PURE: the notice in a `room` of what `said` has. Its button calls (`close!`)."
  [room {:keys [names out] :as said} close!]
  (let [well?  (and names (empty? out))
        [title told] (lines said)
        [x]    (layout/middle room notice-w 0)
        x (long x) y (long from-top) p (long kit/pad) inner (- (long notice-w) p p)
        {:keys [parts] text-h :h} (kit/flow [(+ x p) (+ y p 28) inner] told)
        text-h (long (kit/grid text-h)) bw (long (kit/button-w "Close"))
        h      (long (kit/grid (+ p 28 text-h (if well? 0 (+ 8 (long kit/button-h))) p)))]
    (kit/pane :reload [x y notice-w h]
              (concat [(kit/mark [x y 4 h] (if well? :good :warn))
                       (kit/sign [(+ x p) (+ y p) 16 24] (if well? :ok :alert) (if well? :good :warn))
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] title {:size 20 :bold? true})]
                      parts
                      (when-not well?
                        (kit/button [(- (+ x (long notice-w)) p bw) (- (+ y h) p (long kit/button-h)) bw kit/button-h] "Close" {:do close!}))))))

(defn- to-show
  "What there is to say at `now`, in ms of the wall clock, or nil."
  [now]
  (when-let [{:keys [names out at] :as said} (reload/said)]
    (when (or (nil? names) (seq out) (< (- (long now) (long at)) (long stays-ms))) said)))

(plug/add! :pane {:id :reload :order 270 :on #{:play :pause-menu :main-menu}
                  :pane (fn [{:keys [room]}] (when-let [said (to-show (System/currentTimeMillis))] (notice room said reload/read!)))
                  :also (fn [_] (to-show (System/currentTimeMillis)))})
