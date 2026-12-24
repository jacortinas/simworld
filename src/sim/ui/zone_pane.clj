(ns sim.ui.zone-pane
  "What the player sees and sets of the selected zone, at the bottom left where the selected
   colonist's pane would be. A stockpile can only be deleted so far; a growing zone has its
   crop chosen here, and its sowing stopped.

   Same split as sim.ui.detail-pane: `layout` is pure, `draw` and `click!` are the GL edge.
   The pane has its height from the kind of zone and the crops known, never from the zone's
   state, so the buttons stay where they are."
  (:require
   [sim.command       :as command]
   [sim.defs          :as defs]
   [sim.farming       :as farming]
   [sim.flora         :as flora]
   [sim.screens       :as screens]
   [sim.think         :as think]
   [sim.tile          :as tile]
   [sim.ui-state      :as ui]
   [sim.ui.build-menu :as build-menu]
   [sim.ui.panel      :as panel]
   [sim.world         :as world]
   [sim.zone          :as zone])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 300)
(def ^:const ^:private row-h 18)
(def ^:const ^:private button-h 24)
(def ^:const ^:private gap 3)

(defn crop-line
  "What the button for `crop` says: how long it takes in the soil of zone `z`, nights and
   all, what one plant gives, and the skill it takes."
  [world z crop]
  (let [{:keys [yield sow-min-skill]} (defs/thing crop)
        soils (frequencies (map (fn [[x y]] (tile/tile-at (:grid world) x y)) (:cells z)))
        days  (/ (reduce + 0.0 (map (fn [[soil n]] (* (long n) (flora/days-to-grow crop soil))) soils))
                 (count (:cells z)))]
    (str (defs/thing-label crop) ": "
         (Math/round (double days)) " days, "
         "gives " (reduce + (vals yield))
         (when sow-min-skill (str " (skill " sow-min-skill ")")))))

(defn- percent [x] (str (Math/round (* 100.0 (double x))) "%"))

(defn- rows
  "The lines of text about zone `z`."
  [world z]
  (if (= :growing (:kind z))
    (let [{:keys [cells sown growth dark held-up]} (farming/summary world z)]
      [{:type :text :s (str sown " of " cells " cells sown"
                            (when (pos? (long sown)) (str ", " (percent growth) " grown")))}
       {:type :note :s (cond
                         (= :off held-up)                      "Nothing new is being sown"
                         (not (think/sower? world (:crop z)))  "Nobody here can sow this"
                         (= :cold held-up)                     "Too cold to sow"
                         (pos? (long dark))                    (str "Too dark under a roof: "
                                                                    (if (= dark cells) "all of it" (str dark " cells")))
                         :else                                 "Sown and harvested without orders")}])
    [{:type :text :s (str (count (:cells z)) " cells")}
     {:type :note :s "Loose things are brought here"}]))

(defn- buttons
  "The buttons for zone `z`, top to bottom: [{:id :label :state}], :id being the command and
   its arguments."
  [world z]
  (concat
   (when (= :growing (:kind z))
     (concat
      (for [crop (farming/known-crops world)]
        {:id [:grow crop] :label (crop-line world z crop) :state (if (= crop (:crop z)) :strong :idle)})
      (for [[what label] [[:sow? "Sowing"] [:cut? "Cutting other plants"]]
            :let [on? (get z what true)]]
        {:id [:toggle what] :label (str label (if on? ": on" ": off")) :state (if on? :active :disabled)})))
   [{:id [:delete] :label "Delete zone" :state :idle}]))

(defn layout
  "Pure: the pane for zone `z` with its bottom-left corner at [x y], UI-cam space (Y up):
   {:pane :title :rows [{:row :rect}] :buttons [{:id :label :state :rect}]}."
  [world z [x y]]
  (let [x     (long x)
        y     (long y)
        ipad  (long panel/ipad)
        inner (- (long pane-w) (* 2 ipad))
        rows  (rows world z)
        btns  (buttons world z)
        h     (+ (long panel/title-h) (* 2 ipad) (* (long row-h) (count rows)) (long gap)
                 (* (+ (long button-h) (long gap)) (count btns)))
        top   (- (+ y h) (long panel/title-h) ipad)
        below (- top (* (long row-h) (count rows)) (long gap))]
    {:pane    [x y pane-w h]
     :title   (zone/label z)
     :rows    (map-indexed (fn [i r] {:row r :rect [(+ x ipad) (- top (* (inc (long i)) (long row-h))) inner row-h]})
                           rows)
     :buttons (map-indexed (fn [i b] (assoc b :rect [(+ x ipad)
                                                     (- below (long button-h) (* (long i) (+ (long button-h) (long gap))))
                                                     inner button-h]))
                           btns)}))

(defn- hit?
  "Is screen click (sx,sy), Y down, inside `rect`, Y up?"
  [vh [x y w h] sx sy]
  (let [top (- (double vh) (+ (double y) (double h)))]
    (and (<= (double x) (double sx) (+ (double x) (double w)))
         (<= top (double sy) (+ top (double h))))))

(defn hit
  "Pure: what screen click (sx,sy) lands on in `lay`: the :id of a button, :pane for anywhere
   else on the pane, or nil."
  [lay vh sx sy]
  (or (some #(when (hit? vh (:rect %) sx sy) (:id %)) (:buttons lay))
      (when (hit? vh (:pane lay) sx sy) :pane)))

;; --- GL edge ---------------------------------------------------------------

(defn- current-layout [world]
  (when-let [z (zone/zone world (ui/selected-zone))]
    (layout world z (build-menu/pane-corner (ui/architect-open?)))))

(defn draw
  "Draw the pane of the selected zone, if one is selected."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when-let [{:keys [pane title rows buttons]} (current-layout world)]
    (panel/draw! batch pixel pane {:title title :font font})
    (doseq [{:keys [row rect]} rows]
      (panel/draw-row! batch font pixel row rect))
    (doseq [{:keys [label state rect]} buttons]
      (panel/button! batch font pixel rect label state))
    (screens/hover-cursor! (mapv :rect buttons))))

(defn click!
  "Offer screen click (sx,sy) to the pane. True if it landed there, whether on a button or
   not, so that nothing behind the pane is clicked."
  [sx sy]
  (when-let [lay (current-layout @world/world)]
    (when-let [target (hit lay (.getHeight Gdx/graphics) sx sy)]
      (when (vector? target)
        (let [[verb what] target
              id          (ui/selected-zone)]
          (case verb
            :grow   (command/grow! id what)
            :toggle (command/toggle-field! id what)
            :delete (command/delete-zone! id))))
      true)))
