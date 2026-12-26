(ns sim.ui.research-tab
  "The Research tab: every node as a card, under the question its tier asks. A click on
   a card researches it, or stops if it is the one being researched.

   `tiers` turns the world into plain data and `layout` places it; both are pure and
   tested headless. draw/click! are the GL edge, drawing only through sim.ui.panel."
  (:require
   [clojure.string :as str]
   [sim.command    :as command]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.research   :as research]
   [sim.screens    :as screens]
   [sim.text       :as text]
   [sim.ui-state   :as ui]
   [sim.ui.layout  :as layout]
   [sim.ui.panel   :as panel]
   [sim.world      :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)
   (java.util Locale)))

(set! *warn-on-reflection* true)

;; --- content ---------------------------------------------------------------

(defn- status
  "Where `node` stands: :done, :active, :ready or :locked."
  [world node]
  (cond
    (research/done? world node)          :done
    (= node (research/current world))    :active
    (research/available? world node)     :ready
    :else                                :locked))

(defn- names [nodes] (str/join ", " (map #(:label (defs/research %)) nodes)))

(defn- idea-line
  "Who had the idea, or what would give the colony one."
  [world node]
  (let [{:keys [hint deed] n :count} (:idea (defs/research node))
        saves (str (Math/round (* 100.0 (defs/rule :idea-saves))) "%")]
    (if-let [{:keys [by]} (research/idea world node)]
      (str by " had an idea: " saves " less work")
      (when hint
        (str (str/replace hint "{count}" (str n))
             (when (> (long n) 1) (str " (" (min (long n) (research/deed-count world deed)) " so far)"))
             ": " saves " less work")))))

(defn card
  "Pure: `node` as {:node :status :rows}, the rows in sim.detail's vocabulary."
  [world node]
  (let [{:keys [label unlocks]} (defs/research node)
        st     (status world node)
        cost   (research/cost world node)
        points (min cost (research/points world node))]
    {:node   node
     :status st
     :rows   (cond-> [{:type :header :s label}
                      {:type :note :s (case st
                                        :done   "Done"
                                        :active "Being researched. Click to stop"
                                        :ready  "Click to research"
                                        :locked (str "Needs " (names (research/missing world node)) " first"))}
                      {:type :text :s (str "Opens: " (str/join ", " (map defs/thing-label unlocks)))}]
               (not= :done st)
               (conj {:type :note :s (or (idea-line world node) "")}
                     {:type  :progress
                      :label (String/format Locale/ROOT "%,d / %,d"
                                            (to-array [(long points) (long cost)]))
                      :frac  (if (pos? cost) (/ points cost) 1.0)}))}))

(defn tiers
  "Pure: [{:title :cards} ...], one per tier that has nodes, in order."
  [world]
  (for [[n nodes] (sort-by key (group-by #(:tier (defs/research %)) (research/nodes)))
        :let [{:keys [label question]} (defs/tier n)]]
    {:title (str label ": " question)
     :cards (mapv #(card world %) nodes)}))

(defn footnote
  "What stands in the way of research, or nil."
  [world]
  (when-not (some research/bench? (entity/buildings world))
    "There is no research bench yet. Build one from Architect, Furniture."))

;; --- layout ----------------------------------------------------------------

(def ^:const ^:private card-w 316)
(def ^:const ^:private row-h 18)
(def ^:const ^:private card-rows 6)
(def ^:const ^:private columns 2)
(def ^:const ^:private gap 8)

(defn lines
  "Pure: `rows` of a card, broken where they would leave it."
  [rows]
  (let [[_ _ w _] (panel/content-rect [0 0 card-w 0] false)]
    (mapcat (fn [{:keys [s] :as row}]
              (if s (map #(assoc row :s %) (text/wrap s (- (long w) 4))) [row]))
            rows)))

(defn- card-h ^long [] (long (second (panel/outer-rect [0 (* (long card-rows) (long row-h))] false))))

(defn layout
  "Pure geometry on a `vw` x `vh` viewport:
     {:pane rect :titles [rect ...] :cards [{:index node :rect rect} ...] :foot rect}.
   `cards-per-tier` lists each tier's nodes. The pane is centered over the HUD bar."
  [vw vh cards-per-tier]
  (let [ch      (card-h)
        step    (+ ch (long gap))
        rows-of (fn [nodes] (quot (+ (count nodes) (dec (long columns))) (long columns)))
        tier-h  (fn [nodes] (+ (long row-h) (long gap) (* (long (rows-of nodes)) step)))
        cw      (+ (* (long columns) (long card-w)) (* (dec (long columns)) (long gap)))
        [w h]   (panel/outer-rect [cw (+ (long row-h) (long (reduce + 0 (map tier-h cards-per-tier))))] true)
        bar     (long layout/hud-bar-h)
        pane    [(quot (- (long vw) (long w)) 2)
                 (+ bar (max 0 (quot (- (long vh) bar (long h)) 2)))
                 w h]
        [x y _ inner-h] (panel/content-rect pane true)
        x (long x) y (long y)]
    (loop [ts cards-per-tier, top (+ y (long inner-h)), titles [], cards []]
      (if-let [[nodes & more] (seq ts)]
        (let [title-y (- top (long row-h))]
          (recur more
                 (- top (long (tier-h nodes)))
                 (conj titles [x title-y cw row-h])
                 (into cards
                       (map-indexed
                        (fn [i node]
                          (let [col (rem (long i) (long columns)) row (quot (long i) (long columns))]
                            {:index node
                             :rect  [(+ x (* col (+ (long card-w) (long gap))))
                                     (- title-y (long gap) ch (* row step))
                                     card-w ch]})))
                       nodes)))
        {:pane pane :titles titles :cards cards :foot [x y cw row-h]}))))

(defn- place [vw vh tiers] (layout vw vh (map #(map :node (:cards %)) tiers)))

(defn- inside-pane? [[x y w h] vh sx sy]
  (let [uy (- (double vh) (double sy))]
    (and (<= (double x) (double sx) (+ (double x) (double w)))
         (<= (double y) uy (+ (double y) (double h))))))

;; --- GL edge ---------------------------------------------------------------

(defn- fill-for [status]
  (case status
    :active panel/fill-active
    :done   panel/fill-strong
    :locked panel/fill-sunken
    panel/fill-raised))

(defn draw
  "Draw the tab when it is open."
  [^SpriteBatch batch ^BitmapFont font ^BitmapFont small ^Texture pixel world]
  (when (ui/research-tab-open?)
    (let [ts    (tiers world)
          {:keys [pane titles cards foot]} (place (.getWidth Gdx/graphics) (.getHeight Gdx/graphics) ts)
          by-id (into {} (map (juxt :node identity)) (mapcat :cards ts))]
      (panel/draw! batch pixel pane {:title "Research" :font font})
      (doseq [[t rect] (map vector ts titles)]
        (panel/draw-row! batch font pixel {:type :header :s (:title t)} rect))
      (doseq [{:keys [index rect]} cards
              :let [{:keys [status rows]} (by-id index)
                    [head & body] (lines rows)
                    [bar notes]   ((juxt filter remove) #(= :progress (:type %)) body)
                    [r0 & rs]     (panel/row-rects (panel/content-rect rect false) row-h card-rows)]]
        (panel/draw! batch pixel rect {:fill (fill-for status)})
        (panel/draw-row! batch font pixel head r0)
        (panel/draw-rows! batch small pixel notes rs)
        (panel/draw-rows! batch small pixel bar [(last rs)]))
      (when-let [s (footnote world)]
        (panel/draw-row! batch small pixel {:type :text :s s} foot))
      (screens/hover-cursor! (for [{:keys [index rect]} cards
                                   :when (#{:active :ready} (:status (by-id index)))]
                               rect)))))

(defn click!
  "Offer screen click (sx,sy) to the open tab: a card researches its node. Every click
   on the pane is consumed. Returns true if it was."
  [sx sy]
  (when (ui/research-tab-open?)
    (let [vh (.getHeight Gdx/graphics)
          {:keys [pane cards]} (place (.getWidth Gdx/graphics) vh (tiers @world/world))]
      (when (inside-pane? pane vh sx sy)
        (some-> (panel/hit-index cards vh sx sy) command/toggle-research!)
        true))))
