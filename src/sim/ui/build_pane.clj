(ns sim.ui.build-pane
  "The build menu: every tool there is (sim.tools) as a picture with its name and its cost, under
   the categories plugged in at the point :architect. At the right what the tool in hand does,
   what it takes and how much of that there is; one that has to be learned first says so.

   What differs only in its material, like walls, is one tile, and the material is chosen at the
   right. Under the tiles are the tools used last."
  (:require
   [clojure.string :as str]
   [sim.defs      :as defs]
   [sim.plug      :as plug]
   [sim.stock     :as stock]
   [sim.tools     :as tools]
   [sim.ui-state  :as ui]
   [sim.ui.go     :as go]
   [sim.ui.kit    :as kit]
   [sim.ui.layout :as layout]
   [sim.ui.says   :as says]))

(set! *warn-on-reflection* true)

(plug/add-all! :architect
  [{:id :structure :label "Structure"}
   {:id :furniture :label "Furniture"}
   {:id :zone      :label "Zones"}
   {:id :orders    :label "Orders"}])

;; --- what there is ---------------------------------------------------------------

(defn categories
  "PURE: the categories, left to right, each {:id :label :tools}."
  []
  (let [by-category (group-by :in (tools/tools))]
    (mapv #(assoc % :tools (vec (by-category (:id %) []))) (plug/entries :architect))))

(defn tiles
  "PURE: the tiles for `tools`: [{:label :tool :all}], the tools that are :one-of the same being one
   tile, which stands for the one in `chosen-of`, or the first that is not `locked?`."
  [tools chosen-of locked?]
  (into []
        (comp (map (fn [{:keys [one-of id]}] (or one-of id)))
              (distinct)
              (map (fn [k]
                     (let [all (filterv #(= k (or (:one-of %) (:id %))) tools)
                           t   (or (some #(when (= (:id %) (get chosen-of k)) %) all) (first (remove locked? all)) (first all))]
                       {:label (or (:one-of t) (:label t)) :tool t :all all}))))
        tools))

(defn locked
  "PURE: the research `tool` waits for, a node, or nil."
  [world {:keys [locked-by]}]
  (when locked-by (locked-by world)))

(defn- cost-of
  "What one of it takes: [[material picture n] ...]."
  [tool]
  (for [[material n] (:cost (defs/thing (:builds tool)))] [material (:graphic (defs/thing material)) n]))

(defn- take! [{:keys [id in one-of]} mode]
  (if (= id mode) (ui/put-tool-away!) (ui/take-tool! id in one-of)))

;; --- the right side ----------------------------------------------------------------

(def ^:const ^:private aside-w 240)

(defn- gesture [{:keys [drag? builds]}]
  (cond (and builds drag?) "Drag to place it, with Shift to take it down again."
        builds             "Click where it is to go."
        drag?              "Drag over the map, with Shift to undo it."
        :else              "Click on it, with Shift to undo it."))

(defn- about
  "{:h :parts} about a tile, `w` units wide at [x y]."
  [world mode {:keys [label tool all]} [x y w]]
  (let [x     (long x) y (long y) w (long w)
        node  (locked world tool)
        text  (kit/flow [x (+ y 28) w] (says/items world (str (:about tool) " " (gesture tool))) {:color :dim})
        y1    (+ y 28 (long (:h text)) 8)
        have  (stock/held world)
        ways  (when (< 1 (count all))
                (kit/choice [x y1 w kit/button-h]
                            (for [t all :let [n (locked world t)]]
                              (cond-> {:label (:choice t) :on? (= (:id t) (:id tool))
                                       :do (if n #(go/to! n) #(ui/take-tool! (:id t) (:in t) (:one-of t)))}
                                n (assoc :sign :lock :tip (str "Has to be learned first: " (:label (defs/research n)) "."))))))
        y2    (if ways (+ y1 (long kit/button-h) 4) y1)
        lines (if node
                [(:parts (kit/flow [x y2 w] ["To be learned first: " {:s (:label (defs/research node)) :do #(go/to! node)}]))]
                (when-let [cost (seq (cost-of tool))]
                  (map-indexed
                   (fn [i [material picture n]]
                     (let [ry (+ y2 (* (long i) (long kit/row-h))) there (long (get have material 0))]
                       (cons (kit/picture [x (+ ry 4) 16 16] picture {:count kit/heap})
                             (kit/row [(+ x 24) ry (- w 24) kit/row-h]
                                      (str n " " (name material) " each") (str there " here")
                                      {:value-color (if (< there (long n)) :warn :ink)}))))
                   cost)))]
    {:h     (+ (- y2 y) (cond node 40 :else (* (long kit/row-h) (count (cost-of tool)))))
     :parts (into (conj (:parts text) (kit/text [x y w 24] label {:size 20 :bold? true}))
                  (concat ways (apply concat lines)))}))

;; --- the pane ------------------------------------------------------------------------

(defn- tile [world mode {:keys [label tool all]} [x y]]
  (let [node (every? #(locked world %) all)
        need (when node (:label (defs/research (locked world tool))))]
    (kit/tile [x y kit/tile-w kit/tile-h] (:icon tool) label
              (map (fn [[_ picture n]] {:graphic picture :s (str n)}) (cost-of tool))
              {:on? (boolean (some #(= mode (:id %)) all))
               :locked? node
               :do  #(take! tool mode)
               :tip (if need
                      {:title label :lines [[(:about tool)] ["To be learned first: " {:s need :do #(go/to! (locked world tool))}]]}
                      {:title label :lines [[(:about tool)]]})})))

(defn- last-used [world mode ids [x y w]]
  (let [x (long x) lw (kit/width-of "Last used" 14 false)
        ts (filter #(and % (nil? (locked world %))) (map tools/tool ids))]
    (when (seq ts)
      (cons (kit/text [x y lw kit/button-h] "Last used" {:size 14 :color :dim})
            (mapcat (fn [i {:keys [icon label id] :as t}]
                      (let [bx (+ x (kit/grid (+ lw 8)) (* (long i) 32)) on? (= id mode)]
                        [(kit/box [bx y 28 28] (if on? {:fill :raise :line :pick :thick? true} {:fill :raise :line :line :over? true}))
                         (kit/picture [(+ bx 4) (+ (long y) 4) 20 20] icon {})
                         (kit/press [bx y 28 28] #(take! t mode)
                                    {:tip (str (when-let [of (:one-of t)] (str of ", ")) (str/lower-case (or (:choice t) label)))})]))
                    (range) ts)))))

(defn- pane [{:keys [room world ui] :as frame}]
  (when (= :build (layout/showing frame))
    (let [[x y w h :as rect] (layout/bottom-left room :build)
          x (long x) y (long y) w (long w) h (long h) p (long kit/pad)
          mode  (:mode ui :select)
          cats  (categories)
          open  (or (some #(when (= (:build-tab ui) (:id %)) %) cats) (first cats))
          ts    (tiles (:tools open) (into (or (:chosen-of ui) {}) (when-let [of (:one-of (tools/tool mode))] {of mode})) #(locked world %))
          held  (some (fn [t] (when (some #(= mode (:id %)) (:all t)) t)) ts)
          top   (+ y (long kit/tabs-h) p)
          foot  (- (+ y h) p (long kit/button-h))
          ax    (- (+ x w) p (long aside-w))
          tw    (- ax p p (+ x p))
          step  (+ (long kit/tile-w) (long kit/gap))
          down  (+ (long kit/tile-h) (long kit/gap))]
      (kit/pane :build rect
                (concat
                 (kit/tabs [x y w] (for [{:keys [id label]} cats] {:label label :on? (= id (:id open)) :do #(ui/set-build-tab! id)})
                           {:fold {:open? true :do #(ui/open-pane! nil) :tip "Shut this. Esc does the same."}})
                 (kit/fitted [:build (:id open)] [(+ x p) top tw (- foot (long kit/gap) top)]
                             (fn [tw]
                               (let [n (max 1 (quot (+ (long tw) (long kit/gap)) step))]
                                 {:h     (- (* down (quot (+ (count ts) (dec n)) n)) (long kit/gap))
                                  :parts (into [] (comp (map-indexed (fn [i t] (tile world mode t [(+ x p (* step (rem (long i) n))) (+ top (* down (quot (long i) n)))]))) cat)
                                               ts)})))
                 (last-used world mode (:last-used ui) [(+ x p) foot tw])
                 [(kit/mark [(- ax p) top 1 (- (+ y h) p top)] :line)]
                 (kit/fitted [:about (:id (:tool held))] [ax top aside-w (- (+ y h) p top)]
                             (fn [aw]
                               (if held
                                 (about world mode held [ax top aw])
                                 (kit/flow [ax top aw] ["Take something in hand with a click. Esc or a right click puts it away."] {:color :dim})))))))))

(plug/add! :pane {:id :build :order 80 :pane pane})
