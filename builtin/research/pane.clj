(ns research.pane
  "What can be learned: a tab for every tier, its nodes at the left, and at the right the one that
   is looked at, with what it opens, what it costs, what it needs and who had an idea for it."
  (:require
   [clojure.string :as str]
   [research.research :as research]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.plug       :as plug]
   [sim.text       :as text]
   [sim.tools      :as tools]
   [sim.ui-state   :as ui]
   [sim.ui.go      :as go]
   [sim.ui.kit     :as kit]
   [sim.ui.layout  :as layout]
   [sim.ui.says    :as says]
   [sim.world      :as world]))

(set! *warn-on-reflection* true)

(defn- look-at! "Show node `id`." [id] (swap! ui/ui-state assoc :node id))

(defn toggle!
  "Research `node` from now on, or stop if it is already the one being researched."
  [node]
  (swap! world/world #(research/choose % (when-not (= node (research/current %)) node)))
  nil)

(defn status
  "PURE: where `node` stands: :done, :active, :ready or :locked."
  [world node]
  (cond (research/done? world node)       :done
        (= node (research/current world)) :active
        (research/available? world node)  :ready
        :else                             :locked))

(defn tiers
  "PURE: the tiers that have nodes, in order: [{:n :label :question :nodes} ...]."
  []
  (for [[n nodes] (sort-by key (group-by #(:tier (research/node-of %)) (research/nodes)))
        :let [{:keys [label question]} (defs/entry :tier n)]]
    {:n n :label label :question question :nodes (vec nodes)}))

(defn idea-line
  "PURE: who had the idea for `node`, or what would give us one; nil if nothing would."
  [world node]
  (let [{:keys [hint deed] n :count} (:idea (research/node-of node))
        saves (text/percent (defs/rule :idea-saves))]
    (if-let [{:keys [by]} (research/idea world node)]
      (str by " had an idea: " saves " less work.")
      (when hint
        (str (str/replace hint "{count}" (str n))
             (when (> (long n) 1) (str " (" (min (long n) (long (research/deed-count world deed))) " so far)"))
             ": " saves " less work.")))))

(defn looked-at
  "PURE: the node to show: the one the player chose, else what is being learned, else what could
   be."
  [world ui]
  (or (when (research/node-of (:node ui)) (:node ui))
      (research/current world)
      (first (filter #(= :ready (status world %)) (research/nodes)))
      (first (research/nodes))))

(defn- far
  "How much of the work on `node` is done, 0 to 1."
  ^double [world node]
  (let [cost (double (research/cost world node))]
    (if (or (zero? cost) (research/done? world node)) 1.0 (min 1.0 (/ (double (research/points world node)) cost)))))

(defn- entry [world node on? [x y w]]
  (let [x (long x) y (long y) w (long w) st (status world node) rect [x y w kit/button-h] f (far world node)]
    [(kit/box rect (cond on? {:fill :pick :line :pick}
                         (= :locked st) {:line :line :dashed? true :over? true}
                         :else {:fill :raise :line :line :over? true}))
     (kit/sign [(+ x 8) (+ y 6) 16 16] (case st :done :ok :locked :lock :active :go :research) (cond on? :onpick (= :locked st) :off :else :dim))
     (kit/text [(+ x 32) y (- w 40) kit/button-h] (:label (research/node-of node))
               {:bold? true :color (cond on? :onpick (= :done st) :dim (= :locked st) :off :else :ink)})
     (when (and (< 0.0 f 1.0) (not on?)) (kit/mark [(+ x 4) (- (+ y (long kit/button-h)) 5) (* f (- w 8)) 3] :calm))
     (kit/press rect #(look-at! node))]))

(defn- linked
  "`ids` as words with commas, each of which leads there."
  [ids label to]
  (interpose ", " (map (fn [id] {:s (label id) :do #(go/to! (to id))}) ids)))

(defn- about [world node [x y w]]
  (let [{:keys [unlocks]} (research/node-of node)
        st    (status world node)
        x (long x) y (long y) w (long w)
        cost  (long (research/cost world node))
        did   (min cost (long (research/points world node)))
        bench (some research/bench? (entity/buildings world))
        text  (kit/flow [x (+ y 28) w]
                        (concat ["Opens "]
                                (interpose ", " (map (fn [id]
                                                       (let [tool (tools/tool-id id)]
                                                         (if (and (go/known? tool) (not= :locked st)) {:s (defs/thing-label id) :do #(go/to! tool)} (defs/thing-label id))))
                                                     unlocks))
                                ["."]
                                (when-let [miss (seq (research/missing world node))]
                                  (concat ["\nTo be learned first: "] (linked miss #(:label (research/node-of %)) identity) ["."]))
                                (when-not (= :done st)
                                  (when-let [s (idea-line world node)] ["\n" {:s s :color :dim}]))
                                (when (and (not bench) (not= :done st))
                                  (cons "\n" (says/items world "There is no [research bench](build/research-bench) yet.")))))
        y1    (+ y 28 (long (:h text)) 8)]
    {:h     (+ (- y1 y) (if (= :done st) 0 24))
     :parts (into (conj (:parts text) (kit/text [x y w 24] (:label (research/node-of node)) {:size 20 :bold? true}))
                  (when-not (= :done st)
                    (kit/meter [x y1 w] "Learned" (far world node) :calm {:label-w 56 :value-w 112 :value (format "%d of %d" did cost)})))}))

(defn- pane [{:keys [room world ui] :as frame}]
  (when (= :research (layout/showing frame))
    (let [[x y w h :as rect] (layout/bottom-left room :research)
          x (long x) y (long y) w (long w) h (long h) p (long kit/pad)
          node  (looked-at world ui)
          ts    (tiers)
          tier  (or (some #(when (some #{node} (:nodes %)) %) ts) (first ts))
          st    (status world node)
          top   (+ y (long kit/tabs-h) p)
          foot  (- (+ y h) p (long kit/button-h))
          aw    296
          ax    (- (+ x w) p aw)
          lw    (- ax p p 1 (+ x p))]
      (kit/pane :research rect
                (concat
                 (kit/tabs [x y w] (for [{:keys [n label nodes]} ts]
                                     {:label label :on? (= n (:n tier)) :do #(look-at! (first nodes))})
                           {:fold {:open? true :do #(ui/open-pane! nil) :tip "Shut this. Esc does the same."}})
                 [(kit/text [(+ x p) (- top 4) lw 20] (:question tier) {:color :dim})]
                 (kit/fitted [:research (:n tier)] [(+ x p) (+ top 24) lw (- (+ y h) p top 24)]
                             (fn [lw]
                               (let [cw (kit/grid (- (quot (- (long lw) 8) 2) 3)) nodes (:nodes tier)]
                                 {:h     (- (* 36 (quot (inc (count nodes)) 2)) 8)
                                  :parts (into [] (comp (map-indexed (fn [i n] (entry world n (= n node) [(+ x p (* (rem (long i) 2) (+ (long cw) 8))) (+ top 24 (* 36 (quot (long i) 2))) cw])))
                                                        cat (remove nil?))
                                               nodes)})))
                 [(kit/mark [(- ax p 1) top 1 (- (+ y h) p top)] :line)]
                 (kit/fitted [:node node] [ax top aw (- foot 8 top)] (fn [w] (about world node [ax top w])))
                 (when node
                   (let [f #(toggle! node)]
                     (case st
                       :done   [(kit/sign [ax (+ foot 6) 16 16] :ok :dim)
                                (kit/text [(+ ax 24) foot 200 kit/button-h] "We know this" {:color :dim})]
                       :active (kit/button [ax foot (kit/button-w "Stop") kit/button-h] "Stop" {:do f :tip "What was learned of it is kept."})
                       :ready  (kit/button [ax foot (kit/button-w "Learn this") kit/button-h] "Learn this" {:do f})
                       (kit/button [ax foot (kit/button-w "Learn this") kit/button-h] "Learn this"
                                   {:cannot? true :tip (str "To be learned first: " (str/join ", " (map #(:label (research/node-of %)) (research/missing world node))) ".")})))))))))

(plug/add! :pane     {:id :research :order 80 :w 688 :pane pane})
(plug/add! :main-tab {:id :research :order 40 :label "Research" :sign :research})
;; A node is something that a text can lead to, as [seeds](planting).
(plug/add! :link     {:id :research :there? (comp some? research/node-of)
                      :open! (fn [id] (look-at! id) (ui/open-pane! :research))})
