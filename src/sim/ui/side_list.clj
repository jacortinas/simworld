(ns sim.ui.side-list
  "The list at the right: what goes on, in four groups, the most urgent first.

     Needs you    what is wrong (sim.alerts), and those who wait for an answer
     Under way    what is being built, learned and grown (sim.under-way)
     News         letters, the newest first (sim.letters)
     Suggestions  what one could do now (alerts that are :advice)

   A line has a click that leads to what it is about, and explains itself. `N` goes through all
   that needs the player, one after the other; nothing moves the camera by itself.

   When there is little room the groups get it in that order: the last ones show what still
   fits, or their head only. What needs the player is never folded away for want of room, only
   scrolled."
  (:require
   [sim.alerts       :as alerts]
   [sim.calendar     :as calendar]
   [sim.command      :as command]
   [sim.letters      :as letters]
   [sim.plug         :as plug]
   [sim.record.words :as words]
   [sim.under-way    :as under-way]
   [sim.ui-state     :as ui]
   [sim.ui.go        :as go]
   [sim.ui.kit       :as kit]
   [sim.ui.layout    :as layout]
   [sim.ui.says      :as says]
   [sim.world        :as world]
   [sim.zone         :as zone]))

(set! *warn-on-reflection* true)

;; --- what there is ---------------------------------------------------------------

(def ^:private tones {:critical :bad :warn :warn :note :off :advice :off})

(defn- asks? [letter] (some? (:joiner letter)))

(defn- letter-line [world {:keys [id tick] :as letter}]
  (let [kind (letters/envelope letter)]
    {:key   [:letter id]
     :label (first (letters/titles letter))
     :shorter (rest (letters/titles letter))
     :sign  :letter
     :tone  (case kind :good :good :threat :bad (if (asks? letter) :warn :off))
     :value (if (asks? letter)
              (when-let [until (:expires letter)] (calendar/span (- (long until) (long (:clock world 0)))))
              (let [then {:clock tick}]
                (if (= (calendar/day then) (calendar/day world)) (calendar/clock-label then) (calendar/day-label then))))
     :title (letters/title letter)
     :lines [(words/said world letter)
             (if (asks? letter) "Click to answer." "Click to read it, right click to put it away.")]
     :to    (if (asks? letter) [:answer id] [:letter id])
     :put-away (when-not (asks? letter) id)}))

(defn- alert-line [{:keys [id label shorter value severity sign says pawn-ids thing-ids cells tab go] on-map :map}]
  {:key   (cond-> [:alert id] on-map (conj on-map))
   :label label :shorter shorter :sign sign :value value :tone (tones severity)
   :title label :lines [says]
   :steps (mapv #(cond-> % on-map (assoc :map on-map :key (conj (:key %) on-map)))
                (cond (seq pawn-ids)  (map (fn [p] {:key [id p] :to [:person p tab]}) pawn-ids)
                      (seq thing-ids) (map (fn [e] {:key [id e] :to [:entity e]}) thing-ids)
                      (seq cells)     (map (fn [c] {:key [id c] :to [:cell c]}) cells)
                      :else           [{:key [id nil] :to (if go [:open go] [:nowhere])}]))})

(defn needs
  "PURE: the lines of what needs the player, the worst first. Who asks something comes after those
   who are in danger of their life."
  [world]
  (let [[dire rest] (split-with #(= :critical (:severity %)) (remove #(= :advice (:severity %)) (alerts/everywhere world)))
        asking      (for [l (letters/letters world) :when (asks? l)
                          :let [line (letter-line world l)]]
                      (assoc line :steps [{:key (:key line) :to (:to line)}]))]
    (vec (concat (map alert-line dire) asking (map alert-line rest)))))

(defn groups
  "PURE: the groups that have anything in them, {:id :label :lines}."
  [world]
  (->> [{:id :needs     :label "Needs you"   :lines (needs world)}
        {:id :under-way :label "Under way"   :lines (mapv (fn [l] (assoc l :tone nil :title (:label l) :to (:go l))) (under-way/work world))}
        {:id :news      :label "News"        :lines (mapv #(letter-line world %) (rseq (vec (remove asks? (letters/letters world)))))}
        {:id :advice    :label "Suggestions" :lines (mapv alert-line (filter #(= :advice (:severity %)) (alerts/everywhere world)))}]
       (filterv (comp seq :lines))))

;; --- where a click leads -----------------------------------------------------------

(defn- lead! [[what id tab] tile-size]
  (case what
    :person  (go/person! id tab tile-size)
    :entity  (do (ui/put-tool-away!) (ui/select! id) (go/show! tile-size id))
    :zone    (do (ui/put-tool-away!) (ui/select-zone! id)
                 (when-let [z (zone/zone @world/world id)]
                   (go/show! tile-size (first (sort (:cells z))))))
    :cell    (go/show! tile-size id)
    :open    (go/to! id)
    :letter  (ui/set-open-letter! id)
    :answer  (let [{:keys [targets at] :as letter} (letters/by-id @world/world id)]
               (go/to-map! (:map letter 1))
               (apply go/show! tile-size (cond->> targets at (cons at)))
               (ui/set-open-letter! id))
    nil))

(defn after
  "PURE: the one of `steps` that comes after the one with `key`, all round; the first if that is
   not among them."
  [steps key]
  (when (seq steps)
    (let [i (first (keep-indexed (fn [i s] (when (= key (:key s)) i)) steps))]
      (nth steps (if i (mod (inc (long i)) (count steps)) 0)))))

(defn- take-step! [steps tile-size]
  (when-let [{:keys [key to] on-map :map} (after steps (ui/last-need))]
    (when on-map (go/to-map! on-map))
    (ui/set-last-need! key)
    (lead! to tile-size)))

(defn next-need!
  "Go to the next of all that needs the player."
  [tile-size]
  (take-step! (mapcat :steps (needs @world/world)) tile-size))

;; --- the pane --------------------------------------------------------------------

(def ^:const ^:private row-h 24)

(defn share-out
  "PURE: how many rows each of `groups` shows when there are `rows` rows in all, heads included:
   [n ...], less than it has where it has to be scrolled, 0 where only its head is there.
   `shut?` says which the player has folded."
  [groups shut? rows]
  (first
   (reduce (fn [[out left] {:keys [id lines]}]
             (let [n    (count lines)
                   left (long left)
                   gets (cond (shut? id)                       0
                              (<= n left)                      n
                              (or (= :needs id) (<= 2 left))   (max 0 left)
                              :else                            0)]
               [(conj out gets) (- left gets)]))
           [[] (- (long rows) (count groups))] groups)))

(defn- item [{:keys [world tile-size]} {:keys [label shorter sign value tone progress title lines to steps put-away]} [x y w]]
  (let [x (long x) y (long y) w (long w) rect [x y w row-h]
        value (str value)
        vw (if (seq value) (kit/width-of value 14 false) 0)
        lw (- w 44 vw (if (pos? vw) 8 0))
        labels (cons label shorter)
        label  (or (some #(when (<= (double (kit/width-of % 14 false)) lw) %) labels) (last labels))]
    (remove nil?
            [(kit/box rect {:over? true})
             (when tone (kit/mark [x (+ y 2) 4 (- (long row-h) 4)] tone))
             (kit/sign [(+ x 12) (+ y 4) 16 16] sign (if (#{nil :off} tone) :dim tone))
             (kit/text [(+ x 36) y lw row-h] label {:size 14})
             (when (pos? vw) (kit/text [(- (+ x w) 8 vw) y vw row-h] value {:size 14 :color :dim}))
             (when progress (kit/mark [(+ x 36) (- (+ y (long row-h)) 3) (- w 44) 2] :sunk))
             (when (and progress (pos? (double progress)))
               (kit/mark [(+ x 36) (- (+ y (long row-h)) 3) (* (- w 44) (min 1.0 (double progress))) 2] :calm))
             (kit/explain rect #(says/told world {:title title :lines lines}))
             (kit/press rect #(if steps (take-step! steps tile-size) (lead! to tile-size))
                        (when put-away {:back #(command/dismiss-letter! put-away)}))])))

(defn- head [{:keys [id label lines]} shown shut? [x y w]]
  (let [x (long x) y (long y) w (long w)
        n (str (count lines)) nw (kit/width-of n 14 true)
        lw (kit/width-of label 14 true)
        open? (pos? (long shown))]
    (concat
     [(kit/box [x y w row-h] {:fill :sunk :over? true})
      (kit/sign [(+ x 8) (+ y 6) 12 12] (if open? :unfolded :folded) :dim 12)
      (kit/text [(+ x 24) y lw row-h] label {:size 14 :bold? true})
      (kit/text [(- (+ x w) 8 nw) y nw row-h] n {:size 14 :bold? true :color (if (= :needs id) (or (some #{:bad :warn} (map :tone lines)) :dim) :dim)})
      (kit/press [x y w row-h] #(ui/toggle-group! id)
                 (when (and (not open?) (not shut?)) {:tip "There is no room for these now. Close a pane or fold another group."}))]
     (when (= :needs id) (kit/key-cap [(+ x (long (kit/grid (+ 32 lw)))) (+ y 4)] "N")))))

(defn- pane [{:keys [room world ui] :as frame}]
  (let [groups (groups world)
        shut?  (set (:folded ui))
        [x y w most] (layout/side-list room (layout/showing frame) (:short? ui))
        shows  (share-out groups shut? (quot (long most) (long row-h)))
        x      (long x) w (long w)
        [parts y1]
        (reduce (fn [[parts y] [{:keys [id lines] :as g} n]]
                  (let [y (long y) n (long n) h (* n (long row-h))
                        body [x (+ y (long row-h)) w h]]
                    [(-> parts
                         (into (head g n (shut? id) [x y w]))
                         (into (when (pos? n)
                                 (kit/fitted [:list id] body
                                             (fn [w] {:h     (* (count lines) (long row-h))
                                                      :parts (into [] (comp (map-indexed (fn [i l] (item frame l [x (+ y (long row-h) (* (long i) (long row-h))) w]))) cat)
                                                                   lines)})))))
                     (+ y (long row-h) h)]))
                [[] y] (map vector groups shows))]
    (when (seq groups)
      (kit/pane :list [x y w (- (long y1) (long y))] parts))))

(plug/add! :pane {:id :list :order 60 :pane pane :ahead alerts/everywhere})
