(ns sim.ui.scene
  "Puts the panes on the screen and gives them the mouse.

   A pane is plugged in at the point :pane as {:id :on :pane}: (pane frame) gives a pane made with
   sim.ui.kit, several in a vector, or nil when there is nothing to show; :on is the set of
   screens that have it, #{:play} if not given. The later ones lie on top. The frame is
     :screen :room [w h] in units :tile-size
     :world  as the interface sees it: ten times a second is enough to read by, but at once
             when the game is paused or something was clicked on
     :ui     the view state (sim.ui-state) without what changes with every move of the mouse
     :wall-ms the time of the player
   A pane is made again only when one of these changed (but for the time), or what the entry
   says it goes by :also, (also frame) -> any value.

   What was drawn last is what is clicked on: click!, wheel! and the others look at those very
   panes, so what one sees and what one hits cannot differ. On top of a pane with :modal? there
   is nothing else to hit: a click beside it calls its (:outside). One with :through? is only to
   be read: the mouse does not see it.

   EXPLANATIONS open after a moment under a resting mouse, and stay while it goes over to them,
   for they may have words that explain themselves, or something to click on. Two at most.

   All but the last part of this file is pure."
  (:require
   [sim.clock    :as clock]
   [sim.defs     :as defs]
   [sim.plug     :as plug]
   [sim.text     :as text]
   [sim.ui-state :as ui]
   [sim.ui.kit   :as kit]
   [sim.ui.panel :as panel]
   [sim.ui.size  :as size])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Cursor$SystemCursor)))

(set! *warn-on-reflection* true)

;; --- which panes ------------------------------------------------------------

(defn- as-panes [made]
  (cond (nil? made) nil (map? made) [made] :else (remove nil? made)))

(defn- on-screen [screen]
  (filter #(contains? (:on % #{:play}) screen) (plug/entries :pane)))

(defn look
  "Every pane of `frame`, the topmost last."
  [frame]
  (into [] (mapcat #(as-panes ((:pane %) frame))) (on-screen (:screen frame))))

;; --- what is under the mouse --------------------------------------------------

(defn reachable
  "Those of `panes` that can be clicked on: all, or the last modal one and what lies on it."
  [panes]
  (let [i (last (keep-indexed (fn [i p] (when (:modal? p) i)) panes))]
    (remove :through? (if i (subvec (vec panes) i) panes))))

(defn under
  "The topmost of `panes` at `point`, or nil."
  [panes point]
  (last (filter #(kit/inside? (:rect %) point) (reachable panes))))

(defn- offset
  "How far a scroll part is scrolled, within what there is."
  ^double [{:keys [id h] [_ _ _ rh] :rect} scrolled]
  (max 0.0 (min (- (double h) (double rh)) (double (get scrolled id 0)))))

(defn hit
  "The last of `parts` at `point` that `want?`s, with its :rect as on the screen, or nil.
   Looks into what is scrolled."
  [parts [px py :as point] scrolled want?]
  (some (fn [{:keys [part rect] :as p}]
          (when (kit/inside? rect point)
            (if (= :scroll part)
              (or (let [off (offset p scrolled)]
                    (some-> (hit (:parts p) [px (+ (double py) off)] scrolled want?)
                            (kit/moved 0 (- off))))
                  (when (want? p) p))
              (when (want? p) p))))
        (rseq (vec parts))))

(defn- press? [p] (= :press (:part p)))
(defn- says?  [p] (or (= :explain (:part p)) (and (press? p) (:tip p))))

;; --- explanations ----------------------------------------------------------------

(def ^:const ^:private opens-after "Milliseconds the mouse has to rest." 300)
(def ^:const ^:private closes-after "And be away, so that it can go over to the explanation." 450)

(defn wanted-tips
  "The explanations there should be, outermost first, for the mouse at `point`: `open` are those
   there are, with the panes `shown` for them. Each is {:from :anchor :by :say :over?}."
  [panes open shown point scrolled]
  (let [level (last (keep-indexed (fn [i p] (when (kit/inside? (:rect p) point) i)) shown))
        found (fn [pane]
                (when-let [p (hit (:parts pane) point scrolled says?)]
                  {:from (:id pane) :anchor (:rect p) :by (:rect pane)
                   :say (or (:say p) (:tip p)) :over? (press? p)}))]
    (if level
      (let [kept (subvec (vec open) 0 (inc (long level)))
            more (when (< (count kept) 2) (found (nth shown level)))]
        (cond-> kept more (conj more)))
      (if-let [t (some-> (under panes point) found)] [t] []))))

(defn- which [tips] (mapv (juxt :from :anchor) tips))

(defn next-tips
  "`state` {:open :want :since} one frame later, when `want` is what there should be."
  [{:keys [open since] was :want} want now-ms]
  (let [now-ms (long now-ms)]
    (cond
      (= (which want) (which open)) {:open want :want want :since now-ms}   ; what it says may be new
      (not= (which want) (which was)) {:open open :want want :since now-ms}
      (<= (long (if (seq open) closes-after opens-after)) (- now-ms (long since)))
      {:open want :want want :since now-ms}
      :else {:open open :want want :since since})))

(defn tip-panes
  "The explanations `tips` as panes, none over what it explains."
  [room tips]
  (reduce (fn [shown {:keys [say anchor by over?]}]
            (conj shown (kit/tip [:tip (count shown)] room say anchor by
                                 (cons by (map :rect shown)) over?)))
          [] tips))

;; --- the edge -------------------------------------------------------------------

(defonce ^:private state
  ;; :kept {entry-id [key panes]}, :seen {:world :ms}, :panes with :tips on top, :scrolled {id units},
  ;; :paint {:value :pane} while the button is down
  (atom {:kept {} :seen nil :panes [] :tips nil :shown [] :scrolled {} :paint nil}))

(def ^:const ^:private look-every 100)

(defn- world-to-see
  "The world to show: the one there is, or for a moment longer the last one."
  [{:keys [seen]} world wall-ms]
  (if (or (nil? seen) (clock/paused?*)
          (<= (long look-every) (Math/abs (- (long wall-ms) (long (:ms seen))))))
    (if (identical? world (:world seen)) seen {:world world :ms wall-ms})
    seen))

(defn- same? [[a-world & a] [b-world & b]]
  (and (identical? a-world b-world) (= a b)))

(defn- panes-of [kept {:keys [id pane also]} {:keys [world ui room screen] :as frame}]
  (let [k     [world ui room screen (System/identityHashCode (text/made-of)) (System/identityHashCode (defs/content))
               (System/identityHashCode pane) (when also (also frame))]
        [was made] (kept id)]
    (if (and was (same? was k)) [was made] [k (vec (as-panes (pane frame)))])))

(defn- look!
  "`look`, making again only what changed."
  [screen world tile-size wall-ms]
  (let [{:keys [kept] :as s} @state
        seen   (world-to-see s world wall-ms)
        frame  {:screen screen :world (:world seen) :ui (ui/standing) :room (size/room)
                :tile-size tile-size :wall-ms wall-ms}
        now    (into [] (map (fn [e] [(:id e) (panes-of kept e frame)])) (on-screen screen))]
    (swap! state assoc :seen seen :kept (into kept now) :panes (into [] (mapcat (comp second second)) now))))

(defonce ^:private cursor (atom nil))

(defn- show-cursor! [hand?]
  (when (not= hand? @cursor)
    (reset! cursor hand?)
    (.setSystemCursor Gdx/graphics (if hand? Cursor$SystemCursor/Hand Cursor$SystemCursor/Arrow))))

(defn draw!
  "Draw all panes of `screen` under the camera of the interface. `now-ms` is the time that moves
   pictures, `wall-ms` that of the player."
  [batch screen world tile-size now-ms wall-ms]
  (let [mouse (size/mouse)
        {:keys [panes shown scrolled] :as s} (look! screen world tile-size wall-ms)
        want  (wanted-tips panes (:open (:tips s)) shown mouse scrolled)
        tips  (next-tips (or (:tips s) {:open [] :want [] :since wall-ms}) want wall-ms)
        shown (tip-panes (size/room) (:open tips))
        top   (or (under shown mouse) (under panes mouse))]
    (swap! state assoc :tips tips :shown shown)
    (doseq [p (concat panes shown)]
      (when-let [c (:cover p)] (panel/cover! batch c))
      (panel/draw-pane! batch p {:mouse (when (identical? p top) mouse) :scrolled scrolled
                                 :now-ms now-ms :world world :tile-size tile-size}))
    (show-cursor! (boolean (when top (hit (:parts top) mouse scrolled
                                          #(or (= :explain (:part %)) (and (press? %) (:do %)))))))))

(defn draw-still!
  "The same for a screen that lies under another one: nothing on it answers to the mouse."
  [batch screen world tile-size now-ms wall-ms]
  (let [{:keys [panes scrolled]} (look! screen world tile-size wall-ms)]
    (doseq [p panes]
      (panel/draw-pane! batch p {:mouse nil :scrolled scrolled :now-ms now-ms :world world :tile-size tile-size}))))

(defn stale!
  "Show what there is now, and no longer the last look at it."
  []
  (swap! state assoc :seen nil))

(defn on-pane?
  "Is there a pane at `point`, or one that must be answered first?"
  [point]
  (let [{:keys [panes shown]} @state]
    (boolean (or (under shown point) (under panes point) (some :modal? panes)))))

(defn click!
  "The mouse went down at `point`, `button` :left or :right. True if that was for the
   interface."
  [point button]
  (let [{:keys [panes shown scrolled]} @state
        tip  (under shown point)
        pane (or tip (under panes point))]
    (cond
      pane
      (let [{:keys [paint back] f :do} (hit (:parts pane) point scrolled press?)
            act (if (= :right button) back f)]
        (when act
          (when (and paint (= :left button))
            (swap! state assoc :paint {:gives (:gives paint) :pane (:id pane)}))
          (act)
          (swap! state assoc :tips nil :shown [])       ; it may be about something else now
          (stale!))
        true)

      (some :modal? panes)
      (do (when-let [f (:outside (last (filter :modal? panes)))] (f) (stale!)) true)

      :else false)))

(defn drag!
  "The mouse moved to `point` with the left button down. True while cells are painted."
  [point]
  (let [{:keys [panes scrolled paint]} @state]
    (boolean
     (when paint
       (when-let [pane (under panes point)]
         (let [{:keys [value] change :set!} (:paint (hit (:parts pane) point scrolled press?))]
           (when (and change (= (:pane paint) (:id pane)) (not= value (:gives paint)))
             (change (:gives paint))
             (stale!))))
       true))))

(defn release! "The button is up again." [] (swap! state assoc :paint nil))

(def ^:const ^:private wheel-step 48)

(defn wheel!
  "The wheel turned by `amount` at `point`. True if it was over a pane: that scrolls, if there is
   anything to scroll."
  [point amount]
  (let [{:keys [panes shown scrolled]} @state]
    (when-let [pane (and (not (under shown point)) (under panes point))]
      (when-let [{:keys [id] :as p} (hit (:parts pane) point scrolled #(= :scroll (:part %)))]
        (let [most (- (long (:h p)) (long (nth (:rect p) 3)))]
          (swap! state assoc-in [:scrolled id]
                 (max 0 (min most (+ (long (offset p scrolled)) (* (long wheel-step) (long (Math/signum (double amount))))))))))
      true)))

(defn scroll-to-top! [id] (swap! state update :scrolled dissoc id))
