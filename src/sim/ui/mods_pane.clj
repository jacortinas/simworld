(ns sim.ui.mods-pane
  "The page of the menu about mods: everything two of them disagree about, with whose word holds, to change at any time;
   which were left out, and why; and which are in the game, each to be trusted or not. What there is of mods says sim.mods,
   the words for a disagreement sim.ui.mods-notice."
  (:require
   [sim.mods           :as mods]
   [sim.plug           :as plug]
   [sim.reload         :as reload]
   [sim.ui-state       :as ui]
   [sim.ui.kit         :as kit]
   [sim.ui.layout      :as layout]
   [sim.ui.mods-notice :as notice]))

(set! *warn-on-reflection* true)

(defn option
  "The button of a menu that opens the page."
  []
  (let [open (count (remove :holds (mods/disagreements)))]
    (cond-> {:label "Mods" :do #(ui/open-menu-page! :mods)}
      (pos? open) (assoc :note (str "Mods disagree about " (if (= 1 open) "one thing" (str open " things")))))))

;; What stands on the page, one under the other: each is a function of [x y w] that gives {:h :parts}.

(defn- head [s]
  (fn [[x y w]] {:h 32 :parts [(kit/box [x y w 28] {:line :line :sides #{:bottom}}) (kit/text [x y w 24] s {:bold? true})]}))

(defn- space [h] (fn [_] {:h h}))

(defn- said [& items] (fn [[x y w]] (kit/flow [x y w] items {:color :dim})))

(defn- disagreement
  "One of them, with a button for each who could have their way."
  [{:keys [wants holds trusted?] :as clash} decide!]
  (fn [[x y w]]
    (let [x (long x) y (long y) w (long w)
          button (fn [who]
                   (let [want (first (filter #(= who (:by %)) wants))]
                     {:label (if want (str who ": " (notice/briefly want)) (str "The game: " (notice/as-it-was clash)))
                      :tip   (if want (str who " " (notice/wants want) ".") "As it is without what these mods say of it.")
                      :on?   (= who holds)
                      :do    #(decide! clash who)}))
          rows   (notice/in-rows w (map button (notice/who-could clash)))
          row-h  (+ (long kit/button-h) 4)
          state  (cond trusted? "By trust"
                       holds    "You picked"
                       :else    (str "Not settled, so " (if (some #{:nobody} (notice/who-could clash)) "the game's own" "it is there")))
          sw     (kit/width-of state)]
      {:h     (+ 28 (* row-h (count rows)) 12)
       :parts (concat [(kit/text [x y (- w sw 12) 24] (notice/what clash) {:bold? true})
                       (kit/text [(- (+ x w) sw) y sw 24] state {:color (if holds :dim :warn)})]
                      (mapcat (fn [i row] (kit/choice [x (+ y 28 (* row-h (long i))) w kit/button-h] row)) (range) rows))})))

(defn- left-out [{:keys [name why]}]
  (fn [[x y w]]
    (let [{:keys [h parts]} (kit/flow [(+ (long x) 24) y (- (long w) 24)] [{:s name :bold? true} {:s (str ": " (kit/shortened why)) :color :dim}])]
      {:h (+ (long h) 8) :parts (cons (kit/sign [x (+ (long y) 2) 16 16] :alert :warn) parts)})))

(defn- in-the-game [name version trusted? trust!]
  (let [label "Always trust", tw (kit/grid (+ 24 (kit/width-of label)))]
    (fn [[x y w]]
      {:h     28
       :parts (cons (kit/text [x y (- (long w) tw 12) 24] (str name (when version (str " " version))))
                    (kit/tick [(- (+ (long x) (long w)) tw) y tw 24] label trusted? #(trust! name (not trusted?))
                              {:tip (str "Where mods disagree and you have picked nothing, have it as " name " wants it.")}))})))

(defn- laid-out [[x y w] blocks]
  (reduce (fn [{:keys [h parts]} block]
            (let [made (block [x (+ (long y) (long h)) w])]
              {:h (+ (long h) (long (:h made))) :parts (into parts (:parts made))}))
          {:h 0 :parts []} blocks))

(defn page
  "PURE: the page in a `room` about the mods called `names`, their `versions`, {name version}, those of them that are `trusted`, those `out`, [{:name :why} ...],
   and what they disagree about, `clashes` (sim.mods/disagreements). A button there calls (`decide!` clash who), a tick
   (`trust!` name on?), and the one that loads them all again (`again!`). `cover` is what lies over the screen behind it."
  [[_ rh :as room] {:keys [names versions trusted out clashes cover] :or {cover :night}} {:keys [decide! trust! again!]}]
  (let [w 680 p 16 inner (- w p p)
        open   (count (remove :holds clashes))
        blocks (concat
                (when (seq clashes)
                  (concat [(head (str "Where they disagree" (when (pos? open) (str ", " open " not settled"))))]
                          (map #(disagreement % decide!) clashes)))
                (when (seq out)
                  (concat [(head "Left out, for a fault of theirs")] (map left-out out) [(space 12)]))
                (when (seq names)
                  (cons (head "In the game") (map #(in-the-game % (get versions %) (contains? trusted %) trust!) names)))
                (when (and (empty? names) (empty? out))
                  [(said "There are no mods. A mod is a folder: put it into the folder \"mods\" beside your saves, and press Load again.\n\n"
                         "Take mods only from people you trust. One can do to this computer whatever the game itself can.")]))
        around (+ (long kit/tabs-h) p p (long kit/button-h) p)
        list-h (* 4 (quot (min (- (long rh) 48 around) (long (kit/grid (:h (laid-out [0 0 inner] blocks))))) 4))
        [x y :as rect] (layout/middle room w (+ around list-h))
        x (long x) y (long y) top (+ y (long kit/tabs-h) p)
        by (+ top list-h p) back (long (kit/button-w "Back")) load-w (long (kit/button-w "Load again"))]
    (kit/pane :mods rect {:modal? true :cover cover}
              (concat (kit/tabs [x y w] [{:label "Mods" :on? true :do (fn [])}])
                      (kit/fitted :mods [(+ x p) top inner list-h] #(laid-out [(+ x p) top %] blocks))
                      (kit/button [(+ x p) by back kit/button-h] "Back" {:do #(ui/open-menu-page! nil)})
                      (kit/button [(- (+ x w) p load-w) by load-w kit/button-h] "Load again"
                                  {:do again! :tip "Load all mods from their files, also in the middle of a colony. If one has a fault, all stays as it is. F8"})
                      (when (seq clashes)
                        [(kit/text [(+ x p back 16) by (- inner back load-w 32) kit/button-h]
                                   "What you pick holds for all your colonies." {:color :dim})])))))

(defn- standing []
  {:names (mods/names) :versions (mods/versions) :trusted (mods/trusted) :out (mods/left-out) :clashes (mods/disagreements)})

(plug/add! :pane {:id :mods :order 250 :on #{:main-menu :pause-menu}
                  :pane (fn [{:keys [room ui screen]}]
                          (when (= :mods (:menu-page ui))
                            (page room (assoc (standing) :cover (if (= :main-menu screen) :night :veil))
                                  {:decide! mods/decide! :trust! mods/trust! :again! reload/now!})))
                  :also (fn [_] (standing))})
