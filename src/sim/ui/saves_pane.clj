(ns sim.ui.saves-pane
  "The page of the menu with all colonies that are saved, to open or to delete one, and the notice that one could not be
   saved. What there is of saves says sim.keeping."
  (:require
   [clojure.string   :as str]
   [sim.app          :as app]
   [sim.keeping      :as keeping]
   [sim.mods         :as mods]
   [sim.plug         :as plug]
   [sim.render.photo :as photo]
   [sim.save         :as save]
   [sim.ui-state     :as ui]
   [sim.ui.kit       :as kit]
   [sim.ui.layout    :as layout])
  (:import
   (java.time Instant LocalDate ZoneId ZonedDateTime)
   (java.time.format DateTimeFormatter FormatStyle)))

(set! *warn-on-reflection* true)

(defn- people [n] (if (= 1 n) "1 person" (str n " people")))

(defn in-short
  "\"Red Hollow, day 12, 5 people\""
  [{:keys [name day] n :people}]
  (str name ", day " day ", " (people n)))

(defn option
  "The button of a menu that opens the page."
  []
  (cond-> {:label "Load" :do #(ui/open-menu-page! :saves)}
    (empty? (keeping/all-saves)) (assoc :cannot? true :tip "Nothing is saved yet.")))

;; --- when ----------------------------------------------------------------------------

(defn- plain
  "`s` with common spaces: the letters of the interface have no others."
  [s]
  (str/replace s #"[\u00a0\u202f]" " "))

(defn when-saved
  "\"Today, 14:32\", for the time `at` when it is `now`, both in milliseconds. Hours and dates are written as this
   computer does."
  [at now]
  (let [zone (ZoneId/systemDefault)
        local (fn ^ZonedDateTime [ms] (.atZone (Instant/ofEpochMilli (long ms)) zone))
        then (local at)
        day  (.toLocalDate ^ZonedDateTime then)
        today (.toLocalDate ^ZonedDateTime (local now))]
    (plain (str (condp = day
                  today                            "Today"
                  (.minusDays ^LocalDate today 1)  "Yesterday"
                  (.format ^LocalDate day (DateTimeFormatter/ofLocalizedDate FormatStyle/MEDIUM)))
                ", " (.format ^ZonedDateTime then (DateTimeFormatter/ofLocalizedTime FormatStyle/SHORT))))))

;; --- the page -------------------------------------------------------------------------

(def ^:const ^:private row-h 88)
(def ^:const ^:private picture-w 128)
(def ^:const ^:private picture-h 72)

(defn- why-not
  "Why a save cannot be opened, or nil as far as one can tell."
  [{:keys [version]} damaged?]
  (cond damaged?                                             "It could not be opened."
        (nil? version)                                       nil
        (< (long version) (long save/version)) "From an older version of the game."
        (> (long version) (long save/version)) "From a newer version of the game."))

(defn warning
  "What to know of a save before one opens it, or nil. It can be opened all the same."
  [{:keys [undrawn? mods]}]
  (let [missing (mods/missing mods)]
    (cond undrawn?      "The game stopped while it drew this one."
          (seq missing) (str (if (next missing) "Mods" "Mod") " missing: " (str/join ", " missing)))))

(defn- row
  "One save, `entry`, from [x y] on. `asked?` is it the one that is to be deleted?"
  [[x y w] {:keys [slot name kind saved-at day time] n :people :as entry} damaged? asked? now]
  (let [x (long x) y (long y) w (long w)
        why  (why-not entry damaged?)
        said (cond asked? "This cannot be undone." why why :else (warning entry))
        tx   (+ x 8 (long picture-w) 12)
        by   (+ y (long (kit/grid (quot (- (long row-h) 8 (long kit/button-h)) 2))))
        [yes no] (if asked? ["Delete for good" "Keep"] ["Open" "Delete"])
        nw   (kit/button-w no) yw (kit/button-w yes)
        nx   (- (+ x w) 8 nw) yx (- nx 8 yw)
        tw   (- yx 12 tx)
        frame [(+ x 8) (+ y 4) picture-w picture-h]]
    (concat
     [(kit/box [x y w (- (long row-h) 8)] {:fill :raise :line :line})
      (kit/box frame {:fill :sunk})
      {:part :paint :rect frame :draw (fn [batch rect _] (photo/draw-saved! batch rect slot))}
      (kit/text [tx (+ y 8) tw 24] (or name slot) {:size 20 :bold? true})
      (kit/text [tx (+ y 32) tw 20] (if day (str "Day " day ", " (when time (str time ", ")) (people n)) "Nothing more is known of it.") nil)
      (if said
        (kit/text [tx (+ y 52) tw 20] said {:color :warn})
        (kit/text [tx (+ y 52) tw 20] (str (when-saved saved-at now) (when (= :by-hand kind) ", saved by hand")) {:color :dim}))]
     (if asked?
       (concat (kit/button [yx by yw kit/button-h] yes {:delete? true :do #(do (keeping/delete! slot) (ui/ask-to-delete! nil))})
               (kit/button [nx by nw kit/button-h] no {:do #(ui/ask-to-delete! nil)}))
       (concat (kit/button [yx by yw kit/button-h] yes (if why {:cannot? true :tip why} {:do #(app/open-save! entry)}))
               (kit/button [nx by nw kit/button-h] no {:delete? true :do #(ui/ask-to-delete! slot)}))))))

(defn page
  "PURE: the page in a `room` with `saves`, of which `damaged?` says which are, and `asked` is the slot of the one that is to be
   deleted. `foot` is a line under them, or nil."
  [[_ rh :as room] saves damaged? asked foot now]
  (let [w 680 p 16 inner (- w p p)
        around (+ (long kit/tabs-h) p p (long kit/button-h) p)
        ;; as high as they are, up to what there is room for
        list-h (min (- (long rh) 48 around) (max 40 (- (* (long row-h) (count saves)) 8)))
        list-h (* 4 (quot (long list-h) 4))
        [x y :as rect] (layout/middle room w (+ around list-h))
        x (long x) y (long y) top (+ y (long kit/tabs-h) p)
        by (- (+ y around list-h) p (long kit/button-h))
        back (kit/button-w "Back")]
    (kit/pane :saves rect {:modal? true}
              (concat
               (kit/tabs [x y w] [{:label "Saved colonies" :on? true :do (fn [])}])
               (if (empty? saves)
                 [(kit/text [(+ x p) top inner 24] "Nothing is saved yet." {:color :dim})]
                 (kit/fitted :saves [(+ x p) top inner list-h]
                             (fn [w]
                               {:h     (- (* (long row-h) (count saves)) 8)
                                :parts (mapcat (fn [i {:keys [slot] :as entry}]
                                                 (row [(+ x p) (+ top (* (long row-h) (long i))) (- (long w) (if (< (long w) inner) 4 0))]
                                                      entry (damaged? slot) (= slot asked) now))
                                               (range) saves)})))
               (kit/button [(+ x p) by back kit/button-h] "Back" {:do #(ui/open-menu-page! nil)})
               (when foot [(kit/text [(+ x p back 16) by (- inner back 16) kit/button-h] foot {:color :dim})])))))

(defn- foot
  "What becomes of the game that is played when one opens another."
  []
  (cond (or (not (keeping/on?)) (not (keeping/playing?))) nil
        (keeping/crashed?) "The colony that has stopped is not saved again."
        :else              "The colony you are playing is saved first."))

;; --- what went wrong ------------------------------------------------------------------

(defn notice
  "PURE: says in `room` that the last save came to nothing, and `why`. If the colony has been left, `left?`, there is a
   button to try again, and nothing else can be done before."
  [room {:keys [name why left?]}]
  (let [w 456 p (long kit/pad) inner (- w p p)
        text-at (fn [x y] (kit/flow [(+ (long x) p) (+ (long y) p 28) inner]
                       [(if left?
                          (str "Make room on the disk and try again. Until then " name " is only in this program, and lost once it is closed.\n")
                          "What has happened since the last save is only in this window.\n")
                        {:s (kit/shortened why) :color :dim}]))
        h  (kit/grid (+ p 28 (long (:h (text-at 0 0))) 8 (long kit/button-h) p))
        [x middle] (layout/middle room w h)
        x (long x) y (if left? (long middle) 100)      ; else where a crash is told of, after which nothing is saved
        text (text-at x y)
        by (- (+ y h) p (long kit/button-h))
        bw (kit/button-w (if left? "Let it go" "Close")) aw (kit/button-w "Try again")]
    (kit/pane :save-trouble [x y w h] {:modal? (boolean left?)}
              (concat [(kit/mark [x y 4 h] :bad)
                       (kit/sign [(+ x p) (+ y p) 16 24] :alert :bad)
                       (kit/text [(+ x p 24) (+ y p) (- inner 24) 24] (if left? "The colony you left is not saved" "The colony could not be saved") {:size 20 :bold? true})]
                      (:parts text)
                      (when left? (kit/button [(- (+ x w) p bw 8 aw) by aw kit/button-h] "Try again" {:on? true :do #(keeping/try-again!)}))
                      (kit/button [(- (+ x w) p bw) by bw kit/button-h] (if left? "Let it go" "Close")
                                  (cond-> {:do #(keeping/forget-trouble!)} left? (assoc :delete? true)))))))

(plug/add-all! :pane
  [{:id :saves :order 250 :on #{:main-menu :pause-menu}
    :pane (fn [{:keys [room screen ui wall-ms]}]
            (when (= :saves (:menu-page ui))
              (assoc (page room (keeping/all-saves) keeping/damaged? (:deleting ui) (foot) wall-ms)
                     :cover (if (= :main-menu screen) :night :veil))))
    :also (fn [_] [(keeping/all-saves) (foot)])}
   {:id :save-trouble :order 270 :on #{:play :main-menu :pause-menu}
    :pane (fn [{:keys [room screen]}]
            (when-let [{:keys [left?] :as trouble} (keeping/trouble)]
              (cond-> (notice room trouble) left? (assoc :cover (if (= :main-menu screen) :night :veil)))))
    :also (fn [_] (keeping/trouble))}])
