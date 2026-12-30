(ns sim.saves
  "The saves of the player: which there are, one more, one less.

   A save is up to three files of one name in the folder of sim.save: the world, NAME.npy; beside it
   NAME.edn with what a list says of it, so that nobody has to open a world for that; and NAME.png, how it looked.
   Only the first one has to be there. Without the second it is listed by the name of the file.

   A save is of :kind :own, made by the game itself, of which a few are kept (`tidy!`), or
   :by-hand, which stay until the player deletes them. All of a colony have its :game-id, which
   nothing else is for: no rule of the game may read it.

   A LINE is one way that a colony has gone. Whoever goes back to an old save and plays on from there has the
   same colony twice, and wants to keep both, so each line has a few saves of its own. The :line of a save is a number,
   and stands in the small file alone: a world does not know its line. The first line of a colony has none, and neither
   have saves from before there were lines, which count as one. Playing on without a mod is another way as well: what came of
   that mod is gone there, and the saves that still have it must not make room for those that have not.

   A save that could not be drawn says so too, :undrawn?. It is whole, and may be opened again with a
   later version of the game, but Continue leaves it out until somebody has.

   Everything here works on files at once and in the thread that calls it. sim.keeping is who calls."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.calendar    :as calendar]
   [sim.maps        :as maps]
   [sim.mods        :as mods]
   [sim.save        :as save])
  (:import
   (java.awt.image BufferedImage)
   (java.io ByteArrayOutputStream File)
   (javax.imageio ImageIO)))

(set! *warn-on-reflection* true)

(def ^:const own-kept "So many of its own the game keeps of every line of a colony, as many as RimWorld of a colony. See `tidy!`." 5)

(defn- file ^File [slot ending] (io/file save/*save-dir* (str slot ending)))

(defn picture-file
  "Where the picture of a save is, if it has one."
  ^File [slot]
  (let [f (file slot ".png")] (when (.exists f) f)))

;; ---------------------------------------------------------------------------
;; Which there are
;; ---------------------------------------------------------------------------

(def ^:private ^:const the-end 4102444800000)                               ; the year 2100
(defn- a-time? [ms] (and (int? ms) (<= 0 (long ms) (long the-end))))

(defn- told
  "What the small file beside `slot` says, nil if there is none that makes sense."
  [slot]
  (try (let [m (edn/read-string (slurp (file slot ".edn")))]
         (when (and (map? m) (int? (:version m)) (a-time? (:saved-at m)) (string? (:name m)))
           (cond-> m (not (a-time? (:opened-at m))) (dissoc :opened-at))))
       (catch Throwable _ nil)))             ; an error too: one that is nested without end overflows the stack

(defn all
  "All saves, the newest first: [{:slot :kind :game-id :version :saved-at :name :day :time :people :camera} ...]. One that
   nothing is told of has only a :slot and :saved-at. What the clock keeps of a crash is not among them."
  []
  (->> (.listFiles (io/file save/*save-dir*))
       (keep (fn [^File f]
               (let [n (.getName f)]
                 (when (and (str/ends-with? n ".npy") (not (str/starts-with? n "crash-")) (.isFile f))
                   (let [slot (subs n 0 (- (count n) 4))]
                     (merge {:saved-at (let [ms (.lastModified f)] (if (a-time? ms) ms 0))} (told slot) {:slot slot}))))))
       (sort-by :slot)
       (sort-by :saved-at >)
       vec))

(defn- played-at "When the player was last in the game of `entry`, as far as it knows." ^long [{:keys [saved-at opened-at]}]
  (max (long saved-at) (long (or opened-at 0))))

(defn latest
  "The save to go on with, of those in `entries`: the one that was written or opened last, if this version of the game
   can open and draw it, as far as one can tell without trying."
  [entries]
  (->> entries (filter #(and (= save/version (:version %)) (not (:undrawn? %)))) (sort-by played-at >) first))

;; ---------------------------------------------------------------------------
;; One more, one less
;; ---------------------------------------------------------------------------

(defn delete!
  "Take the save `slot` away for good, if there is one."
  [slot]
  (when (some #(= slot (:slot %)) (all))
    ;; The world last: as long as that is there, so is the save.
    (doseq [ending [".png" ".edn" ".npy"]] (io/delete-file (file slot ending) true))))

(defn- after-all
  "The time `at`, or a little later if there are saves from after it, as the clock of this computer was ahead once: the
   last is always the last. A date in the very last year there is was no clock, and nothing could come after it."
  [at]
  (transduce (comp (map played-at) (filter #(< (long %) (- (long the-end) 31536000000))) (map inc)) max (long at) (all)))

(defn- tell! "Write what a list says of the save `slot`." [slot m]
  (save/put! (str (file slot ".edn")) (.getBytes (pr-str m) "UTF-8")))

(defn opened!
  "Write down that the save `slot` was gone on with, at the time `at` (see `after-all`): whoever leaves it as it was
   wants to come back to it. So it can be drawn."
  [slot at]
  (when-let [m (told slot)] (tell! slot (-> m (assoc :opened-at (after-all at)) (dissoc :undrawn?)))))

(defn undrawn! "Write down that the save `slot` could not be drawn." [slot]
  (when-let [m (told slot)] (tell! slot (assoc m :undrawn? true))))

(defn colony-name [world]
  (or (:colony-name (maps/view world (maps/home world))) "A colony without a name"))

(defn- about
  "What a list says of `world`."
  [world]
  {:version save/version
   :game-id (:game-id world)
   :name    (colony-name world)
   :clock   (:clock world 0)
   :day     (inc (calendar/day world))
   :time    (calendar/clock-label world)
   :people  (count (maps/colonists world))
   :mods    (:mods world)})

(defn- png
  "The bytes of a picture file for {:w :h :rgba}, whose rows go from the foot up, as they come from the graphics card."
  ^bytes [{:keys [w h ^bytes rgba]}]
  (let [w (long w) h (long h)
        image (BufferedImage. w h BufferedImage/TYPE_INT_RGB)
        part  (fn ^long [^long i] (bit-and 0xff (aget rgba i)))
        out   (ByteArrayOutputStream.)]
    (dotimes [y h]
      (dotimes [x w]
        (let [i (* 4 (+ x (* w (- h 1 y))))]
          (.setRGB image x y (unchecked-int (bit-or (bit-shift-left (long (part i)) 16)
                                                    (bit-shift-left (long (part (+ i 1))) 8)
                                                    (long (part (+ i 2)))))))))
    (ImageIO/write image "png" out)
    (.toByteArray out)))

(defn- game-time
  "How far the colony of `entry` had come, in ticks. Those from before that was written down have the day and the hour."
  ^long [{:keys [clock day time]}]
  (let [[_ h m] (when (string? time) (re-matches #"(\d\d?):(\d\d)" time))]
    (cond (int? clock) (long clock)
          (int? day)   (calendar/tick-of (dec (max 0 (min (long day) 1000000))) (if h (+ (double (parse-long h)) (/ (double (parse-long m)) 60.0)) 0))
          :else        0)))

(defn entry "What is known of the save `slot`, as in `all`, or nil." [slot]
  (some-> (told slot) (assoc :slot slot)))

(defn- of-line [id line entries] (filter #(and (= id (:game-id %)) (= line (:line %))) entries))

(defn- end-of-line?
  "Is `from`, a save that may be deleted by now, the latest of its line: was none of it written later, and has none come
   further? Both, as the saves from before there were lines may be of several."
  [id {:keys [slot line saved-at] :as from}]
  (not-any? #(and (not= slot (:slot %))
                  (or (> (long (:saved-at %)) (long (or saved-at 0))) (> (game-time %) (game-time from))))
            (of-line id line (all))))

(defn- lacks-mods?
  "Was `from` played with a mod that `world` is played without?"
  [world from]
  (boolean (seq (mods/without (:mods from) (:mods world)))))

(defn- tidy!
  "Of the `line` of the game `id` only a few of its own stay, those in which the colony had come furthest, and nothing half
   written of the game. Never those in `spared`, and the one just written has to be of them: it is what the player was at last.
   OURS: RimWorld keeps those written last, and knows no lines. There whoever goes back to an old save to look at it, and
   leaves it five times, has lost the colony they were at."
  [id line spared]
  (doseq [{:keys [slot]} (->> (of-line id line (all))
                              (filter #(= :own (:kind %)))
                              (sort-by game-time >)
                              (drop own-kept))
          :when (not (contains? spared slot))]
    (delete! slot))
  (doseq [^File f (.listFiles (io/file save/*save-dir*)) :let [n (.getName f)]
          :when (and (str/starts-with? n (str id)) (str/ends-with? n ".part"))]
    (io/delete-file f true)))

(defn add!
  "Write one more save of `world`, whose game has to have a :game-id. opts:
     :kind    :own or :by-hand
     :at      the time, in milliseconds, see `after-all`
     :camera  where the player looks
     :picture {:w :h :rgba}, how it looks there, or nil
     :undrawn? true if it could not be drawn
     :from    the save that `world` was played on from, as in `all`, nil for a new colony. If that is the latest of its line,
              and no mod it had is missing now, this one is of the same line, and else the first of a new one
     :spare   a slot that has to stay whatever its age, as somebody is about to open it
   Returns its slot."
  [world {:keys [kind at camera picture spare undrawn? from]}]
  (let [id   (:game-id world)
        at   (after-all at)
        line (if (or (nil? from) (and (end-of-line? id from) (not (lacks-mods? world from)))) (:line from) at)
        slot (str id "-" at (when (= :by-hand kind) "-by-hand"))]
    (save/save! world slot)
    (tell! slot (cond-> (assoc (about world) :kind kind :saved-at at :camera camera)
                  line     (assoc :line line)
                  undrawn? (assoc :undrawn? true)))
    (when picture (save/put! (str (file slot ".png")) (png picture)))
    (tidy! id line #{slot spare})
    slot))
