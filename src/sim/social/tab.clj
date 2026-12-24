(ns sim.social.tab
  "The Social tab of the details pane, as rows (sim.detail): everybody else in the colony with
   what this colonist thinks of them, what they think back, and why, the strongest feelings
   first; under that the last things that were said.

   The pane has room for `room` rows. What does not fit is left out here, where it can be said
   what it was, and both halves always get their share."
  (:require
   [clojure.string     :as str]
   [sim.calendar       :as calendar]
   [sim.entity         :as entity]
   [sim.plug           :as plug]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]))

(set! *warn-on-reflection* true)

(def ^:const ^:private room 19)
(def ^:const ^:private for-people "Rows at most for the others." 10)
(def ^:const ^:private explained "So many of the strongest feelings are explained." 3)
(def ^:const ^:private line-px "Pixels of text that fit in one row of the pane." 246)

(defn- signed ^String [n] (str (when (pos? (long n)) "+") n))

(def ^:private widths
  "Pixels each letter takes in the font of the panes; any other takes 8. Text is broken here
   and not by the pane, which only draws the rows it is given."
  (into {} (for [[px letters] {3  "ijlI'|" 4 " ,./:;ft" 5 "()-r!" 7 "kvxyJ" 9 "AFTVXY+"
                               10 "BEHKNPSU" 11 "wCDGMR" 12 "OQ" 13 "m" 15 "W"}
                 c letters]
             [c px])))

(defn width "Pixels `text` takes in a row." ^long [text] (reduce + 0 (map #(widths % 8) text)))

(defn- fits? [text] (<= (width text) (long line-px)))

(defn wrap
  "`text` in lines that fit into a row, broken between words, all but the first indented."
  [text]
  (reduce (fn [lines word]
            (let [longer (some-> (peek lines) (str " " word))]
              (cond (nil? longer)  [word]
                    (fits? longer) (conj (pop lines) longer)
                    :else          (conj lines (str "   " word)))))
          [] (str/split text #" ")))

;; ---------------------------------------------------------------------------
;; The others.
;; ---------------------------------------------------------------------------

(defn- why
  "The weightiest reasons for an opinion in one dim row, as many as fit; none if there are none."
  [reasons]
  (let [parts (map (fn [{:keys [label points]}] (str label " " (signed points))) reasons)
        row   #(str "   " (str/join ", " %))
        fits  (take-while (comp fits? row) (rest (reductions conj [] parts)))]
    (when (seq fits)
      [{:type :note :s (row (last fits))}])))

(defn- person-rows
  "One row for somebody else, with the reasons under it if `explain?`. Those one has no
   feelings about to speak of are dim."
  [world pawn explain? {:keys [other mine theirs]}]
  (let [word (opinion/standing mine)]
    (into [{:type (if (= :acquaintance word) :note :text)
            :s    (str (signed mine) "  " (:name other)
                       (when (not= :acquaintance word) (str ", " (name word)))
                       "  (" (signed theirs) ")")}]
          (when explain? (why (opinion/reasons world pawn other))))))

(defn- people-rows [world pawn]
  (let [circle (opinion/circle world pawn)
        each   (map-indexed (fn [i entry] (person-rows world pawn (< (long i) (long explained)) entry)) circle)
        most   (dec (long for-people))
        shown  (count (take-while #(<= (long %) most) (rest (reductions + 0 (map count each)))))
        left   (- (count circle) shown)]
    (into [{:type :header :s "Opinions (and theirs in return)"}]
          (cond
            (empty? circle) [{:type :note :s "There is nobody else."}]
            (zero? left)    (apply concat each)
            :else           (concat (apply concat (take shown each))
                                    [{:type :note :s (str "and " left (if (= 1 left) " other" " others"))}])))))

;; ---------------------------------------------------------------------------
;; What was said.
;; ---------------------------------------------------------------------------

(def ^:const ^:private just-now "Hours for which something counts as news." 3)

(defn- talk-rows
  "The last things said, newest first, in `n` rows. Older ones are dim."
  [world pawn n]
  (let [news? (fn [{:keys [at]}]
                (<= (- (long (:clock world 0)) (long at)) (* (long just-now) (long calendar/ticks-per-hour))))
        told  (for [entry (rseq (:log (:social pawn) []))]
                (for [line (wrap (:says entry))] {:type (if (news? entry) :text :note) :s line}))
        shown (count (take-while #(<= (long %) (long n)) (rest (reductions + 0 (map count told)))))]
    (if (empty? told)
      [{:type :note :s "Has not said a word yet."}]
      (apply concat (take shown told)))))

(defn rows
  "The rows of the tab for `pawn`."
  [world pawn]
  (let [foe    (some->> (brawl/foe world (:id pawn)) (entity/entity world))
        people (into (if foe [{:type :header :s (str "! Brawling with " (:name foe))}] [])
                     (people-rows world pawn))]
    (vec (concat people
                 [{:type :header :s "Lately"}]
                 (talk-rows world pawn (- (long room) (count people) 1))))))

;; What strangers think of each other they keep to themselves.
(plug/add! :detail-tab {:id :social :label "Social" :rows rows
                        :shown? (fn [_world pawn] (entity/ours? pawn))})
