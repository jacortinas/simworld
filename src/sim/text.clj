(ns sim.text
  "How wide a line of text is in the interface, in units (sim.ui.size), where to break it, and
   where to cut it off.

   There are three sizes of text, 14, 16 and 20 units, each regular or bold. What is made here
   needs no window: the letters are measured by a table of the font we use. When there is a
   window, sim.render.fonts tells the widths of the letters it really made (`go-by!`), which are
   whole pixels and so a little off the table at every size."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io]
   [clojure.string  :as str]))

(set! *warn-on-reflection* true)

(def sizes "The sizes of text there are, in units." [14 16 20])

(def styles "All styles there are, [size bold?]." (vec (for [size sizes bold? [false true]] [size bold?])))

(def ^:private thousandths
  "{letter width}, in thousandths of the size, for :regular and :bold."
  (update-vals (edn/read-string (slurp (io/resource "text-widths.edn")))
               #(into {} (for [[w letters] % c letters] [c w]))))

(def letters
  "Every letter that can be written."
  (str/join (sort (keys (:regular thousandths)))))

(defn- lookup
  "What `wide` says of every letter, quick to ask: [an array of the first 256, a map of the rest]."
  [wide]
  (let [other (double (wide \0))]
    [(double-array (map #(double (or (wide (char %)) other)) (range 256)))
     (into {} (for [c letters :when (<= 256 (int c))] [c (double (wide c))]))]))

(def by-the-table
  "The widths for every style, as in the table."
  (into {} (for [[size bold? :as style] styles]
             [style (let [m (thousandths (if bold? :bold :regular))]
                      (lookup #(some-> (m %) (* (long size)) (/ 1000.0))))])))

(defonce ^:private widths (atom by-the-table))

(defn go-by!
  "Measure text by {style (fn [letter] -> units or nil)} from now on; by the table without."
  ([] (reset! widths by-the-table))
  ([wide] (reset! widths (merge by-the-table (update-vals wide lookup)))))

(defn made-of
  "What text is measured by now: another object when that has changed, for whoever keeps
   something that was laid out with it."
  []
  @widths)

(defn width
  "Units that `text` takes in one line, in 16 units regular unless said otherwise."
  (^double [text] (width text 16 false))
  (^double [text size bold?]
   (let [[near far] (get @widths [size (boolean bold?)])
         ^doubles near near
         ^String s   text]
     (loop [i 0 sum 0.0]
       (if (< i (.length s))
         (let [c (.charAt s i)
               k (int c)]
           (recur (inc i) (+ sum (if (< k 256) (aget near k) (double (get far c (aget near 48)))))))
         sum)))))

(defn wrap
  "`text` in lines of at most `w` units, broken between words, and where it says \\newline. A
   word that is too long by itself gets a line of its own."
  ([text w] (wrap text w 16 false))
  ([text w size bold?]
   (let [w (double w)]
     (into [] (mapcat (fn [line]
                        (reduce (fn [lines word]
                                  (let [longer (some-> (peek lines) (str " " word))]
                                    (cond (nil? longer)                       [word]
                                          (<= (width longer size bold?) w)    (conj (pop lines) longer)
                                          :else                               (conj lines word))))
                                [] (str/split line #" "))))
           (str/split-lines text)))))

(defn cut
  "`text`, or as much of it as fits into `w` units with three dots behind it."
  ([text w] (cut text w 16 false))
  ([text w size bold?]
   (let [w (+ (double w) 1.0e-6)                 ; widths are sums of fractions
         ^String s text]
     (if (<= (width s size bold?) w)
       s
       (let [room (- w (width "…" size bold?))]
         (loop [n (dec (.length s))]
           (let [head (subs s 0 (max 0 n))]
             (if (or (<= n 0) (<= (width head size bold?) room))
               (str (str/trimr head) "…")
               (recur (dec n))))))))))

;; --- words ------------------------------------------------------------------

(defn many
  "\"1 bed\", \"3 beds\"."
  ^String [n one more]
  (str n " " (if (= 1 (long n)) one more)))

(defn signed
  "\"+4\" or \"−4\", with a real minus."
  ^String [n]
  (let [n (long n)] (cond (pos? n) (str "+" n) (neg? n) (str "−" (- n)) :else "0")))

(defn about
  "`n` with its sign, in at most five letters: \"+940\", \"−1.3k\", \"+15k\"."
  ^String [n]
  (let [n (long n) size (abs n)]
    (if (< size 1000)
      (signed n)
      (str (if (neg? n) "−" "+")
           (if (< size 10000)
             (let [tenths (quot size 100)] (str (quot tenths 10) (when (pos? (rem tenths 10)) (str "." (rem tenths 10)))))
             (quot size 1000))
           "k"))))

(defn- letters-apart
  "How many letters have to be put in, taken out or changed to make `b` of `a`."
  [a b]
  (peek (reduce (fn [above [i c]]
                  (reduce (fn [row [j d]] (conj row (min (inc (long (peek row))) (inc (long (above (inc (long j))))) (+ (long (above j)) (if (= c d) 0 1)))))
                          [(inc (long i))] (map-indexed vector b)))
                (vec (range (inc (count b)))) (map-indexed vector a))))

(defn did-you-mean
  "\" Did you mean :drum?\", the one of the keywords `there` are that is nearly written as `id`, or nil."
  [id there]
  (when-let [[apart best] (first (sort (for [k there] [(letters-apart (name id) (name k)) k])))]
    (when (<= (long apart) (min 3 (max 1 (quot (count (name id)) 2)))) (str " Did you mean " best "?"))))

(defn in-words
  "\"a, b and c\"."
  ^String [parts]
  (if (< 1 (count parts))
    (str (str/join ", " (butlast parts)) " and " (last parts))
    (str (first parts))))

(defn percent "A share, 0 to 1, as the player reads it." [x] (str (Math/round (* 100.0 (double x))) "%"))
