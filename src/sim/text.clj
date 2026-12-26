(ns sim.text
  "How wide a line of text is, and where to break it. PURE: the letters are measured from a
   table and not by a font, so that what goes into a row can be decided, and tested, without a
   window."
  (:require
   [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def ^:private widths
  "Pixels each letter takes in the font of the panes; any other takes 8."
  (into {} (for [[px letters] {3  "ijlI'|" 4 " ,./:;ft" 5 "()-r!" 7 "kvxyJ" 9 "AFTVXY+"
                               10 "BEHKNPSU" 11 "wCDGMR" 12 "OQ" 13 "m" 15 "W"}
                 c letters]
             [c px])))

(defn width "Pixels `text` takes in a row." ^long [text] (reduce + 0 (map #(widths % 8) text)))

(defn wrap
  "`text` in lines of at most `px` pixels, broken between words, all but the first indented."
  [text px]
  (reduce (fn [lines word]
            (let [longer (some-> (peek lines) (str " " word))]
              (cond (nil? longer)                       [word]
                    (<= (width longer) (long px))       (conj (pop lines) longer)
                    :else                               (conj lines (str "   " word)))))
          [] (str/split text #" ")))
