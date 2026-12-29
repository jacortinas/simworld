(ns sim.art.signs
  "The signs of the interface: small line drawings, one for each thing it has to say without
   words. Each lies on a grid of 24 with lines of 2, square ends and pointed corners, and has
   ONE color, that of the text beside it. They are drawn at the very size in pixels at which they
   appear (sim.render.fonts), as letters are, and so are no files of their own.

   Paths are absolute M L C Q Z, see sim.art.ink/path. A new sign is a line here."
  (:require
   [sim.art.ink :as ink])
  (:import
   (java.awt BasicStroke Color Graphics2D RenderingHints)
   (java.awt.image BufferedImage)))

(set! *warn-on-reflection* true)

(def ^:private lines
  "Drawn with a line of 2."
  {:people    "M9 5 C7.35 5.03 6.04 6.38 6.05 8.02 C6.06 9.67 7.4 11 9.05 11 C10.7 11 12.04 9.67 12.05 8.02 C12.06 6.38 10.75 5.03 9.1 5 M3 20 L3 17 L6 14 L12 14 L15 17 L15 20 M16 5 C17.66 5 19 6.34 19 8 C19 9.66 17.66 11 16 11 M18 14 L21 17 L21 20"
   :build     "M4 20 L14 10 M11 5 L14 3 L21 10 L19 13 L16 10 L14 10 Z"
   :work      "M9 6 L21 6 M9 12 L21 12 M9 18 L21 18 M3 6 L4 6 M3 12 L4 12 M3 18 L4 18"
   :research  "M9 3 L15 3 M10 3 L10 10 L4 20 L20 20 L14 10 L14 3 M7 15 L17 15"
   :menu      "M4 6 L20 6 M4 12 L20 12 M4 18 L20 18"
   :patient   "M12 4 L12 20 M4 12 L20 12"
   :doctor    "M3 12 L8 12 L10 6 L14 18 L16 12 L21 12"
   :bed       "M3 5 L3 20 M3 16 L21 16 L21 20 M21 16 L21 11 L9 11 L9 16 M6 11 L6 11"
   :basic     "M4 9 L20 9 L20 20 L4 20 Z M4 9 L7 4 L17 4 L20 9 M10 13 L14 13"
   :grow      "M12 21 L12 10 M12 13 C5 13 5 6 5 6 C5 6 12 6 12 13 M12 10 C12 4 19 4 19 4 C19 4 19 10 12 10"
   :mine      "M5 20 L14 10 M6 5 C12 4 18 10 19 17 M12 8 L15 5"
   :plants    "M6 21 L15 7 M12 4 L20 8 L18 14 L11 10 Z"
   :haul      "M4 10 L20 10 L20 20 L4 20 Z M12 2 L12 13 M8 9 L12 13 L16 9"
   :pause     "M8 5 L8 19 M16 5 L16 19"
   :play      "M7 4 L7 20 L19 12 Z"
   :ok        "M4 12 L10 18 L20 6"
   :close     "M5 5 L19 19 M19 5 L5 19"
   :alert     "M12 3 L2 20 L22 20 Z M12 10 L12 14 M12 17 L12 17"
   :letter    "M3 5 L21 5 L21 19 L3 19 Z M3 6 L12 13 L21 6"
   :food      "M4 12 L20 12 C20 17 17 20 12 20 C7 20 4 17 4 12 Z M9 4 L9 8 M14 4 L14 8"
   :lock      "M5 11 L19 11 L19 21 L5 21 Z M8 11 L8 7 C8 4.79 9.79 3 12 3 C14.21 3 16 4.79 16 7 L16 11"
   :path      "M5 20 L11 20 L11 4 L19 4 M16 1 L19 4 L16 7"
   :room      "M4 4 L20 4 L20 20 L14 20 M10 20 L4 20 L4 4"
   :roof      "M2 12 L12 4 L22 12 M6 12 L6 20 L18 20 L18 12"
   :feet      "M7 4 L7 12 M7 16 L7 17 M16 8 L16 16 M16 20 L16 21"
   :warmth    "M10 14 L10 4 L14 4 L14 14 C17 16 16 21 12 21 C8 21 7 16 10 14 M12 9 L12 17 M18 5 L20 5 M18 9 L20 9 M18 13 L20 13"
   :fire      "M12 3 C14 8 19 10 19 15 C19 19 16 21 12 21 C8 21 5 19 5 15 C5 12 7 11 8 8 C9 10 10 11 11 11 C13 9 12 6 12 3"
   :grid      "M4 4 L20 4 L20 20 L4 20 Z M12 4 L12 20 M4 12 L20 12"
   :size      "M3 20 L8 7 L13 20 M5 16 L11 16 M14 20 L18 11 L22 20 M15 17 L21 17"
   :up        "M5 15 L12 8 L19 15"
   :down      "M5 9 L12 16 L19 9"
   :bleeding  "M12 3 C12 3 5 11 5 15 C5 19 8 21 12 21 C16 21 19 19 19 15 C19 11 12 3 12 3 Z"
   :mood      "M4 4 L20 4 L20 20 L4 20 Z M9 9 L9 10 M15 9 L15 10 M8 17 C9 14 15 14 16 17"
   :rest      "M5 5 L13 5 L5 13 L13 13 M14 14 L20 14 L14 20 L20 20"
   :stop      "M6 6 L18 6 L18 18 L6 18 Z"
   :look      "M2 12 C6 5 18 5 22 12 C18 19 6 19 2 12 Z M12 10 L14 12 L12 14 L10 12 Z"
   :open      "M4 11 L20 11 L20 20 L4 20 Z M4 11 L6 6 L20 3 M10 15 L14 15"
   :take-down "M4 20 L20 20 M12 3 L12 14 M7 9 L12 14 L17 9"
   :guard     "M12 3 L20 6 L20 12 C20 16 17 19 12 21 C7 19 4 16 4 12 L4 6 Z"
   :torch     "M12 21 L12 14 M8 14 L16 14 M12 2 C13 5 16 6 16 10 C16 12 15 14 12 14 C9 14 8 12 8 10 C8 7 11 6 12 2"
   :go        "M4 12 L19 12 M13 6 L19 12 L13 18"})

(def ^:private solid
  "Filled."
  {:dot       "M12 6 C15.3 6 18 8.7 18 12 C18 15.3 15.3 18 12 18 C8.7 18 6 15.3 6 12 C6 8.7 8.7 6 12 6 Z"
   :folded    "M8 4 L18 12 L8 20 Z"
   :unfolded  "M4 8 L20 8 L12 18 Z"
   :rising    "M4 17 L20 17 L12 7 Z"})

(def all "The names of all signs." (into (set (keys lines)) (keys solid)))

(def sizes "The sizes in units there are." [12 16 24])

(defn image
  "The sign `id`, white, `px` pixels wide and high. Its lines are as many whole pixels wide as
   comes closest."
  ^BufferedImage [id px]
  (let [px (long px)
        i  (BufferedImage. px px BufferedImage/TYPE_INT_ARGB)
        g  (.createGraphics i)
        k  (/ px 24.0)]
    (doto ^Graphics2D g
      (.setRenderingHint RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
      (.setRenderingHint RenderingHints/KEY_STROKE_CONTROL RenderingHints/VALUE_STROKE_NORMALIZE)
      (.setColor Color/WHITE)
      (.scale k k)
      (.setStroke (BasicStroke. (float (/ (max 1 (Math/round (* 2.0 k))) k))
                                BasicStroke/CAP_SQUARE BasicStroke/JOIN_MITER)))
    (if-let [s (solid id)]
      (.fill g (ink/path s))
      (.draw g (ink/path (lines id))))
    (.dispose g)
    i))
