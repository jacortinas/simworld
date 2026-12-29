(ns sim.render.frames
  "How long the last frames took, for whoever makes the game: the debug overlay (backtick) says it.

   Two things are written down for each frame. When it BEGAN: from one beginning to the next is
   what the player sees, and a frame is late when that is half as long again as usual. And how long
   it WORKED, until all was handed to the graphics card, which has its own time to work in after
   that and is not measured here.

   `summary` and `words` are pure. GL thread only."
  (:require
   [sim.ui-state :as ui]
   [sim.ui.panel :as panel]
   [sim.ui.size  :as size])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(def ^:const ^:private kept "Frames, ten seconds of them." 600)

(defonce ^:private began  (long-array kept))
(defonce ^:private worked (long-array kept))
(defonce ^:private n (atom 0))          ; frames so far

(defn- at ^long [^long i] (rem i (long kept)))

(defn begin! [] (aset ^longs began (at @n) (System/nanoTime)) nil)

(defn end! []
  (let [i (at @n)]
    (aset ^longs worked i (- (System/nanoTime) (aget ^longs began i)))
    (swap! n inc)
    nil))

(defn- middle ^long [^longs sorted] (aget sorted (quot (alength sorted) 2)))

(defn summary
  "{:a-second :work :most-work :late :longest :of} for frames that began at `began` and worked for
   `worked` nanoseconds, the oldest first. Times are in milliseconds. nil for fewer than two."
  [began worked]
  (when (< 1 (count began))
    (let [between (long-array (map - (rest began) began))
          work    (long-array worked)
          ms      (fn [t] (/ (double t) 1e6))]
      (Arrays/sort between)
      (Arrays/sort work)
      (let [usual (middle between)
            late  (* 1.5 (double usual))]
        {:a-second  (/ (* 1e9 (alength between)) (double (max 1 (- (long (last began)) (long (first began))))))
         :work      (ms (middle work))
         :most-work (ms (aget work (dec (alength work))))
         :late      (count (filter #(< late (double %)) between))
         :longest   (ms (aget between (dec (alength between))))
         :of        (alength between)}))))

(defn words [{:keys [a-second work most-work late longest of]}]
  (format "%.0f frames a second, %.1f ms of work each, at most %.1f. Late: %d of %d, the longest %.0f ms"
          (double a-second) (double work) (double most-work) (long late) (long of) (double longest)))

(defn whole
  "Which frames there is all to say of while frame `n` is being drawn, the oldest first. That one has
   begun already, in the place of the oldest."
  [n]
  (let [n (long n)]
    (range (max 0 (- n (dec (long kept)))) n)))

(defn- last-ones [^longs a]
  (mapv #(aget a (at %)) (whole @n)))

(defonce ^:private said (atom nil))     ; [the frame it was made in, words]

(defn draw
  "What there is to say, twice a second, over the middle of the bar at the bottom."
  [^SpriteBatch batch]
  (when (ui/debug?)
    (let [[at s] @said
          now    (long @n)
          s      (if (and s (<= 0 (- now (long at)) 30))
                   s
                   (let [s (some-> (summary (last-ones began) (last-ones worked)) words)]
                     (reset! said [now s])
                     s))]
      (when s
        (let [[w] (size/room)]
          (panel/text-over-map! batch s (- (* 0.5 (double w)) 200.0) 56.0 14 false (panel/color :ink)))))))
