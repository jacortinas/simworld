(ns sim.render.ahead
  "Which world a frame draws. While the clock runs there is a new one thirty times a second, and much
   of what the layers want to know of it hangs on nothing but the world: who is where, what stands
   in which block, where it is dark. That is worked out here on a thread of its own, and the frame
   goes on drawing the world before until it is done, mostly for a single frame.

   Nothing has to be ready: whatever is asked of a world that was not looked at ahead is worked out
   on the spot, as all of it is kept by the functions themselves. So what is `looked-at` is a matter of
   speed and never of what is seen. All of it has to be PURE, and kept for two worlds at least
   (sim.derived), as one is drawn while the next is looked at.

   When the clock stands, the world is drawn as it is at once: an order given in a pause shows in
   the next frame."
  (:import
   (java.util.concurrent Executors ExecutorService ThreadFactory)))

(set! *warn-on-reflection* true)

(def ^:const ^:private longest-ns "A world that takes longer than this is drawn all the same." 100000000)

(defonce ^:private looked-at (atom {}))   ; id -> (fn [world])
(defonce ^:private state (atom nil))      ; {:drawn world :coming {:world :since :done? atom}}

(defn look-at!
  "Have (f world) asked ahead, under the name `id`."
  [id f]
  (swap! looked-at assoc id f)
  id)

(defn next-state
  "PURE. The state after a frame that begins at `now-ns` found the world `newest`; :start is the world that
   is to be looked at from now on, if any. The frame draws :drawn."
  [{:keys [drawn coming] :as state} newest at-once? now-ns]
  (let [{:keys [world since done?]} coming
        ready? (and coming (or @done? (< (long longest-ns) (- (long now-ns) (long since)))))
        drawn  (cond (or at-once? (nil? drawn)) newest
                     ready?                     world
                     :else                      drawn)
        coming (when-not (or at-once? ready?) coming)]
    (if (or coming (identical? drawn newest))
      {:drawn drawn :coming coming :start nil}
      {:drawn drawn :coming {:world newest :since now-ns :done? (atom false)} :start newest})))

(defn forget! "The next frame draws the newest world, whatever was being looked at." [] (reset! state nil))

(defonce ^:private thread
  (delay (Executors/newSingleThreadExecutor
          (reify ThreadFactory
            (newThread [_ r] (doto (Thread. r "ahead") (.setDaemon true)))))))

(defn world-to-draw
  "The world that this frame is to draw, `newest` being the one there is now. `at-once?` when the clock
   stands. GL thread."
  [newest at-once?]
  (let [{:keys [start coming drawn] :as now} (next-state @state newest at-once? (System/nanoTime))]
    (reset! state now)
    (when start
      (.execute ^ExecutorService @thread
                (fn []
                  (try (run! #(% start) (vals @looked-at))
                       (catch Throwable _)              ; whoever draws it will say so
                       (finally (reset! (:done? coming) true))))))
    drawn))
