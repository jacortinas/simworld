(ns sim.render.pace
  "When a frame begins: right after the screen has taken the last one.

   A screen takes a picture at its own refreshes, 59.976 a second on one that says 60. Whoever
   draws 60 a second by the computer's clock slides past them: for some seconds in every minute a
   frame is ready now just before and now just after a refresh, so that pictures are shown twice
   or never, however fast they were drawn. Vsync is there to prevent that. On macOS it does not:
   there OpenGL hands over two frames for every refresh, and an interval of two changes nothing
   (measured on an M4 with macOS 27).

   So on a Mac the game asks the display itself (CVDisplayLink) when it last refreshed, and
   waits for the next time. Everywhere else libGDX's own vsync and limit stay as they are.

   On a faster screen a frame lasts for several refreshes, always equally many: 60 of 120, 72 of 144.
   A frame that took too long is followed by the next at once, and the one after that is in step
   again."
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.backends.lwjgl3 Lwjgl3Graphics$Lwjgl3Monitor)
   (java.nio ByteBuffer)
   (java.util.concurrent.locks LockSupport)
   (org.lwjgl.glfw GLFWNativeCocoa)
   (org.lwjgl.system JNI MemoryUtil Platform)
   (org.lwjgl.system.macosx DynamicLinkLoader)))

(set! *warn-on-reflection* true)

;; --- the sums, in nanoseconds ---------------------------------------------------

(def ^:const ^:private most-period "A frame lasts no longer than this, or 60 a second would not be reached." 17e6)

(defn refreshes-each
  "How many refreshes of `period` a frame lasts: as many as still make 60 frames a second."
  ^long [period]
  (max 1 (long (/ (double most-period) (double period)))))

(defn next-start
  "When the next frame begins, [wait slot]: `wait` from `now`, 0 for at once, and `slot`, the
   refresh it belongs to. The screen refreshed at `refresh` and does so every `period`; `last-slot` is
   the slot of the frame before, nil for none. Times are of one clock, whatever that is."
  [now refresh period last-slot]
  (let [now     (double now)
        period  (double period)
        current (+ (double refresh) (* period (Math/floor (/ (- now (double refresh)) period))))
        gone    (if last-slot (Math/round (/ (- current (double last-slot)) period)) Long/MAX_VALUE)
        left    (- (refreshes-each period) (long gone))]
    (if (<= 1 left (refreshes-each period))
      (let [slot (+ current (* period left))] [(- slot now) slot])
      [0.0 current])))

;; --- the display of a Mac ----------------------------------------------------------

(def ^:private framework "/System/Library/Frameworks/CoreVideo.framework/CoreVideo")

(defonce ^:private link (atom nil))      ; {:id :now :at :call {name address}} once it runs
(defonce ^:private last-slot (atom nil))
(defonce ^:private shown-on (atom nil))  ; {:looked ns :display id}

;; Where the fields of a CVTimeStamp lie, and what its flags mean.
(def ^:const ^:private stamp-bytes 80)
(def ^:const ^:private time-scale 4)     ; int: units of video time in a second
(def ^:const ^:private host-time 16)     ; long: ticks of the machine's clock
(def ^:const ^:private refresh-period 32) ; long: in units of video time
(def ^:const ^:private flags 64)
(def ^:const ^:private video-time-valid 1)
(def ^:const ^:private host-time-valid 2)

(defn- address ^long [^ByteBuffer b] (MemoryUtil/memAddress b))

(defn start!
  "Follow the display from now on. True if that can be done here. Any thread."
  []
  (boolean
   (or @link
       (when (= Platform/MACOSX (Platform/get))
         (try
           (let [lib   (DynamicLinkLoader/dlopen ^CharSequence framework DynamicLinkLoader/RTLD_LAZY)
                 call  (into {} (for [n ["CVDisplayLinkCreateWithActiveCGDisplays" "CVDisplayLinkSetOutputCallback"
                                         "CVDisplayLinkStart" "CVDisplayLinkStop" "CVDisplayLinkGetCurrentTime"
                                         "CVDisplayLinkTranslateTime" "CVDisplayLinkSetCurrentCGDisplay"
                                         "CVGetHostClockFrequency"
                                         ;; a link wants somebody to call at each refresh: this does nothing and says 0
                                         "sched_yield"]]
                                  [n (DynamicLinkLoader/dlsym lib ^CharSequence n)]))
                 now   (MemoryUtil/memCalloc (int stamp-bytes))
                 ok?   (fn [n] (zero? (long n)))]
             (when (and (not-any? zero? (vals call))
                        (ok? (JNI/invokePI (address now) (long (call "CVDisplayLinkCreateWithActiveCGDisplays")))))
               (let [id (.getLong now 0)]
                 (when (and (ok? (JNI/invokePPPI id (long (call "sched_yield")) 0 (long (call "CVDisplayLinkSetOutputCallback"))))
                            (ok? (JNI/invokePI id (long (call "CVDisplayLinkStart")))))
                   (reset! link {:id id :now now :at (MemoryUtil/memCalloc (int stamp-bytes)) :call call
                                 :tick-ns (/ 1e9 (JNI/invokeD (long (call "CVGetHostClockFrequency"))))})))))
           (catch Throwable _ nil))))))

(defn- refresh
  "{:ago ns :period ns} of the latest refresh, or nil if the display does not say."
  []
  (let [{:keys [id ^ByteBuffer now ^ByteBuffer at call tick-ns]} @link
        id (long id)]
    (MemoryUtil/memSet (address now) 0 (long stamp-bytes))
    (MemoryUtil/memSet (address at) 0 (long stamp-bytes))
    (when (zero? (JNI/invokePPI id (address now) (long (call "CVDisplayLinkGetCurrentTime"))))
      ;; the time of the video goes on by whole refreshes, so back in the time of the machine it
      ;; is the moment of the last one
      (.putLong now flags video-time-valid)
      (.putLong at flags host-time-valid)
      (when (zero? (JNI/invokePPPI id (address now) (address at) (long (call "CVDisplayLinkTranslateTime"))))
        (let [ago    (* (double tick-ns) (- (.getLong now host-time) (.getLong at host-time)))
              period (/ (* 1e9 (.getLong now refresh-period)) (double (max 1 (.getInt now time-scale))))]
          (when (and (< 2e6 period 1e8) (< (Math/abs ago) 1e9))
            {:ago ago :period period}))))))

(defn- window-display
  "The id of the display that the window is on, or nil if nobody can say just now: while a screen
   goes to sleep, wakes or is unplugged, macOS has no answer and libGDX throws."
  []
  (try
    (let [monitor (.getMonitor Gdx/graphics)]
      (when (instance? Lwjgl3Graphics$Lwjgl3Monitor monitor)
        (let [id (GLFWNativeCocoa/glfwGetCocoaMonitor (.getMonitorHandle ^Lwjgl3Graphics$Lwjgl3Monitor monitor))]
          (when-not (zero? (int id)) id))))
    (catch Exception _ nil)))

(defn- follow-window!
  "Go by the display that the window is on. Looked for once a second; with no answer all stays as
   it is until the next look. GL thread."
  [now]
  (when (< 1e9 (- (long now) (long (:looked @shown-on 0))))
    (let [display (window-display)]
      (when (and display (not= display (:display @shown-on)))
        (JNI/invokePI (long (:id @link)) (int display) (long ((:call @link) "CVDisplayLinkSetCurrentCGDisplay"))))
      (reset! shown-on {:looked now :display display}))))

(def ^:const ^:private by-the-clock "The period when the display does not say." 16666667.0)

(defn wait!
  "Come back when the next frame should begin. At once if nobody called `start!`. GL thread."
  []
  (when @link
    (let [now (System/nanoTime)
          _   (follow-window! now)
          {:keys [ago period]} (or (refresh) {:ago (- now (double (or @last-slot now))) :period by-the-clock})
          [wait slot] (next-start now (- now (double ago)) period @last-slot)
          until (+ now (long wait))]
      (reset! last-slot slot)
      (loop []
        (let [left (- until (System/nanoTime))]
          (when (pos? left) (LockSupport/parkNanos left) (recur)))))))

(defn stop! []
  (when-let [{:keys [id now at call]} @link]
    (reset! link nil)
    (JNI/invokePI (long id) (long (call "CVDisplayLinkStop")))
    (MemoryUtil/memFree ^ByteBuffer now)
    (MemoryUtil/memFree ^ByteBuffer at)))
