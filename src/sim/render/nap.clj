(ns sim.render.nap
  "While the screen sleeps the game lies still: the clock is paused and nothing is drawn, so that it
   costs next to nothing and no colony lives on with nobody there to see it. When the screen wakes
   the picture is back, and the game stays paused until the player lets it go on.

   Only a Mac says whether its screen sleeps. Elsewhere it never does, as far as the game knows."
  (:require
   [sim.clock :as clock])
  (:import
   (org.lwjgl.system JNI Platform)
   (org.lwjgl.system.macosx DynamicLinkLoader)))

(set! *warn-on-reflection* true)

(def ^:private framework "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics")

(def ^:const ^:private look-every-ns "How often an open eye looks whether the screen sleeps." 1000000000)
(def ^:const ^:private lie-ms "How long one empty frame lasts, and so how late the picture may be back." 250)

(def ^:private calls
  "Addresses of what is asked of macOS, nil where there is no such thing."
  (delay
    (when (= Platform/MACOSX (Platform/get))
      (try
        (let [lib  (DynamicLinkLoader/dlopen ^CharSequence framework DynamicLinkLoader/RTLD_LAZY)
              at   (fn [n] (DynamicLinkLoader/dlsym lib ^CharSequence n))
              main (at "CGMainDisplayID"), asleep (at "CGDisplayIsAsleep")]
          (when-not (or (zero? (long main)) (zero? (long asleep)))
            {:main main :asleep asleep}))
        (catch Throwable _ nil)))))

(defn- display-asleep? []
  (if-let [{:keys [main asleep]} @calls]
    (not (zero? (JNI/invokeI (JNI/invokeI (long main)) (long asleep))))
    false))

(defonce ^:private state (atom {:looked nil :asleep? false}))

(defn asleep?
  "Does the screen sleep, at `now` in nanoseconds? For as long as it does, the clock is paused. Looked at
   once a second, and at every call while it sleeps. GL thread."
  [now]
  (let [{:keys [looked asleep?]} @state]
    (if (and looked (not asleep?) (< (- (long now) (long looked)) (long look-every-ns)))
      false
      (let [sleeps? (display-asleep?)]
        (when sleeps? (clock/pause!))
        (when (not= sleeps? asleep?)
          (println (if sleeps? "[sim] the screen sleeps: paused" "[sim] the screen is awake")))
        (reset! state {:looked now :asleep? sleeps?})
        sleeps?))))

(defn lie-still!
  "Instead of drawing a frame."
  []
  (Thread/sleep (long lie-ms)))
