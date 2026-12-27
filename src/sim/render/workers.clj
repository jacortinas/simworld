(ns sim.render.workers
  "A few threads that work out pictures beside the game: people, pieces of ground. They get
   plain data and give back pixels; only the GL thread hands those to the graphics card. They
   are the last in line for the processor, so they take nothing from a frame or a tick, and
   they never keep the process alive."
  (:import
   (java.util.concurrent Executors ThreadFactory ExecutorService)))

(set! *warn-on-reflection* true)

(def ^:const ^:private threads 3)

(defonce ^:private pool
  (delay (Executors/newFixedThreadPool
          threads
          (reify ThreadFactory
            (newThread [_ r]
              (doto (Thread. r "pictures") (.setDaemon true) (.setPriority Thread/MIN_PRIORITY)))))))

(defn submit!
  "Run `f` on one of the threads, in the order asked. `f` must see to its own errors."
  [^Runnable f]
  (.execute ^ExecutorService @pool f)
  nil)
