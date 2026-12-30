(ns sim.blame
  "Whose code threw. PURE.

   Every system comes in through sim.plug, or as a method of one of a few multimethods, so its functions are known.
   An exception carries the way it took through the code, by the classes that Clojure made of the functions, and the
   first of those that somebody plugged in says who it was. Nothing is wrapped and nothing is noted down while the
   game runs, so it costs nothing until something throws.

   A system that hands nonsense to a function of the core is named and not the core, as it stands nearer to the fault
   than whoever called it."
  (:require
   [clojure.string  :as str]
   [sim.job         :as job]
   [sim.mod-folder  :as mod-folder]
   [sim.mods        :as mods]
   [sim.plug        :as plug]
   [sim.reservation :as reservation]
   [sim.trigger     :as trigger]))

(set! *warn-on-reflection* true)

(defn- owner-of
  "The namespace, as a symbol, that the class name `c` of a function was made in, or nil if it is no function."
  [^String c]
  (let [end (.indexOf c "$")]
    (when (pos? end) (symbol (Compiler/demunge (subs c 0 end))))))

(defn- known
  "{class name of a function -> {:what :id :owner}} of all that is plugged in. If several entries share one, as when one
   function made them all, there is only the :owner to tell."
  []
  (let [entries (for [point (keys plug/points), {:keys [id owner] :as e} (plug/entries point), [_ f] e]
                  [f {:what point :id id :owner owner}])
        methods (for [[what multi] {:job job/advance-delta, :claim reservation/reserved-targets, :script trigger/act}
                      [id f] (methods multi)]
                  [f {:what what :id id :owner (owner-of (.getName (class f)))}])]
    (reduce (fn [m [f who]]
              (let [c (.getName (class f))]
                (if (and (fn? f) (not (str/starts-with? c "clojure.")))
                  (update m c #(if (or (nil? %) (= % who)) who (select-keys who [:owner])))
                  m)))
            {} (concat entries methods))))

(defn- at-the-root ^Throwable [^Throwable t]
  (if-let [cause (.getCause t)] (recur cause) t))

(defn who
  "Whose code threw `t`: {:what :id :owner}, the point of sim.plug or the kind of method, its id, and the namespace it
   is from. If it was nothing that is plugged in, only the :owner, the namespace of ours nearest to the fault. nil if
   there is none."
  [t]
  (let [classes (map #(.getClassName ^StackTraceElement %) (.getStackTrace (at-the-root t)))
        known   (known)
        owners  (into #{} (map :owner) (vals known))
        ours?   (fn [owner] (and owner (or (owners owner) (mod-folder/of-the-game? owner))))]
    (or (some known classes)
        (some->> (map owner-of classes) (filter ours?) first (hash-map :owner)))))

(defn in-words
  "\"snow, a part of snow.snow\"; what `who` says. Of a mod its name."
  [{:keys [id owner]}]
  (let [whose (if-let [mod (mods/whose owner)] (str "the mod " mod) (str owner))]
    (if id (str (name id) ", a part of " whose) whose)))
