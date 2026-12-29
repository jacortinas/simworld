(ns sim.holdings
  "How much of everything there is, and whether it lies in a stockpile, lies about, or is in
   somebody's arms. PURE to whoever asks.

   There may be thousands of stacks, and the interface wants to know ten times a second. So the
   counts are kept beside the world, never in it, and brought up to the next one by the few
   things that are different in it (sim.differs). When the stockpiles are others it is counted anew."
  (:require
   [sim.derived :as derived]
   [sim.differs :as differs]
   [sim.zone    :as zone]))

(set! *warn-on-reflection* true)

(defn- counted
  "`held` with the stack `e` in it `sign` 1 more or, for -1, less often."
  [held stored? {:keys [kind def pos count]} sign]
  (if-not (and def (= :item kind))
    held
    (let [where (cond (nil? pos) :carried (stored? pos) :stored :else :about)
          n     (* (long sign) (long (or count 1)))
          of    (get held def {:stacks 0 :stored 0 :about 0 :carried 0})
          left  (+ (long (:stacks of)) (long sign))]
      (if (zero? left)
        (dissoc held def)
        (assoc held def (assoc of :stacks left where (+ (long (of where)) n)))))))

(defn brought-up
  "`was`, {:entities :zones :stored? :held} or nil for nothing yet, as it is for `world`."
  [was {:keys [entities zones] :as world}]
  (cond
    (and was (identical? entities (:entities was)) (identical? zones (:zones was))) was

    (and was (identical? zones (:zones was)))
    (let [{:keys [stored?]} was
          held (volatile! (:held was))]
      ;; add before taking away, or a kind would be gone for a moment and begin again
      (differs/each (:entities was) entities
                    (fn [_ old new]
                      (when new (vswap! held counted stored? new 1))
                      (when old (vswap! held counted stored? old -1))))
      (assoc was :entities entities :held @held))

    :else
    (let [stored? (zone/stockpile-cells world)]
      {:entities entities :zones zones :stored? stored?
       :held (reduce (fn [held e] (counted held stored? e 1)) {} (vals entities))})))

(defonce ^:private latest (atom nil))    ; of each map

(defn held
  "{thing-def {:stored n :about n :carried n :stacks n}} of all items in `world`; no entry for what
   there is none of."
  [world]
  (:held (derived/remember! latest world (brought-up (derived/latest latest world) world))))
