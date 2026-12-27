(ns sim.stock
  "What the colony has, and how that changed in a day.

   What there is NOW is counted from the items on the map, those in somebody's arms too: they are
   ours, and only on the way. To say how it changed, the counts of the last day are kept under
   :stock, taken every two hours: [{:at tick :held {thing-def count}} ...], the oldest first,
   thirteen of them. A change is only told once there is a count a whole day old.

   Food is ONE line, in meals, whatever it is that one eats: twenty berries are a meal and so is a
   packed one. The rest has a line for every kind."
  (:require
   [sim.alerts   :as alerts]
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.job      :as job]
   [sim.plug     :as plug]
   [sim.text     :as text]
   [sim.zone     :as zone]))

(set! *warn-on-reflection* true)

(def ^:const every "Ticks from one count to the next, two hours." (* 2 calendar/ticks-per-hour))
(def ^:const ^:private kept 13)

(defn held
  "{thing-def how many} of all items in `world`."
  [world]
  (reduce (fn [m {:keys [def count]}] (if def (update m def (fnil + 0) (long (or count 1))) m))
          {} (entity/items world)))

(defn- count-system [world _]
  (let [clock (long (:clock world 0))]
    (if (zero? (rem clock (long every)))
      (update world :stock #(vec (take-last kept (conj (or % []) {:at clock :held (held world)}))))
      world)))

(plug/add! :state {:id :stock :fresh (constantly [])})
(plug/add! :tick/normal {:id :stock :run count-system})

(defn a-day-ago
  "What was held a day ago, or up to two hours earlier; nil when that is not known."
  [world]
  (let [then (- (long (:clock world 0)) (long calendar/ticks-per-day))]
    (:held (last (take-while #(<= (long (:at %)) then) (:stock world []))))))

(defn- food? [def-id] (some? (:nutrition (defs/thing def-id))))

(defn meals
  "How many packed meals the food in `held` comes to."
  ^long [held]
  (let [fills (transduce (comp (filter (fn [[k _]] (food? k)))
                               (map (fn [[k n]] (* (long n) (job/nutrition {:def k})))))
                         + 0.0 held)]
    (long (/ (+ (double fills) 1e-6) (double (job/nutrition {:def :food}))))))

(defn- whereabouts
  "{thing-def {:stored n :about n :carried n}} of all items, looked at once: there may be thousands,
   and somebody looks ten times a second."
  [world]
  (let [stored? (zone/stockpile-cells world)
        by      (java.util.HashMap.)]
    (run! (fn [{:keys [def pos count]}]
            (when def
              (let [^longs n (or (.get by def) (let [n (long-array 3)] (.put by def n) n))
                    k        (cond (nil? pos) 2 (stored? pos) 0 :else 1)]
                (aset n k (+ (aget n k) (long (or count 1)))))))
          (entity/items world))
    (into {} (map (fn [[k ^longs n]] [k {:stored (aget n 0) :about (aget n 1) :carried (aget n 2)}])) by)))

(defn- places
  "\"30 in stockpiles, 5 being carried\" for one of the `whereabouts`."
  [where]
  (for [[k words] [[:stored "in stockpiles"] [:about "lying about"] [:carried "being carried"]]
        :let [n (long (get where k 0))] :when (pos? n)]
    (str n " " words)))

(def ^:private order {:resources 0 :misc 2})

(defn- made-rows
  "See `rows`."
  [world]
  (let [where   (whereabouts world)
        now     (update-vals where #(reduce + 0 (vals %)))
        then    (a-day-ago world)
        eaten   (sort (filter food? (keys now)))
        change  (fn [n was] (when then (- (long n) (long was))))]
    (into [{:id     :food
            :label  "Food"
            :count  (meals now)
            :change (change (meals now) (meals then))
            :low?   (some? (alerts/low-food-alert world (entity/colonists world)))
            :lines  (into [(str "Counted in meals, " (text/many (meals now) "meal" "meals") " in all.")]
                          (map #(str (defs/thing-label %) ": " (text/in-words (places (where %)))))
                          eaten)}]
          (for [k (sort-by (fn [k] [(order (:category (defs/thing k)) 1) k])
                           (remove food? (distinct (concat (keys now) (keys then)))))
                :let [n (now k 0)]]
            {:id      k
             :label   (defs/thing-label k)
             :graphic (:graphic (defs/thing k))
             :count   n
             :change  (change n (get then k 0))
             :lines   [(if (pos? (long n)) (str (text/in-words (places (where k))) ".") "None left.")]}))))

(defonce ^:private latest (atom nil))    ; [world rows]

(defn rows
  "What to show, food first: [{:id :label :graphic :count :change :low? :lines} ...]. :change is
   that of a day, nil when it is not known; :lines say where all of it is. Worked out once for each
   world and content, however often it is asked."
  [world]
  (let [[of content made] @latest]
    (if (and (identical? of world) (identical? content (defs/content)))
      made
      (nth (reset! latest [world (defs/content) (made-rows world)]) 2))))
