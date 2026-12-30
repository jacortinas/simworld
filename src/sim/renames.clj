(ns sim.renames
  "What has another name now than it had once. PURE.

   A mod that calls a thing otherwise says so in its mod.edn, and one that has another name itself does:

     {:name    \"Big Drum\"
      :was     [\"Drum\"]                          ; so all that was :drum/... is :big-drum/... now
      :renamed {:big-drum/skin :big-drum/hide}}

   A save from before then has what it had, under the names of now (sim.save), and mods that speak of the old names go on as
   well: `now` puts the new ones in their place, in whatever data there is.

   NO VERSION IS ASKED FOR, as all that a mod brings begins with its name and AN OLD NAME IS NEVER GIVEN TO ANYTHING NEW
   (sim.mods sees to that). So an old name can only mean one thing, however old the save is, and it does no harm to look
   twice. What was renamed several times is followed to the end.")

(set! *warn-on-reflection* true)

(def none {:names {} :prefixes {} :mods {}})

(defn- next-name
  "What `k` was called after that, or nil if that is its name."
  [{:keys [names prefixes]} k]
  (when-let [prefix (and (keyword? k) (namespace k))]
    (or (names k) (some-> (prefixes prefix) (keyword (name k))))))

(defn name-now
  "What `k` is called now by the `table`, or nil if that goes round in a ring."
  [table k]
  (loop [k k, seen #{k}]
    (if-let [k' (next-name table k)]
      (when-not (seen k') (recur k' (conj seen k')))
      k)))

(defn table
  "Of `mods`, [{:name :prefix :renamed {old new} :was [[name prefix] ...]} ...]: {:names {old new} :prefixes {old new} :mods {old new}}."
  [mods]
  {:names    (into {} (mapcat :renamed) mods)
   :prefixes (into {} (for [{:keys [prefix was]} mods, [_ old] was :when (not= old prefix)] [old prefix]))
   :mods     (into {} (for [{:keys [name was]} mods, [old] was] [old name]))})

(defn now
  "`x`, whatever data it is, with every name in it as it is now. What has none that is old is the same object as before. Where
   two things are one now, a map keeps what it has under that name, or else what is under the first of the old ones."
  [{:keys [names prefixes] :as table} x]
  (letfn [(in-map [m]
            (let [[m moved] (reduce-kv (fn [[m moved :as so-far] k v]
                                         (let [k' (in k), v' (in v)]
                                           (cond (not (identical? k k')) [(dissoc m k) (conj moved [(str k) k' v'])]
                                                 (identical? v v')       so-far
                                                 :else                   [(assoc m k v') moved])))
                                       [m []] m)]
              (reduce (fn [m [_ k v]] (if (contains? m k) m (assoc m k v))) m (sort-by first moved))))
          (in-fields [m] (reduce-kv (fn [r k v] (let [v' (in v)] (if (identical? v v') r (assoc r k v')))) m m))
          (in-all [xs] (let [xs' (map in xs)] (when-not (every? true? (map identical? xs xs')) xs')))
          (in [x]
            (cond (instance? clojure.core.Vec x) x                 ; of plain numbers
                  (keyword? x)                 (or (when (next-name table x) (name-now table x)) x)
                  (or (vector? x) (record? x)) (in-fields x)
                  (map? x)                     (in-map x)
                  (seq? x)                     (if-let [xs (in-all x)] (with-meta (doall xs) (meta x)) x)
                  (coll? x)                    (if-let [xs (in-all x)] (into (empty x) xs) x)           ; a set, a queue
                  :else                        x))]
    (if (and (empty? names) (empty? prefixes)) x (in x))))

(defn mod-now "What the mod that was once called `mod-name` is called now." [{:keys [mods]} mod-name] (get mods mod-name mod-name))
