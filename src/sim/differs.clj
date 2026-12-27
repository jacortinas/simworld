(ns sim.differs
  "What is different between two maps, one of which was made from the other: found by walking only
   the parts that they do not share. Of ten thousand entities some twenty are another object a
   tick later, and to find those costs microseconds and not a look at all of them.

   Clojure's large maps are trees of nodes, and a map made from another keeps every node that has
   not changed as the same object. The fields of those nodes are not public, so they are read by
   reflection, and any map that is no such tree is compared entry by entry: slower, and the same.
   sim.differs-test holds the two against each other. The like for vectors is in sim.derived."
  (:import
   (clojure.lang PersistentHashMap)
   (java.lang.reflect Field)))

(set! *warn-on-reflection* true)

(def ^:private ^Class bitmap-node (Class/forName "clojure.lang.PersistentHashMap$BitmapIndexedNode"))
(def ^:private ^Class array-node (Class/forName "clojure.lang.PersistentHashMap$ArrayNode"))
(def ^:private ^Class collision-node (Class/forName "clojure.lang.PersistentHashMap$HashCollisionNode"))

(defn- field ^Field [^Class c ^String n] (doto (.getDeclaredField c n) (.setAccessible true)))

(def ^:private ^Field root-of (field PersistentHashMap "root"))
(def ^:private ^Field branches (field array-node "array"))          ; 32 nodes, by five bits of the hash
(def ^:private ^Field bits (field bitmap-node "bitmap"))            ; which of the 32 there are
(def ^:private ^Field pairs (field bitmap-node "array"))            ; key and value, or nil and a node
(def ^:private ^Field collisions (field collision-node "array"))    ; key and value
(def ^:private ^Field collision-count (field collision-node "count"))

(defn- each-below
  "(f k v) for every entry below `node`."
  [node f]
  (cond
    (nil? node)                  nil
    (instance? array-node node)  (run! #(each-below % f) ^objects (.get branches node))
    :else
    (let [bitmap?    (instance? bitmap-node node)
          ^objects a (.get (if bitmap? pairs collisions) node)
          n          (if bitmap? (Integer/bitCount (.getInt bits node)) (.getInt collision-count node))]
      (dotimes [i n]
        (let [k (aget a (* 2 i)) v (aget a (inc (* 2 i)))]
          (if (nil? k) (each-below v f) (f k v)))))))

(defn- one-by-one
  "Compare all entries below two nodes that are not of one shape. `old` and `new` are the whole
   maps: what is not below the one node may still be in its map, below another."
  [a b old new f]
  (each-below a (fn [k va] (let [vb (get new k)] (when-not (identical? va vb) (f k va vb)))))
  (each-below b (fn [k vb] (when (nil? (get old k)) (f k nil vb)))))

(defn- compare-nodes [a b old new f]
  (cond
    (identical? a b) nil

    (and (instance? array-node a) (instance? array-node b))
    (let [^objects x (.get branches a) ^objects y (.get branches b)]
      (dotimes [i 32] (compare-nodes (aget x i) (aget y i) old new f)))

    (and (instance? bitmap-node a) (instance? bitmap-node b)
         (= (.getInt bits a) (.getInt bits b)))
    (let [^objects x (.get pairs a) ^objects y (.get pairs b)]
      (dotimes [i (Integer/bitCount (.getInt bits a))]
        (let [ka (aget x (* 2 i)) va (aget x (inc (* 2 i)))
              kb (aget y (* 2 i)) vb (aget y (inc (* 2 i)))]
          (cond
            (and (nil? ka) (nil? kb)) (compare-nodes va vb old new f)
            (and ka kb (= ka kb))     (when-not (identical? va vb) (f ka va vb))
            :else
            (do (if ka (when-not (get new ka) (f ka va nil)) (one-by-one va nil old new f))
                (if kb
                  (when-not (get old kb) (f kb nil vb))
                  (each-below vb (fn [k v] (when (nil? (get old k)) (f k nil v)))))
                ;; the one of them that moved a level down is below the other
                (when (and ka (nil? kb))
                  (when-let [now (get new ka)] (when-not (identical? va now) (f ka va now)))))))))

    :else (one-by-one a b old new f)))

(defn each
  "Calls (f key before after) once for every key of the maps `old` and `new` whose value is
   another object in the one than in the other, with nil where there is none. In no order. No
   value may be nil."
  [old new f]
  (cond
    (identical? old new) nil
    (and (instance? PersistentHashMap old) (instance? PersistentHashMap new))
    (compare-nodes (.get root-of old) (.get root-of new) old new f)
    :else
    (do (doseq [[k a] old] (let [b (get new k)] (when-not (identical? a b) (f k a b))))
        (doseq [[k b] new] (when-not (contains? old k) (f k nil b))))))
