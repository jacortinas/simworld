(ns sim.look
  "What a colonist LOOKS like, as plain data: one def id per layer, e.g.
     {:body :body/thin :hair :hair/bob :skin :skin/tan ...}
   The shapes and colors behind the ids are content (resources/defs/looks.edn);
   sim.art.person draws them.

   A look is a pure function of the colonist's identity, rolled once and STORED on
   the pawn: the library of parts keeps growing, and a derived look would give
   every existing colonist a new haircut each time it did. Each layer rolls on its
   own stream, so new hats never change anybody's shirt, and none of it touches the
   colonist generator's stream."
  (:require
   [sim.defs :as defs]
   [sim.rng  :as rng]))

(set! *warn-on-reflection* true)

(def layers
  "Look key -> the :layer of looks.edn entries it is picked from."
  {:body :body, :head :head, :face :face, :hair :hair, :beard :beard, :hat :hat
   :shirt :shirt, :coat :coat
   :skin :skin, :hair-color :hair-color, :shirt-color :cloth, :pants-color :trouser
   :coat-color :leather, :hat-color :leather})

(def ^:private contrast
  "Color layer -> the color it must stand apart from: a coat the shade of the skin
   reads as no coat, a hat the shade of the hair reads as hair."
  {:shirt-color :skin, :coat-color :skin, :hat-color :hair-color})
(def ^:const ^:private min-contrast 70.0)

(def ^:const ^:private grey-from 45)
(def ^:const ^:private grey-by   75)

(defn identity-seed
  "Deterministic seed from the identity fields. Clojure's string and keyword hashes
   are stable across JVMs."
  ^long [{:keys [name gender age]}]
  (rng/derive-seed (long (hash (str name))) (long (hash gender)) (long (or age 30))))

(defn- distance ^double [a b]
  (Math/sqrt (double (reduce + (map (fn [x y] (let [d (- (double x) (double y))] (* d d))) a b)))))

(defn- pick
  "Weighted pick among the `layer` entries that suit `gender` and stand apart from
   the rgb `against` (nil: anything goes), in sorted-id order."
  [seed layer gender against]
  (let [pool  (->> (defs/all :look)
                   (filter (fn [[_ e]] (and (= layer (:layer e))
                                            (or (nil? (:gender e)) (= gender (:gender e)))
                                            (or (nil? against) (<= min-contrast (distance against (:rgb e)))))))
                   (sort-by key))
        total (reduce + 0.0 (map #(double (:weight (val %) 1)) pool))
        roll  (* total (double (first (rng/next-double seed))))]
    (loop [[[id e] & more] pool, left roll]
      (let [left (- (double left) (double (:weight e 1)))]
        (if (or (neg? left) (empty? more)) id (recur more left))))))

(defn roll
  "The look for an identity map {:name :gender :age}."
  [{:keys [gender age] :as who}]
  (let [seed   (identity-seed who)
        stream (fn [k] (rng/derive-seed seed (long (hash k))))
        choose (fn [look k layer]
                 (assoc look k (pick (stream k) layer gender (:rgb (defs/look (get look (contrast k)))))))
        look   (reduce-kv choose {} (apply dissoc layers (keys contrast)))
        grey?  (< (* (double (first (rng/next-double (stream :grey)))) (- grey-by grey-from))
                  (- (double (or age 30)) grey-from))
        look   (if grey? (choose look :hair-color :grey) look)]
    (reduce-kv choose look (select-keys layers (keys contrast)))))

(defn of
  "`e`'s look: the stored one, else rolled from its identity (old saves, hand-made
   pawns)."
  [e]
  (or (:look e) (roll e)))
