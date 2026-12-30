(ns sim.orders
  "What the player has ordered for ONE plant or building: marks on it, which people then see to. PURE. The
   tools that go over a rectangle (sim.command) and the buttons for what is chosen (sim.actions) both come
   here, so they cannot differ."
  (:require
   [clojure.string :as str]
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.flora  :as flora]
   [sim.gloom  :as gloom]))

(set! *warn-on-reflection* true)

(defn plant
  "World `w` with plant `t` marked for its order (flora/order), or not any more. One too young to give
   anything is passed over, and one nobody can see. A marked plant is what give-chop offers; the mark is
   plain plant state, so it saves for free, and goes when the work is done."
  [w t on?]
  (cond
    (gloom/out-of-sight? w t) w
    (not on?)                 (entity/update-entity w (:id t) dissoc :chop?)
    (flora/ripe? t)           (entity/update-entity w (:id t) assoc :chop? true)
    :else                     w))

(defn open-up
  "World `w` with container `b` to be opened, if it is sealed, or left shut. One that is left shut is not
   taken down either: it would have to be opened first."
  [w b on?]
  (cond
    (not (entity/sealed? b))  w
    (gloom/out-of-sight? w b) w     ; or a drag across the mountain would find it
    on?                       (entity/update-entity w (:id b) assoc :open? true)
    :else                     (entity/update-entity w (:id b) dissoc :open? :deconstruct?)))

(defn warning
  "What the player is to be asked before building `b` is taken down, or nil: the :ask-first of its def, whose
   {words in braces} are keys of `b`, but where that has a :when only while `b` has something under that key,
   and if that is a map its keys are such words too: {name} of who lies there and not of the grave.
   A grave may be dug and filled in again, but not with somebody in it."
  [w b]
  (when-let [{:keys [says] needs :when} (:ask-first (defs/thing (:def b)))]
    (let [held (get b needs)
          word (merge b (when (map? held) held))]
      (when (and (entity/built? b) (not (:deconstruct? b)) (not (gloom/out-of-sight? w b))
                 (or (nil? needs) held))
        (str/replace says #"\{([^{} ]+)\}" (fn [[_ k]] (str (word (keyword k)))))))))

(defn take-down
  "World `w` with building `b` ordered gone. A BLUEPRINT vanishes at once and all that was
   brought to it lies there, one stack per material. A finished building is only marked: a
   colonist takes it apart (sim.job :deconstruct), and opens it first if it is sealed. One that
   nobody can see is left alone."
  [w b]
  (cond
    (gloom/out-of-sight? w b) w
    (entity/blueprint? b)
    (reduce-kv (fn [w material n]
                 (entity/place w (entity/make-item material (:pos b) n) (:pos b)))
               (entity/remove-entity w (:id b))
               (:delivered b {}))
    :else
    (entity/update-entity w (:id b) merge
                          (cond-> {:deconstruct? true} (entity/sealed? b) (assoc :open? true)))))

(defn leave-standing
  "World `w` in which building `b` stays after all."
  [w b]
  (if (:deconstruct? b)
    (entity/update-entity w (:id b) dissoc :deconstruct? :open?)
    w))

(defn call-off
  "World `w` without any order for `e`. A plan is an order as a whole."
  [w e]
  (case (:kind e)
    :tree     (plant w e false)
    :building (cond (entity/blueprint? e) (take-down w e)
                    (:deconstruct? e)     (leave-standing w e)
                    :else                 (open-up w e false))
    w))

(defn ordered?
  "Is there an order for `e` that can be called off?"
  [e]
  (boolean (or (:chop? e) (:deconstruct? e) (and (:open? e) (entity/sealed? e)) (entity/blueprint? e))))
