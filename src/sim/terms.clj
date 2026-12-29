(ns sim.terms
  "The terms this game is played on: how hard a cold snap is, what a field gives, whether a skill is
   ever forgotten. PURE.

   Whoever goes by such a number asks for it in one line, (terms/value world :harvest), and never
   learns who has settled it. Three can, and the last word is the player's:

     the difficulty          difficulty.edn, one of six levels
     the storyteller         :bends in storytellers.edn, a rule of the house they would have
     a rule of the house     terms.edn, chosen by the player one by one

   Which terms there are, and what each is when nobody says otherwise, is terms.edn. A new level
   or rule of the house is content and nothing else; a new term is an entry there and the
   line that asks for it. An id that nothing is known of counts as not chosen.

   All of it can change in the middle of a game (sim.storyteller/change), and holds from then on.
   Making a map asks for none of it: the same seed is the same map for everybody.

   A CHOICE is what the player chooses on one page:
     {:storyteller id :difficulty id :house {rule option}}
   World state, plain and saved: (:terms world), the last two of these. Who tells the story is in
   (:storyteller world)."
  (:require
   [clojure.spec.alpha :as s]
   [sim.defs           :as defs]
   [sim.plug           :as plug]))

(set! *warn-on-reflection* true)

(s/def ::label   string?)
(s/def ::says    string?)
(s/def ::order   int?)
(s/def ::id      keyword?)
(s/def ::sets    (s/map-of keyword? any?))
(s/def ::shown   #{:percent :points})
(s/def ::usual   any?)
(s/def ::usual?  boolean?)
(s/def ::term    (s/keys :req-un [::usual] :opt-un [::label ::says ::shown ::order]))
(s/def ::level   (s/keys :req-un [::label ::says ::order ::sets] :opt-un [::usual?]))
(s/def ::options (s/coll-of (s/keys :req-un [::id ::label ::says] :opt-un [::sets]) :kind vector? :min-count 2))
(s/def ::rule    (s/and (s/keys :req-un [::label ::order ::options ::usual])
                        (fn [{:keys [usual options]}] (some #(= usual (:id %)) options))))

(defs/add-category! :term ::term)
(defs/add-category! :difficulty ::level)
(defs/add-category! :house-rule ::rule)
(defs/add-content! "defs/terms.edn")
(defs/add-content! "defs/difficulty.edn")
(defs/add-leads! {[:difficulty :sets :key] :term, [:house-rule :options :sets :key] :term, [:storyteller :bends :key] :house-rule})

;; --- what there is to choose from ----------------------------------------------

(defn- in-order
  "The entries of `category`, each with its :id."
  [category]
  (sort-by (juxt :order :id) (map (fn [[id entry]] (assoc entry :id id)) (defs/all category))))

(defn tellers "Who can tell the story."                                [] (in-order :storyteller))
(defn levels "The levels of difficulty, from easy to hard."            [] (in-order :difficulty))
(defn rules  "The rules of the house."                                 [] (in-order :house-rule))
(defn shown  "The terms of a difficulty that the player is told of." [] (filter :shown (in-order :term)))

(defn- usual-of [category] (some (fn [[id entry]] (when (:usual? entry) id)) (defs/all category)))

(defn usual
  "What is chosen for whoever has chosen nothing yet."
  []
  {:storyteller (usual-of :storyteller)
   :difficulty  (usual-of :difficulty)
   :house       (into {} (for [{:keys [id options] :as rule} (rules)]
                           ;; whoever has said nothing leaves it to the storyteller, where a rule can be
                           [id (or (some #(when-not (:sets %) (:id %)) options) (:usual rule))]))})

(defn sound
  "`choice` without what there is not: that is as `usual`. For what comes out of a file."
  [choice]
  (let [{:keys [storyteller difficulty house]} (when (map? choice) choice)
        house (when (map? house) house)
        known (fn [category id or-else] (if (defs/entry category id) id or-else))
        usual (usual)]
    {:storyteller (known :storyteller storyteller (:storyteller usual))
     :difficulty  (known :difficulty difficulty (:difficulty usual))
     :house       (into {} (for [{:keys [id options]} (rules)
                                 :let [chosen (get house id)]]
                             [id (if (some #(= chosen (:id %)) options) chosen (get-in usual [:house id]))]))}))

;; --- what has been settled ---------------------------------------------------

(defn choice
  "The choice that the game of `world` is played by."
  [world]
  (assoc (:terms world) :storyteller (get-in world [:storyteller :def])))

(defn played-by
  "`world` with `choice` for its terms. For a game that has not begun; in one that has, somebody else
   takes over with some ceremony (sim.storyteller/change)."
  [world choice]
  (let [{:keys [storyteller] :as choice} (sound choice)]
    (-> world
        (assoc :terms (dissoc choice :storyteller))
        (assoc-in [:storyteller :def] storyteller))))

(defn in-force
  "The option that holds for rule `id` of the house: the player's own, or what the storyteller makes
   of it, or the usual one."
  [{:keys [storyteller house]} id]
  (let [{:keys [options usual]} (defs/entry :house-rule id)
        option (fn [id] (some #(when (and (= id (:id %)) (:sets %)) %) options))]
    (or (option (get house id))
        (option (get-in (defs/storyteller storyteller) [:bends id]))
        (option usual))))

(defn- laid-over
  "`value` in place of `usual`; of maps, only what it says."
  [usual value]
  (if (map? usual) (merge usual value) value))

(defn settled
  "Every term under `choice`, {term value}."
  [choice]
  (let [usual (update-vals (defs/all :term) :usual)]
    (transduce (map :sets) (completing (partial merge-with laid-over)) usual
               (cons (defs/entry :difficulty (:difficulty choice))
                     (map #(in-force choice (:id %)) (rules))))))

(defonce ^:private last-settled (atom nil))     ; {:by [choice content] :terms {term value}}

(defn value
  "What `term` is in `world`, here and now. Asked for everybody at work in every tick, so what was
   `settled` is kept until something else is chosen."
  [world term]
  (let [teller                     (get-in world [:storyteller :def])
        chosen                     (:terms world)
        content                    (defs/content)
        {:keys [by terms]}         @last-settled
        [was-teller was-chosen was-content] by]
    (if (and by (identical? teller was-teller) (identical? chosen was-chosen) (identical? content was-content))
      (get terms term)
      (let [terms (settled (choice world))]
        (reset! last-settled {:by [teller chosen content] :terms terms})
        (get terms term)))))

(plug/add! :state {:id :terms :of :game :fresh (fn [_] (dissoc (usual) :storyteller))})
