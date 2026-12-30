(ns sim.changes
  "What systems and mods change of content that others brought, all of it settled at once. PURE. Who was loaded first is
   not known here, so it cannot matter: the same changes give the same content.

   A change is {category {id {key value}}}, laid over what is there, map into map. In place of a value there can be

     :remove             take it away, or a whole def
     #add 10             so much more                       #times 1.5   so many times as much
     #add [:drum/reed]   these too, in a list or a set      #without [:torch]   not these

   WHAT COMES OF SEVERAL. At each place first comes what is set, then all that is added, then all factors, then what is
   taken out. A whole number stays one. So those who say #add and #times all have their say. Two who SET one thing to two
   values, or of whom one takes away what the other changes, disagree. Then
     1. whoever :needs the other one has the last word, as they know of it;
     2. else the player has, if they were asked before (`chosen`);
     3. else it stays as it is, and is told of: a clash."
  (:require
   [sim.text :as text]))

(set! *warn-on-reflection* true)

(defrecord Op [does with])

(defn op? [x] (instance? Op x))

(def readers "What an EDN reader has to know to read a change."
  {'add #(->Op :add %) 'times #(->Op :times %) 'without #(->Op :without %)})

(defn ops-in? "Is there an #add or the like anywhere in `x`?" [x] (boolean (some op? (tree-seq coll? seq x))))

(defn- fault! [by & words] (throw (ex-info (apply str words) {:by by})))

(defn in-words "The path `at`, as in the files: \":thing :wall :holds-out\"." [at] (apply str (interpose " " at)))

;; ---------------------------------------------------------------------------
;; What each one wants
;; ---------------------------------------------------------------------------

(defn- a-list? [x] (and (coll? x) (not (map? x))))

(defn- fits!
  "`op` can be done to `has`."
  [by at has {:keys [does with] :as op}]
  (let [tag (str "#" (name does)), say #(apply fault! by "it says " tag " " (pr-str with) " at " (in-words at) %&)]
    (case does
      :times   (when-not (number? with) (say ", and that takes a number"))
      :without (when-not (a-list? with) (say ", and that takes a list, as " tag " [:torch]"))
      :add     (when-not (or (number? with) (a-list? with)) (say ", and that takes a number or a list")))
    (cond (and (number? with) (not (number? has)))
          (say ", where " (if (nil? has) "there is nothing" (str (pr-str has) " is")) ", and not a number")
          (and (a-list? with) (not (or (nil? has) (a-list? has))))
          (say ", where " (pr-str has) " is, and not a list"))
    op))

(defn- claims
  "What `by` wants of `has`, which is at the path `at`, when it `says` that: [{:by :at :does :with} ...], one for each place."
  [by at has says]
  (cond (op? says)                                              [(assoc (into {} (fits! by at has says)) :by by :at at)]
        (= :remove says)                                        [{:by by :at at :does :remove}]
        (and (map? says) (or (map? has) (and (nil? has) (seq says)))) (mapcat (fn [[k v]] (claims by (conj at k) (get has k) v)) says)
        (ops-in? says)                                          (fault! by "it sets " (in-words at) " to something with an #add, #times or #without in it")
        :else                                                   [{:by by :at at :does :set :with says}]))

;; ---------------------------------------------------------------------------
;; Who has their way
;; ---------------------------------------------------------------------------

(defn- whole? "Does it say all there is to say of a place?" [{:keys [does]}] (contains? #{:set :remove} does))

(defn- places-above [at] (map #(subvec at 0 %) (range 2 (count at))))

(defn- settled
  "{:stand claims :clashes [...]} of `claims`. (needs? a b): does the mod a build on b?"
  [claims needs? chosen]
  (let [at     (group-by :at claims)
        under  (reduce (fn [m c] (reduce #(update %1 %2 conj c) m (places-above (:at c)))) {} claims)
        rivals (fn [w] (filter #(not= (:by w) (:by %))
                               (concat (under (:at w))
                                       (filter #(if (whole? %) (not= (select-keys w [:does :with]) (select-keys % [:does :with])) (= :remove (:does w)))
                                               (at (:at w))))))
        ;; [the claims for the whole place that stand, a clash or nil]
        judge  (fn [place]
                 (let [wholes (filter whole? (at place))
                       pairs  (for [w wholes, r (rivals w)] [w r])
                       who    (into (sorted-set) (mapcat #(map :by %)) pairs)
                       choice (get chosen place)
                       choice (when (or (= :nobody choice) (contains? who choice)) choice)
                       stand  (filter (fn [w] (let [rs (rivals w)]
                                                (cond (empty? rs) true, choice (= choice (:by w)), :else (every? #(needs? (:by w) (:by %)) rs))))
                                      wholes)]
                   [stand
                    (when (and (empty? stand) (not choice)
                               (some (fn [[w r]] (not (or (needs? (:by w) (:by r)) (needs? (:by r) (:by w))))) pairs))
                      {:at place :wants (vec (for [by who] (or (first (map #(dissoc % :at) (filter #(= by (:by %)) wholes)))
                                                               {:by by :does :change})))})]))
        judged (map judge (sort-by str (distinct (map :at (filter whole? claims)))))
        stand  (mapcat first judged)
        gone   (into #{} (map :at) stand)
        lost   (into #{} (comp (filter #(= :remove (:does %))) (map :at)) stand)]
    {:stand   (remove (fn [c] (or (some gone (places-above (:at c))) (and (not (whole? c)) (lost (:at c)))))
                      (concat stand (remove whole? claims)))
     :clashes (vec (keep second judged))}))

;; ---------------------------------------------------------------------------
;; Doing it
;; ---------------------------------------------------------------------------

(defn- without-key [m [k & more]]
  (cond (not (contains? m k)) m
        more                  (assoc m k (without-key (get m k) more))
        :else                 (dissoc m k)))

(defn- worked
  "`has` after all `ops`, which come in the order of the names of the mods."
  [has ops]
  (let [with (fn [does] (map :with (filter #(= does (:does %)) ops)))]
    (if (number? has)
      (let [x (reduce * (reduce + has (filter number? (with :add))) (with :times))]
        (if (int? has) (Math/round (double x)) x))
      (let [had  (or has [])
            more (remove (set had) (distinct (mapcat seq (filter coll? (with :add)))))
            out  (into #{} cat (with :without))
            all  (remove out (concat had more))]
        (if (set? had) (set all) (vec all))))))

(defn- done
  "`content` once all of `claims` are done to it."
  [content claims]
  (let [wholes  (sort-by (juxt (comp count :at) (comp str :at)) (filter whole? claims))
        content (reduce (fn [c {:keys [at does with]}] (if (= :remove does) (without-key c at) (assoc-in c at with))) content wholes)]
    (reduce (fn [c [at ops]]
              (let [has (get-in c at), now (worked has (sort-by :by ops))]
                (if (= [nil []] [has now]) c (assoc-in c at now))))
            content (sort-by (comp str key) (group-by :at (remove whole? claims))))))

(defn laid
  "`content`, {category {id entry}}, with `changes` laid over it, [{:by name :needs #{name} :says change} ...], in whatever
   order: {:content :unmet :clashes}.
     :needs    all that it builds on, and what those build on
     chosen    {path name}, what the player said of a clash before; :nobody if it is to stay as it was
     wrong     (wrong category id entry) -> why it cannot be like that, in words, or nil
     :unmet    [{:by :category :id} ...], what would be changed and is not there
     :clashes  [{:at path :wants [{:by :does :with} ...]} ...]; :does is :set, :remove, :change (something in it), or
               :alone, when each of them can be, but not all together.
   What one of them wants and can never be is thrown, as an ex-info with :by."
  [content changes chosen wrong]
  (let [changes (sort-by :by changes)
        needs   (into {} (map (juxt :by :needs)) changes)
        needs?  (fn [a b] (contains? (needs a) b))
        unmet   (vec (for [{:keys [by says]} changes, [category entries] says, id (keys entries)
                           :when (not (contains? (get content category) id))]
                       {:by by :category category :id id}))
        all     (vec (for [{:keys [by says]} changes, [category entries] says, [id v] entries
                           :when (contains? (get content category) id)
                           claim (claims by [category id] (get-in content [category id]) v)]
                       claim))
        {:keys [stand clashes]} (settled all needs? chosen)
        now     (done content stand)]
    (reduce (fn [result [[category id :as at] claims]]
              (if-let [reason (when (contains? (get now category) id) (wrong category id (get-in now at)))]
                (let [by-mod (into (sorted-map) (group-by :by claims))
                      alone  (fn [by] (done (select-keys content [category]) (by-mod by)))]
                  (doseq [by (keys by-mod), :let [c (alone by)]
                          :when (contains? (get c category) id)]
                    (when-let [reason (if (= 1 (count by-mod)) reason (wrong category id (get-in c at)))] (fault! by reason)))
                  (let [choice (get chosen at)]
                    (cond-> (assoc-in result (into [:content] at) (get-in (if (by-mod choice) (alone choice) content) at))
                      (not (or (= :nobody choice) (by-mod choice)))
                      (update :clashes #(conj (into [] (remove (fn [c] (= at (take 2 (:at c))))) %)
                                              {:at at :wants (vec (for [by (keys by-mod)] {:by by :does :alone}))})))))
                result))
            {:content now :unmet unmet :clashes clashes}
            (sort-by (comp str key) (group-by #(subvec (:at %) 0 2) all)))))

(defn all-needed
  "Of `needs`, {name [name ...]}, for each name all that it builds on, and what those build on."
  [needs]
  (update-vals needs (fn [ns] (loop [all (set ns)]
                                (let [more (into all (mapcat needs) all)] (if (= more all) all (recur more)))))))

(defn told
  "A clash in a sentence, for whoever wrote one of the mods."
  [{:keys [at wants]}]
  (let [who (text/in-words (map :by wants))]
    (if (= :alone (:does (first wants)))
      (str who " change " (in-words at) ", and it cannot be as all of them want it")
      (str who " disagree about " (in-words at) ", so it stays as it was"
           (when (some (comp a-list? :with) wants) ". With #add [...] both could add to it")))))
