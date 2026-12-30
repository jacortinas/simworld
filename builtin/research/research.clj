(ns research.research
  "What the colony knows, and how it comes to know more.

   A NODE (research.edn) is one thing to learn. Colonists work on the current node at
   a bench (research.bench); finishing it makes its :unlocks buildable. An IDEA is
   the other half: something the colony did or suffered teaches one colonist enough to
   make a node cheaper, once. Ideas belong to people, so each one is announced by a
   letter and leaves that colonist with a good memory.

   State is plain data in the world, so it saves for free:
     {:current node-or-nil
      :points  {node work-done}        ; kept per node, so switching loses nothing
      :done    #{node}
      :ideas   {node {:by name :pawn id}}
      :deeds   {deed {pawn-id times}}
      :by      {node {pawn-id work-done}}}   ; whose work it was, until the node is done

   Points and deeds are written with a world-level ADD (sim.tick-delta :tally-world):
   many colonists may add in the same tick, and adding is safe in any order.

   Ideas never read sim.log. The log is a bounded record of what happened; it must not
   drive the game. A deed worth waiting for (sim.moment) is counted here instead."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as str]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.letters    :as letters]
   [sim.log        :as log]
   [sim.mood       :as mood]
   [sim.plug       :as plug]
   [sim.record     :as record]
   [sim.schedule   :as schedule]
   [sim.tick-delta :as td]))

(set! *warn-on-reflection* true)

(def empty-state
  "A colony that has learned nothing yet."
  {:current nil :points {} :done #{} :ideas {} :deeds {} :by {}})

(defn node-of "The node `id` (:research in the content of any part or mod), or nil." [id] (defs/entry :research id))

;; --- reading ---------------------------------------------------------------

(defn state [world] (:research world empty-state))

(defn done? [world node] (contains? (:done (state world)) node))

(defn idea
  "Who had the idea for `node`: {:by name :pawn id}, or nil."
  [world node]
  (get-in (state world) [:ideas node]))

(defn cost
  "Points `node` takes in all, less the share an idea saves."
  ^double [world node]
  (* (double (:points (node-of node) 0))
     (if (idea world node) (- 1.0 (defs/rule :idea-saves)) 1.0)))

(defn points
  "Points put into `node` so far."
  ^double [world node]
  (double (get-in (state world) [:points node] 0.0)))

(defn missing
  "The nodes that must be finished before `node` can be started."
  [world node]
  (remove #(done? world %) (:requires (node-of node))))

(defn available?
  "Can `node` be researched now?"
  [world node]
  (boolean (and (node-of node)
                (not (done? world node))
                (empty? (missing world node)))))

(defn nodes
  "Every node id, by tier and then by name."
  []
  (sort-by (juxt #(:tier (node-of %)) #(:label (node-of %)) identity)
           (defs/ids :research)))

(defn current
  "The node being researched, or nil. A node that has left the content reads as nil."
  [world]
  (let [node (:current (state world))]
    (when (and node (available? world node)) node)))

(defn locked-by
  "The unfinished node that has to be researched before `thing` can be built or sown, or
   nil when nothing stands in the way."
  [world thing]
  (let [openers (filter #(some #{thing} (:unlocks (node-of %))) (nodes))]
    (when-not (some #(done? world %) openers)
      (first openers))))

(defn bench?
  "Is `e` a finished building that research is done at?"
  [e]
  (and (entity/built? e)
       (= :research (:bench-for (defs/thing (:def e))))))

(defn deed-count
  "How many times the colony has done `deed`, the dead included."
  ^long [world deed]
  (reduce + 0 (vals (get-in (state world) [:deeds deed]))))

;; --- writing ---------------------------------------------------------------

(defn choose
  "Make `node` the one being researched, or stop researching when it is nil. A node
   that cannot be started is ignored."
  [world node]
  (if (or (nil? node) (available? world node))
    (assoc world :research (assoc (state world) :current node))
    world))

(defn work-ops
  "The ops that put `by` points of work of `pawn-id` into `node`."
  [node by pawn-id]
  [(td/tally-world-op [:research :points node] by)
   (td/tally-world-op [:research :by node pawn-id] by)])

(defn- give-idea
  "Colonist `pawn-id` has the idea for `node`, told by letter `letter` with `params`.
   A node takes one idea, and only while it is unfinished."
  [world node pawn-id letter params]
  (if (or (done? world node) (idea world node))
    world
    (let [who   (:name (entity/entity world pawn-id))
          label (:label (node-of node))]
      (-> world
          (assoc :research (assoc-in (state world) [:ideas node] {:by who :pawn pawn-id}))
          (entity/update-entity pawn-id update :thoughts mood/add-thought :had-idea)
          (letters/post {:def     letter
                         :subject (str who ", " label)
                         :targets [pawn-id]
                         :params  (assoc params :name who :node label)})
          (log/append {:type :research/idea :node node :pawn pawn-id})))))

(defn told
  "Colonist `pawn-id` has the idea for `node` from what somebody left behind. `story` says
   how, with {name} for theirs and {node} for what it is about."
  [world pawn-id node story]
  (if (and (node-of node) (entity/entity world pawn-id))
    (give-idea world node pawn-id :idea
               {:story (letters/fill story {:name (:name (entity/entity world pawn-id))
                                             :node (:label (node-of node))})})
    world))

(defn open-questions
  "The unfinished nodes that nobody has an idea about: those that can be researched now, or
   with none of those the rest."
  [world]
  (let [left (remove #(or (done? world %) (idea world %)) (nodes))]
    (or (seq (filter #(available? world %) left)) left)))

(defn bring-ideas
  "Somebody joined: any idea their past gives them (:ideas in backstories.edn) is now
   the colony's."
  [world pawn-id]
  (reduce (fn [w story]
            (let [{:keys [title ideas]} (defs/backstory story)]
              (reduce (fn [w node]
                        (if (node-of node)
                          (give-idea w node pawn-id :idea-brought {:title title})
                          w))
                      w ideas)))
          world
          (vals (:backstory (entity/entity world pawn-id)))))

(defn- most
  "Who did most by `shares`, {pawn-id how much}, the lowest id on a tie."
  [shares]
  (ffirst (sort-by (fn [[id n]] [(- (double n)) id]) shares)))

(defn- thinker
  "Whose idea it is: the living colonist who did `deed` most."
  [world deed]
  (most (filter (fn [[id _]] (entity/entity world id))     ; the dead are gone from it
                (get-in (state world) [:deeds deed]))))

(defn- have-ideas
  "Give every idea whose deed has now been done often enough."
  [world]
  (reduce (fn [w node]
            (let [{:keys [deed story] n :count} (:idea (node-of node))]
              (if (and deed
                       (not (idea w node))
                       (not (done? w node))
                       (>= (deed-count w deed) (long n)))
                (if-let [id (thinker w deed)]
                  (give-idea w node id :idea
                             {:story (letters/fill story {:name (:name (entity/entity w id))})})
                  w)
                w)))
          world
          (nodes)))

(defn finish
  "`node` is learned: its unlocks are open, and nothing is being researched if it was. The record
   names whoever did most of the work, if they are still there."
  [world node]
  (let [{:keys [label unlocks how]} (node-of node)
        r   (state world)
        who (most (get-in r [:by node]))]
    (-> (cond-> world
          (entity/entity world who) (record/noted {:kind :learned :who who :node node}))
        (assoc :research (cond-> (update r :done conj node)
                           true                  (update :by dissoc node)
                           (= node (:current r)) (assoc :current nil)))
        (letters/post {:def     :research-done
                       :subject label
                       :params  {:node  label
                                 :opens (str/join ", " (map defs/thing-label unlocks))
                                 :how   (if how (str "\n\n" how) "")}})
        (log/append {:type :research/done :node node}))))

(defn research-system
  "Normal band, after the jobs: finish the current node once its work is in, and every
   rare interval see whether anybody has earned an idea."
  [world _due]
  (let [node  (current world)
        world (if (and node (>= (points world node) (cost world node)))
                (finish world node)
                world)]
    (if (zero? (mod (long (:clock world 0)) (long (:rare schedule/bands))))
      (have-ideas world)
      world)))

(plug/add! :state       {:id :research :of :game
                         ;; who has built already, in a save from before there was any of this, builds in stone
                         :fresh (fn [world] (cond-> empty-state (seq (:entities world)) (assoc :done #{:stonework})))})
(plug/add! :tick/normal {:id :research :order 130 :run research-system})
(plug/add! :lock        {:id :research :by locked-by :label (comp :label node-of)})
(plug/add! :deed-done   {:id :research :ops (fn [deed pawn-id] [(td/tally-world-op [:research :deeds deed pawn-id] 1)])})
(plug/add! :one-of-us   {:id :research :welcome bring-ideas})
(plug/add! :word        {:id :node :in-words #(:label (node-of %) (name %))})
;; What a script can do (triggers.triggers): whoever set it off has the idea for :node, and :story says how.
(plug/add! :scripted    {:id :idea :act (fn [world {:keys [node story]} _ pawn-id] (told world pawn-id node story))})

;; --- its content -------------------------------------------------------------

;; What one def says about ANOTHER (does the unlocked thing exist, do prerequisites loop) is for
;; research.checks to look into, not for a spec.
(s/def ::label    string?)
(s/def ::question string?)
(s/def ::tier     pos-int?)
(s/def ::points   pos-int?)
(s/def ::requires (s/coll-of keyword? :kind vector?))
(s/def ::unlocks  (s/coll-of keyword? :kind vector?))
(s/def ::deed     keyword?)
(s/def ::hint     string?)
(s/def ::story    string?)
(s/def ::how      string?)
(s/def ::count    pos-int?)
(s/def ::idea     (s/keys :req-un [::deed ::hint ::story ::count]))

(defs/add-category! :research (s/keys :req-un [::label ::tier ::points ::unlocks] :opt-un [::requires ::idea ::how]))
(defs/add-category! :tier     (s/keys :req-un [::label ::question]))
(defs/add-keys! [:backstory] {:ideas (s/coll-of keyword? :kind vector?)})   ; the nodes this person has an idea about
(defs/add-keys! [:script :does] {:node keyword? :story string?})
(defs/add-leads! {[:backstory :ideas]    :research
                  [:script :does :node] :research})
