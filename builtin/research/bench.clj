(ns research.bench
  "Work at the bench: the job, who takes it, and what the player hears of it: how far it is, and advice when nothing is
   being learned."
  (:require
   [research.research :as research]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.job         :as job]
   [sim.movement    :as movement]
   [sim.plug        :as plug]
   [sim.reservation :as reservation]
   [sim.skill       :as skill]
   [sim.terms       :as terms]
   [sim.text        :as text]
   [sim.think       :as think]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

;; --- the job -----------------------------------------------------------------

(defn study
  "A job to RESEARCH the colony's current node at bench `bench-id`, from the cell
   `stand` beside it. It ends after one session, so that a researcher looks up now and
   then to eat, sleep or do something more urgent. Reserves the bench."
  [bench-id stand]
  {:type       :research
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :bench-id   bench-id
   :stand      stand
   :phase      :go-to-bench    ; :go-to-bench | :work
   :ticks      0
   :path       nil
   :path-index 0})

(def ^:const session-ticks
  "How long one sitting at the bench lasts, about an hour and a half on the colony's clock."
  2000)

(defn- study-delta
  [world pawn]
  (let [job   (:job pawn)
        pid   (:id pawn)
        node  (research/current world)
        bench (entity/entity world (:bench-id job))]
    (cond
      (job/done? job) td/empty-delta

      ;; Learned, or the player stopped it: a good end. The points are in the world,
      ;; so nothing is lost, and a changed mind simply sends the work to the new node.
      (nil? node) (job/mark-state-delta pawn :complete)

      (not (and bench (research/bench? bench))) (job/mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-bench
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (job/next-phase-delta pid :work))
            :failed  (td/cat-delta d (job/mark-state-delta pawn :failed))
            :walking (td/cat-delta d (job/mark-in-progress-delta pawn))))

        :work
        (let [ticks (inc (long (:ticks job 0)))]
          (td/cat-delta
           (job/work-xp-delta pawn :research)
           (td/delta (conj (research/work-ops node (* (skill/work-speed world pawn :research) (double (terms/value world :research))) pid)
                           (td/assoc-in-op pid [:job :ticks] ticks)))
           (if (< ticks (long session-ticks))
             td/empty-delta
             (job/mark-state-delta pawn :complete))))))))

(defn- behind?
  "Is `cell` directly behind (north of) building `b`? A colonist working there faces the
   player over the bench instead of turning their back or hiding it."
  [b [x y]]
  (let [[ox oy] (:pos b)
        [w _]   (:size b [1 1])]
    (and (= (long y) (dec (long oy)))
         (<= (long ox) (long x) (+ (long ox) (long w) -1)))))

(defn- give-research
  "While something is being researched, the nearest free bench this pawn can work at,
   from behind it when there is room. The bench is reserved, so a bench is a seat: a
   second researcher needs a second bench."
  [world pawn ctx]
  (when (research/current world)
    (let [pos        (:pos pawn)
          claims     (:claims ctx)
          candidates (for [b     (entity/buildings world)
                           :when (and (research/bench? b)
                                      (reservation/reservable? claims (:id b) (:id pawn)))
                           :let  [stand (think/nearest-stand world pawn ctx (think/adjacent-stand-cells world b)
                                                             #(if (behind? b %) 0 1))]
                           :when stand]
                       [b stand])]
      (when (seq candidates)
        (let [[b stand] (first (sort-by (fn [[b _]] [(think/manhattan pos (:pos b)) (:id b)])
                                        candidates))]
          (study (:id b) stand))))))

(plug/add! :job {:id :research :go-on study-delta :claims (reservation/under :bench-id)})
;; Research is what is left to do when all else is done, so a colony that wants to learn faster gives somebody a better
;; priority for it.
(plug/add! :work/type    {:id :research :order 100 :label "Research" :sign :research})
(plug/add! :work/giver   {:id :research :order 170 :work {:research 10} :give give-research})
(plug/add! :work/skilled {:id :research :phase :work :work :research})
(plug/add! :doing        {:id :research :says "Research"})

;; --- what the player hears of it ---------------------------------------------

(defn- learning [world]
  (when-let [node (research/current world)]
    (let [cost (research/cost world node)
          part (if (pos? cost) (min 1.0 (/ (research/points world node) cost)) 1.0)]
      [{:key      [:node node]
        :label    (:label (research/node-of node))
        :sign     :research
        :value    (text/percent part)
        :progress part
        :lines    [(if (some research/bench? (entity/buildings world))
                     "Somebody with [Research](work) work learns this at the bench."
                     "It waits for a [research bench](build/research-bench).")]
        :go       [:open :research]}])))

(plug/add! :under-way {:id :research :order 20 :look learning})

(defn- choose-advice
  "A research bench stands idle because nothing has been chosen, and there is something
   to choose."
  [world _pawns]
  (when (and (nil? (research/current world))
             (some #(research/available? world %) (research/nodes))
             (some research/bench? (entity/buildings world)))
    {:count 1 :label "Choose what to research"}))

(defn- bench-advice
  "There is something to learn and nowhere to do it."
  [world _pawns]
  (when (and (some #(research/available? world %) (research/nodes))
             (not-any? #(:bench-for (defs/thing (:def %))) (entity/buildings world)))
    {:count 1 :label "Build a research bench"}))

(plug/add! :alert {:id :no-research :order 120 :severity :advice :sign :research :go :research :detect choose-advice
                   :says "The bench stands idle. [Choose something](research) to learn."})
(plug/add! :alert {:id :no-bench :order 130 :severity :advice :sign :research :go :build/research-bench :detect bench-advice
                   :says "Better walls, beds and fields have to be learned first, at a [research bench](build/research-bench)."})
