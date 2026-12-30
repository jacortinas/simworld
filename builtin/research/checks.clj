(ns research.checks
  "What has to be true of the research tree as a whole. A spec sees one def at a time;
   these rules are about what one def says of another.

   `problems` returns a sentence per broken rule, [] for a sound tree. The suite runs it
   over the bundled content. It takes the content as an argument, so a mod's can be
   checked the same way."
  (:require
   [clojure.set  :as set]
   [sim.defs     :as defs]
   [sim.moment   :as moment]
   [sim.plug     :as plug]))

(set! *warn-on-reflection* true)

(defn- before
  "Every node that has to be finished before `node` can be, however far back."
  [nodes node]
  (loop [seen #{} todo (:requires (nodes node))]
    (if-let [n (first todo)]
      (if (seen n)
        (recur seen (rest todo))
        (recur (conj seen n) (concat (rest todo) (:requires (nodes n)))))
      seen)))

(defn- node-problems [{:keys [nodes things tiers deeds]} from-start id]
  (let [{:keys [tier requires unlocks idea]} (nodes id)
        earlier (before nodes id)
        have    (into from-start (mapcat #(:unlocks (nodes %))) earlier)]
    (concat
     (when (empty? unlocks)
       [(str id " unlocks nothing")])
     (for [t unlocks :when (not (contains? things t))]
       (str id " unlocks " t ", which does not exist"))
     (for [r requires :when (not (contains? nodes r))]
       (str id " requires " r ", which does not exist"))
     (when (contains? earlier id)
       [(str id " requires itself, through its own prerequisites")])
     (when-not (contains? tiers tier)
       [(str id " is in tier " tier ", which does not exist")])
     (when-let [deed (:deed idea)]
       (if-let [{:keys [needs]} (deeds deed)]
         (for [t (sort (set/difference needs have))]
           (str id " has an idea that needs " t ", which cannot be built before it"))
         [(str id " has an idea that waits for " deed ", which nothing counts")])))))

(defn problems
  "Every broken rule in `content`, a map of :nodes, :things, :tiers, :backstories and
   :deeds. The no-arg form checks what is loaded."
  ([]
   (problems {:nodes       (defs/all :research)
              :things      (defs/all :thing)
              :tiers       (defs/all :tier)
              :backstories (defs/all :backstory)
              :deeds       (moment/deeds)}))
  ([{:keys [nodes things backstories] :as content}]
   (let [from-start (set (keep (fn [[id t]] (when (:from-start? t) id)) things))
         unlocked   (set (mapcat :unlocks (vals nodes)))]
     (vec
      (concat
       (mapcat #(node-problems content from-start %) (sort (keys nodes)))
       (for [[id t] (sort-by key things)
             :when (and (or (= :building (:kind t)) (:sow-work t)) (not (:found-only? t)))
             :let  [known? (contains? from-start id) opened? (contains? unlocked id)]
             :when (= known? opened?)]
         (if known?
           (str id " is known from the start, so unlocking it does nothing")
           (str id " can never be had: no node unlocks it and it is not :from-start?")))
       (for [[id b] (sort-by key backstories)
             node   (:ideas b)
             :when  (not (contains? nodes node))]
         (str "backstory " id " brings an idea about " node ", which does not exist")))))))

(plug/add! :content-check {:id :research :problems problems})
