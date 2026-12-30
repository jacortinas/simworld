(ns sim.social
  "RELATIONSHIPS: colonists talk, come to like or loathe each other, and it matters.

     sim.social.talk     when somebody talks to whom, and what kind of talk it is
     sim.social.words    the sentence that is told of it
     sim.social.opinion  what each remembers of the others, and thinks of them for it
     sim.social.brawl    a slight or an insult answered with fists
     sim.social.tab      the Social tab
     sim.render.layers.speech    speech bubbles, the dust of a brawl, lines to friends and rivals

   Here is what the rest of the game does to them: whoever is nursed or carried to bed is
   grateful, a tale is remembered, and a death weighs on everybody by what they thought of the dead. That comes on
   top of what the whole colony feels at a death (sim.simulation).

   State: under :social in the world {:brawls :lost who died last}, their :founders, ids, and under
   :social on a pawn {:last tick of the last talk, :wants? to talk, :about what they remember,
   :log what was said}. An opinion is never stored."
  (:require
   [clojure.spec.alpha :as s]
   [sim.calendar       :as calendar]
   [sim.curve          :as curve]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.plug           :as plug]
   [sim.record         :as record]
   [sim.schedule       :as schedule]
   [sim.social.brawl]
   [sim.social.opinion :as opinion]
   [sim.social.tab]
   [sim.social.talk]
   [sim.social.words   :as words]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Content. What each key does is told in social.edn.
;; ---------------------------------------------------------------------------

(s/def ::points    number?)
(s/def ::weight    (s/and number? pos?))
(s/def ::by-fit    (s/coll-of (s/tuple number? number?) :kind vector? :min-count 2))
(s/def ::tone      #{:unkind :kind})
(s/def ::leaves    keyword?)
(s/def ::xp        (s/and number? pos?))
(s/def ::fight     (s/and number? #(< 0.0 (double %) 1.0)))
(s/def ::picture   keyword?)
(s/def ::texts     (s/coll-of string? :kind vector? :min-count 1))
(s/def ::lines     ::texts)
(s/def ::about     ::texts)
(s/def ::when      (s/map-of words/moment? ::texts))   ; only what sim.social.words knows
(s/def ::label     string?)
(s/def ::both      boolean?)
(s/def ::talk      (s/keys :req-un [::label ::weight ::leaves ::picture ::lines ::about]
                           :opt-un [::by-fit ::tone ::xp ::fight ::when ::both]))

(s/def ::opinion   ::points)
(s/def ::days      (s/and number? pos?))
(s/def ::most      pos-int?)
(s/def ::each      ::days)
(s/def ::up-to     ::days)
(s/def ::loses     ::days)
(s/def ::adds-up   (s/keys :req-un [::each ::up-to ::loses]))
(s/def ::mood      (s/and number? #(<= -1.0 (double %) 1.0)))
(s/def ::mood-days ::days)
(s/def ::mood-label string?)
(s/def ::by-itself boolean?)
(s/def ::fact      keyword?)
(s/def ::feeling   (s/and (s/keys :req-un [::label]
                                  :opt-un [::adds-up ::opinion ::days ::most ::mood ::mood-days ::mood-label ::by-itself ::fact])
                          #(or (:adds-up %) (:most %))
                          #(= (contains? % :opinion) (contains? % :days))
                          #(= (contains? % :mood) (contains? % :mood-days) (contains? % :mood-label))))

(s/def ::of        (s/coll-of keyword? :kind set? :min-count 1))
(s/def ::by        ::of)
(s/def ::regard    (s/keys :req-un [::label ::of ::opinion] :opt-un [::by]))

(defs/add-category! :talk ::talk)
(defs/add-category! :feeling ::feeling)
(defs/add-category! :regard ::regard)
(defs/add-content! "defs/social.edn")
(defs/add-keys! [:trait] {:manner (s/map-of #{:kind :unkind :fights} number?)})
(defs/add-leads! {[:talk :leaves] :feeling, [:talk :picture] :graphic, [:feeling :fact] :fact
                  [:regard :of] :trait, [:regard :by] :trait})

(plug/add! :person {:id :social :what "What they remember of others, and what was last said"})
(plug/add! :state {:id :social :fresh (constantly {:brawls []})})
;; They came together wherever they go.
(plug/add! :state {:id :founders :of :game :fresh (constantly nil)})

;; ---------------------------------------------------------------------------
;; Gratitude.
;; ---------------------------------------------------------------------------

(defn- grateful
  "A listener: the patient remembers what the pawn of the event did for them, as `feeling`."
  [feeling]
  (fn [world {:keys [pawn patient]}]
    (if-let [helper (when (not= pawn patient) (entity/entity world pawn))]
      (entity/update-entity world patient opinion/remember (:clock world 0) helper feeling 1.0)
      world)))

;; ---------------------------------------------------------------------------
;; Death.
;; ---------------------------------------------------------------------------

(def ^:private weighs
  "How much of the full grief, or of the full relief, there is for somebody by how strong the
   opinion of them was."
  [[20 0.15] [100 1.0]])

(defn- take-to-heart
  "Whoever lost a friend mourns them, and whoever is rid of a rival cannot help but be glad."
  [world {:keys [pawn-id name faction person]}]
  (if faction
    world
    (let [dead (or person {:id pawn-id :name name})]
      (reduce (fn [w p]
                (let [points (opinion/opinion world p dead)]
                  (if-let [feeling ({:friend :mourned :rival :good-riddance} (opinion/standing points))]
                    (entity/update-entity w (:id p) opinion/remember (:clock world 0) dead feeling
                                          (curve/at weighs (Math/abs points)))
                    w)))
              (assoc-in world [:social :lost] {:name name :at (:clock world 0)})
              (entity/colonists world)))))

;; ---------------------------------------------------------------------------
;; A story told by somebody from elsewhere.
;; ---------------------------------------------------------------------------

(defn- hear-a-tale
  "Everybody who sat there remembers it as something that was said. The teller does too, for the
   bubble over their head, which hangs there for ten seconds."
  [world {:keys [pawn hear says]}]
  (words/keep-in-mind world {:kind :tale :by pawn :to (first hear) :says says :picture :talk-deep :shown 300}
                      (cons pawn hear)))

(plug/add! :event {:id :tale        :on :tale      :hear hear-a-tale})
(plug/add! :event {:id :nursed      :on :tended    :hear (grateful :tended-me)})
(plug/add! :event {:id :carried     :on :rescued   :hear (grateful :rescued-me)})
(plug/add! :event {:id :friend-died :on :pawn-died :hear take-to-heart})

(plug/add! :mood {:id :social :thoughts opinion/thoughts})

;; ---------------------------------------------------------------------------
;; The beginning, and forgetting.
;; ---------------------------------------------------------------------------

(defn- found-system
  "Those who are there when it all begins came together (opinion/reasons counts it for them).
   Settled once; in a save from before there were relationships nobody can say any more."
  [world _due]
  (if (:founders world)
    world
    (let [founders (when (< (long (:clock world 0)) (long calendar/ticks-per-day))
                     (map :id (entity/colonists world)))]
      (reduce #(record/noted %1 {:kind :founded :who %2})
              (assoc world :founders (set founders))
              founders))))

(defn- forget-system
  "Everybody forgets once a day what is over, so that it does not pile up in the save."
  [world _due]
  (let [clock (long (:clock world 0))]
    (reduce (fn [w id]
              (if (schedule/due? clock calendar/ticks-per-day id)
                (entity/update-entity w id opinion/forget clock)
                w))
            world
            (get-in world [:kinds :pawn]))))

;; ---------------------------------------------------------------------------
;; Friends and rivals, for the record.
;; ---------------------------------------------------------------------------

(defn- standing
  "How `a` stands to `b`, as far as it is news: :rivals if they cannot stand them, :friends if both like
   each other, which is said of the pair and so only of the one with the lower id; else nil."
  [world a b]
  (let [thinks (fn [a b] (opinion/standing (opinion/opinion world a b)))]
    (case (thinks a b)
      :rival  :rivals
      :friend (when (and (< (long (:id a)) (long (:id b))) (= :friend (thinks b a))) :friends)
      nil)))

(defn- look-at-two
  "`world` with how `a` stands to `b` now, and a fact of it if that is news: not at the first look, for
   nobody knows since when it has been so, nor soon after the same was news before."
  [world {a-id :id :as a} {b-id :id :as b}]
  (let [clock (long (:clock world 0))
        now   (standing world a b)
        {:keys [is told] :as was} (get-in (record/all world) [:stood [a-id b-id]])
        news? (and was now (not= is now)
                   (if-let [before (get told now)]
                     (<= (long (defs/rule :news-again-after)) (- clock (long before)))
                     true))]
    (if (and was (= is now))
      world
      (-> (cond-> world news? (record/noted {:kind now :who a-id :to b-id}))
          (assoc-in [:record :stood [a-id b-id]]
                    (cond-> {:is now} told (assoc :told told) news? (assoc-in [:told now] clock)))))))

(defn- look-at-friends
  "Each of ours looks once a day at how they stand to all others, everybody at a time of their own."
  [world]
  (let [clock (long (:clock world 0))
        ours  (entity/colonists world)]
    (reduce (fn [w a] (reduce #(look-at-two %1 a %2) w (remove #(= (:id a) (:id %)) ours)))
            world
            (filter #(schedule/due? clock calendar/ticks-per-day (:id %)) ours))))

(defn- of-a-death
  "Who was fond of `person`, who could not stand them, and the last thing they said."
  [world {:keys [id social] :as person} _]
  (let [who  (fn [standing] (mapv :id (filter #(= standing (opinion/standing (opinion/opinion world % person))) (entity/colonists world))))
        said (:says (last (filter #(= id (:by %)) (:log social))))]
    (cond-> {:liked (who :friend) :hated (who :rival)} said (assoc :said said))))

(plug/add! :death-scene {:id :social :scene of-a-death})
;; Before the record is tidied, at 900.
(plug/add! :tick/normal {:id :social/stood :order 899 :run (fn [world _due] (look-at-friends world))})
(plug/add! :tick/normal {:id :found  :run found-system})
(plug/add! :tick/normal {:id :forget :run forget-system})
