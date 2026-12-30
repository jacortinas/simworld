(ns sim.content-check
  "Looks through all content for slips of the pen, which nothing else tells of: a cost of :stoen, which nobody can ever
   bring, a :lable that nobody reads, an incident with no code behind it, a picture that is not there. A spec
   (sim.defs) sees one value at a time and refuses what is wrong. This sees what one def says of another, and only
   REPORTS it: a def may name something that comes with a mod which is not here.

   `problems` is a sentence for each, [] when all is well. The suite wants that of our content, and sim.mods asks it for
   each mod that it loads.

   WHAT IT GOES BY. The keys that an entry can have are those of the spec of its category. So whoever gives defs a new
   key puts it into the spec, as ever, and all is said. For a key in the content of somebody else there is
   `defs/add-keys!`. That what is under a key is the id of something is in `leads` below, or said by a system with
   `defs/add-leads!`. What has no spec but `map?` is not looked into."
  (:require
   [clojure.java.io     :as io]
   [clojure.spec.alpha  :as s]
   [sim.changes         :as changes]
   [sim.defs            :as defs]
   [sim.plug            :as plug]
   [sim.research-checks :as research-checks]
   [sim.rhythm          :as rhythm]
   [sim.trigger         :as trigger]))

(set! *warn-on-reflection* true)

(defn- plugged [point] #(map :id (plug/entries point)))

(def ^:private leads
  "Path in the content -> what an id there is one of: a category of defs, or a function that gives all there are. A path
   begins with the category and goes down by the keys; :key and :val are those of a map whose keys are ids."
  {[:terrain :graphic]             :graphic
   [:terrain :clutter :graphics]   :graphic
   [:terrain :mine-floor]          :terrain
   [:terrain :yield :key]          :thing
   [:thing :graphic]               :graphic
   [:thing :fuel :graphic]         :graphic
   [:thing :fuel :material]        :thing
   [:thing :material]              :material
   [:thing :cost :key]             :thing
   [:thing :yield :key]            :thing
   [:thing :needs :key]            :need
   [:thing :skills :key]           :skill
   [:thing :traits]                :trait
   [:thing :after-eating]          :thought
   [:thing :bench-for]             (plugged :work/type)
   [:thing :architect :in]         (plugged :architect)
   [:thing :bed]                   #(keep :bed (vals (defs/all :terrain)))
   [:graphic :cover]               :graphic
   [:skill :governs]               (plugged :work/type)
   [:backstory :skill-gains :key]  :skill
   [:backstory :ideas]             :research
   [:hediff :on-skin]              :hediff
   [:hediff :death-letter]         :letter
   [:storyteller :taste :key]      :incident
   [:storyteller :clocks :kind]    #(keys (methods rhythm/beat))
   [:incident :contents :key]      :thing
   [:incident :end-letter]         :letter
   [:incident :mildly :letter]     :letter
   [:incident :not-during]         :incident
   [:script :does :do]             #(keys (methods trigger/act))
   [:script :fact :kind]           :fact
   [:place :soil]                  :terrain
   [:place :wall]                  :terrain
   [:place :plants]                :thing
   [:place :crate :contents :key]  :thing
   [:place :scripts :script]       :script
   [:faction :dress :val]          :look
   [:faction :goods :key]          :thing})

;; ---------------------------------------------------------------------------
;; What a spec says
;; ---------------------------------------------------------------------------

(defn- form [spec]
  (cond (s/spec? spec)                          (s/form spec)
        (and (keyword? spec) (s/get-spec spec)) (s/form spec)
        :else                                   spec))

(defn- of-kind [f] (when (seq? f) (name (first f))))

(defn- specs-in "Those that `f`, an s/and or an s/or, is made of." [f]
  (case (of-kind f) "and" (rest f), "or" (take-nth 2 (drop 2 f)), nil))

(defn- keys-in
  "{key spec} for a map that `spec` is about, or nil if it says nothing of keys."
  [spec]
  (let [f (form spec)]
    (if (= "keys" (of-kind f))
      (let [{:keys [req-un opt-un]} (apply hash-map (rest f))]
        (not-empty (into {} (map (juxt (comp keyword name) identity)) (concat req-un opt-un))))
      (not-empty (into {} (map keys-in) (specs-in f))))))

(defn- walk
  "What there is to say of `v`, which is at `path`, for the reader `at` and has to satisfy `spec`: [[what ...] ...]."
  [path at spec v]
  (let [f (form spec), known (when (map? v) (keys-in f))]
    (cond
      known
      (let [added (defs/added-keys path)]
        (mapcat (fn [[k x]]
                  (let [spec (or (known k) (get added k)) path (conj path k) at (conj at k)]
                    (cond (nil? spec)                             [[:unknown path at k]]
                          ;; one that a spec knows was looked at when it was loaded
                          (or (known k) (s/valid? spec x))        (walk path at spec x)
                          :else                                   [[:wrong path at x]])))
                v))

      (keyword? v) [[:id path at v]]

      :else
      (case (of-kind f)
        ("and" "or") (distinct (mapcat #(walk path at % v) (specs-in f)))
        "map-of"  (let [[_ of-key of-val] f]
                    (when (map? v)
                      (mapcat (fn [[k x]] (concat (walk (conj path :key) at of-key k) (walk (conj path :val) (conj at k) of-val x))) v)))
        "coll-of" (when (coll? v) (mapcat #(walk path at (second f) %) v))
        "tuple"   (when (sequential? v) (mapcat #(walk path at %1 %2) (rest f) v))
        nil))))

;; ---------------------------------------------------------------------------
;; What is wrong
;; ---------------------------------------------------------------------------

(defn- there-are [lead] (set (if (keyword? lead) (defs/ids lead) (lead))))

(defn- said [at] (apply str (interpose " " at)))

(defn- of-defs []
  (let [leads (merge leads (defs/added-leads))
        there (update-vals leads there-are)]
    (for [category (sort (defs/categories))
          [id entry] (sort-by (comp str key) (defs/all category))
          [what path at x] (walk [category] [category id] (defs/spec-of category) entry)
          :let [problem (case what
                          :unknown (str (said at) ": nobody knows " x)
                          :wrong   (str (said at) " is not as it has to be: " (pr-str x))
                          :id      (when-let [ids (there path)]
                                     (when-not (ids x)
                                       (str (said at) ": there is no " (when (keyword? (leads path)) (str (leads path) " ")) x))))]
          :when problem]
      problem)))

(defn- picture? [path] (or (io/resource path) (.isFile (io/file path))))

(defn- of-pictures []
  (for [[id {:keys [image facings]}] (sort-by (comp str key) (defs/all :graphic))
        path (distinct (cons image (keep :image (vals facings))))
        :when (not (picture? path))]
    (str ":graphic " id " has no picture: there is no " path)))

(defn- of-buildings
  "Every building in the build menu has a sign there."
  []
  (for [[id {:keys [architect]}] (sort-by key (defs/all :thing))
        :when (and architect (not (defs/entry :graphic (defs/sign id))))]
    (str ":thing " id " is in the build menu without a sign: there is no :graphic " (if-let [mod (namespace id)] (str ":" mod "/icon-") ":icon/") (name id) ", and it has no picture")))

(defn- of-incidents []
  (for [id (sort (defs/ids :incident)) :when (not (plug/entry :incident id))]
    (str ":incident " id " does nothing: no code is plugged in for it")))

(defn- of-patches []
  (concat (for [{:keys [by category id]} (defs/unmet)] (str by " changes " category " " id ", and there is none"))
          (map changes/told (defs/clashes))))

(defn problems
  "A sentence for everything in the content that leads nowhere, once all systems are there."
  []
  (vec (concat (of-defs) (of-pictures) (of-buildings) (of-incidents) (of-patches) (research-checks/problems))))
