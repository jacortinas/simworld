(ns sim.detail
  "Pure content for the pawn details pane (sim.ui.detail-pane). Each TAB is a
   (world, pawn) -> [row ...] producer, where a ROW is a tiny vocabulary the GL
   view interprets:

     {:type :text   :s s}              a plain line
     {:type :header :s s}              a section heading
     {:type :note   :s s}              a dim secondary line (e.g. a thought)
     {:type :bar    :label s :frac f}  a 0..1 meter with a caption
     {:type :bad-bar ...}              the same, for something one wants little of

   So the GL pane stays a dumb interpreter and the CONTENT is headless-tested, the
   same split as sim.inspect / sim.ui.inspect-panel. Tabs are DATA (`tabs`): a later
   phase fills a stub (Health/Gear/Social) by swapping that tab's :rows fn, with no
   change to the shell. Depends only on sim.defs + sim.mood (pure)."
  (:require
   [clojure.string :as str]
   [sim.defs   :as defs]
   [sim.health :as health]
   [sim.mental :as mental]
   [sim.mood   :as mood]))

(set! *warn-on-reflection* true)

;; --- row constructors (the vocabulary) ------------------------------------

(defn- text   [s] {:type :text   :s s})
(defn- header [s] {:type :header :s s})
(defn- note   [s] {:type :note   :s s})
(defn- bar
  [label frac]
  {:type :bar :label label :frac (-> (double frac) (max 0.0) (min 1.0))})

(defn- pct-offset
  "A mood offset as a signed percent string: -0.12 -> \"-12%\", 0.06 -> \"+6%\"."
  [o]
  (let [n (long (Math/round (* 100.0 (double o))))]
    (str (when (pos? n) "+") n "%")))

;; --- Bio tab --------------------------------------------------------------

(defn- passion-mark
  "Trailing marker for a skill's passion: major **, minor *, none ''."
  [passion]
  (case passion :major " **" :minor " *" ""))

(defn- skill-line
  "'<Label> <level><passion>' for skill `sk` on the pawn."
  [pawn sk]
  (let [{:keys [level passion]} (get-in pawn [:skills sk])]
    (str (:label (defs/skill sk) (name sk)) " " (long (or level 0)) (passion-mark passion))))

(defn bio-rows
  "Identity rows for a pawn: name, gender/age, backstories, traits, skills. A bare
   (un-generated) pawn yields just its name; every absent field is skipped, so this
   degrades cleanly."
  [_world pawn]
  (let [g   (some-> (:gender pawn) name)
        age (:age pawn)
        cb  (some-> (defs/backstory (get-in pawn [:backstory :childhood])) :title)
        ab  (some-> (defs/backstory (get-in pawn [:backstory :adulthood])) :title)
        trs (->> (:traits pawn) (keep #(:label (defs/trait %))) sort)
        sks (->> (:skills pawn) keys sort)]
    (vec
     (concat
      [(text (:name pawn))]
      (when (and g age) [(text (str g ", " age))])
      (when cb [(text (str "Childhood: " cb))])
      (when ab [(text (str "Adulthood: " ab))])
      (when (seq trs) (cons (header "Traits") (map text trs)))
      (when (seq sks) (cons (header "Skills") (map #(text (skill-line pawn %)) sks)))))))

;; --- Needs tab ------------------------------------------------------------

(def ^:private need-order
  "Needs in display order. One whose def says :hidden? is left out."
  [[:food "Food"] [:rest "Rest"] [:recreation "Recreation"]])

(defn needs-rows
  "Need meters, then a Mood meter that also says where the mood is heading, then one dim
   note per thought ('Hungry  -6%'). The RimWorld Needs tab's mood breakdown, in miniature."
  [world pawn]
  (let [thoughts (concat (mood/active-thoughts world pawn)   ; situational (current state)
                         (mood/memory-thoughts pawn))        ; memory (decaying past events)
        m        (mood/mood world pawn)
        pct      (fn [x] (long (Math/round (* 100.0 (double x)))))
        now      (pct m)
        goal     (pct (mood/target world pawn))
        breaking (mental/break-label pawn)]
    (vec
     (concat
      ;; a mental break headlines the tab: it is the most urgent thing about a pawn
      (when breaking [(header (str "! Mental break: " breaking))])
      [(header "Needs")]
      (for [[k label] need-order
            :when (not (:hidden? (defs/need k)))]
        (bar label (double (get-in pawn [:needs k] 1.0))))
      [(header "Mood")
       (bar (str "Mood " now "%"
                 (cond (< now goal) (str ", rising to " goal "%")
                       (> now goal) (str ", falling to " goal "%")))
            m)]
      (map (fn [t] (note (str (:label t) "  " (pct-offset (:offset t))))) thoughts)))))

;; --- Health tab (Phase 2) --------------------------------------------------

(def ^:private capacity-order
  "Capacities shown, in display order."
  [[:consciousness "Consciousness"] [:moving "Moving"]
   [:manipulation "Manipulation"] [:sight "Sight"]])

(defn- hediff-line
  "'Cut, left leg (7)' with a trailing '(tended)' once dressed. A part that is gone reads
   'Missing left leg', and '(fresh)' while the stump still wants a bandage."
  [{:keys [def part severity tended?] :as hediff}]
  (let [label (:label (defs/hediff def) (name def))
        part  (str/lower-case (:label (get-in (defs/body :humanlike) [:parts part]) (name part)))]
    (if (health/missing? hediff)
      (str label " " part (when (health/needs-tending? {:health [hediff]}) " (fresh)"))
      (str label ", " part " (" (long (Math/ceil (double severity))) ")"
           (when tended? " (tended)")))))

(defn health-rows
  "Capacity meters + blood + pain + malnutrition, then one line per hediff. A pristine pawn
   reads 'No injuries'; DOWNED headlines the tab when capacities are under the
   act thresholds (the elastic-failure banner)."
  [_world pawn]
  (if-not (health/impaired? pawn)
    [(note "No injuries")]
    (vec
     (concat
      (when (health/downed? pawn) [(header "! Downed")])
      [(header "Capacities")]
      (map (fn [[tag label]] (bar label (health/capacity pawn tag))) capacity-order)
      [(bar "Blood" (health/blood pawn))]
      (let [p (health/pain pawn)]
        (when (pos? p) [(assoc (bar (str "Pain " (long (Math/round (* 100.0 p))) "%") p)
                               :type :bad-bar)]))
      (when-let [{:keys [label]} (health/malnutrition-effects pawn)]
        (let [m (health/malnutrition pawn)]
          [(assoc (bar (str "Malnutrition " (long (Math/round (* 100.0 m))) "%, " label) m)
                  :type :bad-bar)]))
      (when (seq (:health pawn))
        (cons (header "Injuries") (map #(note (hediff-line %)) (:health pawn))))))))

;; --- Stub tabs (Phases 3/4 replace these :rows fns) ------------------------

(defn gear-rows   [_world _pawn] [(note "Unarmed, no apparel")])
(defn social-rows [_world _pawn] [(note "No relationships")])

;; --- Tab registry (DATA) --------------------------------------------------

(def tabs
  "Ordered detail tabs. Each {:id :label :rows (world pawn)->rows}. Adding/filling a
   tab is a data edit; the GL pane never changes."
  [{:id :bio    :label "Bio"    :rows bio-rows}
   {:id :needs  :label "Needs"  :rows needs-rows}
   {:id :health :label "Health" :rows health-rows}
   {:id :gear   :label "Gear"   :rows gear-rows}
   {:id :social :label "Social" :rows social-rows}])

(defn tab
  "The tab spec for `id`, or nil."
  [id]
  (first (filter #(= id (:id %)) tabs)))

(defn rows
  "Rows for tab `tab-id` over (world, pawn). An unknown/absent id falls back to the
   first tab (reload-safe), so the pane always has content."
  [world pawn tab-id]
  ((:rows (or (tab tab-id) (first tabs))) world pawn))
