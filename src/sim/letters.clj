(ns sim.letters
  "The letter feed: stored, saved event notifications (RimWorld's envelope
   stack). The deliberate counterpoint to sim.alerts: an ALERT is a derived
   condition that vanishes when the world improves; a LETTER records that
   something HAPPENED, and history cannot be derived from present state, so
   letters live in the world (:letters, plain data, saves for free) until the
   player dismisses them.

   One writer: ALL posting goes through `post` (the job/assign discipline), so
   id minting, tick stamping, the cap and the log entry can never drift
   between producers. Producers today: the storyteller's incident executors,
   the :pawn-died consumer, and mental/start-break. A future system posts a
   letter with one `post` call and zero UI changes; WHAT it says is content
   (letters.edn: label/body/envelope), resolved at use time like every def.

   A letter:
     {:id n :def kw :tick n :subject str-or-nil :targets [entity-id-or-cell ...]
      :params {kw str}}                          ; only when it has any
   :subject is the instance half of the title (\"Colonist died: Mira\");
   :targets is what the dialog's Jump-to centers the camera on; :params fills the
   {words in braces} of the def's :body. No :read? flag
   yet: opening the dialog is transient view state, and un-dismissed letters
   staying visibly pending IS the RimWorld behavior. Ids mint from
   :next-letter-id (the :next-zone-id pattern)."
  (:require
   [clojure.string :as str]
   [sim.defs :as defs]
   [sim.log  :as log]))

(set! *warn-on-reflection* true)

(def ^:const max-letters
  "Cap on pending letters; past it the OLDEST is dropped (the log's ring
   discipline). A player ignoring 30 letters has stopped reading them."
  30)

(defn letters
  "The pending letters of `world`, oldest first. [] when none."
  [world]
  (:letters world []))

(defn post
  "Append a letter to `world`'s feed: {:def kw, :subject str?, :targets ids?, :params?}.
   Mints the id, stamps the tick, drops the oldest past max-letters, and logs
   :letter/posted. The ONE writer; producers never touch :letters directly."
  [world {:keys [def subject targets params]}]
  (let [id (long (:next-letter-id world 1))
        l  (cond-> {:id      id
                    :def     def
                    :tick    (:clock world 0)
                    :subject subject
                    :targets (vec (or targets []))}
             params (assoc :params params))
        ls (conj (letters world) l)
        ls (if (> (count ls) max-letters) (subvec ls 1) ls)]
    (-> world
        (assoc :letters ls :next-letter-id (inc id))
        (log/append {:type :letter/posted :letter-id id :def def :subject subject}))))

(defn dismiss
  "Remove letter `id` from the feed (a no-op when it is already gone, so a
   double-click cannot throw)."
  [world id]
  (update world :letters (fn [ls] (filterv #(not= id (:id %)) (or ls [])))))

(defn by-id
  "The pending letter with `id`, or nil."
  [world id]
  (first (filter #(= id (:id %)) (letters world))))

;; --- def resolution (use-time reads, graceful on a dangling :def) -----------

(defn title
  "Pill/dialog title for `letter`: the def's label, plus ': subject' when the
   instance carries one. An unknown def falls back to the def keyword's name."
  ^String [letter]
  (let [base (or (:label (defs/letter (:def letter)))
                 (name (:def letter :letter)))]
    (if-let [s (:subject letter)]
      (str base ": " s)
      base)))

(defn fill
  "`text` with every {word} that `params` has (keyed by keyword) filled in."
  ^String [text params]
  (reduce-kv (fn [s k v] (str/replace s (str "{" (name k) "}") (str v)))
             (str text) params))

(defn body
  "Dialog body text for `letter`, its :params filled in; \"\" for an unknown def."
  ^String [letter]
  (fill (:body (defs/letter (:def letter))) (:params letter {})))

(defn envelope
  "Envelope kind for `letter`: :good, :neutral or :threat; :neutral for an
   unknown def or an unspecified envelope."
  [letter]
  (:envelope (defs/letter (:def letter)) :neutral))
