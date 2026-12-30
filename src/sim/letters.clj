(ns sim.letters
  "The letter feed: stored, saved event notifications (RimWorld's envelope
   stack). The deliberate counterpoint to sim.alerts: an ALERT is a derived
   condition that vanishes when the world improves; a LETTER records that
   something HAPPENED, and history cannot be derived from present state, so
   letters live in the world (:letters, plain data, saves for free) until the
   player dismisses them. None is ever thrown away unread: the list folds
   what does not fit.

   One writer: ALL posting goes through `post` (the job/assign discipline), so
   id minting, tick stamping and the log entry can never drift
   between producers. Producers today: the storyteller's incident executors,
   the :pawn-died consumer, and breakdowns/start-break. A future system posts a
   letter with one `post` call and zero UI changes; WHAT it says is content
   (letters.edn: label/body/envelope), resolved at use time like every def.

   A letter:
     {:id n :def kw :tick n :map id :subject str-or-nil :targets [entity-id-or-cell ...]
      :params {kw str}                           ; only when it has any
      :expires n                                 ; tick at which it goes by itself
      :joiner pawn                               ; the person asking to join in it
      :at cell :hurt? true                       ; who is there already, and badly hurt
      :about data}                               ; what whoever posted it has to know to go on
   :map is the one it comes from (sim.maps), where its targets are and an answer has its effect.
   :subject is the instance half of the title (\"Colonist died: Mira\");
   :targets is what the dialog's Jump-to centers the camera on; :params fills the
   {words in braces} of the def's :body. A letter that has `answers` is a question: it is
   answered, not dismissed. No :read? flag
   yet: opening the dialog is transient view state, and un-dismissed letters
   staying visibly pending IS the RimWorld behavior. Ids mint from
   :next-letter-id (the :next-zone-id pattern)."
  (:require
   [clojure.string :as str]
   [sim.defs :as defs]
   [sim.log  :as log]
   [sim.plug :as plug]
   [sim.temperature :as temperature]))

(set! *warn-on-reflection* true)

(defn letters
  "The pending letters of `world`, oldest first. [] when none."
  [world]
  (:letters world []))

(defn post
  "Append a letter to `world`'s feed: {:def kw, :subject str?, :targets ids?, :params?,
   :expires?, :joiner?, :at?, :hurt?, :about?, :fact?}, the last being the id of the fact in the record that it
   tells of (sim.record.words says how). Mints the id, stamps the tick, and logs :letter/posted. The ONE
   writer; producers never touch :letters directly."
  [world {:keys [def subject targets] :as letter}]
  (let [id (long (:next-letter-id world 1))
        l  (merge {:id      id
                   :def     def
                   :tick    (:clock world 0)
                   :map     (:map-id world 1)
                   :subject subject
                   :targets (vec targets)}
                  (select-keys letter [:params :expires :joiner :at :hurt? :about])
                  (when-let [fact (:fact letter)] {:fact fact}))]
    (-> world
        (assoc :letters (conj (letters world) l) :next-letter-id (inc id))
        (log/append {:type :letter/posted :letter-id id :def def :subject subject}))))

(defn dismiss
  "Remove letter `id` from the feed (a no-op when it is already gone, so a
   double-click cannot throw)."
  [world id]
  (update world :letters (fn [ls] (filterv #(not= id (:id %)) (or ls [])))))

(defn from-here?
  "Did `letter` come from the map in view?"
  [world letter]
  (= (:map letter 1) (:map-id world 1)))

(defn overdue
  "The letters from the map in view whose time is up."
  [world]
  (let [clock (long (:clock world 0))]
    (filterv (fn [{:keys [expires] :as l}] (and expires (<= (long expires) clock) (from-here? world l))) (letters world))))

(defn lapse
  "Remove the letters from the map in view whose time is up."
  [world]
  (reduce dismiss world (map :id (overdue world))))

(defn halts?
  "Has a letter come between the worlds `before` and `after` that stops the game?"
  [before after]
  (let [seen (long (:next-letter-id before 1))]
    (boolean (and (< seen (long (:next-letter-id after 1)))
                  (some #(and (<= seen (long (:id %))) (:pauses? (defs/letter (:def %))))
                        (letters after))))))

(defn by-id
  "The pending letter with `id`, or nil."
  [world id]
  (first (filter #(= id (:id %)) (letters world))))

;; --- those who wait for an answer -------------------------------------------

(defn answers
  "What the player can answer to `letter`, left to right, from the point :letter-answer: {:label :do}, with a
   :tip and :cannot? if there is something against it. (do world letter-id) is the world with that answer
   given, which takes the letter away."
  [world letter]
  (into [] (mapcat #((:answers %) world letter)) (plug/entries :letter-answer)))

(defn question?
  "Does `letter` wait for an answer?"
  [world letter]
  (boolean (seq (answers world letter))))

(defn waiting
  "The people who ask something in a letter and are somewhere on the map in view, as pawns to draw:
   each with the :pos where they are, and the id of their letter, negative, for an :id."
  [world]
  (for [{:keys [id joiner at] :as letter} (letters world)
        :when (and joiner at (from-here? world letter))]
    (assoc joiner :pos at :id (- (long id)))))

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

(defn titles
  "What to call `letter` in a list, the best first, for as much room as there is: its :short with
   the subject, the same with the first word of that, the title, the label alone."
  [letter]
  (let [base    (title (dissoc letter :subject))
        subject (:subject letter)
        short   (:short (defs/letter (:def letter)))]
    (cond-> []
      (and short subject) (conj (fill short {:subject subject}) (fill short {:subject (first (str/split subject #" "))}))
      subject             (conj (title letter))
      true                (conj base))))

(defn body
  "What the def of `letter` says, its :params filled in, and then the {temperatures°}, so that a param
   can be one; \"\" for an unknown def. What is shown of a letter is sim.record.words/said."
  ^String [letter]
  (temperature/filled (fill (:body (defs/letter (:def letter)) "") (:params letter {}))))

(defn envelope
  "Envelope kind for `letter`: :good, :neutral or :threat; :neutral for an
   unknown def or an unspecified envelope."
  [letter]
  (:envelope (defs/letter (:def letter)) :neutral))
