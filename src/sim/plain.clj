(ns sim.plain
  "A whole mod in one file, in the words of a player. PURE: `content` makes of it what the game goes by.

   The file is the mod.edn of the mod itself, and a picture lies beside it:

     {:name      \"Drum\"
      :building  {:drum {:label   \"Drum\"
                         :about   \"Whoever has nothing to do plays it.\"
                         :picture \"drum.png\"
                         :menu    :furniture                   ; where in the build menu
                         :cost    {:wood 30}}}
      :memory    {:heard {:label \"Heard the drum\"
                          :about \"Somebody played it close by.\"
                          :mood  5
                          :lasts \"0.5 days\"}}
      :free-time {:play {:says   \"Playing the drum\"
                         :at     :drum
                         :lasts  \"20 seconds\"
                         :odds   3                            ; a stroll is 1
                         :leaves :heard                       ; this memory, for everybody
                         :within 8}}}                         ; cells

   What it changes of the game, or of another mod, is under :changes, as {:thing {:wall {:holds-out #times 1.5}}}; that may be
   all there is. See sim.changes.

   Its names are short, and get that of the mod in front: :drum is :drum/drum to everybody else. A name that the file
   does not have is one of the game, so a pastime can be :at :campfire.
   Whatever these words cannot say goes under :also, in the words of the game: :also {:light {...}} for a building. Whoever
   wants still more has :content and :code beside them. A word may be left out if it has a value of its own below."
  (:require
   [clojure.string :as str]
   [sim.changes    :as changes]
   [sim.text       :as text]))

(set! *warn-on-reflection* true)

(def words
  "What there can be, and what can be said of each: {word [what it has to be, in words, and its test]}, and which must be."
  (let [some-text  ["words in quotes" string?]
        a-number   ["a number" number?]
        a-name     ["a name, as :drum" keyword?]
        some-ticks ["a time, as \"20 seconds\", \"3 hours\" or \"2 days\"" #(and (string? %) (re-matches #"[0-9]+(\.[0-9]+)? (second|hour|day)s?" %))]
        or-code    (fn [[what ok?]] [(str what ", or the name of a function, as my-mod.code/odds") #(or (qualified-symbol? %) (ok? %))])
        in-full    ["a map in the words of the game" map?]]
    {:building  {:must [:label :picture :cost]
                 :says {:label some-text, :about some-text, :picture some-text, :menu a-name, :work a-number, :strength a-number, :also in-full
                        :cost  ["what it takes, as {:wood 30}" #(and (map? %) (seq %) (every? keyword? (keys %)) (every? pos-int? (vals %)))]}}
     :memory    {:must [:label :mood :lasts]
                 :says {:label some-text, :about some-text, :mood a-number, :lasts some-ticks, :also in-full}}
     :free-time {:must [:says :at :lasts]
                 :says {:says some-text, :at a-name, :lasts some-ticks, :odds (or-code a-number), :leaves a-name, :within a-number, :also in-full}}}))

(defn- fault! [& words] (throw (ex-info (apply str words) {})))

(defn- ticks
  "\"20 seconds\" in ticks. Seconds are those of the player at normal speed, hours and days those of the colony."
  [s]
  (let [[_ n unit] (re-matches #"([0-9.]+) (second|hour|day)s?" s)]
    (max 1 (Math/round (* (Double/parseDouble n) (double (case unit "second" 30 "hour" 1250 "day" 30000)))))))

(defn- check!
  "What the file says of each `kind` of thing is in words that there are, and nothing is wanting."
  [kind entries]
  (when-not (map? entries) (fault! kind " has to be a map, as {:drum {...}}"))
  (doseq [[id says] entries, :let [here (str kind " " id), {:keys [must] can :says} (words kind)]]
    (when-not (simple-keyword? id) (fault! here ": a name has to be as :drum"))
    (when-not (map? says) (fault! here " has to be a map, as {:label \"...\"}"))
    (doseq [[word x] says, :let [[what ok?] (can word)]]
      (when-not what (fault! here " says " word ", which is not a word here." (or (text/did-you-mean word (keys can)) (str " It can say " (text/in-words (sort (keys can))) "."))))
      (when-not (ok? x) (fault! here " says " word " " (pr-str x) ", and that has to be " what ".")))
    (when-let [word (first (remove (set (keys says)) must))] (fault! here " does not say " word ": " (first (can word)) "."))))

(defn- building [id {:keys [label about picture menu cost work strength also] :or {menu :furniture work 200 strength 60}}]
  [{:thing   {id (merge (cond-> {:kind :building :ticker-type :long :label label :architect {:in menu :order 1000} :from-start? true
                                 :graphic id :path-cost 21 :holds-out strength :material (key (first cost)) :cost cost :work-to-build work}
                          about (assoc :about about))
                        also)}
    :graphic {id {:image picture}}}])

(defn- memory [id {:keys [label about mood lasts also]}]
  [{:thought {id (merge (cond-> {:label label :mood-offset (/ (double mood) 100.0) :duration (ticks lasts)} about (assoc :says about))
                        also)}}])

(defn- free-time [own id {:keys [says at lasts odds leaves within also] :or {odds 1.0 within 8}}]
  (let [leaves (some-> leaves own)]
    [{:pastime {id (merge (cond-> {:says says :at (own at) :ticks (ticks lasts) :odds odds}
                            ;; who still has it in mind would rather do something else
                            leaves (assoc :near {:cells within :remember leaves} :less-after {leaves 0.2}))
                          also)}}]))

(defn prefix
  "What goes in front of the names of the mod called `mod-name`: \"My Drum\" gives \"my-drum\"."
  [mod-name]
  (let [s (str/replace (str/replace (str/lower-case mod-name) #"[^a-z0-9]+" "-") #"^[-0-9]+|-+$" "")]
    (if (seq s) s "mod")))

(defn content
  "The content, {category {id entry}}, of the mod whose mod.edn is `says`."
  [{:keys [name] :as says}]
  (let [says  (select-keys says (keys words))
        _     (when (changes/ops-in? says) (fault! "#add, #times and #without are words for what is under :changes"))
        _     (run! (fn [[kind entries]] (check! kind entries)) says)
        full  (fn [id] (keyword (prefix name) (clojure.core/name id)))
        own   (fn [kind] (fn [id] (if (contains? (kind says) id) (full id) id)))
        made  (concat (mapcat (fn [[id b]] (building (full id) b)) (:building says))
                      (mapcat (fn [[id m]] (memory (full id) m)) (:memory says))
                      (mapcat (fn [[id f]] (free-time (fn [x] (let [kind (if (= x (:at f)) :building :memory)] ((own kind) x))) (full id) f)) (:free-time says)))]
    (apply merge-with merge {} made)))
