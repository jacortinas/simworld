(ns sim.plain-test
  "A mod in plain words is the same as one written out in full, and a slip in it is told of in words that help."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [clojure.test    :refer [are deftest is use-fixtures]]
   [sim.defs        :as defs]
   [sim.doing       :as doing]
   [sim.entity      :as entity]
   [sim.mods        :as mods]
   [sim.pawngen     :as pawngen]
   [sim.plain       :as plain]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.systems]
   [sim.tools       :as tools]
   [sim.ui.systems]
   [sim.world       :as world]))

(def ^:private state @#'mods/state)
(def ^:dynamic ^:private *folder* nil)

(use-fixtures :each
  (fn [t]
    (let [dir    (io/file (System/getProperty "java.io.tmpdir") (str "sim-plain-test-" (System/nanoTime)))
          before (@#'mods/as-it-is)
          was    @state]
      (try (binding [save/*save-dir* (str dir "/saves") *folder* (str dir "/mods")] (t))
           (finally (@#'mods/back-to! before)
                    (reset! state was)
                    (run! #(io/delete-file % true) (reverse (file-seq dir))))))))

(def ^:private drum
  {:name      "Drum"
   :building  {:drum {:label "Drum" :about "Whoever has nothing to do plays it." :picture "drum.png" :menu :furniture :cost {:wood 30}}}
   :memory    {:heard {:label "Heard the drum" :about "Somebody played it close by." :mood 5 :lasts "0.5 days"}}
   :free-time {:play {:says "Playing the drum" :at :drum :lasts "20 seconds" :odds 3 :leaves :heard :within 8}}})

(defn- load-it! [says & files]
  (doseq [[path in] (partition 2 (list* "mod.edn" (pr-str says) "drum.png" "a picture" files)), :let [f (io/file *folder* "drum" path)]]
    (io/make-parents f)
    (spit f in))
  (with-out-str (mods/load-all! *folder*)))

(defn- camp []
  (reduce (fn [w i] (entity/add-entity w (first (pawngen/pawn (+ 5 (long i)) [(+ 8 (* 3 (long i))) 12]))))
          (-> (world/initial-world {:width 30 :height 30})
              (assoc :storyteller {:def :nobody} :clock 5000)
              (entity/add-entity (@#'entity/make-built :drum/drum [15 15])))
          (range 3)))

(defn- playing [world] (filter #(= :drum/play (:type (:job %))) (entity/colonists world)))
(defn- heard [world] (filter #(some (comp #{:drum/heard} :def) (:thoughts %)) (entity/colonists world)))

(deftest a-drum-in-one-file-is-built-played-and-heard
  (is (= "[sim.mods] loaded: Drum\n" (load-it! drum)) "and there is no slip in what it makes")
  (is (= [] (mods/left-out)))
  (let [tool (first (filter #(= :drum/drum (:builds %)) (tools/tools)))]
    (is (= [:build/drum/drum :furniture "Drum"] ((juxt :id :in :label) (tools/tool (:id tool)))) "it can be taken in hand from the menu")
    (is (= :drum/drum (:icon tool)) "without a sign of its own it is shown as it looks"))
  (let [worlds (take 12000 (iterate simulation/tick (camp)))
        begun  (first (filter (comp seq playing) worlds))
        after  (first (filter (comp seq heard) worlds))]
    (is (some? begun))
    (is (= "Playing the drum" (doing/says begun (first (playing begun)))))
    (is (every? #(<= (count (playing %)) 1) worlds) "one at a time")
    (is (some? after))
    (save/save! begun "mid")
    (let [later #(mapv (juxt :pos :needs :thoughts) (entity/colonists (nth (iterate simulation/tick %) 700)))]
      (is (= (later begun) (later (save/open "mid")))))))

(deftest code-can-be-added-for-what-words-cannot-say
  (load-it! (-> drum
                (assoc :code ["night.clj"])
                (assoc-in [:free-time :play :odds] 'drum.night/odds)
                (assoc-in [:free-time :play :also] {:then 'drum.night/then}))
            "night.clj" "(ns drum.night) (defn odds [_ _] 50.0) (defn then [world _] (update world :songs (fnil inc 0)))")
  (is (= [] (mods/left-out)))
  (is (some :songs (take 6000 (iterate simulation/tick (camp))))))

(deftest a-slip-is-told-of-in-words-that-help
  (are [path value words]
       (let [said (try (plain/content (assoc-in drum path value)) nil (catch Exception e (ex-message e)))]
         (is (str/includes? (str said) words)))
    [:building :drum :cots] {:wood 30}   ":building :drum says :cots, which is not a word here. Did you mean :cost?"
    [:building :drum :cost] 30           "that has to be what it takes, as {:wood 30}"
    [:building :drum :zzzzzzz] 1         "It can say :about, :also, :cost"
    [:free-time :play :lasts] 20         "says :lasts 20, and that has to be a time, as \"20 seconds\""
    [:memory :heard] {:mood 5 :lasts "1 day"} ":memory :heard does not say :label: words in quotes."
    [:building] [:drum]                  ":building has to be a map"
    [:building "drum"] {}                "a name has to be as :drum"))

(deftest a-name-that-leads-nowhere-is-told-of
  (load-it! (assoc-in drum [:free-time :play :at] :durm))
  (is (str/includes? (:why (first (mods/left-out))) ":pastime :drum/play is done at :durm, and there is no such thing. Did you mean :drum/drum?")))

(deftest a-word-that-is-not-there-in-mod-edn
  (load-it! (assoc drum :freetime {}))
  (is (str/includes? (:why (first (mods/left-out))) "mod.edn says :freetime, and nobody knows what that is. Did you mean :free-time?")))

(deftest names-are-the-mods-own
  (is (= ["my-drum" "kitchen" "mod"] (map plain/prefix ["My Drum!" "50-kitchen" "42"])))
  (is (= :campfire (get-in (plain/content (assoc-in drum [:free-time :play :at] :campfire)) [:pastime :drum/play :at])) "or one of the game"))
