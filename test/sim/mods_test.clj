(ns sim.mods-test
  "Mods in a folder of their own: good ones are in the game, and of a faulty one nothing is left but the reason."
  (:require
   [clojure.java.io  :as io]
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.blame        :as blame]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.job          :as job]
   [sim.letters      :as letters]
   [sim.mods         :as mods]
   [sim.plug         :as plug]
   [sim.save         :as save]
   [sim.simulation   :as simulation]
   [sim.systems]
   [sim.trigger      :as trigger]
   [sim.world        :as world]))

(def ^:private state @#'mods/state)
(def ^:dynamic ^:private *folder* nil)

(use-fixtures :each
  (fn [t]
    (let [dir    (io/file (System/getProperty "java.io.tmpdir") (str "sim-mods-test-" (System/nanoTime)))
          before (@#'mods/as-it-is)
          was    @state]
      (try (binding [save/*save-dir* (str dir "/saves") *folder* (str dir "/mods")] (t))
           (finally (@#'mods/back-to! before)
                    (reset! state was)
                    (run! #(io/delete-file % true) (reverse (file-seq dir))))))))

(defn- mod!
  "A mod in the folder `dir`, of files {path what is in it}."
  [dir files]
  (doseq [[path in] files, :let [f (io/file *folder* dir path)]]
    (io/make-parents f)
    (spit f (if (string? in) in (pr-str in)))))

(defn- load! [] (let [said (with-out-str (mods/load-all! *folder*))] said))
(defn- there-is [] [(defs/content) (plug/plugged-in) (update-vals (@#'mods/our-multimethods) methods) (set (map ns-name (all-ns)))])
(defn- why [dir] (:why (first (filter #(= dir (:name %)) (mods/left-out)))))

(def ^:private kitchen
  {"mod.edn"     {:name "Kitchen" :content ["defs/a.edn"] :patches ["b.edn"] :code ["code/oven.clj" "code/cook.clj"]}
   "defs/a.edn"  {:thing {:oven (dissoc (defs/thing :campfire) :architect)}
                  :graphic {:oven {:image "oven.png"} :pot {:image "graphics/torch.png"}}}
   "oven.png"    "a picture"
   "b.edn"       {:thing {:oven {:refund 1.0} :torch {:label "Kitchen torch"}}}
   "code/oven.clj" "(ns kitchen.oven (:require [sim.plug :as plug]))
                    (defn warm [w _] (update w :oven-ticks (fnil inc 0)))
                    (plug/add! :tick/normal {:id :oven :run warm})"
   "code/cook.clj" "(ns kitchen.cook (:require [kitchen.oven :as oven] [sim.job :as job] [sim.tick-delta :as td]))
                    (defmethod job/advance-delta :kitchen/cook [_ _] (throw (ex-info \"burnt\" {})))"})

(defn- camp []
  (entity/add-entity (world/initial-world {:width 20 :height 20 :rng-seed 3})
                     (assoc (entity/make-pawn "Ana" [5 5]) :needs {:food 1.0 :rest 1.0})))

(deftest no-folder-changes-nothing
  (let [was (there-is)]
    (is (= "" (load!)))
    (io/make-parents (io/file *folder* "readme.txt" "x"))
    (is (= "" (load!)) "nor does one without a mod in it")
    (is (= was (there-is)))
    (is (= [] (mods/names) (mods/left-out)))))

(deftest a-mod-is-in-the-game
  (mod! "50-kitchen" kitchen)
  (is (str/includes? (load!) "loaded: Kitchen"))
  (is (= [] (mods/left-out)))
  (is (= ["Kitchen" 1.0] [(first (mods/names)) (:refund (defs/thing :oven))]) "a patch can be about its own content")
  (is (= "Kitchen torch" (defs/thing-label :torch)))
  (is (= [(.getCanonicalPath (io/file *folder* "50-kitchen/oven.png")) "graphics/torch.png"]
         [(:image (defs/graphic :oven)) (:image (defs/graphic :pot))])
      "a picture of its own, and one of ours")
  (defs/load!)
  (is (some? (defs/thing :oven)) "after a reload as well")
  (is (= 3 (:oven-ticks (nth (iterate simulation/tick (camp)) 3))))
  (testing "and what throws in it is told to be its"
    (let [w (entity/update-entity (camp) 1 assoc :job {:type :kitchen/cook :state :pending})]
      (is (= "cook, a part of the mod Kitchen" (blame/in-words (blame/who (try (simulation/tick w) (catch Throwable t t)))))))))

(deftest of-a-faulty-mod-nothing-is-left
  (let [plug "(ns bad.code (:require [sim.plug :as plug] [sim.job :as job] [sim.trigger :as trigger]))
              (plug/add! :doing {:id :bad/ok :says \"x\"})
              (defmethod job/advance-delta :bad/job [_ _] nil)\n"
        code (fn [& s] {"mod.edn" {:code ["x.clj"]} "x.clj" (str/join s)})
        content (fn [in] {"mod.edn" {:content ["x.edn"]} "x.edn" in})
        faults
        {"01-no-label"   [(content {:letter {:oops {:body "No label."}}}) "Invalid :letter def :oops"]
         "02-syntax"     [(content "{:letter {:oops {:label \"x\"}") "x.edn cannot be read: EOF while reading"]
         "02b-syntax"    [{"mod.edn" "{:name"} "mod.edn cannot be read: EOF while reading"]
         "03-taken"      [(content {:thing {:campfire {:kind :building}}}) "x.edn has a :thing :campfire, but there is one already"]
         "04-patch"      [{"mod.edn" {:patches ["x.edn"]} "x.edn" {:thing {:oak {:grow-days 15}}}} "it changes :thing :oak, and there is none"]
         "05-id"         [(code plug "(plug/add! :event {:id :grief :on :pawn-died :hear identity})") "belongs to sim.simulation"]
         "06-code"       [(code plug "\n(no-such-function)") "Unable to resolve symbol: no-such-function in this context (x.clj, line 5)"]
         "07-method"     [(code plug "(defmethod job/advance-delta :haul [_ _] nil) (defmethod trigger/act :bad [_ _ _ _] nil)")
                          "there is a method :haul of sim.job/advance-delta already"]
         "08-namespace"  [(code "(ns sim.heat)") "there is a namespace sim.heat already"]
         "09-key"        [{"mod.edn" {:contents ["x.edn"]}} "mod.edn says :contents, and nobody knows what that is"]
         "10-no-file"    [{"mod.edn" {:content ["y.edn"]}} "there is no file y.edn"]
         "11-outside"    [{"mod.edn" {:code ["../../../somewhere.clj"]}} "is not in the folder of the mod"]
         "12-no-map"     [{"mod.edn" "Kitchen"} "has to be a map"]
         "13-one-file"   [{"mod.edn" {:code "x.clj"}} "has to be a list of files"]
         "15-needs"      [{"mod.edn" {:needs "Kitchen"}} ":needs in mod.edn has to be a list"]
         "14-throws"     [(code plug "(throw (StackOverflowError.))") "StackOverflowError"]}]
    (doseq [[dir [files]] faults] (mod! dir files))
    (mod! "50-kitchen" kitchen)
    (mod! "60-kitchen" kitchen)
    (let [said (load!)]
      (doseq [[dir [_ reason]] faults]
        (is (str/includes? (str (why dir)) reason) dir)
        (is (str/includes? said (str "left out: " dir))))
      (is (= "there is a mod called Kitchen already" (why "60-kitchen")))
      (is (= ["Kitchen"] (mods/names)) "and the good one is there"))
    (is (not (contains? (methods job/advance-delta) :bad/job)))
    (is (nil? (find-ns 'bad.code)))
    (is (nil? (plug/entry :doing :bad/ok)))))

;; Songs are a sort of content that nobody has before this mod, and its code comes after its content.
(def ^:private songs
  {"mod.edn"  {:name "Songs" :content ["songs.edn"] :code ["songs.clj"]}
   "songs.edn" {:song {:songs/dirge {:label "A dirge" :verses 3}}}
   "songs.clj" "(ns songs.code (:require [clojure.spec.alpha :as s] [sim.defs :as defs]))
                (s/def ::verses pos-int?)
                (defs/add-category! :song (s/keys :req-un [::verses]))"})

(deftest a-mod-brings-a-sort-of-content
  (mod! "songs" songs)
  (mod! "tunes" {"mod.edn" {:content ["x.edn"]} "x.edn" {:song {:tunes/reel {:verses 2}}}})
  (load!)
  (is (= [["Songs" "tunes"] []] [(mods/names) (mods/left-out)]))
  (is (= [3 2] (map #(:verses (defs/entry :song %)) [:songs/dirge :tunes/reel])) "and another one can bring more of them"))

(deftest a-sort-of-content-that-nobody-reads-is-a-fault
  (mod! "a" {"mod.edn" {:content ["x.edn"]} "x.edn" {:sogn {:a/b {:verses 1}}}})
  (mod! "songs" (assoc-in songs ["songs.edn" :song :songs/dirge :verses] 0))
  (load!)
  (is (= "There is no category :sogn of defs" (why "a")))
  (is (str/includes? (str (why "songs")) "Invalid :song def :songs/dirge") "what its code says of them holds for its own")
  (is (nil? (defs/spec-of :song))))

(deftest code-comes-after-what-it-requires
  (mod! "a" {"mod.edn" {:code ["c.clj" "b.clj" "a.clj"]} "a.clj" "(ns deep.a) (def x 1)"
             "b.clj" "(ns deep.b (:require [deep.a :as a])) (def x (inc a/x))" "c.clj" "(ns deep.c (:require deep.b [clojure.set :as set])) (def x (inc deep.b/x))"})
  (mod! "b" {"mod.edn" {:code ["x.clj" "y.clj"]} "x.clj" "(ns ring.x (:require ring.y))" "y.clj" "(ns ring.y (:require ring.x))"})
  (load!)
  (is (= ["a"] (mods/names)))
  (is (= 3 @(resolve 'deep.c/x)))
  (is (= "x.clj and y.clj require each other in a ring" (why "b"))))

(deftest a-mod-waits-for-those-it-needs
  (let [has (fn [& names] {"mod.edn" (cond-> {} names (assoc :needs (vec names)))})]
    (mod! "1" (has "3" "2"))
    (mod! "2" (has "3"))
    (mod! "3" (has))
    (mod! "4" (has "Kitchen"))
    (mod! "5" (assoc (has) "mod.edn" {:code ["x.clj"]} "x.clj" "(ns five.code) (no-such-function)"))
    (mod! "6" (has "3" "5"))
    (mod! "7" (has "8"))
    (mod! "8" (has "7"))
    (mod! "9" (has "6"))
    (load!)
    (is (= ["3" "2" "1"] (mods/names)))
    (is (= "it needs the mod Kitchen, which is not here" (why "4")))
    (is (= "it needs the mod 5, which was left out itself" (why "6")))
    (is (= "it needs the mod 8, and that one waits for it in turn" (why "7")))
    (is (= "it needs the mod 7, which was left out itself" (why "8")))
    (is (= "it needs the mod 6, which was left out itself" (why "9")))))

(deftest a-slip-is-told-of-and-no-more
  (mod! "lamp" {"mod.edn" {:content ["x.edn"]}
                "x.edn" {:thing {:lamp (-> (defs/thing :torch) (dissoc :architect) (assoc :from-start? true :cost {:stoen 3}))}}})
  (mod! "z-fine" {"mod.edn" {}})
  (let [said (load!)]
    (is (= 1 (count (filter #(str/includes? % "[sim.mods] in lamp, :thing :lamp :cost: there is no :thing :stoen") (str/split-lines said)))) said)
    (is (not (str/includes? said "in z-fine")) "and only of the one that has it")
    (is (= ["lamp" "z-fine"] (mods/names)))))

(deftest a-mod-that-cannot-be-looked-through-is-played-with
  (mod! "odd" {"mod.edn" {:code ["x.clj"]}
               "x.clj" "(ns odd.code (:require [sim.defs :as defs])) (defs/add-leads! {[:thing :graphic] (fn [] (throw (ex-info \"odd\" {})))})"})
  (is (str/includes? (load!) "in odd, the content could not be looked through: odd"))
  (is (= ["odd"] (mods/names))))

(deftest what-a-faulty-mod-did-is-undone
  (let [was (there-is)]
    (mod! "a" {"mod.edn" {:content ["x.edn"] :patches ["y.edn"] :code ["x.clj" "y.clj"]}
               "x.edn" {:letter {:oops {:label "Oops"}}}
               "y.edn" {:thing {:torch :remove}}
               "x.clj" "(ns bad.code (:require [clojure.spec.alpha :as s] [sim.defs :as defs] [sim.plug :as plug] [sim.job :as job] [sim.reservation :as reservation] [sim.trigger :as trigger]))
                        (defs/add-category! :bad (s/map-of keyword? int?))
                        (plug/add! :doing {:id :bad/ok :says \"x\"})
                        (defmethod job/advance-delta :haul [_ _] nil)
                        (defmethod reservation/reserved-targets :bad/job [_] nil)
                        (remove-method trigger/act :letter)"
               "y.clj" "(ns bad.more (:require [bad.code])) (throw (ex-info \"boom\" {}))"})
    (load!)
    (is (str/includes? (str (why "a")) "boom"))
    (is (= was (there-is)))
    (is (some? (get-method trigger/act :letter)))))

(deftest a-save-knows-its-mods
  (mod! "50-kitchen" kitchen)
  (load!)
  (let [w (assoc (camp) :game-id "a")]
    (is (= ["Kitchen"] (:mods w)))
    (save/save! w "a")
    (is (= w (save/open "a")) "nothing is said while they are here")
    (reset! state {:loaded [{:name "Wolf"}] :left-out []})
    (let [w' (save/open "a")]
      (is (= [:mods-missing] (map :def (letters/letters w'))))
      (is (str/includes? (letters/body (first (letters/letters w'))) "played with Kitchen,"))
      (is (= ["Wolf"] (:mods w')))
      (save/save! w' "b")
      (is (= 1 (count (letters/letters (save/open "b")))) "it is said once"))))
