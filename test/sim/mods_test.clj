(ns sim.mods-test
  "Mods in a folder of their own: good ones are in the game, and of a faulty one nothing is left but the reason."
  (:require
   [clojure.java.io  :as io]
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.blame        :as blame]
   [sim.calendar     :as calendar]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.job          :as job]
   [sim.letters      :as letters]
   [sim.mods         :as mods]
   [sim.mood         :as mood]
   [sim.plug         :as plug]
   [sim.save         :as save]
   [sim.settings     :as settings]
   [sim.simulation   :as simulation]
   [sim.systems]
   [sim.think        :as think]
   [sim.trigger      :as trigger]
   [sim.world        :as world]))

(def ^:private state @#'mods/state)
(def ^:dynamic ^:private *folder* nil)
(def ^:dynamic ^:private *before* "All there is, before a test loads any mod." nil)

(use-fixtures :each
  (fn [t]
    (let [dir    (io/file (System/getProperty "java.io.tmpdir") (str "sim-mods-test-" (System/nanoTime)))
          before (@#'mods/as-it-is)
          was    @state]
      (try (binding [save/*save-dir* (str dir "/saves") *folder* (str dir "/mods") *before* before] (t))
           (finally (@#'mods/back-to! before)
                    (reset! state was)
                    (run! #(io/delete-file % true) (reverse (file-seq dir))))))))

(defn- mod!
  "A mod in the folder `dir`, of files {path what is in it}. It is called as its folder is, if it does not say."
  [dir files]
  (doseq [[path in] files, :let [f (io/file *folder* dir path)]]
    (io/make-parents f)
    (spit f (cond (string? in) in
                  (and (= "mod.edn" path) (map? in)) (pr-str (merge {:name dir} in))
                  :else (pr-str in)))))

(defn- load! [] (let [said (with-out-str (mods/load-all! *folder*))] said))
(defn- there-is [] [(defs/content) (plug/plugged-in) (update-vals (@#'mods/our-multimethods) methods) (set (map ns-name (all-ns)))])
(defn- why [dir] (:why (first (filter #(= dir (:name %)) (mods/left-out)))))

(def ^:private kitchen
  {"mod.edn"     {:name "Kitchen" :content ["defs/a.edn"] :patches ["b.edn"] :code ["code/oven.clj" "code/cook.clj"]}
   "defs/a.edn"  {:thing {:kitchen/oven (dissoc (defs/thing :campfire) :architect)}
                  :graphic {:kitchen/oven {:image "oven.png"} :kitchen/pot {:image "graphics/torch.png"}}}
   "oven.png"    "a picture"
   "b.edn"       {:thing {:kitchen/oven {:refund 1.0} :torch {:label "Kitchen torch"}}}
   "code/oven.clj" "(ns kitchen.oven (:require [sim.plug :as plug]))
                    (defn warm [w _] (update w :oven-ticks (fnil inc 0)))
                    (plug/add! :tick/normal {:id :kitchen/oven :run warm})"
   "code/cook.clj" "(ns kitchen.cook (:require [kitchen.oven :as oven] [sim.plug :as plug]))
                    (plug/add! :job {:id :kitchen/cook :go-on (fn [_ _] (throw (ex-info \"burnt\" {})))})"})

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
  (is (= ["Kitchen" 1.0] [(first (mods/names)) (:refund (defs/thing :kitchen/oven))]) "a patch can be about its own content")
  (is (= "Kitchen torch" (defs/thing-label :torch)))
  (is (= [(.getCanonicalPath (io/file *folder* "50-kitchen/oven.png")) "graphics/torch.png"]
         [(:image (defs/graphic :kitchen/oven)) (:image (defs/graphic :kitchen/pot))])
      "a picture of its own, and one of ours")
  (defs/load!)
  (is (some? (defs/thing :kitchen/oven)) "after a reload as well")
  (is (= 3 (:oven-ticks (nth (iterate simulation/tick (camp)) 3))))
  (testing "and what throws in it is told to be its"
    (let [w (entity/update-entity (camp) 1 assoc :job {:type :kitchen/cook :state :pending})]
      (is (= "cook, a part of the mod Kitchen" (blame/in-words (blame/who (try (simulation/tick w) (catch Throwable t t)))))))))

(deftest of-a-faulty-mod-nothing-is-left
  (let [plug "(ns bad.code (:require [sim.plug :as plug] [sim.job :as job] [sim.trigger :as trigger]))
              (plug/add! :doing {:id :bad/ok :says \"x\"})
              (plug/add! :job {:id :bad/job :go-on (fn [_ _] nil)})
              (defmethod trigger/act :bad/deed [_ _ _ _] nil)\n"
        code (fn [& s] {"mod.edn" {:code ["x.clj"]} "x.clj" (str/join s)})
        content (fn [in] {"mod.edn" {:content ["x.edn"]} "x.edn" in})
        named   (fn [name files] (assoc-in files ["mod.edn" :name] name))
        faults
        {"01-no-label"   [(content {:letter {:no-label/oops {:body "No label."}}}) "Invalid :letter def :no-label/oops"]
         "02-syntax"     [(content "{:letter {:oops {:label \"x\"}") "x.edn cannot be read: EOF while reading"]
         "02b-syntax"    [{"mod.edn" "{:name"} "mod.edn cannot be read: EOF while reading"]
         "03-taken"      [(content {:thing {:campfire {:kind :building}}}) "x.edn has a :thing :campfire, but there is one already"]
         "04-patch"      [{"mod.edn" {:patches ["x.edn"]} "x.edn" {:thing {:oak {:grow-days 15}}}} "it changes :thing :oak, and there is none"]
         "05-id"         [(named "Bad" (code plug "(plug/add! :event {:id :grief :on :pawn-died  :hear identity})")) "belongs to sim.simulation"]
         "06-code"       [(named "Bad code" (code (str/replace plug "bad." "bad-code.") "\n(no-such-function)")) "Unable to resolve symbol: no-such-function in this context (x.clj, line 6)"]
         "07-method"     [(named "Bad job" (code "(ns bad-job.code (:require [sim.trigger :as trigger])) (defmethod trigger/act :letter [_ _ _ _] nil)"))
                          "there is a method :letter of sim.trigger/act already"]
         "07b-job"       [(named "Bad job too" (code "(ns bad-job-too.code (:require [sim.plug :as plug])) (plug/add! :job {:id :haul :go-on identity})"))
                          ":haul at :job belongs to sim.job, so bad-job-too.code cannot take it"]
         "08-namespace"  [(code "(ns sim.heat)") "there is a namespace sim.heat already"]
         "09-key"        [{"mod.edn" {:contents ["x.edn"]}} "mod.edn says :contents, and nobody knows what that is"]
         "10-no-file"    [{"mod.edn" {:content ["y.edn"]}} "there is no file y.edn"]
         "11-outside"    [{"mod.edn" {:code ["../../../somewhere.clj"]}} "is not in the folder of the mod"]
         "12-no-map"     [{"mod.edn" "Kitchen"} "has to be a map"]
         "13-one-file"   [{"mod.edn" {:code "x.clj"}} "has to be a list of files"]
         "15-needs"      [{"mod.edn" {:needs "Kitchen"}} ":needs in mod.edn has to be a list"]
         "14-throws"     [(code "(ns throws.code) (throw (StackOverflowError.))") "StackOverflowError"]
         "16-no-name"    [{"mod.edn" "{}"} "mod.edn has to say what the mod is called"]
         "17-def"        [(content {:letter {:oops {:label "Oops"}}}) "the :letter :oops has to begin with the name of the mod, as :def/oops"]
         "24-sign"       [(content {:graphic {:icon/pot {:image "graphics/torch.png"}}}) "the :graphic :icon/pot has to begin with the name of the mod, as :sign/icon-pot"]
         "18-plugged"    [(code "(ns plugged.x (:require [sim.plug :as plug])) (plug/add! :person {:id :hat :what \"x\"})")
                          "what is plugged in at :person as :hat has to begin with the name of the mod, as :plugged/hat"]
         "19-job"        [(code "(ns job.x (:require [sim.plug :as plug])) (plug/add! :job {:id :dance :go-on identity})")
                          "what is plugged in at :job as :dance has to begin with the name of the mod, as :job/dance"]
         "19b-method"    [(named "Method" (code "(ns method.x (:require [sim.trigger :as trigger])) (defmethod trigger/act :dance [_ _ _ _] nil)"))
                          "the method of sim.trigger/act for :dance has to begin with the name of the mod, as :method/dance"]
         "20-space"      [(code "(ns deep.x)") "the namespace deep.x has to begin with the name of the mod, as space.x"]
         "21-sort"       [(code "(ns sort.x (:require [sim.defs :as defs])) (defs/add-category! :song any?)") "the category of defs :song has to begin with"]
         "22-ours"       [{"mod.edn" {:name "Snow"}} "a mod cannot be called Snow, as the game has something of that name"]
         "23-not-a-list" [{"mod.edn" "{:name \"No list\" :changes {:thing {:wall {:holds-out #add [3]}}}}"} "it says #add [3] at :thing :wall :holds-out"]}]
    (doseq [[dir [files]] faults] (mod! dir files))
    (mod! "50-kitchen" kitchen)
    (mod! "60-pots" {"mod.edn" {:name "Pots"}})
    (mod! "70-pots" {"mod.edn" {:name "pots"}})
    (let [said (load!)]
      (doseq [[dir [_ reason]] faults]
        (is (str/includes? (str (why dir)) reason) dir)
        (is (str/includes? said (str "left out: " dir))))
      (is (= ["there is another mod called Pots, in 70-pots. Take one of them away" "there is another mod called pots, in 60-pots. Take one of them away"]
             (map why ["60-pots" "70-pots"])) "nobody can say which of them is meant")
      (is (= ["Kitchen"] (mods/names)) "and the good one is there"))
    (is (not (contains? (methods trigger/act) :bad/deed)))
    (is (nil? (plug/entry :job :bad/job)))
    (is (nil? (find-ns 'bad.code)))
    (is (nil? (plug/entry :doing :bad/ok)))))

;; Songs are a sort of content that nobody has before this mod, and its code comes after its content.
(def ^:private songs
  {"mod.edn"  {:name "Songs" :content ["songs.edn"] :code ["songs.clj"]}
   "songs.edn" {:songs/song {:songs/dirge {:label "A dirge" :verses 3}}}
   "songs.clj" "(ns songs.code (:require [clojure.spec.alpha :as s] [sim.defs :as defs]))
                (s/def ::verses pos-int?)
                (defs/add-category! :songs/song (s/keys :req-un [::verses]))"})

(deftest a-mod-brings-a-sort-of-content
  (mod! "songs" songs)
  (mod! "Airs" {"mod.edn" {:content ["x.edn"]} "x.edn" {:songs/song {:airs/reel {:verses 2}}}})
  (load!)
  (is (= [["Airs" "Songs"] []] [(mods/names) (mods/left-out)]))
  (is (= [3 2] (map #(:verses (defs/entry :songs/song %)) [:songs/dirge :airs/reel])) "and another one can bring more of them, even if it is loaded before")
  (testing "whoever brings a bad one is at fault, and not who says what they are like"
    (@#'mods/back-to! *before*)
    (reset! state {:loaded [] :left-out []})
    (mod! "Airs" {"x.edn" {:songs/song {:airs/reel {:verses 0}}}})
    (load!)
    (is (= ["Songs"] (mods/names)))
    (is (str/includes? (str (why "Airs")) "Invalid :songs/song def :airs/reel"))))

(deftest a-sort-of-content-that-nobody-reads-is-a-fault
  (mod! "a" {"mod.edn" {:content ["x.edn"]} "x.edn" {:sogn {:a/b {:verses 1}}}})
  (mod! "songs" (assoc-in songs ["songs.edn" :songs/song :songs/dirge :verses] 0))
  (load!)
  (is (= "There is no category :sogn of defs" (why "a")))
  (is (str/includes? (str (why "songs")) "Invalid :songs/song def :songs/dirge") "what its code says of them holds for its own")
  (is (nil? (defs/spec-of :songs/song))))

(deftest code-comes-after-what-it-requires
  (mod! "a" {"mod.edn" {:code ["c.clj" "b.clj" "a.clj"]} "a.clj" "(ns a.a) (def x 1)"
             "b.clj" "(ns a.b (:require [a.a :as a])) (def x (inc a/x))" "c.clj" "(ns a.c (:require a.b [clojure.set :as set])) (def x (inc a.b/x))"})
  (mod! "b" {"mod.edn" {:code ["x.clj" "y.clj"]} "x.clj" "(ns b.x (:require b.y))" "y.clj" "(ns b.y (:require b.x))"})
  (load!)
  (is (= ["a"] (mods/names)))
  (is (= 3 @(resolve 'a.c/x)))
  (is (= "x.clj and y.clj require each other in a ring" (why "b"))))

(deftest a-mod-waits-for-those-it-needs
  (let [has (fn [& names] {"mod.edn" (cond-> {} names (assoc :needs (vec names)))})]
    (mod! "m1" (has "m3" "m2"))
    (mod! "m2" (has "m3"))
    (mod! "m3" (has))
    (mod! "m4" (has "Kitchen"))
    (mod! "m5" (assoc (has) "mod.edn" {:code ["x.clj"]} "x.clj" "(ns m5.code) (no-such-function)"))
    (mod! "m6" (has "m3" "m5"))
    (mod! "m7" (has "m8"))
    (mod! "m8" (has "m7"))
    (mod! "m9" (has "m6"))
    (load!)
    (is (= ["m3" "m2" "m1"] (mods/names)))
    (is (= "it needs the mod Kitchen, which is not here" (why "m4")))
    (is (= "it needs the mod m5, which was left out itself" (why "m6")))
    (is (= "it needs the mod m8, and that one waits for it in turn" (why "m7")))
    (is (= "it needs the mod m7, which was left out itself" (why "m8")))
    (is (= "it needs the mod m6, which was left out itself" (why "m9")))))

(deftest a-slip-is-told-of-and-no-more
  (mod! "lamp" {"mod.edn" {:content ["x.edn"]}
                "x.edn" {:thing {:lamp/lamp (-> (defs/thing :torch) (dissoc :architect) (assoc :from-start? true :cost {:stoen 3}))}}})
  (mod! "z-fine" {"mod.edn" {}})
  (let [said (load!)]
    (is (= 1 (count (filter #(str/includes? % "[sim.mods] look at :thing :lamp/lamp :cost: there is no :thing :stoen") (str/split-lines said)))) said)
    (is (= ["lamp" "z-fine"] (mods/names)))))

(deftest a-mod-that-cannot-be-looked-through-is-played-with
  (mod! "odd" {"mod.edn" {:code ["x.clj"]}
               "x.clj" "(ns odd.code (:require [sim.defs :as defs])) (defs/add-leads! {[:thing :graphic] (fn [] (throw (ex-info \"odd\" {})))})"})
  (is (str/includes? (load!) "look at the content could not be looked through: odd"))
  (is (= ["odd"] (mods/names))))

(deftest what-a-faulty-mod-did-is-undone
  (let [was (there-is)]
    (mod! "a" {"mod.edn" {:content ["x.edn"] :patches ["y.edn"] :code ["x.clj" "y.clj"]}
               "x.edn" {:letter {:a/oops {:label "Oops"}}}
               "y.edn" {:thing {:torch :remove}}
               "x.clj" "(ns a.code (:require [clojure.spec.alpha :as s] [sim.defs :as defs] [sim.plug :as plug] [sim.rhythm :as rhythm] [sim.trigger :as trigger]))
                        (defs/add-category! :a/bad (s/map-of keyword? int?))
                        (plug/add! :doing {:id :bad/ok :says \"x\"})
                        (defmethod trigger/act :bring [_ _ _ _] nil)
                        (defmethod rhythm/beat :bad/beat [_ _] nil)
                        (plug/wrap! :function 'sim.flora/ripe? {:id :a/unripe :call (fn [_ _] false)})
                        (remove-method trigger/act :letter)"
               "y.clj" "(ns a.more (:require [a.code])) (throw (ex-info \"boom\" {}))"})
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

;; ---------------------------------------------------------------------------
;; Nobody ever sorts mods
;; ---------------------------------------------------------------------------

(def ^:private crowd
  "Mods that have to do with each other in every way there is, by the names they give themselves."
  (let [memory (fn [mod mood] {:thought {(keyword mod "glad") {:label mod :mood-offset mood :duration 1000}}})
        rule   (fn [name code] {"mod.edn" {:name name :code ["x.clj"]} "x.clj" code})]
    {"Ash"   {"mod.edn" "{:name \"Ash\" :changes {:thing {:wall {:holds-out #times 1.5} :door {:holds-out 333}} :research {:planting {:unlocks #add [:sunflower]}}}}"}
     "Birch" {"mod.edn" "{:name \"Birch\" :changes {:thing {:wall {:holds-out #add 10} :door {:work-to-build 444} :torch {:refund 0.1}} :research {:planting {:unlocks #add [:berry-bush]}}}}"}
     "Cedar" {"mod.edn" {:name "Cedar" :content ["x.edn"]} "x.edn" (memory "cedar" 0.03)}
     "Alder" {"mod.edn" {:name "Alder" :changes {:thought {:cedar/glad {:mood-offset 0.09}} :thing {:torch {:refund 0.9}}}}}
     "Elm"   {"mod.edn" {:name "Elm" :needs ["Alder"] :content ["x.edn"] :changes {:thought {:cedar/glad {:mood-offset 0.07}}}} "x.edn" (memory "elm" 0.01)}
     "Fir"   (rule "Fir" "(ns fir.x (:require [sim.plug :as plug])) (plug/add! :pastime {:id :fir/hum :kind :walk :odds (constantly 9.0) :give (constantly nil)}) (plug/add! :state {:id :fir/n :fresh (constantly 0)}) (plug/add! :tick/normal {:id :fir/n :run (fn [w _] (update w :tale (fnil conj []) :fir))})")
     "Gum"   (rule "Gum" "(ns gum.x (:require [sim.plug :as plug])) (plug/add! :pastime {:id :gum/sing :kind :walk :odds (constantly 9.0) :give (constantly nil)}) (defn word [] [:gum]) (plug/add! :tick/normal {:id :gum/n :order 7 :run (fn [w _] (update w :tale (fnil into []) (word)))})")
     "Ivy"   (rule "Ivy" "(ns ivy.x (:require [sim.plug :as plug])) (plug/wrap! :tick/normal :gum/n {:id :ivy/louder :run (fn [before w due] (update (before w due) :tale conj :ivy))})")
     "Daisy" (rule "Daisy" "(ns daisy.x (:require [sim.plug :as plug])) (plug/wrap! :function 'gum.x/word {:id :daisy/hush :call (fn [before] (conj (before) :hush))}) (plug/wrap! :tick/normal :gum/n {:id :daisy/softer :run (fn [before w due] (update (before w due) :tale conj :daisy))}) (plug/wrap! :tick/normal :fir/n {:id :daisy/a :instead? true :label \"A\" :run (fn [w _] (update w :tale conj :a))})")
     "Larch" (rule "Larch" "(ns larch.x (:require [sim.plug :as plug])) (plug/wrap! :function 'gum.x/word {:id :larch/twice :call (fn [before] (into (before) (before)))}) (plug/wrap! :tick/normal :fir/n {:id :larch/b :instead? true :label \"B\" :run (fn [w _] (update w :tale conj :b))})")
     "Bad"   {"mod.edn" {:name "Bad" :content ["x.edn"] :changes {:thing {:no-such {:refund 1.0}}}} "x.edn" (memory "bad" 0.02)}
     "Worse" {"mod.edn" {:name "Worse" :needs ["Bad"]}}
     "Hazel" {"mod.edn" {:name "Hazel" :changes {:thought {:bad/glad {:mood-offset 0.05}}}}}}))

(defn- game-with
  "What the game is with the `crowd` in folders called as `folders` says, {name folder}."
  [folders]
  (doseq [[name files] crowd] (mod! (folders name) files))
  (load!)
  (let [functions-of (fn [entry] (into {} (remove (comp fn? val)) entry))
        day          (nth (iterate simulation/tick (camp)) 40)
        folder       (into {} (map (fn [[name folder]] [folder name])) folders)
        game         {:content  (update-vals (defs/content) (partial into []))         ; as a list, for the order counts too
                      :entries  (update-vals (plug/plugged-in) #(map functions-of (:in-order %)))
                      :mods     (mods/names)
                      :left-out (set (map #(update % :name folder) (mods/left-out)))
                      :clashes  (mods/clashes)
                      :day      (dissoc day :entities)
                      :people   (map #(dissoc % :look) (entity/pawns day))}]
    (@#'mods/back-to! *before*)
    (reset! state {:loaded [] :left-out []})
    (run! #(io/delete-file % true) (reverse (file-seq (io/file *folder*))))
    game))

(deftest the-same-mods-are-the-same-game-whatever-their-folders-are-called
  (let [names    (sort (keys crowd))
        numbered (fn [names] (into {} (map-indexed (fn [i name] [name (format "%02d-x" i)])) names))
        one      (game-with (numbered names))]
    (is (= ["Alder" "Ash" "Birch" "Cedar" "Daisy" "Elm" "Fir" "Gum" "Ivy" "Larch"] (:mods one)))
    (is (= {"Bad" "it changes :thing :no-such, and there is none" "Worse" "it needs the mod Bad, which was left out itself"
            "Hazel" "it changes :thought :bad/glad, and there is none"}
           (into {} (map (juxt :name :why)) (:left-out one))))
    (let [content (update-vals (:content one) (partial into {}))]
      (is (= [(Math/round (* 1.5 (+ 10 (:holds-out (defs/thing :wall))))) 333 444] [(get-in content [:thing :wall :holds-out]) (get-in content [:thing :door :holds-out]) (get-in content [:thing :door :work-to-build])]))
      (is (= [:berry-bush :sunflower] (sort (take-last 2 (get-in content [:research :planting :unlocks])))))
      (is (= 0.07 (get-in content [:thought :cedar/glad :mood-offset])) "Elm builds on Alder, and has the last word")
      (is (= (:refund (defs/thing :torch)) (get-in content [:thing :torch :refund])) "nobody has it where two disagree"))
    (is (= [[:plug :tick/normal :fir/n] [:thing :torch :refund]] (map :at (:clashes one))))
    (is (= [:gum :gum :hush :ivy :daisy :fir] (take 6 (get-in one [:day :tale]))) "one wraps the other, by name, and where two are there in place of a thing it is as it was")
    (doseq [order [(reverse names) (shuffle names) (shuffle names) (shuffle names)], :let [other (game-with (numbered order))], part (keys one)]
      (is (= (part one) (part other)) (str part " " (vec order))))))

(deftest the-player-is-asked-once-and-that-holds
  (let [path (str *folder* "-settings.edn")]
    (io/make-parents (io/file path))
    (try
      (binding [settings/*path* path]
        (settings/load!)
        (doseq [[name n] {"Ash" 111 "Birch" 222}] (mod! name {"mod.edn" {:changes {:thing {:wall {:holds-out n}}}}}))
        (is (str/includes? (load!) "look at Ash and Birch disagree about :thing :wall :holds-out, so it stays as it was"))
        (let [was (:holds-out (defs/thing :wall)) [clash] (mods/clashes)]
          (is (= ["Ash" "Birch"] (map :by (:wants clash))))
          (mods/decide! clash nil)
          (is (= [was []] [(:holds-out (defs/thing :wall)) (mods/clashes)]) "not now")
          (mods/decide! clash "Birch")
          (is (= 222 (:holds-out (defs/thing :wall))))
          (@#'mods/back-to! *before*)
          (reset! state {:loaded [] :left-out []})
          (settings/load!)
          (is (= was (:holds-out (defs/thing :wall))) "without the mods it is nobody's")
          (is (not (str/includes? (load!) "disagree")))
          (is (= [222 []] [(:holds-out (defs/thing :wall)) (mods/clashes)]) "it was written down")))
      (finally (io/delete-file path true) (settings/load!) (defs/choose! {})))))

(deftest the-player-can-change-their-mind-and-trust-a-mod
  (let [path (str *folder* "-settings.edn")
        now  (fn [] [(:holds-out (defs/thing :wall)) (map (juxt :holds (comp boolean :trusted?)) (mods/disagreements))])]
    (io/make-parents (io/file path))
    (try
      (binding [settings/*path* path]
        (settings/load!)
        (doseq [[name n] {"Ash" 111 "Birch" 222}] (mod! name {"mod.edn" {:changes {:thing {:wall {:holds-out n}}}}}))
        (mod! "Bad" {"mod.edn" {:code ["none.clj"]}})
        (load!)
        (let [was (:holds-out (defs/thing :wall)), [clash] (mods/disagreements)]
          (is (= [was [[nil false]]] (now)))
          (mods/decide! clash nil)
          (is (= [[] 1] [(mods/clashes) (count (mods/disagreements))]) "who does not want to be asked can still look")
          (mods/trust! "Birch" true)
          (is (= [222 [["Birch" true]]] (now)))
          (mods/decide! (first (mods/disagreements)) "Ash")
          (is (= [111 [["Ash" false]]] (now)) "what is picked comes before trust")
          (mods/decide! (first (mods/disagreements)) :nobody)
          (is (= [was [[:nobody false]]] (now)))
          (is (= [["Bad"] ["Bad"]] (map #(map :name %) [(mods/unread) (mods/left-out)])))
          (mods/read!)
          (is (= [[] ["Bad"]] (map #(map :name %) [(mods/unread) (mods/left-out)])) "it can be read again")
          (@#'mods/back-to! *before*)
          (reset! state {:loaded [] :left-out []})
          (settings/choose! :mods {})
          (settings/load!)
          (load!)
          (is (= [222 [["Birch" true]]] (now)) "trust was written down")
          (mods/trust! "Birch" false)
          (is (= [was [[nil false]]] (now)))))
      (finally (io/delete-file path true) (settings/load!) (defs/choose! {})))))

(deftest a-mod-that-throws-on-the-change-of-another-does-not-stop-the-game
  (mod! "Songs" {"mod.edn" {:code ["x.clj"] :content ["x.edn"]} "x.edn" {:songs/song {:songs/reel {:verses 2}}}
                 "x.clj" "(ns songs.x (:require [sim.defs :as defs])) (defs/add-category! :songs/song (fn [m] (if (= 7 (:verses m)) (throw (IllegalStateException. \"seven\")) true)))"})
  (mod! "Quiet" {"mod.edn" {:changes {:thing {:wall {:holds-out 111}}}}})
  (mod! "Seven" {"mod.edn" {:changes {:songs/song {:songs/reel {:verses 7}}}}})
  (load!)
  (is (= ["Quiet" "Songs"] (mods/names)))
  (is (= [["Seven" true]] (map (juxt :name #(str/includes? (:why %) "seven")) (mods/left-out))))
  (is (= [111 2] [(:holds-out (defs/thing :wall)) (:verses (defs/entry :songs/song :songs/reel))])))

;; ---------------------------------------------------------------------------
;; Changing what another one does
;; ---------------------------------------------------------------------------

(def ^:private monks
  {"mod.edn" {:name "Monks" :code ["monks.clj"]}
   "monks.clj" "(ns monks.fast (:require [sim.plug :as plug] [sim.calendar :as calendar]))
                (defn fast-day? [world] (zero? (mod (calendar/day world) 7)))
                (plug/wrap! :think/reflex :eat
                  {:id :monks/fast
                   :give (fn [before world pawn ctx] (when-not (fast-day? world) (before world pawn ctx)))})"})

(defn- hungry
  "Ana, with nothing in her stomach to speak of and a meal beside her, on `day`."
  [day]
  (-> (camp)
      (entity/update-entity 1 assoc :needs {:food 0.1 :rest 1.0})
      (entity/add-entity (entity/make-item :food [6 5]))
      (assoc :clock (calendar/tick-of day 12))))

(defn- does-next [world] (:type (think/deliberate world (entity/entity world 1))))

(deftest monks-eat-nothing-on-a-fast-day
  (mod! "monks" monks)
  (is (= [:eat :eat] (map (comp does-next hungry) [6 7])))
  (load!)
  (is (= ["Monks"] (mods/names)) (pr-str (mods/left-out)))
  (is (= :eat (does-next (hungry 6))) "as anybody")
  (is (not= :eat (does-next (hungry 7))))
  (is (= :eat (does-next (hungry 8))))
  (testing "and it goes with the mod"
    (@#'mods/back-to! *before*)
    (is (= :eat (does-next (hungry 7))))))

(def ^:private devout
  "They say grace for a hundred ticks before a meal, and nothing gets them down."
  (update monks "monks.clj" str
          "(require '[sim.tick-delta :as td])
           (plug/wrap! :job :eat
             {:id :monks/grace
              :go-on (fn [before world {:keys [id job] :as pawn}]
                       (let [said (:monks/grace job 0)]
                         (if (and (= :consume (:phase job)) (< said 100))
                           (td/delta [(td/assoc-in-op id [:job :monks/grace] (inc said))])
                           (before world pawn))))})
           (plug/wrap! :function 'sim.mood/target
             {:id :monks/peace :call (fn [before world pawn] (max 0.7 (before world pawn)))})"))

(defn- a-meal
  "How many ticks Ana, wretched and hungry, takes to have eaten, and the mood she is heading for by then."
  []
  (loop [w (entity/update-entity (hungry 6) 1 update :thoughts into (repeat 3 {:def :colonist-died :age 0})), n 0]
    (if (or (= n 2000) (< 0.5 (:food (:needs (entity/entity w 1)))))
      [n (mood/target w (entity/entity w 1))]
      (recur (simulation/tick w) (inc n)))))

(deftest monks-change-how-they-eat-and-how-they-feel
  (let [[ticks mood] (a-meal)]
    (is (< 200 ticks 1000))
    (is (< mood 0.6))
    (mod! "monks" devout)
    (load!)
    (is (= ["Monks"] (mods/names)) (pr-str (mods/left-out)))
    (is (= [(+ 100 ticks) 0.7] (a-meal)))
    (testing "and all of it goes with the mod"
      (@#'mods/back-to! *before*)
      (is (= [ticks mood] (a-meal))))))

(deftest a-function-in-two-hands-is-settled-as-anything-is
  (let [path (str *folder* "-settings.edn")
        rule (fn [name n] {"mod.edn" {:name name :code ["x.clj"]}
                           "x.clj"   (let [p (str/lower-case name)]
                                       (str "(ns " p ".x (:require [sim.plug :as plug])) (plug/wrap! :function 'sim.mood/target {:id :" p
                                            "/x :instead? true :label \"Always " n "\" :call (fn [_ _] " n ")})"))})
        now  (fn [] (mood/target (camp) (entity/entity (camp) 1)))
        was  (now)]
    (try
      (binding [settings/*path* path]
        (settings/load!)
        (mod! "a" (rule "Ash" 0.11))
        (mod! "b" (rule "Birch" 0.22))
        (load!)
        (is (= was (now)))
        (let [[clash :as all] (mods/clashes)]
          (is (= [[[:plug :function 'sim.mood/target] "mood target"]] (map (juxt :at :label) all)))
          (mods/decide! clash "Birch")
          (is (= 0.22 (now)))
          (@#'mods/back-to! *before*)
          (reset! state {:loaded [] :left-out []})
          (is (= was (now)))
          (settings/load!)
          (load!)
          (is (= 0.22 (now)) "and that holds when the game is started anew")
          (mods/decide! clash :nobody)
          (is (= was (now)))))
      (finally (io/delete-file path true) (settings/load!) (defs/choose! {})))))

(deftest two-mods-in-the-place-of-one-thing-are-settled-by-the-player
  (let [path (str *folder* "-settings.edn")
        rule (fn [name job & [needs]]
               {"mod.edn" (cond-> {:name name :code ["x.clj"]} needs (assoc :needs needs))
                "x.clj"   (let [p (str/lower-case name)]
                            (str "(ns " p ".x (:require [sim.plug :as plug])) (plug/wrap! :think/reflex :eat {:id :" p "/way :instead? true :label \"Everybody " job "s\""
                                 " :give (fn [_ _ _] {:type :" job "})})"))})
        now  (fn [] [(does-next (hungry 6)) (map :holds (mods/disagreements))])
        anew (fn [] (@#'mods/back-to! *before*) (reset! state {:loaded [] :left-out []}) (load!))]
    (io/make-parents (io/file path))
    (try
      (binding [settings/*path* path]
        (settings/load!)
        (mod! "a" (rule "Ash" "pray"))
        (load!)
        (is (= [:pray []] (now)) "one alone has its way")
        (mod! "b" (rule "Birch" "sing"))
        (is (str/includes? (anew) "look at Ash and Birch disagree about :plug :think/reflex :eat, so it stays as it was"))
        (is (= [:eat [nil]] (now)))
        (let [[clash] (mods/clashes)]
          (is (= [["Ash" :instead "Everybody prays"] ["Birch" :instead "Everybody sings"]] (map (juxt :by :does :with) (:wants clash))))
          (mods/decide! clash "Birch")
          (is (= [:sing ["Birch"]] (now)))
          (is (= [] (mods/clashes)))
          (mods/decide! clash :nobody)
          (is (= [:eat [:nobody]] (now))))
        (testing "and that holds when the game is started anew, as trust does"
          (mods/decide! (first (mods/disagreements)) "Ash")
          (settings/load!)
          (anew)
          (is (= [:pray ["Ash"]] (now)))
          (settings/choose! :mods {})
          (mods/trust! "Birch" true)
          (is (= [:sing ["Birch"]] (now)))
          (mods/trust! "Birch" false)
          (is (= [:eat [nil]] (now))))
        (testing "one that changes what is there comes round whichever holds"
          (mod! "monks" monks)
          (mods/decide! (first (mods/disagreements)) "Ash")
          (anew)
          (is (= [:pray ["Ash"]] (now)))
          (is (not= :pray (does-next (hungry 7)))))
        (testing "where they are not settled it is as the game has it, also if that is a part of it in place of another"
          (settings/choose! :mods {})
          (@#'mods/back-to! *before*)
          (reset! state {:loaded [] :left-out []})
          (binding [*ns* (create-ns 'sim.pretend)]
            (plug/wrap! :think/reflex :eat {:id :pretend/ours :instead? true :label "x" :give (fn [_ _ _] {:type :ours})}))
          (load!)
          (is (= [:ours [nil]] (now)))
          (mods/decide! (first (mods/disagreements)) "Ash")
          (is (= :pray (does-next (hungry 6)))))
        (testing "who builds on the other has the last word, and nobody is asked"
          (settings/choose! :mods {})
          (mod! "b" (rule "Birch" "sing" ["Ash"]))
          (anew)
          (is (= [:sing []] (now)))))
      (finally (io/delete-file path true) (settings/load!) (defs/choose! {})))))

(deftest a-mod-that-wraps-what-is-not-there-is-left-out
  (let [code (fn [mod & s] {"mod.edn" {:name mod :code ["x.clj"]} "x.clj" (str "(ns " (str/lower-case mod) ".x (:require [sim.plug :as plug]))" (str/join s))})]
    (doseq [[dir files] {"1" (code "A" "(plug/wrap! :think/reflex :eet {:id :a/x :give (fn [_ _ _ _])})")
                         "2" (code "B" "(plug/wrap! :think/reflex :eat {:id :b/x :giv (fn [_ _ _ _])})")
                         "3" (code "C" "(plug/wrap! :think/reflex :eat {:id :fast :give (fn [_ _ _ _])})")
                         "4" (code "D" "(plug/wrap! :think/reflex :eat {:id :d/x :instead? true :give (fn [_ _ _])})")
                         "5" (code "E" "(plug/wrap! :think/reflex :eat {:id :e/x :give 3})")
                         "6" (code "F" "(plug/wrap! :think/reflexes :eat {:id :f/x :give (fn [_ _ _ _])})")
                         "7" (code "G" "(doseq [id [:g/x :g/y]] (plug/wrap! :think/reflex :eat {:id id :instead? true :label \"G\" :give (fn [_ _ _])}))")
                         "91" (code "I" "(plug/wrap! :function 'sim.mood/targte {:id :i/x :call (fn [_ _ _])})")
                         "92" (code "J" "(plug/wrap! :function 'sim.job/harvest {:id :j/x :call (fn [_ _ _])})")
                         "93" (code "K" "(plug/wrap! :function 'sim.flora/grow-system {:id :k/x :call (fn [_ _ _])})")
                         "94" (code "L" "(plug/wrap! :function 'sim.mood/target {:id :l/x :give (fn [_ _ _])})")
                         "95" (code "M" "(plug/wrap! :job :eat {:id :m/x :claim (fn [_ _])})")
                         "8" (code "H" "(plug/wrap! :think/reflex :a/x {:id :h/x :give (fn [_ _ _ _])})")}]
      (mod! dir files))
    (load!)
    (is (= [] (mods/names)))
    (doseq [[dir reason] {"1" "it changes :eet at :think/reflex, and there is none. Did you mean :eat?"
                          "2" "it changes a function :giv of :eat at :think/reflex, and there is none"
                          "3" "what is wrapped round :eat at :think/reflex as :fast has to begin with the name of the mod, as :c/fast"
                          "4" "has to say what comes of that, as :label"
                          "5" "has a :give that is not a function"
                          "6" "There is no point :think/reflexes to plug into"
                          "7" "it puts two things in the place of :eat at :think/reflex"
                          "91" "it changes sim.mood/targte, and there is none. Did you mean sim.mood/target?"
                          "92" "it changes sim.job/harvest, which is private to its file"
                          "93" "it changes sim.flora/grow-system, which comes in at :tick/rare as "
                          "94" "it changes a function :give of sim.mood/target at :function, and there is none"
                          "95" "it changes a function :claim of :eat at :job, and there is none"
                          "8" "it changes :a/x at :think/reflex, and there is none"}]
      (is (str/includes? (str (why dir)) reason) dir))
    (is (= :eat (does-next (hungry 6))))))

(deftest what-throws-in-a-wrap-is-told-to-be-its
  (mod! "monks" (update monks "monks.clj" str/replace "(zero? (mod (calendar/day world) 7))" "(throw (ex-info \"no bell\" {}))"))
  (load!)
  (is (= "fast, a part of the mod Monks" (blame/in-words (blame/who (try (does-next (hungry 6)) (catch Throwable t t)))))))
