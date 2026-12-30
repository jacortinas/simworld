(ns sim.reload-test
  "Mods loaded again while a colony is played: what was changed is there, and when anything is wrong nothing has happened."
  (:require
   [clojure.java.io  :as io]
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.app          :as app]
   [sim.clock        :as clock]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.inspect      :as inspect]
   [sim.keeping      :as keeping]
   [sim.mod-check    :as mod-check]
   [sim.mod-start    :as mod-start]
   [sim.mods         :as mods]
   [sim.plug         :as plug]
   [sim.reload       :as reload]
   [sim.save         :as save]
   [sim.settings     :as settings]
   [sim.simulation   :as simulation]
   [sim.stats        :as stats]
   [sim.systems]
   [sim.ui.measure   :as measure]
   [sim.ui.reload-notice :as reload-notice]
   [sim.ui-state     :as ui]
   [sim.world        :as world]))

(def ^:private state @#'mods/state)
(def ^:dynamic ^:private *folder* nil)

(defn- camp []
  (entity/add-entity (world/initial-world {:width 20 :height 20 :rng-seed 3})
                     (assoc (entity/make-pawn "Ana" [5 5]) :needs {:food 1.0 :rest 1.0})))

(use-fixtures :each
  (fn [t]
    (let [dir    (io/file (System/getProperty "java.io.tmpdir") (str "sim-reload-test-" (System/nanoTime)))
          before (@#'mods/as-it-is)
          was    @state, played @world/world, screen @app/app, mode (ui/mode)]
      (try (binding [save/*save-dir* (str dir "/saves") *folder* (str dir "/mods") settings/*path* (str dir "/settings.edn")]
             (.mkdirs (io/file dir "mods"))
             (swap! app/app assoc :screen :play)
             (reset! world/world (camp))
             (t))
           (finally (@#'mods/back-to! before)
                    (reset! state was) (reset! world/world played) (reset! app/app screen) (ui/set-mode! mode) (reload/read!)
                    (run! #(io/delete-file % true) (reverse (file-seq dir))))))))

(defn- write! [dir path in]
  (let [f (io/file *folder* dir path)]
    (io/make-parents f)
    (spit f (if (string? in) in (pr-str in)))))

(defn- quietly [f] (let [got (volatile! nil)] (with-out-str (vreset! got (f))) @got))
(defn- load! [] (quietly #(mods/load-all! *folder*)))
(defn- again! [] (quietly reload/now!))
(defn- ticks! [n] (dotimes [_ n] (swap! world/world simulation/tick)))

(defn- oven-code [by] (str "(ns oven.code (:require [sim.plug :as plug]))
                            (defn warm [w _] (update w :oven/ticks (fnil + 0) " by "))
                            (plug/add! :state {:id :oven/ticks :fresh (constantly 0)})
                            (plug/add! :tick/normal {:id :oven/warm :run warm})"))

(defn- oven! [by label]
  (write! "oven" "mod.edn" {:name "Oven" :content ["a.edn"] :code ["code.clj"]})
  (write! "oven" "a.edn" {:thing {:oven/oven (assoc (dissoc (defs/thing :campfire) :architect) :label label)}})
  (write! "oven" "code.clj" (oven-code by)))

(defn- all-there-is []
  {:content (defs/content) :plugged (update-vals (plug/plugged-in) (comp not-empty :in-order)) :methods (update-vals (@#'mods/our-multimethods) methods)
   :spaces (into {} (map (juxt ns-name identity)) (all-ns)) :state @state :world @world/world})

(deftest a-change-is-in-the-colony-that-is-played
  (oven! 1 "Oven")
  (load!)
  (ticks! 3)
  (is (= 3 (:oven/ticks @world/world)))
  (oven! 10 "Better oven")
  (let [{:keys [names out ms at]} (again!)]
    (is (= [["Oven"] []] [names (vec out)]))
    (is (and ms at)))
  (is (= "Better oven" (:label (defs/thing :oven/oven))))
  (is (= 3 (:oven/ticks @world/world)) "what it had in the world is still there")
  (ticks! 2)
  (is (= 23 (:oven/ticks @world/world)))
  (testing "as often as one likes, and nothing is there twice"
    (dotimes [_ 3] (again!))
    (ticks! 1)
    (is (= 33 (:oven/ticks @world/world)))
    (is (= 1 (count (filter (comp #{:oven/warm} :id) (plug/entries :tick/normal)))))))

(deftest a-mod-can-come-and-go
  (let [was (dissoc (all-there-is) :state :world)]
    (load!)
    (oven! 1 "Oven")
    (is (= ["Oven"] (:names (again!))))
    (ticks! 5)
    (is (= 5 (:oven/ticks @world/world)))
    (run! io/delete-file (.listFiles (io/file *folder* "oven")))
    (is (= [] (vec (:names (again!)))))
    (let [now (all-there-is)]
      (doseq [k (keys was)] (is (= (k was) (k now)) (str k))))
    (ticks! 5)))

(deftest what-is-wrong-changes-nothing
  (oven! 1 "Oven")
  (load!)
  (ticks! 3)
  (let [was (all-there-is)
        refused (fn [what why]
                  (testing what
                    (let [{:keys [names out]} (again!)]
                      (is (nil? names))
                      (is (= "oven" (str/lower-case (:name (first out)))))
                      (is (str/includes? (str (:why (first out))) why)))
                    (let [now (all-there-is)]
                      (doseq [k (keys was)] (is (= (k was) (k now)) (str k)))
                      (is (identical? (:world was) (:world now))))))]
    (write! "oven" "code.clj" "(ns oven.code) (no-such)")
    (refused "code that cannot be read" "Unable to resolve symbol: no-such")
    (write! "oven" "code.clj" (str/replace (oven-code 1) "(update w" "(throw (ex-info \"burnt\" {})) (update w"))
    (refused "a tick that throws" "burnt")
    (write! "oven" "code.clj" (oven-code 1))
    (write! "oven" "a.edn" "{:thing {")
    (refused "content that cannot be read" "a.edn cannot be read")
    (is (= 4 (:oven/ticks (simulation/tick @world/world))) "and it goes on as before")
    (oven! 2 "Oven")
    (is (= ["Oven"] (:names (again!))) "until it is mended")
    (is (= 5 (:oven/ticks (simulation/tick @world/world))))))

(deftest a-new-one-with-a-fault-stops-nobody
  (oven! 1 "Oven")
  (load!)
  (oven! 2 "Oven")
  (write! "bad" "mod.edn" {:name "Bad" :code ["x.clj"]})
  (write! "bad" "x.clj" "(ns bad.x) (oops)")
  (let [{:keys [names out]} (again!)]
    (is (= [["Oven"] ["bad"]] [names (map :name out)])))
  (is (= 2 (:oven/ticks (simulation/tick @world/world)))))

(deftest what-the-core-was-given-meanwhile-stays
  (oven! 1 "Oven")
  (load!)
  (let [was @#'inspect/describe-tile, mine (fn [& _] ["mine"])]
    (try (alter-var-root #'inspect/describe-tile (constantly mine))       ; as when a file of ours is loaded again in the REPL
         (is (= ["Oven"] (:names (again!))))
         (is (identical? mine inspect/describe-tile))
         (finally (alter-var-root #'inspect/describe-tile (constantly was))))))

(deftest nobody-changes-our-functions-by-force
  (let [was stats/stat]
    (write! "force" "mod.edn" {:name "Force" :code ["x.clj"]})
    (write! "force" "x.clj" "(ns force.x (:require [sim.stats])) (alter-var-root #'sim.stats/stat (constantly (fn [& _] 99.0)))")
    (load!)
    (is (str/includes? (:why (first (mods/left-out))) "it changes sim.stats/stat by force"))
    (is (identical? was stats/stat))))

(deftest a-tool-that-is-gone-is-put-away
  (oven! 1 "Oven")
  (write! "oven" "code.clj" (str (oven-code 1) "(plug/add! :tool {:id :oven/poke :order 900 :label \"Poke\" :in :orders :icon :mine :drag? false :on-click (fn [_ _ _])})"))
  (load!)
  (ui/set-mode! :oven/poke)
  (again!)
  (is (= :oven/poke (ui/mode)))
  (oven! 1 "Oven")
  (again!)
  (is (= :select (ui/mode))))

(deftest a-mended-mod-lets-time-go-on
  (oven! 1 "Oven")
  (load!)
  (let [started (atom 0)]
    (with-redefs [clock/crash (constantly {:tick 1}) clock/start! #(swap! started inc)]
      (swap! keeping/state assoc :crashed? true)
      (again!)
      (is (= 1 @started))
      (is (not (keeping/crashed?)) "and it is saved again"))))

(deftest time-may-run-meanwhile
  (oven! 1 "Oven")
  (load!)
  (let [on? (atom true)
        clock (future (while @on? (world/in-turn! simulation/tick)))]
    (try (dotimes [i 8]
           (oven! (inc i) "Oven")
           (is (= ["Oven"] (:names (again!)))))
         (finally (reset! on? false)))
    (is (nil? (deref clock 10000 :late)) "no tick has met half a mod")
    (is (< 8 (:clock @world/world)))))

(deftest not-while-a-colony-is-made
  (swap! app/app assoc :screen :worldgen)
  (is (nil? (:names (again!)))))

(deftest the-notice-says-it-in-a-few-words
  (let [title (comp first reload-notice/lines)]
    (is (= ["Mods loaded again" "Some mods were left out" "Nothing has changed"]
           (map title [{:names ["Oven"] :ms 1234} {:names ["Oven"] :out [{:name "Bad" :why "x"}] :ms 1} {:out [{:name "Bad" :why "x"}]}]))))
  (doseq [room [[1280 800] [960 600]], out [[] [{:name "Bad" :why (apply str (repeat 60 "wrong "))} {:name "Worse" :why "y"}]], names [nil ["Oven" "Drum"]]]
    (is (= [] (measure/faults room [(reload-notice/notice room {:names names :out out :ms 480} (fn []))])) (str room out names))))

(deftest a-new-mod-can-be-played-with-at-once
  (load!)
  (let [dir (mod-start/make! "My Drum")]
    (is (= "my-drum" (.getName dir)))
    (is (thrown-with-msg? Exception #"already" (mod-start/make! "My Drum")))
    (is (= [["My Drum"] []] ((juxt :names (comp vec :out)) (again!))))
    (is (= "Hello from My Drum, 1 of us" ((:note (plug/entry :tile-note :my-drum/greeting)) @world/world [5 5])))
    (is (some? (defs/entry :pastime :my-drum/song)))
    (ticks! 50)))

(deftest a-mod-that-goes-by-chance-is-found
  (is (nil? (mod-check/differs (camp) 2000)) "the game itself does not")
  (testing "dice of its own"
    (oven! "(rand-int 1000)" "Oven")
    (load!)
    (let [{:keys [how path says]} (mod-check/differs (camp) 1000)]
      (is (= [:again [:oven/ticks]] [how path]))
      (is (str/includes? says "two plays of the same day")))
    (is (= ["oven/code.clj, line 2: (defn warm [w _] (update w :oven/ticks (fnil + 0) (rand-int 1000)))"] (mod-check/suspects))))
  (testing "something else than what was saved"
    (write! "oven" "code.clj" (str/replace (oven-code 1) ":fresh (constantly 0)" ":fresh (constantly 0) :mended (fn [w] [(+ 5 (:oven/ticks w)) \"Warmer.\"])"))
    (again!)
    (let [{:keys [how says]} (mod-check/differs (camp) 1000)]
      (is (= :saved how))
      (is (str/includes? says "a colony that was saved and opened")))))
