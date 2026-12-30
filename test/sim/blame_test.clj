(ns sim.blame-test
  "A fault is planted at every kind of door that a system comes in by, and the right one is named."
  (:require
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.blame      :as blame]
   [sim.clock      :as clock]
   [sim.entity     :as entity]
   [sim.events     :as events]
   [sim.flora      :as flora]
   [sim.job        :as job]
   [sim.plug       :as plug]
   [sim.save       :as save]
   [sim.simulation :as simulation]
   [sim.systems    :as systems]
   [sim.world      :as world]))

(defn- boom [& _] (throw (ex-info "boom" {})))

(def ^:private faults
  "How the fault comes in -> the entry that has it, and what has to be so for it to be met."
  [[:tick/normal  {:run (fn [_ _] (boom))}]
   [:tick/normal  {:run (fn [_ _] (doall (map boom [1 2])))}]             ; in a lazy one, looked at there
   [:step         {:run (fn [_ _] (boom))}]
   [:event        {:on :pretend/cue :hear (fn [_ _] (boom))}]
   [:think/idle   {:give (fn [_ _ _] (boom)) :order 1}]
   [:mood         {:thoughts (fn [_ _] (boom))}]
   ;; it calls the core with nonsense, and is named, not the core
   [:tick/normal  {:run (fn [w _] (flora/grown {:def :nothing} :grass) w)}]])

(defn- plugged-in [point entry f]
  (binding [*ns* (create-ns 'pretend.mod)] (plug/add! point (assoc entry :id :pretend/fault)))
  (try (f) (finally (plug/remove! point :pretend/fault))))

(use-fixtures :each (fn [t] (t) (remove-method job/advance-delta :pretend/fault)))

(defn- camp []
  (-> (systems/with-state (world/initial-world {:width 20 :height 20 :rng-seed 3}))
      (entity/add-entity (assoc (entity/make-pawn "Ana" [5 5]) :needs {:food 1.0 :rest 1.0}))
      (events/enqueue (events/event :pretend/cue))))

(defn- thrown "What some ticks of `world` throw, or nil." [world]
  (try (dorun (take 200 (iterate simulation/tick world))) nil (catch Throwable t t)))

(deftest a-planted-fault-is-named
  (is (nil? (thrown (camp))) "nothing is wrong without one")
  (doseq [[point entry] faults]
    (plugged-in point entry
      #(is (= {:what point :id :pretend/fault :owner 'pretend.mod} (blame/who (thrown (camp)))) point)))
  (testing "in a job, which is a method and no entry"
    (defmethod job/advance-delta :pretend/fault [_ _] (boom))
    (is (= {:what :job :id :pretend/fault :owner 'sim.blame-test}
           (blame/who (thrown (entity/update-entity (camp) 1 assoc :job {:type :pretend/fault :state :pending})))))))

(deftest what-nobody-plugged-in-is-told-by-its-file
  (is (= {:owner 'sim.flora} (blame/who (try (flora/days-to-grow :nothing :grass) (catch Throwable t t)))))
  (is (= {:owner 'sim.flora} (blame/who (ex-info "round it" {} (try (flora/days-to-grow :nothing :grass) (catch Throwable t t))))))
  (is (nil? (blame/who (doto (Exception. "from nowhere") (.setStackTrace (make-array StackTraceElement 0))))))
  (is (= "snow, a part of snow.snow" (blame/in-words {:what :tick/normal :id :snow :owner 'snow.snow})))
  (is (= "sim.flora" (blame/in-words {:owner 'sim.flora}))))

(deftest the-clock-tells-it
  (let [saved @world/world err (java.io.StringWriter.)
        dir (str (java.nio.file.Files/createTempDirectory "blame" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (clock/stop!)
    (plugged-in :tick/normal {:run (fn [_ _] (boom))}
      #(try (reset! world/world (camp))
            (binding [save/*save-dir* dir *err* err]
              (clock/start!)
              (clock/resume!)
              (loop [n 0] (when (and (clock/running?*) (< n 20000)) (Thread/sleep 1) (recur (inc n))))
              (is (= 'pretend.mod (:owner (:who (clock/crash)))))
              (is (str/includes? (str err) "in fault, a part of pretend.mod")))
            (finally (clock/stop!) (clock/pause!) (reset! world/world saved))))))
