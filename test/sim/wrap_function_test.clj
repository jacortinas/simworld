(ns sim.wrap-function-test
  "Any public function of the game can be changed by its name (plug/wrap! :function), and comes back as it was."
  (:require
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.curve      :as curve]
   [sim.job        :as job]
   [sim.mod-folder :as mod-folder]
   [sim.plug       :as plug]
   [sim.skill      :as skill]
   [sim.systems]
   [sim.ui.systems])
  (:import
   (clojure.lang MultiFn)))

;; Functions to be changed: these belong to nobody else, and are called as the game calls its own.
(defn ^:dynamic *not-this* [] 1)
(defn plain "Of any number of things." ([] [:none]) ([a] [a]) ([a b & more] (into [a b] more)))
(defn typed ^double [^long a b ^double c] (+ a (double b) c))
(defn counted ^long [xs] (count xs))
(defn named [a {:keys [b]} & {:keys [c]}] [a b c])
(defn- ours-alone [] 1)
(defn handed-over [w _] w)
(def a-number 3)
(defmulti by-kind :kind)
(defmacro no-value [] 1)

(defn- calls "What those that were compiled before anybody changed anything get." []
  [(plain) (plain 1) (plain 1 2) (plain 1 2 3 4) (typed 1 2 3.0) (counted [1 2]) (named 1 {:b 2} :c 3)])

(def ^:private as-ever [[:none] [1] [1 2] [1 2 3 4] 6.0 2 [1 2 3]])

(defn- wrap! [sym id call & more]
  (plug/wrap! :function (symbol "sim.wrap-function-test" (name sym)) (apply hash-map :id id :call call more)))

(use-fixtures :each (fn [t] (let [before (plug/plugged-in)] (try (t) (finally (plug/back-to! before))))))

(deftest whoever-calls-it-gets-the-changed-one
  (let [was [plain typed counted named]]
    (is (= as-ever (calls)))
    (wrap! 'plain   :t/plain   (fn [before & args] (conj (apply before args) :changed)))
    (wrap! 'typed   :t/typed   (fn [before a b c] (* 10 (before a b c))))
    (wrap! 'counted :t/counted (fn [before xs] (+ 0.0 (before xs) 1)))       ; not even a whole number has to come out
    (wrap! 'named   :t/named   (fn [before a m & more] (apply before (inc a) m more)))
    (is (= [[:none :changed] [1 :changed] [1 2 :changed] [1 2 3 4 :changed] 60.0 3 [2 2 3]] (calls)))
    (is (instance? clojure.lang.IFn$LODD typed) "it is still called with plain numbers")
    (testing "any number of them, each round the others by its number"
      (wrap! 'plain :t/first (fn [before & args] (conj (apply before args) :first)) :order 1)
      (is (= [1 :changed :first] (plain 1)))
      (plug/remove! :function :t/plain)
      (is (= [1 :first] (plain 1))))
    (testing "and at last what was there is there again, the very same"
      (doseq [id [:t/first :t/typed :t/counted :t/named]] (plug/remove! :function id))
      (is (= as-ever (calls)))
      (is (every? true? (map identical? was [plain typed counted named]))))))

(deftest only-one-can-take-its-place
  (wrap! 'plain :t/a (fn [& _] :a) :instead? true :label "A")
  (is (= :a (plain 1)))
  (wrap! 'plain :t/b (fn [& _] :b) :instead? true :label "B")
  (is (= [1] (plain 1)) "nobody has said which")
  (plug/hold! {[:function 'sim.wrap-function-test/plain] :t/b})
  (is (= :b (plain 1)))
  (wrap! 'plain :t/round (fn [before & args] [(apply before args)]))
  (is (= [:b] (plain 1))))

(deftest a-file-that-is-loaded-again-brings-its-new-function
  (let [was plain, again (fn [& _] [:new])]
    (wrap! 'plain :t/plain (fn [before & args] (conj (apply before args) :changed)))
    (try
      (with-redefs [plain again] (is (= [:new :changed] (plain 1))))
      (is (= [1 :changed] (plain 1)) "and is changed once, not twice")
      (alter-var-root #'plain (constantly again))
      (plug/remove! :function :t/plain)
      (is (identical? again plain))
      (finally (alter-var-root #'plain (constantly was))))))

(deftest while-more-is-to-come-nothing-is-changed
  (binding [plug/*wait?* true]
    (wrap! 'plain :t/plain (fn [_ & _] :changed))
    (is (= [1] (plain 1))))
  (plug/in-place!)
  (is (= :changed (plain 1))))

(deftest what-cannot-be-changed-says-why
  (binding [*ns* (the-ns 'sim.wrap-function-test)] (plug/add! :tick/normal {:id :t/handed :run handed-over}))
  (let [why (fn [sym] (plug/wrap! :function sym {:id :t/x :call (fn [& _])})
              (let [{:keys [lacks why]} (first (filter #(= sym (:target %)) (plug/wraps)))] (when lacks (str lacks ", " why))))]
    (doseq [[sym says] '{sim.wrap-function-test/ours-alone  "sim.wrap-function-test/ours-alone, which is private to its file"
                         sim.wrap-function-test/a-number    "which is no function"
                         sim.wrap-function-test/by-kind     "which is no function"
                         sim.wrap-function-test/no-value    "which is no function"
                         sim.wrap-function-test/no-such     "and there is none"
                         sim.no-such/thing                  "and there is none"
                         thing                              "and there is none"
                         sim.plug/entry                     "which holds all this together"
                         sim.wrap-function-test/handed-over "which comes in at :tick/normal as :t/handed: wrap that"}]
      (is (str/ends-with? (str (why sym)) says) sym))
    (is (nil? (why 'sim.wrap-function-test/plain)))
    (is (= [1 1 3] [(ours-alone) (*not-this*) a-number])))
  (testing "but one that a mod has handed over is still called by everybody else"
    (binding [plug/*wait?* true, *ns* (create-ns 't.mod)] (plug/add! :tick/normal {:id :t/given :run plain}))
    (wrap! 'plain :t/plain (fn [_ & _] :changed))
    (is (= :changed (plain 1))))
  (is (thrown-with-msg? Exception #"wrap one" (plug/add! :function {:id 'sim.wrap-function-test/plain :call identity}))))

(deftest the-games-own-are-reached-where-the-game-asks-them
  (let [pawn {:skills {:construction {:level 0 :xp 0.0 :passion nil}}}
        was  (skill/success pawn :construction)]
    (plug/wrap! :function 'sim.skill/success {:id :t/steady :call (fn [before pawn skill] (max 0.99 (before pawn skill)))})
    (is (< was 0.99))
    (is (= 0.99 (skill/success pawn :construction)))))

(defn- every-function "Every public function there is in the game, by its var." []
  (for [n (sort-by ns-name (all-ns)) :when (mod-folder/of-the-game? (ns-name n))
        [_ v] (sort-by key (ns-publics n))
        :when (and (bound? v) (fn? @v) (not (instance? MultiFn @v)) (not (:macro (meta v))))]
    v))

(deftest every-function-of-the-game-can-be-stood-in-for
  (let [typed? (fn [f] (into #{} (filter #(str/starts-with? (.getName ^Class %) "clojure.lang.IFn$")) (supers (class f))))
        all    (every-function)]
    (is (< 1000 (count all)))
    (is (= [] (vec (for [v all, :let [f (@#'plug/stand-in v @v)] :when (not= (typed? @v) (typed? f))] v)))
        "called with plain numbers where it was, and nowhere else")))

(deftest a-job-can-be-changed-while-it-goes-on
  (let [world {} pawn {:id 1 :job {:type :t/hum}}]
    (plug/add! :job {:id :t/hum :go-on (fn [_ _] :hums) :claims (fn [_] [7])})
    (is (= :hums (job/advance-delta world pawn)))
    (plug/wrap! :job :t/hum {:id :t/pause :go-on (fn [before w p] (if (:tired p) :rests (before w p)))})
    (is (= [:hums :rests] [(job/advance-delta world pawn) (job/advance-delta world (assoc pawn :tired true))]))
    (is (= 2.0 (curve/at [[0 1.0] [2 3.0]] 1)) "and nothing else")))
