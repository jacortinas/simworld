(ns sim.ui-state-test
  "Tests for the view-state atom. The debug overlay is gated by a :debug?
   flag here — a view concern, never serialized — so its toggle is plain,
   pure state we can drive headlessly."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.ui-state :as ui]))

;; ui-state is a defonce global; reset it before each test so toggles don't
;; leak across tests (and so we exercise the 'key absent' starting state).
(use-fixtures :each
  (fn [run]
    (reset! ui/ui-state {:camera {:x 0.0 :y 0.0 :zoom 1.0} :selected nil})
    (run)))

(deftest debug-defaults-off
  (testing "debug? is falsey before the flag has ever been set"
    (is (not (ui/debug?)))))

(deftest toggle-debug-cycles
  (testing "toggle-debug! flips the flag and returns the NEW state"
    (is (true?  (ui/toggle-debug!)) "absent/false -> true, returns true")
    (is (true?  (ui/debug?))        "reads back true")
    (is (false? (ui/toggle-debug!)) "true -> false, returns false")
    (is (false? (ui/debug?))        "reads back false")))

(deftest hover-round-trips
  (testing "set-hover! stores a [tx ty]; hover reads it; nil clears"
    (is (nil? (ui/hover)) "absent key reads nil")
    (ui/set-hover! [3 7])
    (is (= [3 7] (ui/hover)))
    (is (= [3.5 7.5] (ui/hover-point)) "the middle, unless told")
    (ui/set-hover! [3 7] [3.1 7.9])
    (is (= [3.1 7.9] (ui/hover-point)))
    (ui/set-hover! nil)
    (is (nil? (ui/hover)))))

(deftest mode-defaults-to-select
  (testing "absent :mode reads :select (reload/reset-safe)"
    (is (= :select (ui/mode)))))

(deftest set-mode-round-trips
  (ui/set-mode! :zone-stockpile)
  (is (= :zone-stockpile (ui/mode)))
  (ui/set-mode! :select)
  (is (= :select (ui/mode))))

(deftest drag-round-trips-and-clears
  (testing "set-drag! stores the in-progress rect; clear-drag! resets to nil"
    (is (nil? (ui/drag)) "absent key reads nil")
    (ui/set-drag! {:start [0 0] :current [2 3]})
    (is (= {:start [0 0] :current [2 3]} (ui/drag)))
    (ui/clear-drag!)
    (is (nil? (ui/drag)))))

(deftest region-and-pathgrid-debug-toggles
  (reset! ui/ui-state (assoc @ui/ui-state :debug-regions? false :debug-pathgrid? false))
  (is (false? (boolean (ui/debug-regions?))))
  (is (true? (ui/toggle-debug-regions?)) "toggles on")
  (is (true? (ui/debug-regions?)))
  (is (true? (ui/toggle-debug-pathgrid?)) "independent flag toggles on from false")
  (is (false? (ui/toggle-debug-pathgrid?)) "toggles back off"))

(deftest there-is-one-place-for-panes
  (ui/toggle-pane! :work)
  (ui/toggle-pane! :research)
  (is (= :research (ui/open-pane)) "opening one closes the other")
  (ui/toggle-pane! :research)
  (is (nil? (ui/open-pane)))
  (testing "whoever is selected takes it, but not from the tool in hand"
    (ui/open-pane! :work)
    (ui/select! 5)
    (is (nil? (ui/open-pane)))
    (ui/take-tool! :mine :orders nil)
    (ui/select! 5)
    (is (= [:build :mine] [(ui/open-pane) (ui/mode)]))))

(deftest tools-used-last-are-remembered
  (doseq [id [:mine :chop :mine]] (ui/take-tool! id :orders nil))
  (ui/take-tool! :build/wood-wall :structure "Wall")
  (is (= [:build/wood-wall :mine :chop] (:last-used @ui/ui-state)) "each once, the latest first")
  (is (= {"Wall" :build/wood-wall} (:chosen-of @ui/ui-state)))
  (is (= :structure (ui/build-tab))))

(deftest an-entity-or-a-zone-is-selected-never-both
  (ui/select! 5)
  (ui/select-zone! 2)
  (is (= [nil 2] [(ui/selected) (ui/selected-zone)]))
  (ui/select! 5)
  (is (= [5 nil] [(ui/selected) (ui/selected-zone)]))
  (testing "backing out lets go of a zone as it does of anybody"
    (is (nil? (:selected-zone (ui/back-out {:mode :select :selected-zone 2}))))))
