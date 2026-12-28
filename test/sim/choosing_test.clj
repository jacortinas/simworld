(ns sim.choosing-test
  "What a click with Shift does to the chosen, and how the view keeps them."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.choosing :as choosing]
   [sim.command :as command]
   [sim.entity :as entity]
   [sim.ui.colony :as colony]
   [sim.ui-state :as ui]
   [sim.world :as world]))

(use-fixtures :each colony/with-atoms)

(def ^:private camp
  "Three of ours, a stranger, two trees and a wall; by name in `who`."
  (-> (colony/quiet)
      (colony/person "Ada Reyes" [10 10])
      (colony/person "Jo Bell" [12 10])
      (colony/person "Cy Moss" [14 10])
      (entity/add-entity (assoc (entity/make-pawn "Osk" [16 10]) :faction :kilners :mind :traveler))
      (entity/add-entity (entity/make-tree [10 20]))
      (entity/add-entity (entity/make-tree [12 20]))
      (entity/add-entity (entity/make-built :wall [20 20]))))

(def ^:private people (mapv :id (entity/pawns camp)))
(def ^:private trees (mapv :id (entity/trees camp)))
(def ^:private wall (:id (first (entity/buildings camp))))

(defn- e [id] (entity/entity camp id))

(deftest there-are-five-kinds
  (is (= [:ours :ours :ours :others] (map (comp choosing/kind-of e) people)))
  (is (= [:plants :buildings :goods]
         [(choosing/kind-of (e (first trees))) (choosing/kind-of (e wall)) (choosing/kind-of (entity/make-item :wood [0 0] 5))])))

(deftest shift-adds-and-takes-out
  (let [[ada jo cy osk] people [oak elm] trees
        shift (fn [ids & there] (choosing/toggled camp ids (map e there)))]
    (is (= [ada] (shift [] ada)))
    (is (= [ada jo] (shift [ada] jo)) "whoever was first leads")
    (is (= [jo] (shift [ada jo] ada)))
    (is (= [ada] (shift [ada])) "nobody there")
    (testing "only what is of the kind that is chosen"
      (is (= [ada] (shift [ada] oak)))
      (is (= [ada] (shift [ada] osk)) "a stranger is of another kind")
      (is (= [ada cy] (shift [ada] osk cy oak)) "but one looks through to what lies below")
      (is (= [oak elm] (shift [oak] ada elm))))))

(deftest one-is-more-than-several
  (ui/choose! [3 4 3])
  (is (= [[3 4] nil] [(ui/chosen) (ui/selected)]))
  (ui/forget-gone! {4 {}})
  (is (= [[4] 4] [(ui/chosen) (ui/selected)]) "who is gone is not chosen any more")
  (ui/select-zone! 1)
  (is (= [[] 1] [(ui/chosen) (ui/selected-zone)]) "a zone or things, never both")
  (ui/choose! [3 4])
  (is (= [[3 4] nil] [(ui/chosen) (ui/selected-zone)])))

(deftest clicks-with-and-without-shift
  (reset! world/world camp)
  (ui/start-over! 0 0)
  (let [[ada jo] people
        shift! (fn [[x y]] (command/shift-click! x y [(+ x 0.5) (+ y 0.5)] 0.0))]
    (command/left-click! 10 10)
    (shift! [12 10])
    (is (= [ada jo] (ui/chosen)))
    (shift! [30 30])
    (is (= [ada jo] (ui/chosen)) "beside everything")
    (command/left-click! 10 10)
    (is (= [ada] (ui/chosen)) "without Shift that one alone")
    (command/add-to-chosen! jo)
    (is (= [ada jo] (ui/chosen)) "as a click on a chip does")))

(deftest all-of-them-are-sent
  (reset! world/world camp)
  (ui/start-over! 0 0)
  (let [[ada jo cy osk] people]
    (ui/choose! [ada jo])
    (command/right-click! 12 15)
    (is (= [true true false] (map #(= :go-to (:type (:job (entity/entity @world/world %)))) [ada jo cy])))
    (is (= [ada jo] (ui/chosen)))
    (ui/choose! [osk])
    (command/right-click! 12 15)
    (is (nil? (:job (entity/entity @world/world osk))) "nobody orders strangers about")
    (is (= [] (ui/chosen)))))
