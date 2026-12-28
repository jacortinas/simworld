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
        shift! (fn [[x y]] (command/shift-click! (command/there x y [(+ x 0.5) (+ y 0.5)] 0.0)))]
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

;; --- a box ------------------------------------------------------------------

(defn- box
  ([from to] (box [] from to false))
  ([ids from to add?] (first (choosing/boxed camp ids from to add?))))

(deftest a-box-takes-the-best-kind-in-it
  (let [[ada jo cy osk] people]
    (is (= [ada jo cy] (box [9 9] [21 21])) "our people, and neither the stranger nor trees and walls")
    (is (= [cy jo ada] (box [21 21] [9 9])) "whoever is nearest to where it began leads")
    (is (= [osk] (box [15.5 9] [21 21])))
    (is (= [wall] (box [9 19] [21 21])) "a building before trees")
    (is (= trees (box [9 19] [13 21])))
    (is (= [] (box [30 30] [35 35])))
    (testing "people count where they are drawn, things by their cell"
      (is (= [ada] (box [10.4 9.9] [10.6 9.98])) "their head is in the cell above")
      (is (= [wall] (box [20.9 20.9] [25 25]))))))

(deftest a-box-with-shift-adds
  (let [[ada jo cy] people]
    (is (= [cy ada jo] (box [cy] [9 9] [13 11] true)))
    (is (= [cy] (box [cy] [30 30] [35 35] true)) "an empty one changes nothing")
    (is (= [cy] (box [cy] [9 19] [13 21] true)) "and trees do not come to people")
    (is (= [jo] (box [cy] [11 9] [13 11] false)))))

(deftest there-is-a-limit
  (let [w (reduce (fn [w i] (entity/add-entity w (entity/make-tree [(rem i 40) (+ 5 (quot i 40))]))) (colony/quiet) (range 230))
        [ids more] (choosing/boxed w [] [0 0] [40 40] false)]
    (is (= [200 30] [(count ids) more]))
    (is (= [200 200 30] (let [[ids' more] (choosing/boxed w ids [0 0] [40 40] true)] [(count ids') (count (set ids')) more])))))

(deftest how-they-are-numbered-does-not-matter
  (let [spots  [[10 10] [13 11] [17 12] [11 15] [15 16]]
        world  (fn [order] (reduce (fn [w i] (colony/person w (str "P" i) (nth spots i))) (colony/quiet) order))
        names  (fn [w ids] (mapv #(:name (entity/entity w %)) ids))
        a      (world [0 1 2 3 4]) b (world [4 2 0 3 1])
        one    (fn [w nm] (some #(when (= nm (:name %)) (:id %)) (entity/pawns w)))]
    (is (= (names a (first (choosing/boxed a [] [9 9] [18 18] false))) (names b (first (choosing/boxed b [] [9 9] [18 18] false)))))
    (is (= (names a (first (choosing/alike a (one a "P3") [0 0] [40 40]))) (names b (first (choosing/alike b (one b "P3") [0 0] [40 40])))))))

(deftest all-that-are-alike-in-view
  (let [[ada jo cy] people
        w     (-> camp
                  (entity/add-entity (entity/make-flora :berry-bush [11 20] 1.0))
                  (entity/add-entity (entity/make-blueprint :wall [22 20]))
                  (entity/add-entity (entity/make-built :wall [24 20])))
        alike (fn [id from to] (first (choosing/alike w id from to)))]
    (is (= [jo ada cy] (alike jo [0 0] [40 40])) "the one leads, and there is no stranger among them")
    (is (= [ada jo] (alike ada [0 0] [13 40])))
    (is (= trees (alike (first trees) [0 0] [40 40])) "the bush is another plant")
    (is (= 2 (count (alike wall [0 0] [40 40]))) "and a plan is no wall")
    (is (nil? (alike 99999 [0 0] [40 40])))))

(deftest nobody-out-of-sight-is-taken
  (with-redefs [sim.gloom/hides? (fn [_] #(= (first people) (:id %)))]
    (is (= (subvec people 1 3) (box [9 9] [21 21])))))

(deftest two-hundred-and-no-more
  (reset! world/world camp)
  (let [[ada jo] people
        full     (vec (cons ada (range 9000 9199)))
        there    (choosing/entities @world/world [jo])]
    (is (= full (choosing/toggled @world/world full there)))
    (is (= (rest full) (choosing/toggled @world/world full (choosing/entities @world/world [ada]))) "but one can go")))
