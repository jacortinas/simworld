(ns sim.letters-test
  "The letter feed is plain stored state with one writer, so the model tests
   are direct; the producer tests drive the REAL entry points (the incident
   handler, the :pawn-died consumer, start-break) and assert a letter landed,
   which is the whole point: events that used to happen silently now notify."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.events  :as events]
   [sim.letters :as letters]
   [sim.mental  :as mental]
   [sim.simulation]                       ; registers the :pawn-died consumer
   [sim.world   :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- base-world [] (world/initial-world {:width 10 :height 10}))

;; --- the model -------------------------------------------------------------

(deftest a-list-in-words
  (is (= ["" "Ana" "Ana and Bo" "Ana, Bo and Cy"]
         (map letters/in-words [[] ["Ana"] ["Ana" "Bo"] ["Ana" "Bo" "Cy"]]))))

(deftest post-mints-ids-and-stamps-ticks
  (let [w (-> (assoc (base-world) :clock 42)
              (letters/post {:def :cold-snap})
              (letters/post {:def :colonist-died :subject "Mira" :targets [7]}))
        [a b] (letters/letters w)]
    (is (= [1 2] [(:id a) (:id b)]) "ids mint monotonically")
    (is (= 42 (:tick a)) "tick stamped from the clock")
    (is (= "Mira" (:subject b)))
    (is (= [7] (:targets b)))
    (is (= 3 (:next-letter-id w)))))

(deftest post-logs-through-the-chokepoint
  (let [w (letters/post (base-world) {:def :cold-snap})]
    (is (some #(= :letter/posted (:type %)) (seq (:log w)))
        "every post leaves a log entry; producers cannot skip it")))

(deftest no-letter-is-thrown-away-unread
  (let [w (reduce (fn [w i] (letters/post w {:def :cold-snap :subject (str i)}))
                  (base-world) (range 200))]
    (is (= (map str (range 200)) (map :subject (letters/letters w))))))

(deftest a-letter-that-will-not-wait-counts-the-hours-and-then-goes
  (let [w  (-> (base-world)
               (letters/post {:def :cold-snap})
               (letters/post {:def :colonist-died :subject "Bo" :expires 30000}))
        at (fn [tick] (letters/lapse (assoc w :clock tick)))
        l  (letters/by-id w 2)]
    (is (= ["Colonist died: Bo (24h)" "Colonist died: Bo (1h)"]
           [(letters/heading w l) (letters/heading (at 29000) l)]))
    (is (= "Cold snap" (letters/heading w (letters/by-id w 1))))
    (is (= [1 2] (map :id (letters/letters (at 29999)))))
    (is (= [1] (map :id (letters/letters (at 30000)))) "the other one stays")))

(deftest dismiss-removes-by-id-and-tolerates-absence
  (let [w  (-> (base-world)
               (letters/post {:def :cold-snap})
               (letters/post {:def :mental-break}))
        w' (letters/dismiss w 1)]
    (is (= [2] (map :id (letters/letters w'))))
    (is (= w' (letters/dismiss w' 1)) "double-dismiss is a no-op")
    (is (nil? (letters/by-id w' 1)))
    (is (= 2 (:id (letters/by-id w' 2))))))

(deftest def-resolution-degrades-gracefully
  (let [known   {:def :colonist-died :subject "Bo"}
        unknown {:def :no-such-letter}]
    (is (= "Colonist died: Bo" (letters/title known)))
    (is (= :threat (letters/envelope known)))
    (is (seq (letters/body known)))
    (is (= "no-such-letter" (letters/title unknown)) "falls back to the keyword")
    (is (= :neutral (letters/envelope unknown)))
    (is (= "" (letters/body unknown)))))

;; --- producers -------------------------------------------------------------

(deftest pawn-death-posts-a-letter
  (let [w (events/handle (base-world)
                         (events/event :pawn-died {:pawn-id 9 :name "Mira" :at [1 1]}))
        [l] (letters/letters w)]
    (is (= :colonist-died (:def l)))
    (is (= "Mira" (:subject l)))
    (is (= [[1 1]] (:targets l)) "it leads to where it happened"))
  (testing "and one from hunger says so"
    (let [w (events/handle (base-world)
                           (events/event :pawn-died {:pawn-id 9 :name "Mira" :at [1 1] :cause :malnutrition}))]
      (is (= ["Colonist starved: Mira"] (map letters/title (letters/letters w)))))))

(deftest mental-break-posts-a-letter
  (let [pawn  {:kind :pawn :name "Glum" :needs {:food 1.0}}
        w     (entity/add-entity (base-world) pawn)
        p     (first (entity/pawns w))
        w'    (mental/start-break w p (first mental/breaks))
        [l]   (letters/letters w')]
    (is (= :mental-break (:def l)))
    (is (= "Glum" (:subject l)))
    (is (= [(:id p)] (:targets l)) "targets the breaking pawn for Jump-to")))

(deftest cold-snap-incident-posts-a-letter
  (let [w (events/handle (base-world) {:type :incident :incident :cold-snap})]
    (is (= [:cold-snap] (map :def (letters/letters w))))))
