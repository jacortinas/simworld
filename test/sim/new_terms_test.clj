(ns sim.new-terms-test
  "Another storyteller, another difficulty, another rule of the house in the middle of a game: what has
   happened stays, what was planned goes."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing]]
   [sim.command     :as command]
   [sim.danger      :as danger]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.letters     :as letters]
   [sim.settings    :as settings]
   [sim.simulation  :as simulation]
   [sim.storyteller :as storyteller]
   [sim.terms       :as terms]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(def ^:private day 30000)

(defn- colony [seed]
  (reduce (fn [w i] (entity/add-entity w (entity/make-pawn (str "P" i) [(+ 6 (long i)) 7])))
          (world/initial-world {:width 20 :height 15 :seed seed})
          (range 3)))

(defn- by [choice] (merge (terms/usual) choice))
(defn- happen [w id] (events/handle w (events/event :incident {:incident id})))
(defn- told "The letters of `w` by their defs." [w] (map :def (letters/letters w)))

(defn- dangers
  "When dangers come to `w` in so many days, by the storyteller alone."
  [w days]
  (let [end (+ (:clock w) (* days day))]
    (loop [w w, out []]
      (if (< end (:clock w))
        out
        (let [[evs w] (events/drain (storyteller/storyteller-system w nil))]
          (recur (update (events/apply-events w evs) :clock + storyteller/check-interval)
                 (into out (keep #(when (danger/grade (:incident %)) (:clock w))) evs)))))))

(deftest what-has-happened-stays
  (let [w (-> (colony 3) (assoc :clock (* 20 day)) (happen :cold-snap) (happen :wanderer-joins)
              (update :clock + 9000)
              (assoc-in [:storyteller :last-joined] 4711)
              (assoc-in [:storyteller :fired] {:cold-snap (* 20 day)})
              (assoc-in [:storyteller :losses] [77]))
        n (storyteller/change w (by {:storyteller :drunk :difficulty :cruel}))]
    (is (= (:active-incidents w) (:active-incidents n)) "the snap goes on as long and as hard as it began")
    (is (= (weather/degrees w) (weather/degrees n)))
    (is (= (dissoc (:storyteller w) :def :since) (dissoc (:storyteller n) :def :since)))
    (is (= {:def :drunk :since (:clock w)} (select-keys (:storyteller n) [:def :since])))
    (testing "and who waits for an answer still gets one"
      (let [letter (first (filter :joiner (letters/letters n)))]
        (is (= 4 (count (entity/colonists (storyteller/welcome n (:id letter))))))))
    (testing "and it is over when it was to be over"
      (let [until (:until (first (:active-incidents w)))
            after (fn [w] (told (storyteller/storyteller-system (assoc w :clock (* 600 (inc (quot until 600)))) nil)))]
        (is (some #{:cold-snap-over} (after n)))))
    (testing "the next one comes in the new size"
      (is (< 1.0 (:hard (last (:active-incidents (happen (assoc n :active-incidents []) :cold-snap)))))))
    (testing "and the whole world goes on"
      (is (= (+ 300 (:clock n)) (:clock (nth (iterate simulation/tick n) 300)))))))

(deftest nobody-opens-with-a-danger
  (doseq [seed (range 40), teller [:clerk :drunk :grandmother]]
    (let [w (storyteller/change (assoc (colony seed) :clock (* 40 day) :storyteller {:def :nobody}) (by {:storyteller teller}))
          [danger] (dangers w 30)]
      (is (<= (* 42 day) danger)))))

(deftest what-was-planned-goes
  (let [w      (assoc (colony 5) :clock (* 12 day))
        stays  (dangers w 60)
        change (fn [w & tellers] (reduce #(storyteller/change %1 (by {:storyteller %2})) w tellers))]
    (is (not= stays (dangers (change w :grandmother) 60)))
    (is (not= stays (dangers (change w :grandmother :clerk) 60)) "nor does it come back with whoever planned it")
    (is (<= (* 25 day) (first (dangers (change w :grandmother) 60))) "she takes her time from now on")))

(deftest one-letter-says-who-went-and-who-came
  (let [w (storyteller/change (assoc (colony 3) :clock 600) (by {:storyteller :grandmother}))
        [letter :as all] (letters/letters w)
        text (letters/body letter)]
    (is (= 1 (count all)))
    (is (= "New storyteller: The Grandmother" (first (letters/titles letter))))
    (is (str/includes? text (:leaves (defs/storyteller :clerk))))
    (is (str/includes? text "She counted 3 people."))
    (is (not (str/includes? text "{")) "every blank is filled")
    (testing "one after nobody only says who came"
      (is (str/starts-with? (letters/body (first (letters/letters (storyteller/change (assoc-in (colony 3) [:storyteller :def] :nobody) (by {:storyteller :clerk})))))
                            "The Clerk has opened"))))
  (testing "and none is sent for less"
    (let [w (storyteller/change (assoc (colony 3) :clock 600) (by {:difficulty :hard :house {:skills :never-fade :torches :always}}))]
      (is (empty? (letters/letters w)))
      (is (= {:difficulty :hard :house {:skills :never-fade :torches :always}} (:terms w)))
      (is (= 0 (get-in w [:storyteller :since])) "nor does it start any clock again")))
  (doseq [[id {:keys [arrives leaves label]}] (defs/all :storyteller)]
    (is (and arrives leaves) (str id " has something to say"))
    (is (str/starts-with? label "The "))))

(deftest skills-fade-from-now-on-or-no-more
  (let [w     (update-in (colony 3) [:entities 1] assoc :skills {:mining {:level 15 :xp 100.0 :passion :none}})
        level (fn [w] (get-in (nth (iterate simulation/tick w) 6000) [:entities 1 :skills :mining]))
        gran  (storyteller/change w (by {:storyteller :grandmother}))]
    (is (< (:xp (level w)) 100.0))
    (is (= 100.0 (:xp (level gran))))
    (is (< (:xp (level (storyteller/change gran (by {:storyteller :drunk})))) 100.0))
    (is (< (:xp (level (storyteller/change gran (by {:storyteller :grandmother :house {:skills :fade}})))) 100.0) "the player has the last word")))

(deftest the-choice-is-kept-for-the-next-game
  (let [file   (java.io.File/createTempFile "sim-settings" ".edn")
        choice (by {:storyteller :drunk :difficulty :mild})
        was    @world/world]
    (try
      (binding [settings/*path* (str file)]
        (reset! world/world (colony 3))
        (command/change-terms! choice)
        (is (= choice (terms/choice @world/world)))
        (settings/load!)
        (is (= choice (settings/chosen-of :terms)))
        (is (= choice (terms/choice (terms/played-by (colony 9) (settings/chosen-of :terms)))))
        (spit file "{:size 100 :terms {:storyteller :somebody-from-a-mod}}")
        (settings/load!)
        (is (= (terms/usual) (terms/choice (terms/played-by (colony 9) (settings/chosen-of :terms))))
            "what there is no more counts as not chosen"))
      (finally (reset! world/world was)
               (.delete file)
               (settings/load!)))))
