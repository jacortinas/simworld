(ns sim.ui.play-panes-test
  "What the panes of the play screen say and what a click on them does, each in a line or two; that
   everything lies where it should is sim.ui.panes-test."
  (:require
   [clojure.string       :as str]
   [clojure.test         :refer [deftest is testing]]
   [sim.clock            :as clock]
   [sim.entity           :as entity]
   [sim.health           :as health]
   [sim.letters          :as letters]
   [sim.research         :as research]
   [sim.think            :as think]
   [sim.ui-state         :as ui]
   [sim.ui.bottom-bar    :as bottom-bar]
   [sim.ui.colonist-bar  :as colonist-bar]
   [sim.ui.colony        :as colony]
   [sim.ui.crash-notice  :as crash-notice]
   [sim.ui.letter-pane   :as letter-pane]
   [sim.ui.research-pane :as research-pane]
   [sim.ui.size          :as size]
   [sim.ui.size-pane     :as size-pane]
   [sim.world            :as world]))

(defn- pane [w view id] (colony/pane (colony/frame [1280 800] w view) id))
(defn- playing
  "Call (f) with `w` as the world, and nothing touched yet."
  [w f]
  (colony/with-atoms #(do (reset! world/world w) (reset! ui/ui-state @#'ui/at-first) (f))))

;; --- the bar ---------------------------------------------------------------------

(deftest the-weather-is-what-hangs-over-everybody
  (let [at (fn [clock & incidents] (bottom-bar/conditions {:clock clock :active-incidents incidents}))]
    (is (= "Clear" (at 0)))
    (is (= "Cold snap" (at 500 {:def :cold-snap :until 999})))
    (is (= "Clear" (at 1500 {:def :cold-snap :until 999})) "it is over, though still in the list")
    (is (= "Clear" (at 10 {:def :made-up-disaster :until 999})) "nobody knows what that is")
    (is (= "Heavy snow, Cold snap" (bottom-bar/conditions {:clock 500 :active-incidents [{:def :cold-snap :until 999}]
                                                           :weather {:kind :heavy-snow :last :heavy-snow}})))))

(deftest the-weather-can-be-asked-what-it-does
  (playing (assoc (colony/quiet) :weather {:kind :rain :last :rain :since 0 :lasts 99999})
           (fn []
             (let [tips (map #((:tip %)) (filter (comp fn? :tip) (:parts (pane @world/world {} :bar))))]
               (is (some #(= "Rain" (:title %)) tips))
               (is (some #(re-find #"soaked" (pr-str (:lines %))) tips))))))

(deftest the-speed-of-the-world-is-counted-once-a-second
  (let [first-look (bottom-bar/sample-rate nil 1000 0)]
    (is (= {:ms 1000 :tick 0 :rate nil} first-look))
    (is (= first-look (bottom-bar/sample-rate first-look 1500 15)))
    (is (= 30.0 (:rate (bottom-bar/sample-rate first-look 2000 30))))
    (is (= 0.0 (:rate (bottom-bar/sample-rate first-look 2000 0))) "while it is paused")
    (is (nil? (:rate (bottom-bar/sample-rate {:ms 1000 :tick 8000 :rate 90.0} 1500 0))) "another world")))

(deftest a-button-opens-its-pane-and-shuts-it
  (playing (colony/quiet)
           (fn []
             (colony/click! (pane @world/world {} :bar) "People")
             (is (= :people (ui/open-pane)))
             (colony/click! (pane @world/world {:open :people} :bar) "People")
             (is (nil? (ui/open-pane))))))

(deftest choosing-a-speed-lets-time-go-on
  (let [before [(clock/paused?*) (clock/speed*)]]
    (try
      (clock/pause!)
      (colony/click! (pane (colony/quiet) {} :bar) "5")
      (is (= [false 5.0] [(clock/paused?*) (clock/speed*)]))
      (finally (if (first before) (clock/pause!) (clock/resume!)) (clock/set-speed! (second before))))))

(deftest what-lies-under-the-mouse-is-told-in-the-corner
  (let [w    (colony/busy)
        note (fn [room view] (playing w (fn [] (ui/set-hover! [3 3]) (colony/pane (colony/frame room w view) :note))))
        x    (fn [room view] (first (:rect (note room view))))]
    (is (str/includes? (colony/words (note [1280 800] {})) "Grass"))
    (is (= [8 8] [(x [1280 800] {}) (x [1280 800] {:open :work})]))
    (is (:through? (note [1280 800] {})) "and takes no click")
    (is (< 8 (x [960 400] {:open :work})) "beside the stock where that is in the way")))

;; --- the people at the top ----------------------------------------------------------

(deftest chips-stand-in-the-middle-and-go-on-below
  (let [places #(colonist-bar/places [1280 800] %)
        middle (fn [ps] (/ (+ (apply min (map first ps)) (apply max (map first ps)) 92) 2))]
    (is (> 6 (abs (- 624 (middle (places 3))))) "between the stock and the map")
    (is (= 1 (count (distinct (map second (places 5))))))
    (is (< 1 (count (distinct (map second (places 20))))))
    (is (> 300 (count (places 300))) "no more than fit")
    (is (every? #(< (second %) 266) (places 300)) "in the upper third")))

(deftest a-double-click-needs-the-same-chip-soon-enough
  (let [was {:id 7 :ms 1000}]
    (is (colonist-bar/double-click? was 7 1200))
    (is (not (colonist-bar/double-click? nil 7 1200)))
    (is (not (colonist-bar/double-click? was 8 1200)))
    (is (not (colonist-bar/double-click? was 7 1500)))
    (is (not (colonist-bar/double-click? was 7 900)) "the clock of the computer was set back")))

(deftest a-double-click-goes-to-the-colonist
  (let [w  (colony/person (colony/quiet) "Mira" [5 4])
        id (:id (first (entity/colonists w)))]
    (playing w
             (fn []
               (reset! @#'colonist-bar/last-click nil)
               (let [click #(colony/click! (pane w {} [:chip id]) "Mira") far {:x 0.0 :y 0.0 :zoom 6.0}]
                 (swap! ui/ui-state assoc :camera far)
                 (click)
                 (is (= [id far] [(ui/selected) (ui/camera)]) "one click only selects")
                 (click)
                 (is (= {:x (* 32 5.5) :y (* 32 35.5) :zoom ui/standard-zoom} (ui/camera))))))))

(deftest a-chip-has-the-color-of-the-worst-trouble-only
  (let [signs (fn [f] (let [w (colony/person (colony/quiet) "Mira" [5 4] f)]
                        (map (juxt :sign :color) (filter #(= :sign (:part %)) (colony/all-parts (pane w {} [:chip (:id (first (entity/colonists w)))]))))))]
    (is (= [] (signs #(assoc % :needs {:food 0.9 :rest 0.9} :job {:type :sleep}))))
    (is (= [[:bleeding :bad]] (signs #(assoc % :needs {:food 0.0 :rest 0.9} :mood 0.01
                                             :health [{:def :cut :part :torso :severity 30.0 :age 1}]))))))

;; --- a person, a zone, a node ------------------------------------------------------------

(deftest the-pane-of-a-colonist-goes-with-the-selection
  (let [w  (colony/busy 2)
        id (:id (first (entity/colonists w)))]
    (is (str/includes? (colony/words (pane w {:chosen [id]} :colonist)) "Mira"))
    (is (nil? (pane w {} :colonist)))
    (is (nil? (pane w {:chosen [id] :open :work} :colonist)) "there is one place for both")
    (playing w (fn []
                 (colony/click! (pane w {:chosen [id] :short? true} :colonist) "Health")
                 (is (= :health (ui/detail-tab)) "a tab makes the short one long again")))))

(deftest strangers-show-no-needs
  (let [w (colony/busy 1)
        them (:id (first (remove entity/ours? (entity/pawns w))))
        said (colony/words (pane w {:chosen [them]} :colonist))]
    (is (str/includes? said "Caspian"))
    (is (not (str/includes? said "Rest")))))

(deftest a-node-tells-what-to-expect
  (let [said (fn [w node] (colony/words (pane w {:open :research :node node} :research)))
        w    (colony/quiet)]
    (is (every? #(str/includes? (said w :stonework) %)
                ["Stonework" "Opens" "Stone wall" "Dig out 20 rock (0 so far): 30% less work" "0 of 12000" "no" "research bench" "Learn this"]))
    (is (= [:ready :done] [(research-pane/status w :stonework) (research-pane/status (research/finish w :stonework) :stonework)]))
    (is (str/includes? (said (research/finish w :stonework) :stonework) "We know this"))
    (testing "an idea in hand, and more points than it leaves to do"
      (let [s (said (-> w (assoc-in [:research :points :stonework] 9000.0) (assoc-in [:research :ideas :stonework] {:by "Mira" :pawn 1})) :stonework)]
        (is (str/includes? s "Mira had an idea: 30% less work."))
        (is (str/includes? s "8400 of 8400"))))
    (playing w (fn []
                 (colony/click! (pane w {:open :research :node :stonework} :research) "Learn this")
                 (is (= :stonework (research/current @world/world)))
                 (colony/click! (pane @world/world {:open :research :node :stonework} :research) "Stop")
                 (is (nil? (research/current @world/world)))))))

(deftest every-node-is-on-a-tab
  (is (= (set (research/nodes)) (set (mapcat :nodes (research-pane/tiers))))))

(deftest a-cell-of-the-work-table-gives-the-next-number
  (let [w (colony/person (colony/quiet) "Mira" [5 4])
        id (:id (first (entity/colonists w)))]
    (playing w
             (fn []
               (let [cell (first (filter :paint (colony/all-parts (pane w {:open :work} :work))))
                     wt   (:id (first (think/work-types)))
                     now  #(get (think/pawn-priorities (entity/entity @world/world id)) wt)
                     was  (now)]
                 ((:do cell))
                 (is (not= was (now))))))))

;; --- letters, sizes, the crash ------------------------------------------------------------

(deftest a-letter-has-the-buttons-that-make-sense
  (let [on   (fn [letter] (let [w (letters/post (colony/quiet) letter)
                                parts (:parts (pane w {:open-letter (:id (last (letters/letters w)))} :letter))]
                            (filter #{"Go there" "Let them join" "Turn them away" "Later" "Put away" "Close"} (map :s parts))))]
    (is (= ["Close" "Put away"] (on {:def :newcomer})))
    (is (= ["Close" "Put away" "Go there"] (on {:def :newcomer :at [3 3]})))
    (is (= ["Later" "Turn them away" "Let them join"] (on {:def :wanderer-joins :joiner {:name "Ulf"}})))))

(deftest a-letter-is-answered
  (let [w (colony/busy 2) l (first (filter :joiner (letters/letters w)))]
    (playing w (fn []
                 (is (:modal? (pane w {:open-letter (:id l)} :letter)))
                 (colony/click! (pane w {:open-letter (:id l)} :letter) "Let them join")
                 (is (some #(= "Ottilie Vandermeer" (:name %)) (entity/colonists @world/world)))
                 (is (nil? (pane @world/world {:open-letter (:id l)} :letter)) "and gone")))))

(deftest a-size-that-does-not-fit-cannot-be-chosen
  (let [page (size-pane/page [1280 800] [1280 800] :auto 100)]
    (is (:do (colony/at page "125%")))
    (is (nil? (:do (colony/at page "150%"))))
    (is (str/includes? (colony/words page) "125% is the most that fits this window."))))

(deftest the-question-says-how-long-there-is
  (is (str/includes? (colony/words (size-pane/question [960 600] 1)) "in 1 second."))
  (is (= ["Keep it" "Go back"] (filter #{"Keep it" "Go back"} (keep :s (colony/all-parts (size-pane/question [960 600] 9)))))))

(deftest the-crash-notice-says-what-happened-and-where-the-colony-is
  (let [said (fn [crash] (str/join " " (crash-notice/lines crash)))]
    (is (every? #(str/includes? (said {:tick 42 :error "boom" :file "saves/crash-42.npy"}) %) ["42" "boom" "saves/crash-42.npy"]))
    (is (str/includes? (said {:tick 42 :error "boom" :file nil}) "could not be saved"))
    (is (str/includes? (said {:tick 42 :error "boom" :who {:what :tick/rare :id :orchard :owner 'mod.orchard}}) "It was in orchard, a part of mod.orchard."))
    (is (< (count (said {:tick 1 :error (apply str (repeat 5000 "x")) :file nil})) 400) "an endless message is cut")))
