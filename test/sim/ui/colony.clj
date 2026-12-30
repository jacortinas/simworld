(ns sim.ui.colony
  "Worlds with a lot to show, for the tests of panes, and a way to look at a pane and click on it
   without a window."
  (:require
   [clojure.string   :as str]
   [research.research :as research]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.health       :as health]
   [sim.letters      :as letters]
   [sim.record       :as record]
   [sim.screens.main-menu]
   [sim.screens.pause-menu]
   [sim.screens.worldgen]
   [sim.storyteller  :as storyteller]
   [sim.systems]
   [sim.ui-state     :as ui]
   [sim.ui.scene     :as scene]
   [sim.ui.systems]
   [sim.world        :as world]
   [sim.zone         :as zone]))

(defn quiet "A small world with nobody in it." []
  (world/initial-world {:width 40 :height 40}))

(defn person
  "`w` with one more colonist at `cell`, changed by `f`."
  ([w nm cell] (person w nm cell identity))
  ([w nm cell f]
   (entity/add-entity w (f (assoc (entity/make-pawn nm cell)
                                  :gender :female :age 27 :traits [:slothful] :mood 0.5
                                  :skills (into {} (map-indexed (fn [i id] [id {:level (rem (* 7 i) 21) :xp 0 :passion (get [nil :minor :major] (rem i 3))}]))
                                                (defs/ids :skill)))))))

(def ^:private names
  ["Mira Okonkwo" "Bartholomew Featherstonehaugh" "Jo" "Ann-Sophie de la Croix" "Hassan Greaves" "Wilhelmina Wolkenstein"
   "Ivo" "Quinn Ferro" "Leon Sato" "Juno Okafor" "Pawn-11" "Maximiliane Winterbottom" "Tariq" "Zoe" "Ulf" "Edda"])

(defn busy
  "Everything at once: `n` colonists, some hurt, hungry or about to break, strangers, sites, fields,
   letters, goods by the thousand and how they changed."
  ([] (busy 9))
  ([n]
   (let [day   30000
         w     (reduce (fn [w i] (person w (nth names (rem i (count names))) [(+ 2 (rem i 30)) (+ 3 (quot i 30))])) (quiet) (range n))
         ids   (mapv :id (entity/colonists w))
         on    (fn [w i f] (if-let [id (get ids i)] (entity/update-entity w id f) w))
         w     (-> w
                   (on 0 #(assoc % :needs {:food 0.0 :rest 0.05} :malnutrition 0.5 :mood 0.03))
                   (on 1 #(assoc % :mood 0.1 :mental-state {:id :sad-wander :age 10}))
                   (on 2 #(assoc % :blood 0.3 :health [{:def :missing :part :left-leg}]))
                   (on 5 #(assoc % :drafted {:since 0} :job {:type :stand :state :pending :idle? true :since 0}))
                   (on 4 #(assoc % :conditions {:hypothermia 0.4 :heatstroke 0.1}))
                   (entity/add-entity (assoc (entity/make-built :campfire [38 38]) :burns-until (* 3 day))))
         w     (if-let [id (get ids 3)] (health/apply-damage w id {:kind :cut :amount 15.0} 11) w)
         w     (reduce (fn [w [i [def-id cnt]]] (entity/add-entity w (entity/make-item def-id [(+ 1 i) 20] cnt)))
                       w (map-indexed vector [[:wood 75] [:stone 75] [:food 10] [:berries 60]]))
         w     (reduce (fn [w i] (entity/add-entity w (entity/make-item :wood [(rem i 40) (+ 30 (quot i 40))] 75))) w (range 200))
         w     (reduce (fn [w [def-id at]] (entity/add-entity w (entity/make-blueprint def-id at)))
                       w [[:wood-wall [10 10]] [:wood-wall [11 10]] [:door [12 10]] [:campfire [14 14]]])
         w     (-> (reduce research/finish w [:planting :carpentry]) (research/choose :stonework)
                   (assoc-in [:research :points :stonework] 2000.0)
                   (assoc-in [:research :ideas :stonework] {:by "Wilhelmina Wolkenstein" :pawn 1}))
         [w _] (zone/paint w :growing [20 20] [27 25] :props {:crop :strawberry-plant})
         w     (entity/add-entity w (entity/make-flora :strawberry-plant [20 20] 0.4))
         w     (zone/add-stockpile w [30 20] [34 24])
         w     (entity/add-entity w (assoc (entity/make-pawn "Caspian Thistlethwaite" [30 10]) :faction :kilners :mind :traveler))
         w     (storyteller/ask-to-join w (assoc (entity/make-pawn "Ottilie Vandermeer" [0 0]) :gender :female :traits [:kind] :skills {:mining {:level 9}})
                                        {:def :wanderer-joins})
         w     (reduce (fn [w s] (letters/post w {:def :colonist-died :subject s :targets [(first ids)] :params {:name s}})) w
                       ["Ada" "Bartholomew Featherstonehaugh" "Cy" "Dora"])
         w     (reduce (fn [w [i f]] (record/noted (assoc w :clock (* i 7000)) (merge {:who (ids 0)} f))) w
                       (map-indexed vector (concat [{:kind :founded} {:kind :opened :thing :old-crate}
                                                    {:kind :tended :to (peek ids)} {:kind :learned :node :planting}
                                                    {:kind :found :what "a house about to fall in"}]
                                                   (repeat 3 {:kind :tended :who (peek ids) :to (ids 0)}))))
         ;; one who has died, with all that a letter can say of it and a life longer than there is room for
         w     (person w "Dora Winterbottom-Ashe" [31 31])
         dora  (:id (peek (vec (entity/colonists w))))
         w     (reduce (fn [w i] (record/noted w {:kind :tended :who dora :to (nth ids (rem i (count ids))) :because [(inc (long i))]})) w (range 24))
         [w f] (record/note w {:kind :death :who dora :of :hypothermia :degrees -28 :left n :near (zipmap ids (cycle [:down :asleep :awake]))
                               :liked ids :hated ids :fire {:count 1 :steps 120 :roofed? false} :because [1]})
         w     (-> (entity/remove-entity w dora)
                   (letters/post {:def :colonist-froze :subject "Dora Winterbottom-Ashe" :targets [[31 31]] :fact f}))]
     (assoc w :clock (* 3 day) :colony-name "Featherstonehaugh Hollow"
            :active-incidents [{:def :cold-snap :since 0 :until (* 9 day)}]
            :stock [{:at (* 2 day) :held {:wood 20 :stone 2000 :food 500}}]))))

(defn frame
  "A frame of `world` in `room`, `view` being what is not as at first."
  [room world view]
  {:screen :play :room room :tile-size 32 :world world :wall-ms 0
   :ui (merge @#'ui/at-first {:hover [5 5]} view)})

(defn pane
  "The pane `id` of `frame`, or nil."
  [frame id]
  (first (filter #(= id (:id %)) (scene/look frame))))

(defn all-parts "The parts of `pane`, those that are scrolled too." [pane]
  (mapcat #(tree-seq (fn [p] (= :scroll (:part p))) :parts %) (:parts pane)))

(defn words "All that can be read on `pane`, in one line." [pane]
  (str/join " " (keep :s (all-parts pane))))

(defn at
  "The part that takes a click on the words `s` of `pane`."
  [pane s]
  (let [parts (all-parts pane)
        [x y w h] (:rect (first (filter #(and (= :text (:part %)) (= s (:s %))) parts)))
        mx (+ x (/ w 2)) my (+ y (/ h 2))]
    (last (filter (fn [{[px py pw ph] :rect :keys [part]}]
                    (and (= :press part) (<= px mx (+ px pw)) (<= py my (+ py ph))))
                  parts))))

(defn click! "Click on the words `s` of `pane`." [pane s]
  ((:do (at pane s))))

(defn with-atoms
  "Call `f` with the atoms of the game free to use, and put them back."
  [f]
  (let [w @world/world u @ui/ui-state]
    (try (f) (finally (reset! world/world w) (reset! ui/ui-state u)))))
