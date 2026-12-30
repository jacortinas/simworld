(ns sim.ui.panes-test
  "Every pane, in every state worth looking at, in windows of many sizes and at every size of the
   interface: nothing may leave the window, cover anything else, be cut short or lie between two
   pixels. sim.ui.measure does the looking."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing]]
   [sim.actions        :as actions]
   [sim.entity         :as entity]
   [sim.letters        :as letters]
   [sim.plug           :as plug]
   [sim.research       :as research]
   [sim.ui.colony      :as colony]
   [sim.ui.crash-notice :as crash-notice]
   [sim.ui.mods-notice  :as mods-notice]
   [sim.ui.kit         :as kit]
   [sim.ui.measure     :as measure]
   [sim.ui.scene       :as scene]
   [sim.ui.side-list   :as side-list]
   [sim.ui.size-pane   :as size-pane]
   [sim.terms          :as terms]
   [sim.ui.terms-pane  :as terms-pane]
   [sim.screens.worldgen :as making]
   [sim.zone           :as zone]))

(def ^:private world (delay (colony/busy)))

(defn- zone-of [w kind] (:id (first (zone/zones w kind))))

(defn- views
  "[what view] for everything that can be open."
  [w]
  (let [ids (map :id (entity/pawns w))]
    (concat
     [["nothing" {}]
      ["all folded" {:folded #{:needs :under-way :news :advice}}]
      ["a letter" {:open-letter (:id (last (letters/letters w)))}]
      ["a question" {:open-letter (:id (first (filter :joiner (letters/letters w))))}]
      ["a field" {:selected-zone (zone-of w :growing)}]
      ["a stockpile" {:selected-zone (zone-of w :stockpile)}]]
     (for [tab [:structure :furniture :zone :orders]] [tab {:open :build :build-tab tab :last-used [:build/wood-wall :build/door :mine]}])
     (for [[tool tab] [[:build/wall :structure] [:build/wood-wall :structure] [:build/bed :furniture] [:zone-growing :zone] [:mine :orders]]]
       [tool {:open :build :build-tab tab :mode tool}])
     (for [tab [:everyone :unwell :idle :travelers]] [tab {:open :people :people {:tab tab :sort :mood}}])
     [[:work {:open :work}]]
     (for [n (research/nodes)] [n {:open :research :node n}])
     (for [id (cons (last ids) (take 4 ids)), tab [:skills :mood :health :life :social :gear]]
       [[id tab] {:chosen [id] :detail-tab tab}])
     [["short" {:chosen [(first ids)] :short? true}]
      ["three people" {:chosen (vec (take 3 ids))}]
      ["all people" {:chosen (mapv :id (entity/colonists w))}]
      ["strangers" {:chosen (mapv :id (remove entity/ours? (entity/pawns w)))}]
      ["a tree" {:chosen [(:id (first (entity/trees w)))]}]
      ["one plan" {:chosen [(:id (first (entity/buildings w)))]}]
      ["buildings" {:chosen (mapv :id (entity/buildings w))}]
      ["more than one can choose" {:chosen (vec (take 200 (map :id (entity/items w)))) :left-out 7}]])))

(def ^:private may-cut?
  "Names may be too long for their place, and what somebody does for its line. All else has to
   fit."
  #(or (some (fn [nm] (str/starts-with? nm (subs % 0 (dec (count %)))))
             (mapcat (fn [p] [(:name p) (first (str/split (:name p) #" "))]) (entity/pawns @world)))
       (str/starts-with? % "Bartholomew") (str/starts-with? % "Featherst")))

(deftest nothing-is-where-it-should-not-be
  (doseq [[room percent] measure/rooms]
    (is (= []
           (measure/at-real-pixels
            percent
            (fn []
              (into [] (comp (mapcat (fn [[what view]]
                                       (map #(str what ": " %)
                                            (measure/faults room (scene/look (colony/frame room @world view)) {:may-cut? may-cut?}))))
                             (take 5))
                    (views @world)))))
        (str room " at " percent "%"))))

(deftest a-fault-would-be-found
  (testing "the same look, with one part moved out of its pane and one put on another"
    (let [room  [960 600]
          panes (scene/look (colony/frame room @world {:open :build}))
          moved (fn [id f] (mapv #(if (= id (:id %)) (f %) %) panes))]
      (is (seq (measure/faults room (moved :bar #(update % :parts conj (kit/sign [2000 0 16 16] :ok :ink))))))
      (is (seq (measure/faults room (moved :minimap #(update-in % [:rect 0] - 400))))))))

(deftest the-other-screens-fit-too
  (doseq [[[rw rh :as room] _] measure/rooms
          :let [frame {:room room :world @world :tile-size 32 :wall-ms 0}]]
    (doseq [panes [(scene/look (assoc frame :screen :main-menu :ui {}))
                   (scene/look (assoc frame :screen :pause-menu :ui {}))
                   (scene/look (assoc frame :screen :main-menu :ui {:menu-page :terms :terms (terms/usual)}))
                   (scene/look (assoc frame :screen :main-menu :ui {:menu-page :saves}))
                   (scene/look (assoc frame :screen :main-menu :ui {:menu-page :mods}))
                   [(terms-pane/page room (terms/usual) nil)]
                   [(terms-pane/page room (assoc (terms/usual) :storyteller :grandmother :difficulty :cruel) (terms/usual))]
                   [(terms-pane/page room {:storyteller :grandmother :difficulty :hard :house {:skills :fade}} (terms/usual))]
                   [(size-pane/page room [rw rh] :auto 100)]
                   [(size-pane/page room [4000 3000] 200 200)]
                   [(size-pane/question room 12)]
                   [(mods-notice/notice room [{:name "Kitchen" :why "there is no file defs/kitchen.edn"}])]
                   [(mods-notice/notice room (repeat 12 {:name "Kitchen" :why (str/join " " (repeat 60 "too bad"))}))]
                   [(mods-notice/question room [{:at [:thing :wall :holds-out] :wants [{:by "Kitchen" :does :set :with 400 :gives 600} {:by "Smithy" :does :set :with 500 :gives 500}]}] vector vector)]
                   [(mods-notice/question room [{:at [:research :planting :unlocks] :wants (for [i (range 7)] {:by (str "A mod with a long name " i) :does :set :with [:rice-plant :torch] :gives [:rice-plant :torch]})}
                                                {:at [:thing :torch] :wants [{:by "A" :does :remove} {:by "B" :does :change} {:by "C" :does :alone}]}] vector vector)]
                   [(making/panes room {:status :running :phase :terrain} 4)]
                   [(making/panes room {:status :failed :error (ex-info (str/join " " (repeat 200 "too bad")) {})} 1)]
                   [(crash-notice/panes room {:tick 123456 :error (apply str (repeat 40 "trouble ")) :file "saves/crash-123456.npy"
                                                              :who {:what :tick/normal :id :somebody-with-a-very-long-name :owner 'somebody.with.a-long.name}})]]]
      (is (seq panes))
      (is (= [] (measure/faults room panes {:may-cut? #(str/starts-with? % "trouble")})) (str room)))))

(deftest a-large-colony-keeps-its-people-in-the-window
  (let [w (colony/busy 300)]
    (doseq [room [[960 600] [1280 800] [1920 1080]]
            :let [panes (scene/look (colony/frame room w {}))]]
      (is (= [] (measure/faults room panes {:may-cut? (constantly true)})))
      (is (some? (colony/pane (colony/frame room w {}) [:chip :more])) "the rest is counted"))))

(deftest the-actions-go-up-when-there-are-many
  (try
    (doseq [i (range 9)]
      (plug/add! :action {:id [::more i] :sign :ok :label "Something" :for (constantly true) :do (fn [w _] w)}))
    (let [ids (mapv :id (entity/colonists @world))]
      (doseq [[room percent] measure/rooms, chosen [(subvec ids 0 1) (subvec ids 0 3) ids]
              :let [panes (scene/look (colony/frame room @world {:chosen chosen}))
                    rows  (filter #(and (vector? (:id %)) (= :actions (first (:id %)))) panes)]]
        (is (= [] (measure/at-real-pixels percent #(measure/faults room panes {:may-cut? may-cut?}))) (str room))
        (is (= (count (actions/row @world chosen)) (count (filter #(= :press (:part %)) (mapcat :parts rows)))))
        (is (apply > (map #(second (:rect %)) (cons {:rect [0 10000]} rows))) "each one over the last")))
    (finally (doseq [i (range 9)] (plug/remove! :action [::more i])))))

(deftest forty-are-as-easy-to-read-as-three
  (let [w (colony/busy 40)]
    (doseq [room [[960 600] [1280 800] [1920 1080]]
            :let [panes (scene/look (colony/frame room w {:chosen (mapv :id (entity/colonists w))}))]]
      (is (= [] (measure/faults room panes {:may-cut? (constantly true)}))))))

(deftest what-needs-the-player-comes-first
  (let [groups (fn [& ns] (map (fn [id n] {:id id :lines (range n)}) [:needs :under-way :news :advice] ns))
        shown  (fn [rows shut? & ns] (side-list/share-out (apply groups ns) shut? rows))]
    (is (= [3 4 5 2] (shown 18 #{} 3 4 5 2)) "all of it, where there is room")
    (is (= [3 4 5 0] (shown 16 #{} 3 4 5 2)) "the last group is folded first")
    (is (= [3 4 2 0] (shown 13 #{} 3 4 5 2)) "then the news are scrolled,")
    (is (= [3 0 0 0] (shown 7 #{} 3 4 5 2)) "and gone but for their head")
    (is (= [2 0 0 0] (shown 6 #{} 3 4 5 2)) "what needs the player is scrolled, never folded")
    (is (= [0 4 5 2] (shown 15 #{:needs} 3 4 5 2)) "but by the player")))

(defn- with
  "Call f while `entries`, [[point entry] ...], are plugged in."
  [entries f]
  (try (doseq [[point entry] entries] (plug/add! point entry))
       (f)
       (finally (doseq [[point {:keys [id]}] entries] (plug/remove! point id)))))

(defn- all-fit
  "Is nothing where it should not be in any of `views`, {what view}, of world `w`?"
  [w views]
  (doseq [[room percent] measure/rooms, [what view] views]
    (is (= [] (measure/at-real-pixels percent #(vec (take 5 (measure/faults room (scene/look (colony/frame room w view)) {:may-cut? may-cut?})))))
        (str what ", " room " at " percent "%"))))

(deftest needs-that-a-system-brings-have-room
  (let [id    (:id (first (entity/colonists @world)))
        views {"somebody" {:chosen [id]} "short" {:chosen [id] :short? true} "people" {:open :people :people {:tab :everyone :sort :mood}}}]
    (doseq [n [1 2 5]]
      (with (for [i (range n)] [:need-bar {:id [::need i] :label "Drink" :level (constantly 1.0) :tone (constantly :bad)}])
        (fn []
          (let [parts (fn [id view] (colony/all-parts (colony/pane (colony/frame [1280 800] @world view) id)))
                bars  (fn [id view] (count (filter #(= "Drink" (:s %)) (parts id (views view)))))]
            (all-fit @world views)
            (is (= (min n 2) (bars :colonist "somebody")) "five in all under a name")
            (is (= n (bars :people "people")) "and every one has a column")))))))

(deftest what-is-noted-under-the-stock-has-room
  (doseq [n [1 3 20]]
    (with (for [i (range n)] [:stock-note {:id [::note i] :note (constantly "All that we have is worth 1,123,400 silver")}])
      #(all-fit (assoc @world :clock n) {"nothing" {} "somebody" {:chosen [(:id (first (entity/colonists @world)))]}}))))

(deftest a-letter-with-many-answers-has-room-for-them
  (let [w      (letters/post @world {:def :newcomer :subject "Ulf" :about {::names ["Bartholomew" "Mira" "Oskar" "Featherstonehaugh" "Ana" "Bo" "Cy" "Dagny" "Edda"]}})
        view   {:open-letter (:id (last (letters/letters w)))}
        labels (fn [w view] (map :s (filter :s (:parts (colony/pane (colony/frame [960 600] w view) :letter)))))]
    (with [[:letter-answer {:id ::sit :answers (fn [_ l] (for [n (::names (:about l))] {:label (str "Send " n) :do letters/dismiss}))}]]
      (fn []
        (all-fit w {"nine" view})
        (is (= 9 (count (filter #(str/starts-with? % "Send ") (labels w view)))) "every one has a button")
        (is (some #{"Later"} (labels w view)))))))
