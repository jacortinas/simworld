(ns groundwork.groundwork-test
  "Rock is worked smooth by people who decide for themselves, corners too, and the order for it
   says nothing of what nobody has seen, nor outlives what it was given for."
  (:require
   [clojure.test     :refer [deftest is testing]]
   [sim.calendar     :as calendar]
   [sim.command      :as command]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.farming      :as farming]
   [sim.flora        :as flora]
   [sim.gloom        :as gloom]
   [groundwork.groundwork   :as groundwork]
   [sim.inspect      :as inspect]
   [sim.movement     :as movement]
   [groundwork.layer :as layer]
   [sim.reservation  :as reservation]
   [sim.rest         :as rest]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.save         :as save]
   [sim.simulation   :as simulation]
   [sim.think        :as think]
   [sim.tile         :as tile]
   [sim.tools        :as tools]
   [sim.ui.systems]
   [sim.world        :as world]
   [sim.zone         :as zone]))

(def ^:private terrains {\# :stone, \. :rough-stone, \, :grass, \~ :water})

(defn- drawn
  "A quiet world that looks like `rows`: # is rock and . a floor dug into it, both under an overhead
   mountain, and everything else lies open. The middle of the map has to be open, for from there it is seen."
  [& rows]
  (let [w (count (first rows)) h (count rows)
        base (world/initial-world {:width w :height h :seed 3})]
    (reduce (fn [world [x y c]]
              (cond-> (update world :grid tile/set-tile x y (terrains c))
                (#{\# \.} c) (update :roof-grid roof/set-roof x y :thick)))
            (assoc base :storyteller {:def :nobody})
            (for [y (range h) x (range w)] [x y (nth (nth rows y) x)]))))

(defn- lit
  "`world` with all of it seen that can be."
  [world]
  (assoc-in world [:gloom :seen] (set (range (count (:tiles (:grid world)))))))

(def ^:private a-room
  (lit (drawn "#########"
              "#########"
              "##.....##"
              "##.....##"
              "##.....##"
              "##.....##"
              "#########"
              "#########"
              "#########")))

(defn- everywhere [{{:keys [width height]} :grid}] (for [y (range height) x (range width)] [x y]))
(defn- terrain [w [x y]] (tile/tile-at (:grid w) x y))
(defn- marks [w] (get-in w [:groundwork :orders]))

(defn- mason [at] (assoc (entity/make-pawn "Ana" at)
                         :needs {:food 1.0 :rest 1.0 :recreation 1.0}
                         :skills {:construction {:level 8 :xp 0}}))

(defn- done-already
  "`w` with the work on every marked cell all but finished."
  [w]
  (reduce (fn [w [cell [id made]]]
            (assoc-in w [:groundwork :done [id cell]] (- (:lay-work (defs/terrain made)) 2)))
          w (groundwork/open-orders w)))

(defn- run [w n] (nth (iterate simulation/tick w) n))

(defn- until [w pred cap]
  (loop [w w n 0]
    (if (or (pred w) (>= n cap)) w (recur (simulation/tick w) (inc n)))))

(deftest a-room-is-smooth-all-round
  (let [w0    (-> a-room (groundwork/mark :smooth (everywhere a-room)) (entity/add-entity (mason [4 3])))
        ring  (for [x (range 1 8) y (range 1 7) :when (or (#{1 7} x) (#{1 6} y))] [x y])
        inner (for [x (range 2 7) y (range 2 6)] [x y])]
    (is (= (set (concat ring inner)) (set (keys (marks w0)))) "the floor and the rock beside it, not what is behind that")
    (let [w (loop [w (done-already w0) n 0]
              (is (empty? (roof-support/unsupported-roof-cells w)) "the roof is held the whole time")
              (if (or (empty? (marks w)) (> n 3000)) w (recur (run w 20) (+ n 20))))]
      (is (every? #(= :smooth-rock (terrain w %)) ring) "corners too, which only a corner of the floor touches")
      (is (every? #(= :smooth-floor (terrain w %)) inner))
      (is (= :stone (terrain w [0 0])))
      (is (= {:orders {} :done {}} (:groundwork w)))
      (is (= (:roof-grid w0) (:roof-grid w))))))

(deftest a-corner-is-worked-on-from-the-floor-it-touches
  (let [w (-> a-room (groundwork/mark :smooth [[1 1]]) (entity/add-entity (mason [6 5])))
        job (think/deliberate w (first (entity/pawns w)))]
    (is (= [:groundwork [1 1] [2 2]] ((juxt :type :cell :stand) job)))))

(deftest each-works-where-they-can-get-to
  (let [w    (reduce (fn [w y] (entity/add-entity w (entity/make-built :wall [4 y])))
                     (lit (drawn "###########"
                                 "###########"
                                 "##.......##"
                                 "##.......##"
                                 "##.......##"
                                 "###########"
                                 "###########"))
                     [2 3 4])
        w    (groundwork/mark w :smooth [[2 2] [4 1]])
        cell (fn [w at] (let [w (entity/add-entity w (mason at))] (:cell (think/deliberate w (first (entity/pawns w))))))]
    (is (= [2 2] (cell w [2 3])))
    (is (= [4 1] (cell w [8 4])) "past what is out of reach")
    (is (= [4 1] (cell (groundwork/unmark w [[2 2]]) [3 2])) "rock over the end of a wall is worked on from either side")
    (is (nil? (cell (groundwork/unmark w [[4 1]]) [8 4])))))

(deftest how-long-it-takes
  (doseq [[cell work] [[[1 3] 3250] [[3 3] 1400]]]
    (let [w     (-> a-room (groundwork/mark :smooth [cell]) (entity/add-entity (mason [2 3])))
          w'    (until w #(empty? (marks %)) 6000)]
      (is (< (- (:clock w') 60) (/ work 0.8) (:clock w')) (str cell " by an ordinary builder in the dark"))
      (is (pos? (get-in (first (entity/pawns w')) [:skills :construction :xp])) "and it teaches"))))

(deftest smoothed-rock-is-still-rock-to-dig
  (let [[rock smooth] (map defs/terrain [:stone :smooth-rock])]
    (is (= (select-keys rock [:mine-work :yield :drop-chance :mine-floor])
           (select-keys smooth [:mine-work :yield :drop-chance :mine-floor]))))
  (let [w (-> a-room (update :grid tile/set-tile 1 3 :smooth-rock)
              (command/mark-mine [1 3] [1 3] true)
              (entity/add-entity (mason [4 3])))]
    (is (= :rough-stone (terrain (until w #(empty? (:mine-cells %)) 1500) [1 3])))))

(deftest a-smooth-floor-is-walked-at-full-speed
  (let [on (fn [t] (movement/step-cost (update a-room :grid tile/set-tile 3 3 t) (mason [2 3]) [2 3] [3 3]))]
    (is (< (on :smooth-floor) (on :rough-stone)))
    (is (not (:dirties? (defs/terrain :smooth-floor))))))

(deftest one-cell-one-builder
  (let [w (-> a-room (groundwork/mark :smooth [[1 2] [1 5]])
              (entity/add-entity (mason [2 3])) (entity/add-entity (mason [3 3])))
        w (run w 2)]
    (is (= #{[1 2] [1 5]} (set (keys (reservation/claims w)))) "each has one of their own")))

(deftest building-comes-first-and-mending-after
  (let [w (-> a-room (groundwork/mark :smooth [[1 2]]) (entity/add-entity (mason [2 3]))
              (entity/add-entity (assoc (entity/make-built :wood-wall [6 5]) :damage 50.0)))
        next-job (fn [w] (:type (think/deliberate w (first (entity/pawns w)))))]
    (is (= :groundwork (next-job w)))
    (is (= :deconstruct (next-job (entity/update-entity w (:id (first (entity/buildings w))) assoc :deconstruct? true))))))

(deftest rock-takes-a-mark-from-its-open-side-only
  (let [with-cave ["###########"
                   "###...#####"      ; a cave that nobody knows of, with one wall between
                   "###...#####"
                   "###########"
                   "##.......##"
                   "##.......##"
                   "##.......##"
                   "###########"
                   "###########"
                   "###########"
                   "###########"]
        marked  (fn [rows] (let [w (apply drawn rows)]
                             (marks (groundwork/mark (lit w) :smooth (everywhere w)))))]
    (is (not-any? (fn [[_ y]] (< y 3)) (keys (marked with-cave))))
    (is (= (marked with-cave) (marked (assoc with-cave 1 "###########" 2 "###########")))
        "the same marks as if there were no cave")))

(deftest nothing-is-marked-in-the-dark
  (testing "a tunnel goes on into the dark: neither its floor nor its walls can be told"
    (let [w  (drawn "###########"
                    "###########"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,"
                    ",,,,,,,,,,,")
          w  (reduce (fn [w y] (-> w (update :grid tile/set-tile 5 y :rough-stone)
                                   (update :roof-grid roof/set-roof 5 y :thick)))
                     w (range 2 9))
          w  (reduce (fn [w [x y]] (-> w (update :grid tile/set-tile x y :stone)
                                       (update :roof-grid roof/set-roof x y :thick)))
                     w (for [y (range 2 9) x (range 11) :when (not= 5 x)] [x y]))
          w  (reduce (fn [w x] (update w :grid tile/set-tile x 1 :stone)) w (range 11))
          hidden (filter #(gloom/hidden? w %) (map (fn [y] [5 y]) (range 2 9)))
          m  (marks (groundwork/mark w :smooth (everywhere w)))]
      (is (seq hidden) "there is a dark part")
      (is (seq m) "and one that is not")
      (is (not-any? (set hidden) (keys m)))
      (is (every? (fn [[x y]] (some #(not (gloom/hidden? w %)) (filter #(tile/passable? (terrain w %)) (cons [x y] (tile/neighbors-8 (:grid w) x y)))))
                  (keys m))))))

(deftest an-order-does-not-outlive-its-ground
  (let [w0    (-> a-room (groundwork/mark :smooth [[1 3] [3 3]]) (assoc-in [:groundwork :done [:smooth [1 3]]] 100.0))
        left  (fn [w] (let [w (run w 61)] [(set (keys (marks w))) (set (map second (keys (:done (:groundwork w)))))]))]
    (is (= [#{[1 3] [3 3]} #{[1 3]}] (left w0)) "for want of a builder nothing happens")
    (testing "dug out, or to be dug"
      (is (= [#{[3 3]} #{}] (left (update w0 :grid tile/set-tile 1 3 :smooth-rock))))
      (is (= #{[3 3]} (first (left (command/mark-mine w0 [1 3] [1 3] true))))))
    (testing "built on, but a bed does no harm"
      (is (= #{[1 3]} (first (left (entity/add-entity w0 (entity/make-blueprint :wall [3 3]))))))
      (is (= #{[1 3] [3 3]} (first (left (entity/add-entity w0 (entity/make-built :bed [3 3])))))))
    (testing "buried"
      (is (= #{[1 3]} (first (left (update w0 :grid tile/set-tile 3 3 :collapsed-rocks))))))
    (testing "whoever is at it does something else"
      (let [busy (-> w0 (groundwork/unmark [[3 3]]) (entity/add-entity (mason [2 3])) (run 30))]
        (is (= :groundwork (:type (:job (first (entity/pawns busy))))))
        (is (not= :groundwork (:type (:job (first (entity/pawns (run (groundwork/unmark busy [[1 3]]) 2)))))))))))

(deftest what-was-done-stays-done
  (let [w (-> a-room (groundwork/mark :smooth [[1 3]]) (entity/add-entity (mason [2 3])) (run 500))
        done (get-in w [:groundwork :done [:smooth [1 3]]])
        off  (run (groundwork/unmark w [[1 3]]) 200)
        on   (run (groundwork/mark off :smooth [[1 3]]) 500)]
    (is (< 350 done 500))
    (is (= done (get-in off [:groundwork :done [:smooth [1 3]]])))
    (is (< (+ done 100) (get-in on [:groundwork :done [:smooth [1 3]]])))))

(deftest saved-in-the-middle-of-it
  (let [dir  (str (System/getProperty "java.io.tmpdir") "/sim-groundwork-" (System/nanoTime))
        slot "groundwork-test"
        w    (-> a-room (groundwork/mark :smooth (everywhere a-room)) (entity/add-entity (mason [4 3])) (run 700))
        same #(dissoc % :log)]
    (binding [save/*save-dir* dir]
      (try
        (save/save! w slot)
        (is (= (same (run w 3000)) (same (run (save/load! slot) 3000))))
        (save/save! (dissoc w :groundwork) slot)
        (is (= {:orders {} :done {}} (:groundwork (save/load! slot))) "and a colony from before there was any of it")
        (finally (.delete (java.io.File. (save/path slot))) (.delete (java.io.File. dir)))))))

(deftest the-note-says-what-is-to-be-done
  (let [w     (groundwork/mark a-room :smooth [[1 3] [3 3]])
        said  (fn [w cell] (filter #(re-find #"(?i)smooth" %) (inspect/describe-tile w cell)))
        begun (assoc-in w [:groundwork :done [:smooth [3 3]]] 350.0)]
    (is (= ["  Marked: smooth"] (said w [1 3])))
    (is (= ["  Marked: smooth, 25% done"] (said begun [3 3])))
    (is (= ["  Smooth, 25% done"] (said (groundwork/unmark begun [[3 3]]) [3 3])))
    (is (= [] (said begun [5 3])))
    (is (= "Smooth floor 100%" (first (inspect/describe-tile (update w :grid tile/set-tile 3 3 :smooth-floor) [3 3]))))))

(deftest every-kind-has-its-tool-and-its-mark
  (doseq [id (defs/ids :groundwork) :let [{:keys [in label about on-commit]} (tools/tool id)]]
    (is (= [(:in (groundwork/kind id)) (:label (groundwork/kind id))] [in label]))
    (is (string? about))
    (is (fn? on-commit)))
  (let [before @world/world]
    (try
      (reset! world/world a-room)
      (let [{:keys [on-commit]} (tools/tool :smooth)]
        (on-commit [0 0] [8 3] false)
        (is (= 21 (count (marks @world/world))) "five of rock at the top, two at the sides of three rows, and the floor")
        (is (= [[[0.62 0.80 0.95] 21]] (map (fn [[color cells]] [color (count cells)]) (layer/marked @world/world [0 0 8 8]))))
        (is (= [[1 2] [1 3]] (second (first (layer/marked @world/world [0 2 1 8])))) "of those only what is in sight")
        (on-commit [0 0] [8 8] true)
        (is (empty? (marks @world/world))))
      (finally (reset! world/world before)))))

(deftest waking-in-a-smooth-room
  (let [smoothed (fn [w] (reduce (fn [w [[x y] [_ made]]] (update w :grid tile/set-tile x y made))
                                 w (groundwork/open-orders (groundwork/mark w :smooth (everywhere w)))))
        shut  (reduce (fn [w c] (entity/add-entity w c)) a-room [(entity/make-built :bed [3 3])])
        slept (fn [w]
                (let [w  (-> w (assoc :clock (calendar/tick-of 1 22))
                             (entity/add-entity (assoc-in (mason [3 3]) [:needs :rest] 0.1)))
                      w' (until w #(let [p (first (entity/pawns %))] (and (> (:clock %) (+ (:clock w) 2000)) (not (rest/asleep? p)))) 15000)]
                  (set (map :def (:thoughts (first (entity/pawns w')))))))
        fine  (smoothed shut)]
    (is (contains? (slept fine) :woke-in-smooth-room))
    (is (= 0.03 (:mood-offset (defs/thought :woke-in-smooth-room))))
    (testing "one rough cell and it is a room like any other"
      (is (not (contains? (slept (update fine :grid tile/set-tile 1 1 :stone)) :woke-in-smooth-room)))
      (is (not (contains? (slept (update fine :grid tile/set-tile 5 5 :rough-stone)) :woke-in-smooth-room)))
      (is (not (contains? (slept shut) :woke-in-smooth-room))))
    (testing "nor does it take a mountain for a room without any smooth wall"
      (is (not (groundwork/finished? (world/initial-world {}) :smooth [5 5]))))))

;; --- the fungal floor -------------------------------------------------------

(defn- roofed [w cells] (reduce (fn [w [x y]] (update w :roof-grid roof/set-roof x y :thin)) w cells))

(def ^:private a-hut
  "Grass with a room of wooden walls and a door on it, under a thin roof."
  (let [walls (for [x (range 2 8) y (range 2 7) :when (and (or (#{2 7} x) (#{2 6} y)) (not= [4 6] [x y]))] [x y])
        w     (apply drawn (repeat 10 ",,,,,,,,,,"))]
    (-> (reduce (fn [w at] (entity/add-entity w (entity/make-built :wood-wall at))) w walls)
        (entity/add-entity (entity/make-built :door [4 6]))
        (roofed (for [x (range 2 8) y (range 2 7)] [x y])))))

(deftest a-fungal-floor-is-laid-under-any-roof
  (testing "in a hut, and nowhere without a roof, nor under a wall"
    (let [w (-> a-hut (groundwork/mark :fungal-floor (everywhere a-hut)) done-already (entity/add-entity (mason [4 4])))]
      (is (= (set (conj (for [x (range 3 7) y (range 3 6)] [x y]) [4 6])) (set (keys (marks w)))))
      (let [w (until w #(empty? (marks %)) 3000)]
        (is (= #{:fungal-floor} (set (for [x (range 3 7) y (range 3 6)] (terrain w [x y])))))
        (is (not (gloom/underground? w 4 4)) "a hut is no cave for it"))))
  (testing "in a mountain, on rough floor and on smooth, where it stays as dark as it was"
    (let [w  (-> a-room (update :grid tile/set-tile 3 3 :smooth-floor))
          w  (-> w (groundwork/mark :fungal-floor (everywhere w)) done-already (entity/add-entity (mason [4 4])))
          w' (until w #(empty? (marks %)) 6000)]
      (is (= 20 (count (marks w))) "the floor, and none of the rock")
      (is (= {:deep-fungal-floor 20} (dissoc (frequencies (:tiles (:grid w'))) :stone)))
      (is (gloom/underground? (roofed w' [[4 4]]) 4 4) "under a thin roof too")
      (is (empty? (marks (groundwork/mark w' :fungal-floor (everywhere w')))) "and it is not laid twice")))
  (testing "a cell takes 500 ticks of work"
    (is (= [500 500] (map #(:lay-work (defs/terrain %)) [:fungal-floor :deep-fungal-floor])))))

(deftest a-floor-that-lost-its-roof-is-not-waited-for
  (let [w    (groundwork/mark a-hut :fungal-floor [[4 4] [5 4]])
        open (update w :roof-grid roof/set-roof 4 4 nil)]
    (is (= [[5 4]] (keys (groundwork/open-orders open))))
    (is (= {[5 4] :fungal-floor} (marks (run open 120))))))

(deftest nothing-that-wants-soil-takes-a-fungal-floor
  (let [field (reduce (fn [w [x y]] (update w :grid tile/set-tile x y (if (< x 5) :fungal-floor :grass)))
                      (drawn ",,,,,,,,,," ",,,,,,,,,," ",,,,,,,,,,") (everywhere (drawn ",,,,,,,,,," ",,,,,,,,,," ",,,,,,,,,,")))]
    (doseq [floor [:fungal-floor :deep-fungal-floor]]
      (is (zero? (flora/soil floor)) "no wild plant comes up")
      (doseq [crop (farming/crops) :when (not (:bed (defs/thing crop)))]
        (is (< (tile/fertility floor) (:fertility-min (defs/thing crop))) (str crop))))
    (is (= #{5 6 7 8 9} (set (map first (:cells (first (:zones (first (zone/paint field :growing [0 0] [9 2] :props {:crop :rice-plant})))))))))))

(deftest a-floor-is-content
  (testing "a kind of groundwork that nobody has heard of: planks, laid under a roof on anything one can walk on"
    (let [floor {:groundwork {:planks {:label "Planks" :doing "Laying planks" :about "Wood." :in :orders :order 1
                                       :icon :icon/mine :color [0.8 0.6 0.4]
                                       :needs-roof? true :makes-any :planks}}
                 :terrain    {:planks {:passable? true :path-cost 0 :lay-work 50}}}
          file  (java.io.File/createTempFile "planks" ".edn")]
      (spit file (pr-str floor))
      (try
        (with-redefs [clojure.java.io/resource (let [f clojure.java.io/resource]
                                                 (fn [p & more] (if (= p "planks") (.toURL (.toURI file)) (apply f p more))))]
          (defs/add-content! "planks")
          (is (= "Planks" (:label (tools/tool :planks))) "and it has a button at once")
          (is (contains? (set (map :id (tools/tools))) :planks))
          (let [w (-> (drawn "#......" "......." "......." ",,,,,,," "~~~~~~~" ",,,,,,," ",,,,,,,") lit)
                w (reduce (fn [w x] (update w :roof-grid roof/set-roof x 3 :thin)) w (range 3))
                w (-> (groundwork/mark w :planks (everywhere w)) (entity/add-entity (mason [3 3])))]
            (is (= (set (concat (for [x (range 7) y (range 3) :when (not= [0 0] [x y])] [x y]) [[0 3] [1 3] [2 3]])) (set (keys (marks w)))))
            (is (= {:planks 23} (select-keys (frequencies (:tiles (:grid (until w #(empty? (marks %)) 6000)))) [:planks])))))
        (finally (defs/remove-content! "planks") (.delete file))))))
