(ns sim.defs-test
  (:require
   [clojure.set  :as set]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs     :as defs]
   [sim.systems]))

;; Reload the bundled defs before AND after each test: before so the shared
;; global registry is full regardless of order; after so a test that swapped in
;; alternate sources (load-sources!) can't leave it partial for a sibling ns
;; whose entities construct via sim.entity/make-thing (which fails fast on a
;; missing def).
(use-fixtures :each (fn [t] (defs/load!) (t) (defs/load!)))

(deftest terrain-lookup-returns-entry
  (testing "a known terrain resolves to its def"
    (let [g (defs/terrain :grass)]
      (is (= 1 (:path-cost g)))
      (is (true? (:passable? g)))))
  (testing "impassable terrain reports passable? false"
    (is (false? (:passable? (defs/terrain :wall))))))

(deftest terrain-unknown-falls-back-to-grass
  (testing "an unmapped terrain key returns the grass entry (matches old terrain-info)"
    (is (= (defs/terrain :grass) (defs/terrain :no-such-terrain)))))

(deftest material-lookup-returns-entry
  (is (= 0.7 (:weight (defs/material :wood))))
  (is (= \s (:char (defs/material :stone)))))

(deftest needs-fall-slower-as-they-run-low
  (let [day (fn [k level] (* 240 (defs/need-decay k level)))   ; 240 rare ticks
        near (fn [a b] (< (abs (- a b)) 0.001))]
    (is (near 1.6 (day :food 1.0)))
    (is (near 0.8 (day :food 0.2)))
    (is (near 0.4 (day :food 0.1)))
    (is (near 0.95 (day :rest 0.28)) "a band ends below its bound"))
  (testing "an unknown need falls back to the default rate"
    (is (= 0.0125 (defs/need-decay :no-such-need 0.1)))))

(deftest shipped-defs-load-and-validate
  (testing "loading bundled EDN returns a registry with the four categories"
    (let [db (defs/load!)]
      (is (map? db))
      (is (contains? db :terrain))
      (is (contains? db :material))
      (is (contains? db :need))
      (is (contains? db :thing))
      (is (contains? db :graphic)))))

(deftest load-rejects-malformed-entry
  (testing "a terrain entry with a non-boolean :passable? throws a useful message"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)passable"
         (defs/load-sources! {:terrain [{:grass {:passable? "yes"}}]}))))
  (testing "a need entry with an out-of-range :decay throws"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)decay"
         (defs/load-sources! {:need [{:food {:decay 9.0}}]})))))

(deftest ids-returns-all-keys-in-a-category
  (testing "ids enumerates the def keys registered under a category"
    (is (set/subset? #{:grass :dirt :gravel :rough-stone :stone :collapsed-rocks :water :deep-water :wall
             :old-floor :vault-floor :vault-wall}
           (defs/ids :terrain)))
    (is (set/subset? #{:stone :wood :food :berries :rice :potatoes :corn :corpse} (defs/ids :material))))
  (testing "an unknown category is the empty set"
    (is (= #{} (defs/ids :no-such-category)))))

(deftest load-sources-merges-later-wins
  (testing "a later source overrides an earlier one for the same key (the mod seam)"
    (defs/load-sources! {:material [{:wood {:weight 0.7}}
                                    {:wood {:weight 9.9}}]})
    (is (= 9.9 (:weight (defs/material :wood))))))

(deftest every-terrain-has-a-valid-color
  (testing "each terrain def carries a [r g b] base color of 3 doubles in [0,1]"
    (doseq [k (defs/ids :terrain)]
      (let [c (:color (defs/terrain k))]
        (is (vector? c) (str k " :color should be a vector"))
        (is (= 3 (count c)) (str k " :color should have 3 components"))
        (is (every? #(<= 0.0 (double %) 1.0) c) (str k " :color components in [0,1]"))))))

(deftest terrain-color-returns-base-and-fallback
  (testing "terrain-color returns the def's color"
    (is (= (:color (defs/terrain :grass)) (defs/terrain-color :grass))))
  (testing "an unknown terrain falls back to grass's color (terrain falls back to grass)"
    (is (= (defs/terrain-color :grass) (defs/terrain-color :no-such-terrain)))))

(deftest load-rejects-a-negative-path-cost
  (testing "ground can only slow a walker down: a step that cost less than none would break
            the route planner"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)path-cost"
         (defs/load-sources! {:terrain [{:road {:path-cost -1 :passable? true}}]})))))

(deftest load-rejects-out-of-range-color
  (testing "a terrain :color component above 1.0 fails validation"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)color"
         (defs/load-sources! {:terrain [{:grass {:passable? true
                                                 :color [2.0 0.0 0.0]}}]})))))

(deftest thing-lookup-returns-construction-template
  (testing "a known thing-def resolves to its template"
    (let [c (defs/thing :colonist)]
      (is (= :pawn (:kind c)))
      (is (= :never (:ticker-type c)))
      (is (= 6.5217 (:move-ticks c)))
      (is (= {:food 1.0 :rest 1.0 :recreation 1.0} (:needs c)))))
  (testing "an item thing-def references its material orthogonally"
    (is (= :item (:kind (defs/thing :wood))))
    (is (= :wood (:material (defs/thing :wood)))))
  (testing "an unknown thing-def is nil (callers fail-fast at construction)"
    (is (nil? (defs/thing :no-such-thing)))))

(deftest wall-thing-def-is-a-building-blocker
  (defs/load!)
  (let [w (defs/thing :wall)]
    (is (= :building (:kind w)) "wall is a building-kind thing-def")
    (is (true? (:blocks-path? w)) "wall blocks pathing")
    (is (= :stone (:material w)))
    (is (= :wall (:graphic w)))))

(deftest thing-defs-load-and-validate
  (testing "the bundled registry includes the :thing category"
    (is (contains? (defs/load!) :thing)))
  (testing "ids enumerates every thing type of the core; systems bring more"
    (is (set/subset? #{:colonist :tree :sunflower :berry-bush :rice-plant :potato-plant :corn-plant :strawberry-plant
             :rice :potatoes :corn :wood :food :berries :stone :wall :door :wood-wall
             :corpse :campfire :research-bench :bed
             :old-wall :old-crate :casket :gravestone}
           (defs/ids :thing)))))

(deftest load-rejects-malformed-thing-entry
  (testing "an unknown :ticker-type throws (the band set is closed)"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)ticker"
         (defs/load-sources! {:thing [{:colonist {:kind :pawn :ticker-type :sometimes}}]}))))
  (testing "a missing required :kind throws"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"(?i)kind"
         (defs/load-sources! {:thing [{:bad {:ticker-type :never}}]})))))

(deftest graphic-lookup-returns-entry
  (is (= "graphics/tree.png" (:image (defs/graphic :tree))))
  (is (= :time (:pick (defs/graphic :campfire))))
  (testing "an unknown graphic is nil (the render path degrades, never throws)"
    (is (nil? (defs/graphic :no-such-graphic)))))

(deftest load-rejects-malformed-graphic-entry
  (doseq [[why bad] {"no image"                     {:draw-size [1 1]}
                     "a non-positive :draw-size"    {:image "x.png" :draw-size [0 1]}
                     "a grid with nothing to pick"  {:image "x.png" :grid [4 1]}
                     "a pick with no grid"          {:image "x.png" :pick :seed}
                     "an unknown pick"              {:image "x.png" :grid [4 1] :pick :whim}}]
    (testing why
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"(?i)graphic"
           (defs/load-sources! {:graphic [{:bad bad}]}))))))

(deftest load-rejects-malformed-faction-entry
  (let [people {:label "Islander" :plural "Islanders" :dress {:hat :hat/beanie} :goods {:wood 1.2}}
        try-it (fn [people] (:label (get-in (defs/load-sources! {:faction [{:islanders people}]})
                                            [:faction :islanders])))]
    (try
      (is (= "Islander" (try-it people)))
      (is (thrown? clojure.lang.ExceptionInfo (try-it (dissoc people :label))))
      (is (thrown? clojure.lang.ExceptionInfo (try-it (assoc people :dress :hat/beanie))))
      (is (thrown? clojure.lang.ExceptionInfo (try-it (assoc people :goods {:wood 0}))))
      (finally (defs/load!)))))

(deftest load-rejects-malformed-look-entry
  (doseq [bad [{:rgb [1 2 3]} {:layer :skin :rgb [1 2 300]} {:layer :hair :gender :robot}]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"(?i)look"
                          (defs/load-sources! {:look [{:bad bad}]})))))

;; --- patches ---------------------------------------------------------------

(defn- with-files
  "(f) while there are the content files `files`, {path what is in it}. What was brought meanwhile is forgotten again."
  [files f]
  (let [read   @#'defs/read-resource
        before (defs/brought)]
    (try (with-redefs [defs/read-resource (fn [path & more] (or (files path) (apply read path more)))] (f))
         (finally (defs/back-to! before)))))

(deftest a-patch-changes-what-others-have
  (let [was (defs/thing :campfire)]
    (with-files {"p" {:thing {:campfire {:serves #{:cooking} :light {:radius 9.0} :refund :remove}
                              :torch    :remove}}}
      (fn []
        (defs/add-patch! "p")
        (let [now (defs/thing :campfire)]
          (is (= #{:cooking} (:serves now)))
          (is (= (assoc (:light was) :radius 9.0) (:light now)) "map into map")
          (is (= (dissoc was :light :refund) (dissoc now :light :refund :serves)) "and the rest is as it was")
          (is (not (contains? now :refund))))
        (is (nil? (defs/thing :torch)))
        (defs/load!)
        (is (= #{:cooking} (:serves (defs/thing :campfire))) "after a reload as well")
        (is (= [] (defs/unmet)))))
    (is (= was (defs/thing :campfire)))
    (is (some? (defs/thing :torch)))))

(deftest a-patch-that-spoils-something-is-refused-whole
  (let [was (defs/content)]
    (with-files {"p" {:thing {:campfire {:kind "a building"} :wall {:refund 1.0}}}}
      (fn []
        (is (thrown-with-msg? Exception #"Invalid :thing def :campfire" (defs/add-patch! "p")))
        (is (= was (defs/content)))
        (is (= was (defs/load!)) "and is not tried again")))))

(deftest what-a-patch-would-change-and-is-not-there-is-told
  (with-files {"p" {:thing {:cauldron {:refund 1.0} :wall {:refund 1.0}} :spell {:frost {:cost 3}}}
               "c" {:thing {:cauldron (dissoc (defs/thing :campfire) :architect)}}}
    (fn []
      (defs/add-patch! "p")
      (is (= 1.0 (:refund (defs/thing :wall))) "what is there is changed")
      (is (= #{[:thing :cauldron] [:spell :frost]} (set (map (juxt :category :id) (defs/unmet)))))
      (testing "it may come later"
        (defs/add-content! "c")
        (is (= 1.0 (:refund (defs/thing :cauldron))))
        (is (= [[:spell :frost]] (map (juxt :category :id) (defs/unmet))))))))

(deftest whoever-is-first-it-comes-to-the-same
  (with-files {"heat" {:thing {:wall {:refund 0.1}}} "dying" {:thing {:wall {:refund 0.2}}} "mod" {:thing {:wall {:refund 0.3}}}}
    (fn []
      (let [refund #(:refund (defs/thing :wall)), was (refund), from {"heat" {:name "sim.heat"} "dying" {:name "sim.dying"} "mod" {:name "Mod" :mod? true}}]
        (doseq [order [["heat" "dying"] ["dying" "heat"]]]
          (doseq [p order] (defs/add-patches! (select-keys from [p])))
          (is (= was (refund)) "two parts of the game that disagree change nothing")
          (is (= [[:thing :wall :refund]] (map :at (defs/clashes))) "and that is told, so the suite fails")
          (run! defs/remove-content! order))
        (doseq [order [["mod" "dying"] ["dying" "mod"]]]
          (doseq [p order] (defs/add-patches! (select-keys from [p])))
          (is (= [0.3 []] [(refund) (defs/clashes)]) "a mod changes the game as it is with all of its own")
          (run! defs/remove-content! order))))))

(deftest what-is-there-is-in-the-same-order-whichever-file-came-first
  (let [files (into {} (for [i (range 6)] [(str "/mods/" (- 9 i) ".edn") {:storyteller {(keyword (str "m" i) "one") (defs/storyteller :clerk)}}]))
        ids   (fn [order] (with-files files (fn [] (doseq [[path i] order] (defs/add-content! path {:name (str "M" i) :mod? true})) (keys (defs/all :storyteller)))))
        order (map (fn [i] [(str "/mods/" (- 9 i) ".edn") i]) (range 6))]
    (is (= (ids order) (ids (reverse order)) (ids (shuffle order))))))
