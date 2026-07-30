(ns sim.artgen-test
  "Tests for the seeded sprite generators. The load-bearing property is
   REPRODUCIBILITY: the sprite registry pins a seed and (regenerate!) must emit
   the identical grid forever, or a committed PNG would drift away from the code
   that claims to produce it. The rest is shape contract (canvas sizes the graphic
   defs' :draw-size depends on) and the well-formedness every emitted grid needs
   to survive the renderer."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.artgen :as ag]))

(defn- rect? [rows]
  (let [w (count (first rows))]
    (and (pos? w) (every? #(= w (count %)) rows))))

(defn- chars-used [rows]
  (into #{} (remove #{\space \.}) (apply concat rows)))

(deftest generators-are-reproducible-for-a-pinned-seed
  (doseq [[gen-id args] [[:sunflower {}] [:campfire {}] [:smoke-puff {}]
                         [:flower-stalk {:width 16 :height 24}]]]
    (testing (str gen-id)
      (is (= (ag/generate gen-id (assoc args :seed 3))
             (ag/generate gen-id (assoc args :seed 3)))
          "same seed, same grid and palette")
      (is (not= (:rows (ag/generate gen-id (assoc args :seed 3)))
                (:rows (ag/generate gen-id (assoc args :seed 4))))
          "a different seed is a different plant, not the same one recolored"))))

(deftest every-emitted-grid-is-rectangular-and-fully-mapped
  (doseq [[gen-id args] [[:sunflower {:seed 3}] [:campfire {:seed 3}]
                         [:flower-stalk {:seed 5}]
                         [:butterfly {:frame :up}] [:butterfly {:frame :out}]
                         [:smoke-puff {:seed 2}]]]
    (testing (str gen-id " " args)
      (let [{:keys [rows palette]} (ag/generate gen-id args)]
        (is (rect? rows))
        (is (every? palette (chars-used rows))
            "every non-blank char has a color, else it renders as a hole")))))

(deftest canvas-sizes-match-what-the-graphic-defs-assume
  (testing "the sunflower is 32x64: a 1x2-tile plant anchored at its base"
    (let [rows (:rows (ag/sunflower {:seed 3}))]
      (is (= 64 (count rows)))
      (is (= 32 (count (first rows))))))
  (testing "the campfire is one 32x32 tile"
    (let [rows (:rows (ag/campfire {:seed 3}))]
      (is (= 32 (count rows)))
      (is (= 32 (count (first rows))))))
  (testing "butterfly frames are 8x8 and differ from each other"
    (let [a (:rows (ag/butterfly {:frame :up}))
          b (:rows (ag/butterfly {:frame :out}))]
      (is (= 8 (count a) (count b)))
      (is (= 8 (count (first a)) (count (first b))))
      (is (not= a b) "two frames or there is no wingbeat")))
  (testing "a smoke puff is 16x16: half a tile, and no dark form shadow in it"
    (let [{:keys [rows]} (ag/smoke-puff {:seed 2})]
      (is (= 16 (count rows)))
      (is (= 16 (count (first rows))))
      (is (not-any? #(re-find #"k" %) rows)
          "the shadow step never appears as a mass: a dark-bottomed puff reads
           as a pebble sitting on the ground, which is what the first pass did")
      (is (some #(re-find #"e" %) rows) "and the soft fringe is there")))
  (testing "flower-stalk honors its canvas args"
    (let [rows (:rows (ag/flower-stalk {:width 8 :height 8 :seed 7 :outer-r 2.6}))]
      (is (= 8 (count rows)))
      (is (= 8 (count (first rows)))))))

(deftest the-outline-is-optional-for-small-sprites
  (is (some #(re-find #"#" %) (:rows (ag/flower-stalk {:seed 5})))
      "outlined by default")
  (is (not-any? #(re-find #"#" %)
                (:rows (ag/flower-stalk {:seed 5 :width 8 :height 8 :outer-r 2.6
                                         :outline? false})))
      "a 1px ring would swallow an 8px sprite, so it can be turned off"))

(deftest a-flower-sits-above-its-stem
  (testing "the head occupies the top of the canvas and the stem reaches the base"
    (let [rows (:rows (ag/flower-stalk {:seed 5 :petal :bloom-pink}))
          top  (first (keep-indexed (fn [i r] (when (re-find #"[pPq]" r) i)) rows))]
      (is (< top 4) "petals start near the top row")
      (is (re-find #"[gdL]" (last rows)) "the stem reaches the anchor row"))))

(deftest unknown-generators-fail-loudly
  (is (thrown? clojure.lang.ExceptionInfo (ag/generate :no-such-gen {}))))

(deftest icons-are-deterministic-uniform-and-outlined
  (let [glyphs [:tab-architect :tab-work :tab-menu :wall :wood-wall :door
                :campfire :stockpile :roof-area :no-roof :chop :mine :deconstruct]]
    (doseq [g glyphs]
      (let [{:keys [rows palette]} (ag/icon {:glyph g})]
        (testing (str g " is a 14x14 canvas (12px glyph + pad for the outline)")
          (is (= 14 (count rows)))
          (is (every? #(= 14 (count %)) rows)))
        (testing (str g " carries a silhouette and maps every char")
          (is (some #(re-find #"#" %) rows))
          (is (every? (fn [row] (every? #(or (= \space %) (= \. %) (palette %)) row))
                      rows)))))
    (is (= (ag/icon {:glyph :wall}) (ag/icon {:glyph :wall}))
        "no seeded draw: an icon reproduces exactly")))

(deftest no-roof-derives-from-the-house-plus-the-red-slash
  (let [house (:rows (ag/icon {:glyph :roof-area}))
        no    (:rows (ag/icon {:glyph :no-roof}))]
    (is (not= house no))
    (is (some #(re-find #"r" %) no) "the NO stroke is present")
    (is (not-any? #(re-find #"r" %) house))))

(deftest unknown-icon-glyphs-fail-loudly
  (is (thrown? clojure.lang.ExceptionInfo (ag/icon {:glyph :no-such-glyph}))))

(deftest portraits-are-deterministic-and-identity-varied
  (testing "one seed, one face, forever"
    (is (= (ag/portrait {:seed 42 :gender :female})
           (ag/portrait {:seed 42 :gender :female}))))
  (testing "the canvas is the icon-standard 14x14"
    (let [{:keys [rows palette]} (ag/portrait {:seed 7 :gender :male})]
      (is (= 14 (count rows)))
      (is (every? #(= 14 (count %)) rows))
      (is (every? (fn [row] (every? #(or (= \space %) (= \. %) (palette %)) row))
                  rows)
          "every char maps, eyes included")))
  (testing "seeds actually vary the face (skin, hair or style differs)"
    (is (< 1 (count (distinct (map #(:rows (ag/portrait {:seed % :gender :male}))
                                   (range 8))))))))
