(ns sim.entity-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]
   [sim.world    :as world]))

;; make-* now reads thing-defs from the shared global registry; reload the
;; bundled defs before each test so a sibling ns swapping in alternate sources
;; can't leave the registry partial. Mirrors sim.defs-test's fixture.
(use-fixtures :each (fn [t] (defs/load!) (t)))

(deftest make-tree-shape
  (testing "a tree is a :tree kind entity at a position"
    (let [t (entity/make-tree [4 5])]
      (is (= :tree (:kind t)))
      (is (= [4 5] (:pos t)))
      (is (nil? (:id t)) "id is minted at add (mint-at-add), not at construction"))))

(deftest make-flora-constructs-any-species
  (testing "a sunflower is a :tree KIND (so it rides the flora system, the :kinds
            index, chop designation and the depth sort) with its own :def"
    (let [f (entity/make-flora :sunflower [2 3])]
      (is (= :sunflower (:def f)))
      (is (= :tree (:kind f)))
      (is (= :sunflower (:graphic f)))
      (is (= [2 3] (:pos f)))
      (is (= 1.0 (:growth f)) "mature by default")))
  (testing "growth is runtime state, settable for a sapling"
    (is (= 0.05 (:growth (entity/make-flora :sunflower [0 0] 0.05)))))
  (testing "make-tree is make-flora :tree"
    (is (= (entity/make-flora :tree [4 5] 0.5) (entity/make-tree [4 5] 0.5)))))

(deftest footprint-default-is-a-single-cell
  (let [b {:kind :building :pos [3 4]}]
    (is (= [[3 4]] (entity/footprint b)) "no :size -> just the :pos cell")
    (is (entity/building-covers? b [3 4]))
    (is (not (entity/building-covers? b [4 4])))))

(deftest footprint-spans-the-size-rect
  (let [b {:kind :building :pos [2 1] :size [2 3]}]      ; 2 wide, 3 tall
    (is (= #{[2 1] [3 1] [2 2] [3 2] [2 3] [3 3]} (set (entity/footprint b))))
    (testing "covers? spans the rect and stops at its edges"
      (is (entity/building-covers? b [2 1]) "origin")
      (is (entity/building-covers? b [3 3]) "far corner")
      (is (not (entity/building-covers? b [4 1])) "past the width")
      (is (not (entity/building-covers? b [2 4])) "past the height")
      (is (not (entity/building-covers? b [1 1])) "before the origin"))))

(deftest building-at-finds-a-multicell-building-from-any-cell
  (let [w (-> {:grid (tile/make-grid 6 6) :entities {} :kinds (entity/empty-kinds)}
              (entity/add-entity (assoc (entity/make-building [1 1]) :size [3 1])))]
    (is (some? (entity/building-at w [1 1])) "found from the origin")
    (is (some? (entity/building-at w [3 1])) "found from the far footprint cell")
    (is (= (:id (entity/building-at w [1 1])) (:id (entity/building-at w [3 1])))
        "same building from both cells")
    (is (nil? (entity/building-at w [4 1])) "nothing just past the footprint")))

(deftest trees-query-filters-by-kind
  (testing "trees returns only :tree entities"
    (let [w (-> {:entities {}}
                (entity/add-entity (entity/make-pawn "P" [0 0]))
                (entity/add-entity (entity/make-tree [1 1]))
                (entity/add-entity (entity/make-tree [2 2])))]
      (is (= 2 (count (entity/trees w))))
      (is (every? #(= :tree (:kind %)) (entity/trees w))))))

(deftest ticker-type-defaults
  (is (= :never (:ticker-type (entity/make-pawn "P" [0 0]))))
  (is (= :long  (:ticker-type (entity/make-item :stone [0 0]))))
  (is (= :rare  (:ticker-type (entity/make-tree [0 0])))))   ; trees grow on the rare band (sim.flora)

(deftest add-entity-maintains-schedule-index
  (testing "adding a :long item registers it in its long home bucket"
    (let [[w item] (entity/spawn {:entities {} :schedule (schedule/empty-index) :next-entity-id 1}
                                 (entity/make-item :wood [3 3]))]
      (is (contains? (get-in w [:schedule :long (schedule/home-bucket (:id item) 1000)])
                     (:id item)))))
  (testing "removing it clears the bucket"
    (let [[w item] (entity/spawn {:entities {} :schedule (schedule/empty-index) :next-entity-id 1}
                                 (entity/make-item :wood [3 3]))
          w'       (entity/remove-entity w (:id item))]
      (is (empty? (get-in w' [:schedule :long (schedule/home-bucket (:id item) 1000)]))))))

(deftest make-thing-stamps-def-backref-and-template
  (testing "a constructed pawn carries its :def back-ref and the template content"
    (let [p (entity/make-thing :colonist [3 4])]
      (is (= :colonist (:def p)))
      (is (= :pawn (:kind p)))
      (is (= :never (:ticker-type p)))
      (is (= 6.5217 (:move-ticks p)))
      (is (= {:food 1.0 :rest 1.0 :recreation 1.0} (:needs p)))
      (is (= [3 4] (:pos p)))
      (is (nil? (:id p)) "id is minted at add (mint-at-add), not at construction")))
  (testing "an item thing copies its material from the def"
    (let [w (entity/make-thing :wood [1 1])]
      (is (= :item (:kind w)))
      (is (= :long (:ticker-type w)))
      (is (= :wood (:material w)))
      (is (= :wood (:def w))))))

(deftest make-thing-throws-on-unknown-def
  (testing "constructing an undefined type fails fast (no silent fallback)"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown thing-def"
                          (entity/make-thing :no-such-type [0 0])))))

(deftest wrappers-preserve-entity-shape
  (testing "make-pawn yields a named pawn with runtime scaffolding"
    (let [p (entity/make-pawn "Riker" [2 2])]
      (is (= :pawn (:kind p)))
      (is (= "Riker" (:name p)))
      (is (= :colonist (:def p)))
      (is (contains? p :job))
      (is (contains? p :carrying))))
  (testing "make-item yields an item with :carried-by scaffolding"
    (is (contains? (entity/make-item :stone [0 0]) :carried-by))))

(deftest make-thing-copies-the-graphic-ref
  (testing "a pawn has none: it is drawn from its look"
    (is (nil? (:graphic (entity/make-pawn "Riker" [0 0])))))
  (testing "items copy their own graphic, independent of material"
    (is (= :meal (:graphic (entity/make-item :food [1 1]))))
    (is (= :rock  (:graphic (entity/make-item :stone [1 1])))))
  (testing "a tree carries the tree graphic"
    (is (= :tree (:graphic (entity/make-tree [2 2]))))))

;; ---------------------------------------------------------------------------
;; :kinds index — a DERIVED per-kind id index maintained at the
;; add-entity/remove-entity chokepoint (mirrors :schedule). pawns/items/trees
;; read it, so they yield ids in ascending order (a sorted-set per kind).
;; ---------------------------------------------------------------------------

(deftest empty-kinds-shape
  (let [k (entity/empty-kinds)]
    (is (= #{:pawn :item :tree} (set (keys k))) "the three known kinds")
    (is (every? empty? (vals k)) "each starts empty")
    (is (every? sorted? (vals k)) "each is a sorted set, so queries iterate ascending by id")))

(deftest add-entity-maintains-kinds-index
  (testing "add-entity inserts the id into the matching kind set; remove-entity clears it"
    (let [w0        {:entities {} :kinds (entity/empty-kinds) :next-entity-id 1}
          [w1 pawn] (entity/spawn w0 (entity/make-pawn "P" [0 0]))
          [w  tree] (entity/spawn w1 (entity/make-tree [1 1]))]
      (is (contains? (get-in w [:kinds :pawn]) (:id pawn)))
      (is (contains? (get-in w [:kinds :tree]) (:id tree)))
      (is (not (contains? (get-in w [:kinds :item]) (:id pawn))) "wrong-kind sets untouched")
      (let [w' (entity/remove-entity w (:id pawn))]
        (is (not (contains? (get-in w' [:kinds :pawn]) (:id pawn))) "remove clears the index")))))

(deftest add-entity-indexes-without-preexisting-kinds
  (testing "add-entity fnil-creates the kind set on a world lacking :kinds"
    (let [[w pawn] (entity/spawn {:entities {} :next-entity-id 1} (entity/make-pawn "P" [0 0]))]
      (is (contains? (get-in w [:kinds :pawn]) (:id pawn))))))

(deftest kind-queries-return-ascending-by-id
  (testing "pawns iterate ascending by id regardless of insertion order"
    ;; Ids are minted at ADD now, so we honor explicit ids (add-entity's
    ;; honor-existing-id branch) to insert a HIGHER id before a lower one and
    ;; prove the sorted-set query re-sorts regardless of insertion order.
    (let [w   (-> {:entities {} :kinds (entity/empty-kinds) :next-entity-id 1}
                  (entity/add-entity (assoc (entity/make-pawn "hi" [1 1]) :id 5))   ; higher id, added FIRST
                  (entity/add-entity (assoc (entity/make-pawn "lo" [0 0]) :id 2)))  ; lower id, added SECOND
          ids (map :id (entity/pawns w))]
      (is (= [2 5] ids) "ascending by id, even though the higher id was added first"))))

(deftest reindex-kinds-rebuilds-equals-incremental-and-idempotent
  (testing "reindex-kinds rebuilds :kinds from :entities, == incremental, idempotent"
    (let [incremental (-> {:entities {} :kinds (entity/empty-kinds)}
                          (entity/add-entity (entity/make-pawn "P" [0 0]))
                          (entity/add-entity (entity/make-item :wood [1 1]))
                          (entity/add-entity (entity/make-tree [2 2])))
          rebuilt     (entity/reindex-kinds (dissoc incremental :kinds))]
      (is (= (:kinds incremental) (:kinds rebuilt)) "rebuild reproduces the incremental index")
      (is (= (:kinds rebuilt) (:kinds (entity/reindex-kinds rebuilt))) "idempotent"))))

(deftest kind-queries-read-only-the-index
  (testing "an entity in :entities but absent from :kinds is invisible until reindex"
    (let [pawn (assoc (entity/make-pawn "ghost" [0 0]) :id 1)   ; hand-placed, so give it an id
          w    {:entities {(:id pawn) pawn} :kinds (entity/empty-kinds)}]
      (is (empty? (entity/pawns w)) "the index is authoritative for kind queries")
      (is (= [(:id pawn)] (map :id (entity/pawns (entity/reindex-kinds w))))
          "reindex-kinds repairs the index"))))

(deftest make-building-is-a-built-wall
  (let [b (entity/make-building [2 3])]
    (is (= :building (:kind b)))
    (is (= :wall (:def b)))
    (is (true? (:blocks-path? b)) "blocks-path? copied from the def")
    (is (= :built (:state b)))
    (is (= :stone (:material b)))
    (is (= [2 3] (:pos b)))))

(deftest buildings-query-reads-the-kind-index
  (let [w (-> {:entities {} :kinds (entity/empty-kinds)}
              (entity/add-entity (entity/make-building [0 0]))
              (entity/add-entity (entity/make-building [1 0])))]
    (is (= 2 (count (entity/buildings w))))
    (is (every? #(= :building (:kind %)) (entity/buildings w)))))

;; ---------------------------------------------------------------------------
;; Blueprints -- a building DESIGNATED but not yet built (the construction loop).
;; Same :kind :building as the finished structure (so it rides :kinds, footprint
;; and selection for free), but :state :blueprint with its path-affecting flags
;; stripped so the ghost never blocks paths or acts as a portal while unbuilt.
;; ---------------------------------------------------------------------------

(deftest make-blueprint-is-an-unbuilt-non-blocking-building
  (let [bp (entity/make-blueprint :wall [2 3])]
    (testing "shape: a building in the :blueprint state with empty progress"
      (is (= :building (:kind bp)))
      (is (= :wall (:def bp)))
      (is (= :blueprint (:state bp)))
      (is (= {} (:delivered bp)) "no material delivered yet")
      (is (= 0 (:work-done bp)) "no construction work done yet")
      (is (= [2 3] (:pos bp))))
    (testing "path-affecting flags are stripped so the ghost never blocks paths"
      (is (not (contains? bp :blocks-path?)) "a wall blueprint drops :blocks-path?")
      (is (not (contains? bp :portal?)))
      (is (not (contains? bp :open-ticks)))))
  (testing "a door blueprint also strips its portal/open flags"
    (let [bp (entity/make-blueprint :door [0 0])]
      (is (= :blueprint (:state bp)))
      (is (not (contains? bp :portal?)) "a door ghost is not yet a region portal")
      (is (not (contains? bp :open-ticks))))))

(deftest blueprint-reads-cost-and-work-from-its-def-not-its-instance
  (testing "the bill and labor target live on the def, never copied onto the blueprint"
    (let [bp (entity/make-blueprint :wall [0 0])]
      (is (not (contains? bp :cost)) "cost is not stamped on the instance")
      (is (not (contains? bp :work-to-build)))
      (is (= {:stone 5} (:cost (defs/thing (:def bp)))) "read from the def at use time")
      (is (= 350 (:work-to-build (defs/thing (:def bp))))))))

(deftest blueprint?-and-built?-discriminate-state
  (is (entity/blueprint? (entity/make-blueprint :wall [0 0])))
  (is (not (entity/blueprint? (entity/make-building [0 0]))))
  (is (entity/built? (entity/make-building [0 0])))
  (is (not (entity/built? (entity/make-blueprint :wall [0 0])))))

(deftest blueprints-query-filters-buildings-by-state
  (testing "blueprints returns only unbuilt buildings; buildings returns both states"
    (let [w (-> {:entities {} :kinds (entity/empty-kinds)}
                (entity/add-entity (entity/make-building [0 0]))            ; built wall
                (entity/add-entity (entity/make-blueprint :wall [1 0]))     ; ghost
                (entity/add-entity (entity/make-blueprint :door [2 0])))]   ; ghost
      (is (= 3 (count (entity/buildings w))) "buildings spans built + blueprint")
      (is (= 2 (count (entity/blueprints w))) "blueprints filters to :state :blueprint")
      (is (every? entity/blueprint? (entity/blueprints w))))))

;; ---------------------------------------------------------------------------
;; Stacks on the ground
;; ---------------------------------------------------------------------------

(deftest place-puts-one-stack-on-a-cell-and-loses-nothing
  (let [w0    (assoc (world/initial-world {:width 5 :height 5}) :next-entity-id 1)
        put   (fn [w & items] (reduce (fn [w [def-id pos n]] (entity/place w (entity/make-item def-id pos n) pos)) w items))
        lying (fn [w] (into {} (map (juxt :pos (juxt :def :count))) (entity/items w)))]
    (testing "it fills up a stack of its kind, and the rest goes beside it"
      (is (= {[2 2] [:wood 75] [2 1] [:wood 15]} (lying (put w0 [:wood [2 2] 50] [:wood [2 2] 40])))))
    (testing "something else on the cell: beside it"
      (is (= {[2 2] [:wood 50] [2 1] [:stone 40]} (lying (put w0 [:wood [2 2] 50] [:stone [2 2] 40])))))
    (testing "not on or under a building, planned or finished, nor behind a wall"
      (let [w (reduce entity/add-entity w0 [(entity/make-blueprint :wall [0 0])
                                            (entity/make-building [1 0]) (entity/make-building [1 1])
                                            (entity/make-building [1 2]) (entity/make-building [0 2])])]
        (is (= {[0 1] [:wood 75] [0 0] [:wood 5]} (lying (put w [:wood [0 0] 80])))
            "with no room left it all lies where it was put")))
    (testing "a carried stack keeps its id; one that joins another is gone"
      (let [[w1 p]    (entity/spawn w0 (entity/make-pawn "p" [2 2]))
            [w2 item] (entity/spawn w1 (entity/make-item :wood [4 4] 30))
            held      (entity/pick-up w2 (:id p) (:id item) 30)]
        (is (= [2 2] (:pos (entity/entity (entity/drop-carried held (:id p)) (:id item)))))
        (is (= {[2 2] [:wood 40]}
               (lying (entity/drop-carried (put held [:wood [2 2] 10]) (:id p)))))))))

(deftest stacks-with-another-mark-stay-apart
  (let [w0    (assoc (world/initial-world {:width 5 :height 5}) :next-entity-id 1)
        put   (fn [w n mark] (entity/place w (cond-> (entity/make-item :food [2 2] n) mark (assoc :mark mark)) [2 2]))
        lying (fn [w] (set (map (juxt :pos :count :mark) (entity/items w))))
        good  (put w0 3 nil)
        both  (put good 4 {:bad? true})]
    (is (= #{[[2 2] 3 nil] [[2 1] 4 {:bad? true}]} (lying both)))
    (is (= #{[[2 2] 3 nil] [[2 1] 6 {:bad? true}]} (lying (put both 2 {:bad? true}))) "those with the same one are one stack")
    (testing "a part of a stack has the mark of the whole, in the hand and where it is put down"
      (let [[w p] (entity/spawn both (entity/make-pawn "p" [2 3]))
            bad   (first (filter :mark (entity/items w)))
            w     (entity/pick-up w (:id p) (:id bad) 1)]
        (is (= [1 {:bad? true}] ((juxt :count :mark) (entity/entity w (:carrying (entity/entity w (:id p)))))))
        (is (= #{[[2 2] 3 nil] [[2 1] 3 {:bad? true}] [[2 3] 1 {:bad? true}]} (lying (entity/drop-carried w (:id p)))))))))
