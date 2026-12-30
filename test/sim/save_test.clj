(ns sim.save-test
  "A game in a file and out of it again, and files that are no good."
  (:require
   [clojure.java.io :as io]
   [clojure.set     :as set]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.maps        :as maps]
   [sim.plug        :as plug]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.social.brawl :as brawl]
   [sim.systems]
   [sim.world       :as world]
   [sim.worldgen    :as worldgen]
   [sim.zone        :as zone]
   [taoensso.nippy  :as nippy]))

(defn- in-a-folder-of-its-own [f]
  (let [dir (io/file (System/getProperty "java.io.tmpdir") (str "sim-save-test-" (System/nanoTime)))]
    (try (binding [save/*save-dir* (str dir)] (f))
         (finally (run! #(io/delete-file % true) (reverse (file-seq dir)))))))

(use-fixtures :each in-a-folder-of-its-own)

(def ^:private small {:width 48 :height 48 :clearing-radius 6})

(defn- land [world seed]
  (world/seed-colony (worldgen/generate world (assoc small :ground-seed seed)) seed [[23 23] [24 23] [25 24]]))

(def ^:private two
  "A game with two maps and three of ours on each."
  (delay (let [w (land (world/initial-world small) 5)]
           (maps/add w (merge (land (world/another-map w small) 6) (select-keys w [:rng-seed]))))))

(defn- ticks [world n] (nth (iterate simulation/tick world) n))
(defn- there-and-back [world] (save/save! world "a") (save/open "a"))
(defn- file [slot] (io/file (save/path slot)))

(deftest what-is-loaded-is-what-was-saved
  (let [w (ticks @two 700)]
    (is (= w (there-and-back w)) "on both maps, with all that is derived")
    (testing "and the file holds nothing that is derived"
      (let [{:keys [version frozen]} (nippy/thaw-from-file (save/path "a"))
            world (nippy/thaw frozen)]
        (is (= save/version version))
        (doseq [m (maps/all world)]
          (is (empty? (set/intersection (:derived maps/of-core) (set (keys m))))))))))

(deftest it-goes-on-as-if-it-had-never-been-in-a-file
  (let [walking (ticks @two 130)
        [a b]   (map :id (entity/colonists walking))
        burning (ticks (events/handle walking (events/event :struck {:at (:pos (entity/entity walking a))})) 20)
        brawl   (ticks (brawl/start walking (entity/entity walking a) (entity/entity walking b) "nothing at all") 40)]
    (is (some :move (entity/colonists walking)) "in the middle of a step")
    (is (seq (:fires burning)))
    (is (seq (get-in brawl [:social :brawls])))
    (doall
     (pmap (fn [w]
             (let [slot (str (gensym "s"))
                   back (do (save/save! w slot) (save/open slot))]
               (is (= (ticks w 2000) (ticks back 2000)))))
           [walking burning brawl]))))

(deftest a-system-that-is-new-since-then-starts-fresh-on-every-map
  (let [w     (ticks @two 10)
        fresh (fn [w] (map (juxt :fires :dirt) (maps/all w)))
        w'    (there-and-back (-> w (dissoc :fires :dirt :social) (update-in [:elsewhere 2] dissoc :fires :dirt)))]
    (is (= (fresh (world/initial-world small)) (take 1 (fresh w'))))
    (is (apply = (fresh w')))
    (is (some? (:social w')))
    (is (not-any? :clock (vals (:elsewhere w'))) "what is the game's is in one place")))

(deftest a-file-that-is-no-good-says-so-in-a-sentence
  (let [says (fn [slot] (try (save/open slot) nil (catch clojure.lang.ExceptionInfo e (:says (ex-data e)))))
        w    @two
        damaged "The file of this colony is damaged and cannot be opened."
        spit-bytes (fn [slot ^bytes b] (io/make-parents (file slot)) (with-open [o (io/output-stream (file slot))] (.write o b)))]
    (is (= "This colony is not there any more." (says "nobody")))
    (testing "older and newer ones"
      (nippy/freeze-to-file (doto (file "old") io/make-parents) (dissoc w :kinds :schedule :item-cells))
      (is (= "This colony is from an older version of the game and cannot be opened." (says "old")) "from before there were versions")
      (nippy/freeze-to-file (file "new") (save/sealed (inc save/version) w))
      (is (= "This colony is from a newer version of the game and cannot be opened." (says "new"))))
    (testing "half of one, none of it, another file, something else that is frozen"
      (save/save! w "whole")
      (let [all (java.nio.file.Files/readAllBytes (.toPath (file "whole")))]
        (spit-bytes "half" (java.util.Arrays/copyOf all (quot (alength all) 2)))
        (spit-bytes "last" (java.util.Arrays/copyOf all (dec (alength all)))))
      (spit-bytes "empty" (byte-array 0))
      (spit-bytes "text" (.getBytes "Dear diary, today I dug a hole."))
      (nippy/freeze-to-file (file "list") [1 2 3])
      (nippy/freeze-to-file (file "odd") (save/sealed save/version {:clock "noon"}))
      (nippy/freeze-to-file (file "none") {:version save/version})
      (nippy/freeze-to-file (file "hollow") (save/sealed save/version (assoc w :grid {})))
      (nippy/freeze-to-file (file "short") (save/sealed save/version (update-in w [:grid :tiles] pop)))
      (nippy/freeze-to-file (file "strangers") (save/sealed save/version (assoc-in w [:entities 1] 5)))
      (doseq [slot ["half" "last" "empty" "text" "list" "odd" "none" "hollow" "short" "strangers"]]
        (is (= damaged (says slot)) slot)))))

(deftest one-wrong-bit-is-found
  (save/save! @two "whole")
  (let [all (java.nio.file.Files/readAllBytes (.toPath (file "whole"))) r (java.util.Random. 4)]
    (dotimes [_ 150]
      (let [bad (aclone all) i (.nextInt r (alength all))]
        (aset-byte bad i (unchecked-byte (bit-xor (aget all i) (bit-shift-left 1 (.nextInt r 8)))))
        (with-open [o (io/output-stream (file "bad"))] (.write o ^bytes bad))
        (let [w (try (save/open "bad") (catch clojure.lang.ExceptionInfo e (:says (ex-data e))))]
          (is (or (string? w) (= @two w)) (str "byte " i " and it opens as another world")))))))

(deftest nothing-in-a-file-says-where-to-write
  (doseq [id ["../../elsewhere" "/tmp/x" "a/b" "a\\b" ".." "" 7]]
    (nippy/freeze-to-file (doto (file "strange") io/make-parents) (save/sealed save/version (assoc @two :game-id id)))
    (is (= "The file of this colony is damaged and cannot be opened."
           (try (save/open "strange") nil (catch clojure.lang.ExceptionInfo e (:says (ex-data e)))))
        (pr-str id))
    (is (thrown? clojure.lang.ExceptionInfo (save/save! @two id)) (pr-str id))))

(deftest a-write-that-fails-leaves-the-old-one
  (save/save! @two "a")
  (is (thrown? Throwable (save/save! (assoc @two :log (proxy [java.io.InputStream] [] (read [] -1))) "a")))
  (is (= @two (save/open "a")))
  (is (= ["a.npy"] (seq (.list (io/file save/*save-dir*)))) "and nothing half written"))

(deftest scripts-read-an-old-one-as-well-as-can-be
  (nippy/freeze-to-file (doto (file "old") io/make-parents)
                        (dissoc @two :kinds :schedule :item-cells :map-id :next-map-id :elsewhere :ground-seed :next-entity-id :fires))
  (let [w (save/load! "old")]
    (is (= {} (:fires w)))
    (is (= (:entities @two) (:entities w)))
    (is (= (inc (entity/max-entity-id w)) (:next-entity-id w)))
    (is (= 100 (- (:clock (ticks w 100)) (:clock w))))))

;; --- which version -----------------------------------------------------------------

(defn- cells? [x] (and (set? x) (seq x) (every? (fn [[x y]] (and (int? x) (int? y))) x)))
(defn- by-id? [x] (and (map? x) (seq x) (every? (fn [[id e]] (and (int? id) (= id (:id e)))) x)))
(defn- all-with [& ks] (fn [x] (and (coll? x) (seq x) (every? #(every? (partial contains? %) ks) x))))
(defn- with [& ks] (fn [x] (and (map? x) (every? (partial contains? x) ks))))
(defn- grid-of [k] (fn [{:keys [width height] :as x}] (and (vector? (get x k)) (= (* (long width) (long height)) (count (get x k))))))

(def ^:private core-of-version
  "What the core has in a world, by the version of the saves: each key, and what is true of what is under it. A system
   says itself what is its own (point :state), and is not in here."
  {1 {:active-incidents (all-with :def :since :until)
      :clock            nat-int?
      :colony-name      string?
      :elsewhere        (fn [x] (and (map? x) (seq x) (every? (fn [[id m]] (= id (:map-id m))) x)))
      :entities         by-id?
      :events           (all-with :type)
      :game-id          string?
      :grid             (grid-of :tiles)
      :ground-seed      int?
      :home-map         int?
      :letters          (all-with :id :def :tick :map :targets)
      :log              (all-with :tick :type)
      :made-with        map?
      :map-id           int?
      :mine-cells       cells?
      :mine-progress    (fn [x] (and (map? x) (cells? (set (keys x))) (every? number? (vals x))))
      :next-entity-id   int?
      :next-letter-id   int?
      :next-map-id      int?
      :next-zone-id     int?
      :no-roof-cells    cells?
      :research         (with :current :points :done :ideas :deeds :by)
      :rng-seed         int?
      :roof-cells       cells?
      :roof-grid        (grid-of :cells)
      :still-since      nat-int?
      :storyteller      (with :def :since :last-joined :fired :recent)
      :triggers         (all-with :script :area)
      :zones            (all-with :id :kind :cells)}})

(def ^:private lived-in
  "A game in which there is something of everything."
  (delay
    (let [w (-> (assoc @two :game-id "a")
                (update :mine-cells into [[1 1]])
                (assoc :roof-cells #{[2 2]} :no-roof-cells #{[3 3]} :mine-progress {[1 1] 2.5} :triggers [{:script :cave-found :area [0 0 1 1]}])
                (as-> w (first (zone/paint w :stockpile [22 22] [24 24])))
                (events/enqueue (events/event :incident {:incident :cold-snap}))
                (ticks 300)
                (events/enqueue (events/event :nothing)))]
      ;; and the other map has stood still
      (assoc-in w [:elsewhere 2 :still-since] 5))))

(deftest the-version-goes-with-what-the-core-has-in-a-world
  (let [core (into #{} (mapcat maps/of-core) [:game :map :others])
        sound (core-of-version save/version)
        hint "If a colony of before could not go on like this, raise sim.save/version and start a new entry here; if it can, mend this one."]
    (is (= [#{} #{}] [(set/difference core (set (keys sound))) (set/difference (set (keys sound)) core)])
        (str "The core has other keys than when this version was set. " hint))
    (doseq [[k sound?] sound
            :let [x (if (= :still-since k) (get-in @lived-in [:elsewhere 2 k]) (get @lived-in k ::none))]]
      (is (sound? x) (str k " is not what it was when this version was set. " hint)))
    (testing "and all of it has been in a file"
      (is (= @lived-in (there-and-back @lived-in))))))

(deftest a-key-that-nobody-answers-for-is-found
  (let [nobodys (fn [w] (set (remove (comp seq maps/owners) (mapcat keys (maps/all w)))))]
    (is (= #{} (nobodys @lived-in)) "a key of the core stands in sim.maps/of-core, one of a system is plugged in at :state")
    (is (= #{:stray} (nobodys (assoc @lived-in :stray 1))))
    (testing "and a system that comes with one of its own needs no word here"
      (plug/add! :state {:id :stray :fresh (constantly 1)})
      (try (is (= #{} (nobodys (assoc @lived-in :stray 1))))
           (finally (plug/remove! :state :stray))))))
