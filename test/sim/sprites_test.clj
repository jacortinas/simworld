(ns sim.sprites-test
  "Every graphic reference in content leads to real art. No GL context needed."
  (:require
   [clojure.java.io :as io]
   [clojure.test    :refer [deftest is]]
   [sim.art.forge   :as forge]
   [sim.defs        :as defs]))

(defn- full [path] (.getCanonicalPath (io/file path)))
(def ^:private built (into {} (map (fn [[k spec]] [(full (forge/path k)) spec])) (forge/images)))

(deftest every-graphic-names-an-image-the-forge-builds
  (doseq [id   (defs/ids :graphic)
          :let [g (defs/graphic id)]
          path (map full (cons (:image g) (map :image (vals (:facings g)))))]
    (is (contains? built path) (str id " -> " path))
    (is (.exists (io/file path)) (str path " missing: run (sim.art.forge/build!)"))
    (is (= (:grid g [1 1]) (:grid (built path) [1 1])) (str id " cuts its image as the forge drew it"))))

(deftest no-stray-images
  (is (= (set (keys built))
         (into #{} (comp (filter #(.endsWith (str %) ".png")) (map full))
               (mapcat #(file-seq (io/file %)) ["graphics" "builtin"])))))

(deftest every-reference-in-content-resolves
  (doseq [k (defs/ids :terrain)
          ;; rock has no image: sim.render.rock shapes it from the map; nor has water, whose
          ;; waves are drawn as they move (sim.render.layers.water)
          id (concat (when-not (or (:opaque? (defs/terrain k)) (:waves (defs/terrain k))) [(:graphic (defs/terrain k))])
                     (get-in (defs/terrain k) [:clutter :graphics]))]
    (is (some? (defs/graphic id)) (str "terrain " k " -> " id)))
  (doseq [k (defs/ids :thing) :when (not (#{:colonist :corpse} k))]   ; drawn from their look
    (is (some? (defs/graphic (:graphic (defs/thing k)))) (str "thing " k))))
