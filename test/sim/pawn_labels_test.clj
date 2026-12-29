(ns sim.pawn-labels-test
  "Whom the names on the map are asked for, and where on the screen they are. Which of them are shown is
   sim.names-test's."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity :as entity]
   [sim.render.crowd :as crowd]
   [sim.ui.colony :as colony]
   [sim.ui.pawn-labels :as labels]
   [sim.ui.size :as size])
  (:import
   (sim.render.names Plate)))

;; --- world->screen ---------------------------------------------------------

(deftest camera-center-projects-to-screen-center
  (is (= [400.0 300.0]
         (labels/world->screen {:x 100.0 :y 80.0 :zoom 1.0} 800 600 100.0 80.0))))

(deftest zoom-scales-offsets-from-center
  (testing "zoom 2 = twice the world per screen pixel, so offsets halve"
    (is (= [500.0 300.0]
           (labels/world->screen {:x 100.0 :y 80.0 :zoom 2.0} 800 600 300.0 80.0)))
    (is (= [400.0 250.0]
           (labels/world->screen {:x 100.0 :y 80.0 :zoom 2.0} 800 600 100.0 -20.0)))))

(deftest pan-shifts-projection
  (let [p1 (labels/world->screen {:x 0.0 :y 0.0 :zoom 1.0} 800 600 50.0 50.0)
        p2 (labels/world->screen {:x 10.0 :y 0.0 :zoom 1.0} 800 600 50.0 50.0)]
    (is (= (- (first p1) 10.0) (first p2))
        "panning the camera right moves the point left on screen")))

;; --- zoom gate -------------------------------------------------------------

(deftest labels-vanish-when-zoomed-far-out
  (is (labels/visible-at-zoom? 1.0))
  (is (labels/visible-at-zoom? labels/max-label-zoom) "boundary is inclusive")
  (is (not (labels/visible-at-zoom? (+ labels/max-label-zoom 0.1)))))

;; --- whose name ------------------------------------------------------------

(def ^:private camp
  (-> (colony/quiet)
      (colony/person "Ada Reyes" [18 20])
      (colony/person "Jo Bell" [20 20])
      (colony/person "Cy Moss" [22 20] #(assoc % :needs {:food 0.0 :rest 1.0} :malnutrition 0.5))))

(defn- camera [zoom] {:x (* 32 20.5) :y (* 32 19.5) :zoom zoom})

(defn- named [zoom why]
  (mapv #(.-text ^Plate %) (labels/plates camp (camera zoom) [800 600] 32 why)))

(deftest who-could-be-named
  (is (= ["Ada" "Jo" "Cy"] (named 1.0 (constantly nil))))
  (is (= [] (named 3.5 (constantly nil))) "far away nobody")
  (let [jo (:id (second (vec (entity/colonists camp))))]
    (is (= ["Jo"] (named 3.5 {jo :chosen})) "but for whom one has chosen")))

(deftest the-plate-hangs-under-the-feet
  (let [^Plate jo (second (labels/plates camp (camera 1.0) [800 600] 32 (constantly nil)))
        [x y]     (size/over-map [400.0 284.0])]            ; the middle of the lower side of their cell
    (is (< (Math/abs (- (double x) (+ (.-x jo) (/ (.-w jo) 2.0)))) 1e-6))
    (is (< (Math/abs (- (double y) (+ (.-y jo) 20.0))) 1e-6) "2 units below it, and 18 high")))

(deftest who-is-in-trouble
  (is (= [(:id (last (vec (entity/colonists camp))))] (vec (labels/in-trouble camp)))))

(deftest who-is-under-the-mouse
  (let [people (crowd/all (crowd/of camp))
        [ada] (vec (entity/colonists camp))]
    (is (= (:id ada) (labels/pointed-at camp people [18.5 20.5] 0.1)))
    (is (nil? (labels/pointed-at camp people [15.5 20.5] 0.1)))
    (is (nil? (labels/pointed-at camp people nil 0.1)))))
