(ns sim.art.social
  "The pictures of sim.social: the speech bubble and what is in it, one for every kind of talk,
   and what a brawl looks like. Functions [g i] like those in sim.art.things: 128 units to a
   tile, y down.

   What is in a bubble is drawn on its own, since the bubble is mirrored to lean over to
   whoever is spoken to and its picture is not. It has to be told from the others at the size
   of a thumbnail, so each is one plain shape in a color of its own."
  (:require
   [sim.art.ink :refer [fill! line! minus oval part! plus poly round]]
   [sim.plug    :as plug]))

(set! *warn-on-reflection* true)

(def ^:private paper [250 246 234])

(defn- bubble!
  "The empty bubble, its tail at the lower left. The middle of the paper is [64 52]."
  [g _]
  (part! g (plus (round 10 12 108 80 44) "M26 80 L20 118 L58 86 Z") paper {:line 4 :depth 5 :light 0 :dark 0.12}))

(defn- small! "Three dots: somebody is going on about something." [g _]
  (doseq [x [38 64 90]]
    (part! g (oval x 52 9.5 9.5) [92 120 150] {:line 2.4 :depth 3})))

(defn- deep! "A moon and a star: the talks one has at night." [g _]
  (part! g (minus (oval 58 52 28 28) (oval 71 44 23 23)) [104 104 178] {:line 3 :depth 4})
  (part! g (poly (for [i (range 10)]
                   (let [r (if (even? i) 13 5.5) a (Math/toRadians (+ -90.0 (* 36.0 (double i))))]
                     [(+ 84 (* (double r) (Math/cos a))) (+ 41 (* (double r) (Math/sin a)))])))
         [246 200 84] {:line 2.4 :depth 2}))

(defn- slight! "A small dark cloud." [g _]
  (part! g (plus (oval 47 52 15 13) (oval 64 43 18 16) (oval 82 51 15 13) (round 36 48 58 17 16))
         [86 92 116] {:line 3 :depth 5})
  (doseq [x [48 64 80]]
    (line! g (format "M%d 72 L%d 81" (long x) (- (long x) 4)) [70 112 170] 4.6)))

(defn- insult! "A flash of lightning." [g _]
  (part! g "M74 20 L42 56 L59 56 L50 86 L88 46 L69 46 L84 20 Z" [226 78 52] {:line 3.4 :depth 4}))

(defn- kind! "A daisy." [g _]
  (doseq [i (range 7)]
    (let [a (Math/toRadians (+ -90.0 (* (/ 360.0 7.0) (double i))))]
      (part! g (oval (+ 64 (* 18.5 (Math/cos a))) (+ 52 (* 18.5 (Math/sin a))) 11 11)
             [240 146 172] {:line 2.4 :depth 3})))
  (part! g (oval 64 52 11 11) [248 204 88] {:line 2.4 :depth 3}))

;; --- a brawl -----------------------------------------------------------------

(def ^:private dust [236 222 194])

(defn- burst
  "A star of `points` spikes about [cx cy], from `inner` to `outer` units, turned by `turn`."
  [cx cy points inner outer turn]
  (poly (for [i (range (* 2 (long points)))]
          (let [r (if (even? i) outer inner)
                a (Math/toRadians (+ (double turn) (* (/ 180.0 (double points)) (double i))))]
            [(+ (double cx) (* (double r) (Math/cos a))) (+ (double cy) (* (double r) (Math/sin a)))]))))

(defn- dust!
  "One moment of the cloud that two people fighting kick up: puffs that go round, open in the
   middle so that one still sees who it is. No ink, like smoke."
  [g i]
  (let [i     (double i)
        puffs (vec (for [k (range 9)]
                     (let [a (Math/toRadians (+ (* 40.0 (double k)) (* 10.0 i)))]
                       [(+ 64 (* 38 (Math/cos a))) (+ 86 (* 19 (Math/sin a)))
                        (+ 16.0 (* 5.0 (Math/sin (+ (* 1.9 (double k)) (* 1.6 i)))))])))]
    (doseq [ring (range 6) [x y r] puffs]
      (let [r (* (double r) (- 1.0 (* 0.14 (double ring))))]
        (fill! g (oval x y r (* 0.85 r)) dust 0.26)))
    ;; clods that fly
    (doseq [k (range 3)]
      (let [a (Math/toRadians (+ 215.0 (* 55.0 (double k)) (* 9.0 i)))]
        (part! g (oval (+ 64 (* 48 (Math/cos a))) (+ 72 (* 44 (Math/sin a))) 3.4 3.4)
               [150 118 84] {:line 1.8 :depth 1.5})))))

(defn- hit! "Where a fist lands." [g _]
  (part! g (burst 64 64 8 25 56 -80) [240 120 48] {:line 4.6 :depth 4})
  (part! g (burst 64 64 8 14 34 -60) [255 232 130] {:line 0 :depth 2}))

(plug/add-all! :image
  [{:id :talk-bubble :draw bubble!}
   {:id :talk-small  :draw small!}
   {:id :talk-deep   :draw deep!}
   {:id :talk-slight :draw slight!}
   {:id :talk-insult :draw insult!}
   {:id :talk-kind   :draw kind!}
   {:id :brawl-dust  :draw dust! :grid [4 1]}
   {:id :brawl-hit   :draw hit!}])
