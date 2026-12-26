(ns sim.curve
  "Curves written as points: how RimWorld tunes anything that changes by degrees, such as
   how likely an age is or how much a colony wants more people.")

(set! *warn-on-reflection* true)

(defn at
  "The value at `x` of the line through `points` ([[x y] ...], x rising), flat beyond both
   ends."
  ^double [points x]
  (let [x (double x)
        [before after] (split-with (fn [[px _]] (<= (double px) x)) points)
        [x0 y0] (last before)
        [x1 y1] (first after)]
    (cond
      (nil? x0) (double y1)
      (nil? x1) (double y0)
      :else (+ (double y0) (* (- (double y1) (double y0))
                              (/ (- x (double x0)) (- (double x1) (double x0))))))))
