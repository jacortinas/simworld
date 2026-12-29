(ns sim.render.dark
  "How the inside of a mountain looks to the player, where no daylight comes. PURE.

   Every point of the picture is so much OPEN, so much KNOWN and so much UNKNOWN, and the three make 1
   (sim.render.lighting). What is open is painted as anywhere else; what is unknown is black, whatever
   shines in it. What is known can always be read, in one of three ways:
     remembered   grey, by how light the paint is, like a drawn map: nobody sees it now
     made out     pale and cool, with a little of its own color: one of ours is near enough to make it out
                  in the dark (sim.gloom/eyesight)
     lit          a light gives it its color, and never makes it darker than it was without
   People and things are LIFTED: lighter than the floor they stand on, or nobody would find them.

   The numbers stand here once. `look` works a color out, and `shader` says the same to the graphics
   card, so whoever changes one changes the other."
  (:require
   [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def ^:private numbers
  "Colors and shares from 0 to 1. A look is :least + :by times the paint. :own is how much of its color
   the paint keeps, :lifted the same on people and things."
  {:lightness  [0.30 0.55 0.15]          ; how much each color counts for how light something is
   :remembered {:least [0.088 0.092 0.104] :by [0.40 0.42 0.45]}
   :made-out   {:least [0.045 0.095 0.115] :by [0.78 1.0 1.08] :own 0.25 :lifted 0.55}
   :lit        {:least 0.10 :by 1.02 :haze 0.15}
   :lift       0.62                      ; the power that lifts people and things
   :colored-at 0.30                      ; so much light and more shows all of the color it gives
   :sight-ends [0.2 0.8]                 ; light in which it begins, and no longer, matters who is near
   :painted    0.07})                    ; paint darker than that is no surface: rock that goes on unseen

(defn- smooth ^double [from to x]
  (let [t (max 0.0 (min 1.0 (/ (- (double x) (double from)) (- (double to) (double from)))))]
    (* t t (- 3.0 (* 2.0 t)))))

(defn- mix [a b t] (mapv #(+ (* (- 1.0 (double t)) (double %1)) (* (double t) (double %2))) a b))

(defn lightness
  "How light the color `rgb` is, 0 to 1."
  ^double [rgb]
  (reduce + 0.0 (map * (:lightness numbers) rgb)))

(defn look
  "The color of `paint`, [r g b], where it is known and dark. `light` is the color of the light on it and
   `sight` how well somebody makes it out, each 0 to 1. `body?`: a person or a thing, and not the ground."
  [paint {:keys [light sight body?] :or {light [0.0 0.0 0.0] sight 0.0}}]
  (let [{:keys [remembered made-out lit lift colored-at sight-ends painted]} numbers
        there   (if body? 1.0 (smooth 0.0 painted (reduce max paint)))
        bright  (reduce max light)
        l       (Math/pow (lightness paint) (if body? (double lift) 1.0))
        shaded  (fn [{:keys [least by]} c] (mapv #(+ (* there (double %1)) (* (double %2) (double %3))) least by c))
        memory  (shaded remembered [l l l])
        near    (shaded made-out (mix [l l l] paint (if body? (:lifted made-out) (:own made-out))))
        dark    (mix memory near (* (double sight) (- 1.0 (smooth (sight-ends 0) (sight-ends 1) bright))))
        colored (mapv #(+ (* (double %1) (+ (double (:least lit)) (* (double (:by lit)) (double %2))))
                          (* there (double (:haze lit)) (double %2)))
                      paint light)
        colored (mapv #(* (double %) (max 1.0 (/ (lightness dark) (max 0.001 (lightness colored))))) colored)]
    (mix dark colored (smooth 0.0 colored-at bright))))

(defn- glsl [n] (if (vector? n) (str "vec3(" (str/join ", " n) ")") (str (double n))))

(def shader
  "`look` for the graphics card: vec3 inTheDark(paint, light, sight, body), `body` being 1 or 0."
  (let [{:keys [remembered made-out lit lift colored-at sight-ends painted]} numbers]
    (str
     "float lightness(vec3 c) { return dot(c, " (glsl (:lightness numbers)) "); }
      vec3 inTheDark(vec3 paint, vec3 light, float sight, float body) {
        float there = max(body, smoothstep(0.0, " painted ", max(paint.r, max(paint.g, paint.b))));
        float bright = max(light.r, max(light.g, light.b));
        float l = pow(lightness(paint), mix(1.0, " lift ", body));
        vec3 memory = there * " (glsl (:least remembered)) " + l * " (glsl (:by remembered)) ";
        vec3 near = there * " (glsl (:least made-out)) "
                  + mix(vec3(l), paint, mix(" (:own made-out) ", " (:lifted made-out) ", body)) * " (glsl (:by made-out)) ";
        vec3 dark = mix(memory, near, sight * (1.0 - smoothstep(" (sight-ends 0) ", " (sight-ends 1) ", bright)));
        vec3 colored = paint * (" (:least lit) " + " (:by lit) " * light) + there * " (:haze lit) " * light;
        colored *= max(1.0, lightness(dark) / max(0.001, lightness(colored)));
        return mix(dark, colored, smoothstep(0.0, " (glsl colored-at) ", bright));
      }\n")))
