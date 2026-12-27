(ns sim.temperature
  "How a temperature is written for the player: in the scale they have chosen (sim.settings).

   The world itself reckons in degrees Celsius, as RimWorld's rules do, and so does all content.
   Only what somebody reads goes through here, so another scale changes no rule and no colony.
   In a text that is content a temperature stands in braces, {-1.6°}, in Celsius like the rest."
  (:require
   [clojure.string :as str]
   [sim.settings   :as settings]))

(set! *warn-on-reflection* true)

(def scales
  "Those there are, in the order they are offered."
  [{:id :fahrenheit :label "Fahrenheit" :sign "°F" :zero 32.0 :step 1.8}
   {:id :celsius    :label "Celsius"    :sign "°C" :zero 0.0  :step 1.0}])

(defn scale "The one that was chosen." []
  (let [id (settings/chosen-of :scale)]
    (or (some #(when (= id (:id %)) %) scales) (first scales))))

(defn text
  "`degrees` Celsius in whole degrees of the player's scale, \"57°F\"."
  ^String [degrees]
  (let [{:keys [sign zero step]} (scale)]
    (str (Math/round (+ (double zero) (* (double step) (double degrees)))) sign)))

(defn filled
  "`s` with every temperature in braces written out."
  ^String [s]
  (str/replace s #"\{(-?\d+(?:\.\d+)?)°\}" (fn [[_ degrees]] (text (parse-double degrees)))))
