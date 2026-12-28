(ns sim.keys
  "Which keys are held down at this moment, for whoever is called by a click and wants to know."
  (:import
   (com.badlogic.gdx Gdx Input$Keys)))

(set! *warn-on-reflection* true)

(defn shift?
  "Is a Shift key held? Never without a window."
  []
  (if-let [input Gdx/input]
    (or (.isKeyPressed input Input$Keys/SHIFT_LEFT)
        (.isKeyPressed input Input$Keys/SHIFT_RIGHT))
    false))
