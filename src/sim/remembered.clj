(ns sim.remembered
  "What is worth saying of somebody, living or dead: what they built, whom they nursed, what nobody else
   can do now. Systems know that, each a part of it, and say so at the point :remembered; the Life tab, the
   letter of a death and a gravestone ask here.

   Words only. No rule of the game asks this."
  (:require
   [sim.plug :as plug]))

(set! *warn-on-reflection* true)

(def ^:const in-a-letter "So many at most in the letter of a death." 3)
(def ^:const in-a-life   "So many at most at the top of the Life tab." 5)

(defn lines
  "What is worth saying of the person with this `id`, a sentence each, the weightiest first."
  [world id]
  (->> (plug/entries :remembered)
       (mapcat (fn [{:keys [lines]}] (lines world id)))
       (sort-by (comp - double #(:weight % 0.0)))
       (mapv :says)))
