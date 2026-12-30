(ns sim.content-check-test
  "Our content has no slips, and one of each kind would be found."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is use-fixtures]]
   [sim.content-check :as check]
   [sim.defs          :as defs]
   [sim.core]))      ; everything there is, what draws as well

(use-fixtures :each (fn [t] (let [before (defs/brought)] (try (t) (finally (defs/back-to! before))))))

(def ^:private not-built-yet
  "Skills that everybody has, for work that nobody can do yet. Take a line out once there is that work."
  #{":skill :cooking :governs: there is no :cook"
    ":skill :crafting :governs: there is no :craft"
    ":skill :shooting :governs: there is no :hunt"
    ":skill :social :governs: there is no :warden"})

(deftest our-content-has-no-slips
  (is (= not-built-yet (set (check/problems)))))

(defn- with-slip
  "What there is to say once `patch` is laid over our content."
  [patch]
  (let [file (doto (java.io.File/createTempFile "slip" ".edn") .deleteOnExit)]
    (spit file (pr-str patch))
    (let [before (defs/brought)]
      (defs/add-patch! (.getPath file))
      (try (remove not-built-yet (check/problems)) (finally (defs/back-to! before))))))

(deftest one-of-each-kind-is-found
  (doseq [[patch said]
          {{:thing {:torch {:cost {:stoen 2}}}}            ":thing :torch :cost: there is no :thing :stoen"
           {:thing {:torch {:lable "Torch"}}}              ":thing :torch :lable: nobody knows :lable"
           {:thing {:torch {:light {:colour [1 1 1]}}}}    ":thing :torch :light :colour: nobody knows :colour"
           {:thing {:bed {:graphic :bad}}}                 ":thing :bed :graphic: there is no :graphic :bad"
           {:thing {:rice {:material :rise}}}              ":thing :rice :material: there is no :material :rise"
           {:thing {:berries {:after-eating :ate-well}}}   ":thing :berries :after-eating: there is no :thought :ate-well"
           {:terrain {:grass {:clutter {:graphics [:tuft]}}}} ":terrain :grass :clutter :graphics: there is no :graphic :tuft"
           {:incident {:cold-snap {:brings {:snwo 5}}}}    ":incident :cold-snap :brings: there is no :falling :snwo"
           {:incident {:cold-snap {:warmer "cold"}}}       ":incident :cold-snap :warmer is not as it has to be: \"cold\""
           {:script {:grave-found {:does [{:do :lettr}]}}} ":script :grave-found :does :do: there is no :lettr"
           {:script {:grave-found {:does [{:do :letter :letter :grave}]}}} ":script :grave-found :does :letter: there is no :letter :grave"
           {:graphic {:torch {:image "graphics/troch.png"}}} ":graphic :torch has no picture: there is no graphics/troch.png"
           {:graphic {:icon/bed :remove :bed :remove}}     ":thing :bed is in the build menu without a sign: there is no :graphic :icon/bed, and it has no picture"
           {:research {:planting {:unlocks [:rice-plan]}}} ":planting unlocks :rice-plan, which does not exist"}]
    (let [found (with-slip patch)]
      (is (some #{said} found) (str said "\n" (str/join "\n" found)))))
  (is (= [" changes :thing :oak, and there is none"] (map #(re-find #" changes.*" %) (with-slip {:thing {:oak {:grow-days 3}}}))))
  (let [file (doto (java.io.File/createTempFile "slip" ".edn") .deleteOnExit)]
    (spit file (pr-str {:incident {:eclipse {:label "Eclipse" :weight 1}}}))
    (defs/add-content! (.getPath file))
    (is (= [":incident :eclipse does nothing: no code is plugged in for it"] (remove not-built-yet (check/problems))))))
