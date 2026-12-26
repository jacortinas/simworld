(ns sim.tools-test
  "The interaction-tool registry is plain data; these tests pin its shape so a
   new tool entry stays well-formed. The handler fns themselves mutate the world
   atom via sim.command, so they are exercised through command-test, not invoked
   here."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.tools    :as tools]))

(deftest select-is-not-a-tool
  (testing "the default :select mode has no placement tool (input falls through)"
    (is (nil? (tools/tool :select)))
    (is (nil? (tools/tool nil)))))

(deftest a-building-says-itself-how-it-is-placed
  (doseq [[mode drag? def-id] [[:build/wall true :wall]             ; a line of them
                               [:build/door true :door]             ; one along the whole line
                               [:build/campfire false :campfire]    ; one to a click
                               [:build/bed false :bed]]
          :let [t (tools/tool mode)]]
    (is (= def-id (:builds t)))
    (is (= drag? (:drag? t)) (str mode)))
  (is (nil? (tools/tool :build/crate)) "nobody can build what was found")
  (is (nil? (tools/tool :build/nonsense))))

(deftest deconstruct-is-a-click-tool
  (let [t (tools/tool :deconstruct)]
    (is (some? t))
    (is (false? (:drag? t))   "deconstruct removes one building per click")
    (is (fn? (:on-click t))   "a click tool exposes :on-click")))

(deftest zone-is-a-drag-tool
  (let [t (tools/tool :zone-stockpile)]
    (is (some? t))
    (is (true? (:drag? t))    "zoning paints a rectangle via drag")
    (is (fn? (:on-commit t))  "a drag tool exposes :on-commit")))

(deftest every-tool-is-well-formed
  (testing "each registered tool is exactly one of click (:on-click) or drag (:on-commit)"
    (doseq [{mode :id :as t} (tools/tools)]
      (if (:drag? t)
        (is (fn? (:on-commit t)) (str mode " is a drag tool, needs :on-commit"))
        (is (fn? (:on-click t))  (str mode " is a click tool, needs :on-click"))))))
