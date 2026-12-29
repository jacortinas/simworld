(ns sim.ui.saves-pane-test
  "Continue, Load and Save: what the menus offer, and the page with all that is saved."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing]]
   [sim.app           :as app]
   [sim.keeping       :as keeping]
   [sim.render.photo  :as photo]
   [sim.save          :as save]
   [sim.ui-state      :as ui]
   [sim.ui.colony     :as colony]
   [sim.ui.measure    :as measure]
   [sim.ui.saves-pane :as saves-pane]
   [sim.ui.scene      :as scene]
   [sim.world         :as world]))

(def ^:private room [1280 800])
(def ^:private noon 1766923200000)

(def ^:private saved
  [{:slot "c" :kind :own :version save/version :saved-at noon :name "Red Hollow" :day 12 :time "6:24" :people 5 :camera {:x 1.0 :y 1.0 :zoom 1.0}}
   {:slot "b" :kind :by-hand :version save/version :saved-at (- noon 86400000) :name "Bartholomew's Unreasonably Far Away Landing Place" :day 1234 :time "23:24" :people 1}
   {:slot "a" :kind :own :version (inc save/version) :saved-at 5000 :name "Later" :day 3 :time "1:24" :people 3}
   {:slot "0123456789abcdef-0123-4567-89ab-cdef01234567-1766923200000" :saved-at 4000}])

(defn- with-saves
  "`f` while `entries` are what is saved, and `more` is so too of sim.keeping."
  [entries more f]
  (let [was @keeping/state]
    (try (swap! keeping/state merge {:on? true :game nil :writing 0 :kept nil :by-hand nil :crashed? false :saves entries :damaged #{} :sitting nil :unsaved []} more)
         (colony/with-atoms f)
         (finally (reset! keeping/state was)))))

(defn- look [screen id]
  (first (filter #(= id (:id %))
                 (scene/look {:screen screen :room room :tile-size 32 :world @world/world :wall-ms noon :ui (ui/standing)}))))

(defn- lines "All that can be read on `pane`, piece by piece." [pane] (keep :s (colony/all-parts pane)))

(defn- press
  "What a click on the words `s` of `pane` does, or nil."
  [pane s]
  (when (some #{s} (lines pane)) (:do (colony/at pane s))))

(defn- pane [& {:keys [saves asked foot damaged] :or {saves saved damaged #{}}}]
  (saves-pane/page room saves damaged asked foot noon))

(deftest continue-comes-first-if-there-is-anything
  (with-saves [] nil
    (fn []
      (let [menu (look :main-menu :main-menu)]
        (is (not-any? #{"Continue"} (lines menu)))
        (is (nil? (press menu "Load")) "and there is nothing to load"))))
  (with-saves saved nil
    (fn []
      (let [opened (atom :nothing) menu (look :main-menu :main-menu)]
        (is (= "Continue" (first (filter #{"Continue" "New colony" "Load" "Interface" "Quit"} (lines menu)))))
        (is (some #{"Red Hollow, day 12, 5 people"} (lines menu)))
        (with-redefs [app/open-save! #(reset! opened %)]
          (colony/click! menu "Continue"))
        (is (nil? @opened) "the last one, whichever that is by then"))))
  (with-saves [] {:writing 1}
    (fn [] (is (some #{"Continue"} (lines (look :main-menu :main-menu))) "the first one is on its way")))
  (with-saves (subvec saved 2) nil
    (fn []
      (is (not-any? #{"Continue"} (lines (look :main-menu :main-menu))) "none that this version can open")
      (is (some? (press (look :main-menu :main-menu) "Load")) "but one can see them"))))

(deftest one-is-opened-and-one-is-deleted-only-when-said-twice
  (with-saves [(first saved)] nil
    (fn []
      (let [deleted (atom []) opened (atom nil)
            page #(look :main-menu :saves)]
        (with-redefs [keeping/delete! #(swap! deleted conj %) app/open-save! #(reset! opened %)]
          (colony/click! (look :main-menu :main-menu) "Load")
          (colony/click! (page) "Delete")
          (is (= [] @deleted))
          (is (some #{"This cannot be undone."} (lines (page))))
          (is (not-any? #{"Open"} (lines (page))))
          (colony/click! (page) "Keep")
          (is (some #{"Open"} (lines (page))))
          (colony/click! (page) "Delete")
          (colony/click! (page) "Back")
          (colony/click! (look :main-menu :main-menu) "Load")
          (is (not-any? #{"Delete for good"} (lines (page))) "going away takes the question back")
          (colony/click! (page) "Delete")
          (colony/click! (page) "Delete for good")
          (is (= ["c"] @deleted))
          (colony/click! (page) "Open")
          (is (= (first saved) @opened)))))))

(deftest what-cannot-be-opened-says-why
  (let [words (fn [& more] (str/join "\n" (lines (apply pane more))))]
    (is (str/includes? (words :saves [(nth saved 2)]) "From a newer version of the game."))
    (is (str/includes? (words :saves [(assoc (first saved) :version 0)]) "From an older version of the game."))
    (is (str/includes? (words :saves [(first saved)] :damaged #{"c"}) "It could not be opened."))
    (is (nil? (press (pane :saves [(nth saved 2)]) "Open")))
    (is (str/includes? (words :saves [(assoc (first saved) :mods ["Kitchen" "Wolf"])]) "Mods missing: Kitchen, Wolf"))
    (is (str/includes? (words :saves [(assoc (first saved) :undrawn? true)]) "The game stopped while it drew this one."))
    (is (some? (press (pane :saves [(assoc (first saved) :undrawn? true)]) "Open")) "it may be better by now")
    (is (some? (press (pane :saves [(nth saved 2)]) "Delete")))
    (is (some? (press (pane :saves [(nth saved 3)]) "Open")) "one that nothing is known of may be tried")))

(deftest the-menu-saves-and-says-so
  (let [w @world/world label #(first (filter #{"Save" "Saving" "Saved"} (lines (look :pause-menu :pause-menu))))
        can? #(some? (press (look :pause-menu :pause-menu) (label)))]
    (with-saves [] {:game "g"}
      (fn []
        (is (= ["Save" true] [(label) (can?)]))
        (swap! keeping/state assoc :by-hand {:world @world/world :done? false})
        (is (= ["Saving" false] [(label) (can?)]))
        (swap! keeping/state assoc-in [:by-hand :done?] true)
        (is (= ["Saved" false] [(label) (can?)]))
        (swap! world/world assoc :clock 77)
        (is (= ["Save" true] [(label) (can?)]) "something has happened since")
        (swap! keeping/state assoc :crashed? true)
        (is (= ["Save" false] [(label) (can?)]))))
    (with-saves [] nil (fn [] (is (= ["Save" false] [(label) (can?)]) "no game that was begun")))
    (is (some? w))))

(deftest a-colony-that-is-not-saved-is-told-of-on-the-title-screen
  (with-saves saved {:unsaved [{:world {} :name "Greenreach" :sitting (Object.) :why "No space left on device"}]}
    (fn []
      (let [tried (atom 0) notice #(look :main-menu :save-trouble)]
        (is (:modal? (notice)))
        (is (some #{"The colony you left is not saved"} (lines (notice))))
        (with-redefs [keeping/try-again! #(swap! tried inc)] (colony/click! (notice) "Try again"))
        (is (= 1 @tried))
        (colony/click! (notice) "Let it go")
        (is (nil? (notice)))))))

(deftest the-page-fits-every-window
  (doseq [[room percent] measure/rooms
          [saves asked foot] [[[] nil nil]
                              [saved nil "The colony you are playing is saved first."]
                              [saved "b" nil]
                              [(vec (mapcat (fn [i] (map #(update % :slot str i) saved)) (range 8))) "c0" "The colony that has stopped is not saved again."]]]
    (is (= [] (measure/at-real-pixels
               percent
               #(measure/faults room [(saves-pane/page room saves #{"c"} asked foot noon)]
                                {:may-cut? (fn [s] (or (str/starts-with? s "Barth") (str/starts-with? s "0123")))})))
        (str room " at " percent "%, " (count saves)))
    (is (= [] (measure/at-real-pixels percent #(measure/faults room [(saves-pane/notice room {:name "Greenreach" :why (str/join " " (repeat 60 "No space left")) :left? (boolean foot)})]))))))

(deftest when-it-was
  (is (str/starts-with? (saves-pane/when-saved noon noon) "Today, "))
  (is (str/starts-with? (saves-pane/when-saved (- noon 86400000) noon) "Yesterday, "))
  (is (not (re-find #"day, |[^\x20-\x7e]" (saves-pane/when-saved 5000 noon))) "a date, in letters that the interface has"))

(deftest a-picture-shows-the-middle-of-the-window
  (is (= [0 0 1920 1080] (photo/part 1920 1080)))
  (is (= [320 0 1920 1080] (photo/part 2560 1080)))
  (is (= [0 125 1600 900] (photo/part 1600 1150)))
  (is (every? pos? (drop 2 (photo/part 1 1)))))
