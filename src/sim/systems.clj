(ns sim.systems
  "Every system there is. How one plugs itself in is in sim.plug.

   A NEW ONE is a folder in `builtin`, written as a mod is, and nothing has to be said of it here: see
   sim.mod-folder. What stands below are systems that the core itself needs, one line each. What draws
   of those is listed in sim.ui.systems."
  (:require
   [sim.entity :as entity]
   [sim.maps :as maps]
   [sim.mod-folder :as mod-folder]
   [sim.plug :as plug]
   ;; one to a line, with nothing else on it: git then merges two new ones by itself
   [sim.eating]                          ; meals, and feeding whoever cannot get up
   [sim.finds]                           ; crates and caskets, and what is in them
   [sim.stock]                           ; what we have, and what we had a day ago
   [sim.weather]                         ; how warm it is outside, what falls, the wind
   [sim.heat]                            ; how warm it is, cell by cell
   [sim.dying]                           ; who bleeds to death, and knows it
   [sim.first-names]                     ; who has which first name, so that nobody else gets it
   [sim.record.system]                   ; who did what, and because of what
   ))

(set! *warn-on-reflection* true)

;; Then the parts of the game that are written as mods are, each in a folder of its own.
(mod-folder/load-own!)

(defn with-state
  "`world` with what every system starts with (point :state), where it has nothing of that
   system yet: a new world, or a save from before the system was there."
  [world]
  (reduce (fn [w {:keys [id fresh]}]
            (if (contains? w id) w (assoc w id (fresh w))))
          world
          (plug/entries :state)))

;; What of the point :once this game has had. A new one needs none of it.
(plug/add! :state {:id :once :of :game :fresh (fn [_] (into #{} (map :id) (plug/entries :once)))})

(defn- everybody
  "`world` with everybody in it as (f world pawn) says, on whatever map, and those too who ask in a letter to join."
  [world f]
  (let [on-this-map (fn [w] (reduce (fn [w {:keys [id]}] (entity/update-entity w id #(f w %))) w (entity/pawns w)))]
    (cond-> (reduce #(maps/on %1 %2 on-this-map) world (maps/ids world))
      (:letters world) (update :letters (partial mapv (fn [letter] (cond-> letter (:joiner letter) (update :joiner #(f world %)))))))))

(defn caught-up
  "`world`, as it comes out of a save, once it and everybody in it has had what is plugged in at :once and was not there yet
   when it was written. That is noted, so it happens once in the life of a game. What is not there now is forgotten: when
   a mod comes back, there are people who joined without it."
  [world]
  (let [here  (into #{} (map :id) (plug/entries :once))
        world (update world :once #(into #{} (filter here) %))
        had   (:once world)
        new   (remove (comp had :id) (plug/entries :once))]
    (if (empty? new)
      world
      (assoc (reduce (fn [w {:keys [person] on-map :world}]
                       (cond-> w
                         on-map (as-> w (reduce #(maps/on %1 %2 on-map) w (maps/ids w)))
                         person (everybody person)))
                     world new)
             :once (into had (map :id) new)))))
