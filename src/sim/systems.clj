(ns sim.systems
  "Every system that lives in a file of its own, one line each. Being required here is all it
   takes to be in the game; how one plugs itself in is in sim.plug. What draws is listed in
   sim.ui.systems, and pictures in sim.art.systems.

   The core never requires a system, and one system never another, but for sim.finds: what a
   crate or casket holds is asked of it by sim.places (core) and sim.caves. What a system draws
   may require the system itself."
  (:require
   [sim.plug :as plug]
   ;; one to a line, with nothing else on it: git then merges two new ones by itself
   [sim.eating]                          ; meals, and feeding whoever cannot get up
   [sim.finds]                           ; crates and caskets, and what is in them
   [sim.travelers]                       ; people from elsewhere, who pass by or stay a while
   [sim.social]                          ; talk, friends, rivals and brawls
   [sim.torches]                         ; torches against the dark
   [sim.caves]                           ; caves, and the mushrooms that shine in them
   [sim.trails]                          ; grass worn down where people walk
   [sim.dirt]                            ; what boots bring into the house
   [sim.traffic]                         ; where people walk, for whoever asks
   [sim.stock]                           ; what we have, and what we had a day ago
   [sim.weather]                         ; how warm it is outside, what falls, the wind
   [sim.heat]                            ; how warm it is, cell by cell
   [sim.exposure]                        ; what cold and heat do to people
   [sim.refuge]                          ; where they go to get out of it
   [sim.outdoors]                        ; what the weather does to who is out in it
   [sim.snow]                            ; snow that lies until it melts
   [sim.lightning]                       ; storms strike, and who hears of it sees to the rest
   [sim.larder]                          ; food keeps longer in the cold
   [sim.fuel]                            ; fires that burn wood, and keeping them fed
   [sim.wet]                             ; how wet it is, cell by cell
   [sim.firefighting]                    ; who puts it out
   [sim.blaze]                           ; what the player hears of it
   [sim.dying]                           ; who bleeds to death, and knows it
   [sim.burning]                         ; what that does to people
   [sim.fire]                            ; what burns, and what that does
   [sim.draft]                           ; people who stand where they are put
   [sim.repair]                          ; builders mend what is damaged
   [sim.groundwork]                      ; rock worked smooth, and floors that are laid
   [sim.fungus]                          ; mushrooms that grow in the dark
   [sim.first-names]                     ; who has which first name, so that nobody else gets it
   [sim.record.system]                   ; who did what, and because of what
   ))

(set! *warn-on-reflection* true)

(defn with-state
  "`world` with what every system starts with (point :state), where it has nothing of that
   system yet: a new world, or a save from before the system was there."
  [world]
  (reduce (fn [w {:keys [id fresh]}]
            (if (contains? w id) w (assoc w id (fresh w))))
          world
          (plug/entries :state)))
