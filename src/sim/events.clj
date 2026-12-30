(ns sim.events
  "Event queue and processing pipeline.

   Events are plain maps with a :type key and arbitrary payload. They live in
   (:events world) and are drained each tick. Whoever cares about one listens for its
   :type (point :event of sim.plug), as many as like, so systems need not know each other:

     :pawn-died  {:pawn-id :name :at :faction :cause :person :fact}  somebody died, who was :person; the :fact of it, if ours (sim.health)
     :joined     {:pawn}                      somebody became a colonist (sim.storyteller)
     :tended     {:pawn :patient}             a wound was dressed (sim.job)
     :rescued    {:pawn :patient}             somebody was carried to a bed (sim.job)
     :slept      {:pawn :at}                  somebody has slept long enough to call it a night; again every hour until they are up (sim.job)
     :built      {:pawn :thing :id}           somebody finished a building: its def and its id (sim.job)
     :taken-down {:pawn :thing}               somebody took a building down, the :thing as it was, with all it held (sim.job)
     :harvested  {:pawn :gives :of}           what somebody got from a plant with the def :of, material -> units, if anything (sim.job)
     :ate        {:pawn :food :at}            somebody ate, or was fed, the stack :food as it was (sim.eating)
     :dying      {:pawn :of :until}           somebody awake will most likely be dead by the tick :until, of the hediff :of, or
                                              :bled. A guess and no promise; once for each time they come to that (sim.dying)
     :opened     {:id :pawn}                  a container was opened (sim.job)
     :refuelled  {:id :pawn}                  somebody brought a fire what it burns (fuel.fuel)
     :destroyed  {:thing}                     a thing had all it could take and is gone (sim.damage)
     :unknown    {:thing}                     an old save is opened, and the game does not know any more what this thing was. It is taken away next (sim.gone)
     :torch-fell {:at}                        somebody went down with a burning torch in hand (torches.torches)
     :tale       {:pawn :hear :says}          somebody told a story to those with the ids :hear (travelers.travelers)
     :blow       {:pawn :foe}                 a brawler struck their foe (social.brawl)
     :incident   {:incident :times}           the storyteller's next beat; a danger at so many :times its size
     :struck     {:at}                        lightning struck a cell (lightning.lightning)
     :weather    {:kind :lasts :over :hard}   let there be this weather now; all but :kind if wanted (sim.weather)

   Announced by nobody yet, but agreed on, so that whoever announces one and whoever hears it can be built apart:

     :made       {:pawn :bench :recipe :gives}  something was made at a bench, material -> units
     :cleaned    {:pawn :at :units}           somebody swept so much dirt off a cell; dirt.dirt takes it away
     :buried     {:pawn :who :at}             somebody was laid in a grave
     :recovered  {:pawn :of}                  somebody who was dying of :of is not any more
     :felt       {:pawn :about :feeling}      somebody thinks otherwise of somebody now; social.social writes it down

   Most gameplay should be expressible as 'tick reads world + events, produces
   new world + new events'."
  (:require
   [sim.log  :as log]
   [sim.plug :as plug]))

(set! *warn-on-reflection* true)

(defn event
  "Construct a new event. type is a keyword; extras are merged in."
  ([type] {:type type})
  ([type extras] (assoc extras :type type)))

(defn enqueue
  "Append an event to the world's event queue."
  [world event]
  (update world :events (fnil conj []) event))

(defn enqueue-many
  [world events]
  (update world :events (fnil into []) events))

(defn drain
  "Return [events-vec world']. The two parts are usually consumed together as
   events flow through the tick pipeline. When the queue is empty (the common
   case while no system enqueues), `world` is returned UNCHANGED, so an idle
   event pipeline costs zero per-tick allocation rather than re-assoc'ing a fresh
   empty vector every tick forever."
  [world]
  (let [evs (:events world)]
    (if (seq evs)
      [evs (assoc world :events [])]
      [[] world])))

(defn handle
  "The world after everybody who listens for `event` (point :event) has heard it, in order.
   One that nobody listens for changes nothing: whoever announces it need not know."
  [world {:keys [type] :as event}]
  (reduce (fn [w {:keys [on hear]}] (if (= on type) (hear w event) w))
          world
          (plug/entries :event)))

(defn apply-events
  "Fold a sequence of events into the world, each through `handle`. Every one leaves a log
   entry."
  [world events]
  (reduce
   (fn [w event]
     (-> w
         (handle event)
         (log/append {:type :event :event event})))
   world events))
