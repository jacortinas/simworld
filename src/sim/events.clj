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
     :opened     {:id :pawn}                  a container was opened (sim.job)
     :refuelled  {:id :pawn}                  somebody brought a fire what it burns (sim.fuel)
     :destroyed  {:thing}                     a thing had all it could take and is gone (sim.damage)
     :torch-fell {:at}                        somebody went down with a burning torch in hand (sim.torches)
     :tale       {:pawn :hear :says}          somebody told a story to those with the ids :hear (sim.travelers)
     :blow       {:pawn :foe}                 a brawler struck their foe (sim.social.brawl)
     :incident   {:incident :times}           the storyteller's next beat; a danger at so many :times its size
     :struck     {:at}                        lightning struck a cell (sim.lightning)
     :weather    {:kind :lasts :over :hard}   let there be this weather now; all but :kind if wanted (sim.weather)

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
