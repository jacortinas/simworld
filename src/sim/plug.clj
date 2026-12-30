(ns sim.plug
  "Where systems plug in.

   The core never names a system. At a number of POINTS it asks who has something for it, and
   a system answers from a file of its own: `add!`, with the point and an ENTRY, a map with
   an :id. So all that a system is can be read in one place, and two people can build two
   systems at the same time without editing the same file. The core's own parts come in by
   the same door.

   TO ADD A SYSTEM
     1. A folder builtin/<name> with a mod.edn, which names its files (sim.mod-folder, sim.mods). It is
        written as a mod of anybody's is, and no file outside of it has to hear of it.
     2. <name>.clj: its docstring says what it does, and it plugs itself in at the bottom. What it draws
        goes in a file of its own.
     3. <name>.edn: its content, as {category {id entry}}. A new building or crop is only this, with a
        picture. What it changes of what others have, as when a campfire is to say something new, is a
        patch, see sim.defs.
     4. <name>_test.clj, beside it.
   If that is not enough, the core lacks a point: add the point, not the system, to the core.

   RULES
   - Order is a number and never the order of loading: entries come by :order, then by :id.
     The core's own are 10, 20, 30 and so on, so there is room between them. An entry without
     a number comes after them all, but for a last resort (go there, stroll about).
   - An :id belongs to the file that added it. If another file takes it, that is an error:
     two systems would undo each other without a word. The same file loaded again replaces
     its own, so a reload works. All ids of a mod begin with its name, as :drum/play (sim.mods).
   - What a system remembers is under ONE key of the world (point :state) and ONE key on a
     pawn, both named after it. Nobody else writes to them. By :state everybody knows whose
     the key is, the saves and their test too, so no file of the core has to hear of it.
   - Systems do not call each other. One announces what happened (sim.events) and whoever
     cares listens, as many as like. What one pawn does to another goes that way too, for a
     job may only write to what it has reserved.
   - Where there is exactly ONE answer for each kind of thing it is a multimethod, and a
     system adds a method: job/advance-delta (how a job goes on), reservation/reserved-targets
     (what it claims), trigger/act (what a script can do).")

(set! *warn-on-reflection* true)

(def points
  "point -> [the keys an entry must have besides :id, what it is]."
  {:state        [#{:fresh} "What a system remembers in the world, under the key :id. (fresh world) is what it starts with, in a new world or an old save. It is its map's, unless the entry says :of :game (sim.maps); (going-on? world), if given, says whether a map has to go on for its sake when none of ours is there"]
   :once         [#{:person} "What everybody needs who is in a save from before this was there: (person world pawn) -> pawn, once when that save is opened and not again in that game, unless this was away in between, as a mod can be: so leave alone whoever has it already. Of everybody, so ask entity/ours? if it is for ours only. Whoever is made later has to be made with it"]
   :person       [#{:what} "A key of a person that a system keeps something under, and :what that is: the namespace that plugs it in owns it, and nobody else writes it but :through the functions that are named, if any. See sim.person, where those of the core stand"]
   :tick/normal  [#{:run} "(run world nil) -> world, on every tick. Throttle it with schedule/due?"]
   :tick/rare    [#{:run} "(run world due) -> world, over the things of :ticker-type :rare whose turn it is"]
   :tick/long    [#{:run} "The same for :ticker-type :long"]
   :catch-up     [#{:run} "What becomes of a map that stood still, once somebody comes back: (run world ticks) -> world, after so many ticks that it missed, with the clock as it is now. Roughly is good enough"]
   :step         [#{:run} "(run world walkers) -> world, on every tick, once everybody has gone where they go in it: walkers are the pawns who have begun a step, as they are then, by id. Looked for once, for all who care"]
   :event        [#{:on :hear} "(hear world event) -> world, for every event of type :on"]
   :incident     [#{:happen} "(happen world size) -> world: the storyteller's incident :id, whose content is an :incident def. The size of a danger is a factor, 1 being the ordinary one (sim.danger); of anything else it is 1. (room? world), if given, says whether it can happen now"]
   :place        [#{:for :cells} "Where on the map is a good place for what comes from outside and is meant as :for, a :present or a :danger: (cells world) -> cells, in tile order, none if it cannot say. Who asks has the last word on which will do"]

   :think/state  [#{:when :give} "What has somebody wholly in its grip: if (when world pawn), then (give world pawn ctx), a job or nil, and nothing else, and no orders are taken unless it says :takes-orders? true. Who was drafted is so no longer, unless it says :stays-drafted? true. :minds as for a reflex"]
   :think/reflex [#{:when :give} "What comes before all work. :minds is the set of minds that have it, #{:colonist} if not given, or :all. :even-drafted? true if people have it while they are drafted (draft.draft)"]
   :think/idle   [#{:give} "What to do when there is nothing else to do. :minds as for a reflex"]
   :pastime      [#{:kind :odds :give} "One way to spend free time, of the :kind people get bored of: (give world pawn ctx) -> a job or nil, as a giver does; (odds world pawn), how likely it is beside the others, a stroll being 1.0, and 0 for not now. The job that comes of it says :pastime id. Whoever has another reason to want some asks think/pastime"]
   :table        [#{:seats} "Where one can sit down to eat: (seats world pawn) -> cells, the best first, and lazily, as the first that nobody has claimed and that they would go to is taken. How far is still worth it, only this knows. With none somebody eats where they stand, and minds it"]
   :need-bar     [#{:label :level} "Something that a colonist has more or less of, shown as a bar in their pane and as a column of the table of people: (level world pawn) from 0 to 1, a :label of 48 units at most, and if there is something to say of it (tone world pawn), :warn, :bad or nil, and (mark pawn), where on the bar it becomes serious. The pane has room for the first five"]
   :stock-note   [#{:note} "A line under the stock: (note world) -> a string, or nil for nothing to say. It is asked on another thread, once for each world that is shown"]
   :letter-answer [#{:answers} "What the player can answer to a letter, a button for each: (answers world letter) -> [{:label :do} ...], or nil for a letter that is no question or not yours; (do world letter-id) -> world, the letter gone. With :cannot? and a :tip it says why not now. What you have to know then goes into the letter as :about (sim.letters/post)"]
   :treat        [#{:wants :treat} "What a doctor can do for a condition of the body, by the :id it has in :conditions: (wants pawn), :now for a doctor at once, :soon for one as with a wound, :rest for a bed only, nil for nothing now; (treat world doctor patient quality), the patient after one treatment. If they still want one after that they get the next"]
   :think/view   [#{:view} "(view world), worked out once a tick and only if asked for, is @(:id ctx) for every giver. A giver never goes through all the pawns, items or trees itself"]
   :work/type    [#{:label} "A kind of work, a column of the work table, with its :sign there. :handless? if it takes no hands"]
   :work/giver   [#{:work :give} "(give world pawn ctx) -> a job or nil. :work is {work-type order}, its place among the givers of each type"]
   :work/skilled [#{:phase :work} "A job of type :id is skilled work of type :work while in :phase, so whoever loves that work enjoys it"]
   :unfit-bed    [#{:unfit?} "(unfit? world cell): is a bed there one to lie down in only if there is no other to be had?"]
   :worldgen     [#{:pass} "A pass over a new map, (pass state) -> state, see sim.worldgen for the state and the order of the core's own"]
   :light        [#{:lights} "Who has lights on the map: (lights world) -> [light ...], see sim.light. Asked many times a tick, so it must not go through all the entities (light/shining does not). They are drawn, throw shadows, and count as light"]
   :heat         [#{:gives} "What gives warmth: (gives world) -> [{:at cell :degrees :until} ...], so many degrees every 10 ticks, as long as the cells round it are colder than :until, see sim.heat; or takes it, with :degrees under 0, as long as they are warmer. A building needs only :heat in its def"]
   :wet          [#{:gives} "What wets: (gives world) -> [{:at cell :units} ...], so many units every 75 ticks, 1000 being soaked; :at :sky is all that has no roof, see fire.wet. A building needs only :wet in its def"]
   :element      [#{:pour} "What can come down on some cells at once, see sim.elements: (pour world cells amount) -> world"]
   :reaction     [#{:react} "What it does in that very moment: (react world cells amounts) -> world, once all of {element amount} is there"]
   :shun         [#{:ticks} "Where nobody goes of their own accord, or only to avoid a long way round: (ticks world) -> a double for every cell of the map, what stepping there counts for on top when a route is planned, infinite for never; or nil if there is nothing now. Who is sent there goes (pathgrid/shunned)"]
   :weather-odds [#{:factor} "What makes a kind of weather more or less likely to be next: (factor world kind) -> a number that its weight is multiplied by, 0 if it cannot be. When it makes another more than four times as likely as the one there is, that one is over the sooner"]
   :underfoot    [#{:ticks} "What lies on the ground and is slow to walk in: (ticks world cell) -> the ticks it adds to a step there. The dearest of all that is in a cell counts, never the sum"]
   :stat         [#{:stats :factor} "What makes somebody faster or slower where they are: (factor world pawn) -> a number that the stats in the set :stats are multiplied by"]

   :command      [#{:obey} "What a right-click on a cell means for the selected colonist: (obey world pawn cell) -> the world with the order given, or nil if it is not for that cell. :for-one? true if it is work for one: the nearest who can gets it. :spread? true if each of several is to get a cell of their own (sim.formation)"]

   :action       [#{:sign :label :for :do} "A button for what is chosen, see sim.actions: (for world e), is it for this one, which has to be quick; (do world ids) -> world, for all who can. :key, a letter; :tip, which can have links as in sim.ui.says; (cannot world e), why not, in words, or nil. For what can be switched (on? world e), and (off world ids) -> world. (ask world e), if given, is what the player is asked before it is done with that one, or nil. (look world ids), if given, is the id of what the camera is taken to"]

   :mood         [#{:thoughts} "(thoughts world pawn) -> [{:id :label :offset} ...], what weighs on somebody or cheers them right now; :from can be the id of the fact in the record that it comes from, or (from world pawn) that finds it when somebody asks. What lasts is a memory instead (mood/add-thought)"]
   :expects      [#{:expects} "What people expect of life here, and the mood that comes of it: (expects world pawn) -> {:label :offset :says}, or nil to leave it to the next. The first answer in order holds. The core's comes last: a poor colony that expects very little, +30"]
   :remembered   [#{:lines} "What is worth saying of somebody, living or dead: (lines world id) -> [{:says :weight} ...], a sentence each, and how much it weighs beside what others say, 0 to 1: the share of all that the colony has of it is a good measure. Somebody dead is on no map any more, so whoever has something to say of them has kept it. For the letter of a death, the Life tab, a gravestone, see sim.remembered"]
   :deed         [#{} "Something the colony can do or suffer that gives an idea: a node of research.edn names it by its :id, and whoever sees it happen counts it (research/deed-op in a job, research/count-deed elsewhere). :needs, if any, are the things it cannot be done without"]
   :learns       [#{:factor} "What makes somebody learn faster or slower: (factor pawn skill) -> a number that all they learn is multiplied by. No world: it is asked where there is none. It is asked in every tick of work, so it has to be quick"]
   :alert        [#{:severity :detect} "(detect world colonists) -> an alert or nil, see sim.alerts"]
   :doing        [#{:says} "What somebody with a job of type :id is doing, or who is in the state :id: a few words like \"Hauling wood\", or (says world pawn job) that gives them"]
   :under-way    [#{:look} "(look world) -> [{:key :label :sign :value :progress :lines :go} ...], work that takes a while, for the list at the right, see sim.under-way"]
   :detail-tab   [#{:label :rows} "A tab of the pane of a colonist: (rows world pawn) -> rows, see sim.detail. (shown? world pawn), if given, says whether they have it at all: not everybody is ours"]

   :death-scene  [#{:scene} "What a system knows of a death that nobody can ask for later: (scene world person found) -> a map, which goes into the fact of it (sim.record.death); (found things) is [steps thing] of the nearest of them on foot, or nil"]
   :tile-note    [#{:note} "(note world cell) -> a short line about a cell that people can see, for the note at the bottom left, or nil"]
   :main-tab     [#{:label :sign} "A button on the bottom bar. It opens the pane :id at the bottom left, or calls (:do)"]
   :architect    [#{:label} "A category of the build menu"]
   :tools        [#{:ids :tool} "Tools that come of content, so that a def of anybody's has its own: (ids) -> the ids of all, (tool id) -> what one would plug in at :tool, or nil if the id is none of these"]
   :tool         [#{:in :label :icon :drag?} "A tool in category :in of the build menu, see sim.tools. A building needs none: its def says :architect"]
   :pane         [#{:pane} "A pane of the interface: (pane frame) -> a pane, several or nil, on the screens in the set :on, #{:play} if not given. (ahead world), if given, asks beforehand and beside the game what takes long and is kept; see sim.ui.scene. One that a building :opens is as wide as :w, and lies at `layout/bottom-left`"]
   :image        [#{:draw} "The picture graphics/<id>.png, see sim.art.forge"]
   :minimap      [#{:color :px :tiles} "Dots on the minimap, at the cells (tiles world); :color is the name of one in sim.ui.panel"]
   :layer        [#{:at :draw} "Something to draw on the map, (draw frame), see sim.screens.play for :at and the frame. (dispose!), if given, frees what it holds on the graphics card when the window closes; (rehearse world), if given, is worlds to be drawn once behind the loading screen, with what this one may not have yet"]})

(defonce ^:private plugged (atom {}))   ; {point {:by-id {id entry} :in-order [entry ...]}}

(defn entries
  "Everything plugged in at `point`, in order. The same object until something is added."
  [point]
  (get-in @plugged [point :in-order] []))

(defn entry
  "What is plugged in at `point` as `id`, or nil."
  [point id]
  (get-in @plugged [point :by-id id]))

(defn- in-order [by-id]
  {:by-id by-id :in-order (vec (sort-by (juxt :order :id) (vals by-id)))})

(def ^:const ^:private after-the-core 1000)

(defn add!
  "Plug `entry` in at `point`. Returns its :id."
  [point {:keys [id] :as entry}]
  (let [[needs] (or (points point)
                    (throw (ex-info (str "There is no point " point " to plug into") {:point point})))
        missing (remove #(contains? entry %) (conj needs :id))
        owner   (ns-name *ns*)]
    (when (seq missing)
      (throw (ex-info (str "What " owner " plugs in at " point " lacks " (vec missing)) {:point point :entry entry})))
    (swap! plugged update point
           (fn [{:keys [by-id]}]
             (when-let [other (:owner (get by-id id))]
               (when (not= owner other)
                 (throw (ex-info (str id " at " point " belongs to " other ", so " owner " cannot take it")
                                 {:point point :id id}))))
             (in-order (assoc by-id id (merge {:order after-the-core} entry {:owner owner})))))
    id))

(defn add-all!
  "Plug all of `more` in at `point`, numbered 10, 20, 30... in the order given."
  [point more]
  (doseq [[i entry] (map-indexed vector more)]
    (add! point (merge {:order (* 10 (inc (long i)))} entry))))

(defn plugged-in
  "All that is plugged in now, to go back to it later (`back-to!`)."
  []
  @plugged)

(defn back-to!
  "Let what was plugged in `before` be all there is."
  [before]
  (reset! plugged before)
  nil)

(defn remove!
  "Unplug `id` from `point`: for the REPL and for tests."
  [point id]
  (swap! plugged update point #(in-order (dissoc (:by-id %) id)))
  nil)

(defn view
  "A function of no arguments that gives (f entries) of `point`, and works it out again only
   after something was plugged in."
  [point f]
  (let [memo (atom nil)]
    (fn []
      (let [now                  (entries point)
            {:keys [from value]} @memo]
        (if (and from (identical? from now))
          value
          (let [value (f now)]
            (reset! memo {:from now :value value})
            value))))))
