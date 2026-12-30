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

   TO CHANGE WHAT ANOTHER ONE DOES, wrap its entry (`wrap!`). Monks who eat nothing on a fast day, and else as anybody:

     (plug/wrap! :think/reflex :eat
       {:id   :monks/fast
        :give (fn [before world pawn ctx]
                (when-not (fast-day? world) (before world pawn ctx)))})

   The function gets what was there first, as `before`, and then what that would have got. Any number can wrap one entry:
   for each, `before` is all the others that come after it, and at last the entry itself. Whoever does not go by what was
   there at all says so, with :instead? true, and there can only be one of those.
   How a job goes on is the entry of its kind, so whoever says grace before a meal wraps :go-on of :job :eat, and takes over
   for as long as that lasts. And what is no entry at all, ANY PUBLIC FUNCTION of the game, is wrapped by its name:

     (plug/wrap! :function 'sim.skill/success
       {:id   :guild/steady-hands
        :call (fn [before pawn skill] (max 0.5 (before pawn skill)))})

   Try it with an entry first. Entries are made to be changed, and a function can have another name in the next version of the
   game: then the mod is left out, and says so. It reaches whoever calls the function, but not who was handed it before.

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
   - One thing is no entry but a multimethod, and a system adds a method: rhythm/beat (the clocks of a storyteller).")

(set! *warn-on-reflection* true)

(def points
  "point -> [the keys an entry must have besides :id, or [one of several], what it is]."
  {:state        [#{:fresh} "What a system remembers in the world, under the key :id. (fresh world) is what it starts with, in a new world or an old save. It is its map's, unless the entry says :of :game (sim.maps); (going-on? world), if given, says whether a map has to go on for its sake when none of ours is there. (mended world), if given, is for when an old save is opened: nil, or [what is under :id now, what to say of it] if some of what it remembers was of things that the game has lost"]
   :once         [#{[:person :world]} "What a save from before this was there needs, once when it is opened and not again in that game, unless this was away in between, as a mod can be: so leave alone what is right already. Either (person world pawn) -> pawn, of everybody, so ask entity/ours? if it is for ours only; whoever is made later has to be made with it. Or (world world) -> world, on every map in turn: to put what a system remembers there into another shape than it had in an older version of the system"]
   :person       [#{:what} "A key of a person that a system keeps something under, and :what that is: the namespace that plugs it in owns it, and nobody else writes it but :through the functions that are named, if any. See sim.person, where those of the core stand"]
   :tick/normal  [#{:run} "(run world nil) -> world, on every tick. Throttle it with schedule/due?"]
   :tick/rare    [#{:run} "(run world due) -> world, over the things of :ticker-type :rare whose turn it is"]
   :tick/long    [#{:run} "The same for :ticker-type :long"]
   :catch-up     [#{:run} "What becomes of a map that stood still, once somebody comes back: (run world ticks) -> world, after so many ticks that it missed, with the clock as it is now. Roughly is good enough"]
   :step         [#{:run} "(run world walkers) -> world, on every tick, once everybody has gone where they go in it: walkers are the pawns who have begun a step, as they are then, by id. Looked for once, for all who care"]
   :event        [#{:on :hear} "(hear world event) -> world, for every event of type :on"]
   :incident     [#{:happen} "(happen world size) -> world: the storyteller's incident :id, whose content is an :incident def. The size of a danger is a factor, 1 being the ordinary one (sim.danger); of anything else it is 1. (room? world), if given, says whether it can happen now"]
   :place        [#{:for :cells} "Where on the map is a good place for what comes from outside and is meant as :for, a :present or a :danger: (cells world) -> cells, in tile order, none if it cannot say. Who asks has the last word on which will do"]

   :think/state  [#{:when :give} "What has somebody wholly in its grip: if (when world pawn), then (give world pawn ctx), a job or nil, and nothing else, and no orders are taken unless it says :takes-orders? true. Who was drafted is so no longer, unless it says :stays-drafted? true. Whoever is in one that says :beside-themselves? true is not bored, no match for a fight, and nobody carries them to bed. :minds as for a reflex"]
   :trouble      [#{:severity :sign :tab :says :when} "What can be wrong with somebody, for the colonist bar and the table of people: (when world pawn), and what it :says after their name, \"is hurt\". They show the first that holds, so the :order is by how bad it is; the core's go from bleeding, 10, to idle, 80. The :alert that tells of all who have it is an entry of its own"]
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
   :job          [#{:go-on} "A kind of job, by its :type: (go-on world pawn) -> what they do for it in this tick, as a delta (sim.tick-delta), see sim.job for what most are made of. (claims job) -> the entities and cells that nobody else may have meanwhile, which is whatever it writes to, see reservation/under; without it, none"]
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
   :unsafe       [#{:unsafe?} "(unsafe? world cell): is that no place to be without a reason? Nobody strolls there, sits down there or looks for shelter there; who is sent there goes"]
   :scripted     [#{:act} "What a script can do, see triggers.triggers: (act world action trigger pawn-id) -> world, for {:do :id ...} in a :script def"]
   :deed         [#{} "Something the colony can do or suffer that may count for something, as an idea for research, whose node names it by its :id. Whoever sees it done says so (moment/deed-ops in a job, moment/deed-done elsewhere). :needs, if any, are the things it cannot be done without"]
   :deed-done    [#{:ops} "What comes of a deed in the very tick it is done: (ops deed pawn-id) -> ops of sim.tick-delta, of the kind that may come from many pawns at once"]
   :one-of-us    [#{:welcome} "(welcome world pawn-id) -> world, in the moment somebody is one of ours, a founder too. Of those who come later there is the event :joined as well, a tick after"]
   :lock         [#{:by :label} "What has to come before a thing can be built or sown, see sim.lock: (by world thing) -> an id of yours, or nil; (label id) is what the player reads. A :link of yours should lead there"]
   :word         [#{:in-words} "How the detail :id of a fact in the record is written in a sentence: (in-words value)"]
   :content-check [#{:problems} "What has to hold in content that no spec can see: (problems) -> a sentence for everything that is wrong"]
   :learns       [#{:factor} "What makes somebody learn faster or slower: (factor pawn skill) -> a number that all they learn is multiplied by. No world: it is asked where there is none. It is asked in every tick of work, so it has to be quick"]
   :alert        [#{:severity :detect} "(detect world colonists) -> an alert or nil, see sim.alerts"]
   :doing        [#{:says} "What somebody with a job of type :id is doing, or who is in the state :id: a few words like \"Hauling wood\", or (says world pawn job) that gives them"]
   :under-way    [#{:look} "(look world) -> [{:key :label :sign :value :progress :lines :go} ...], work that takes a while, for the list at the right, see sim.under-way"]
   :detail-tab   [#{:label :rows} "A tab of the pane of a colonist: (rows world pawn) -> rows, see sim.detail. (shown? world pawn), if given, says whether they have it at all: not everybody is ours"]

   :death-scene  [#{:scene} "What a system knows of a death that nobody can ask for later: (scene world person found) -> a map, which goes into the fact of it (sim.record.death); (found things) is [steps thing] of the nearest of them on foot, or nil"]
   :tile-note    [#{:note} "(note world cell) -> a short line about a cell that people can see, for the note at the bottom left, or nil"]
   :main-tab     [#{:label :sign} "A button on the bottom bar. It opens the pane :id at the bottom left, or calls (:do)"]
   :architect    [#{:label} "A category of the build menu"]
   :zone         [#{:label :color} "A kind of zone that the player paints on the ground (sim.zone): what one is called, \"Growing zone\", and its [r g b a]. (takes? world zone cell), can that cell be part of one like it, which can be walked on and is in no zone; (fresh world), what is on a new one, a map or several, as one for each ground there is, and (ground zone), what two must have in common to be one. For its pane (says world zone) -> [s tone], how it does, (full world zone), how full it is, and :left, what becomes of what is there when it is deleted; (note world zone), what the note at the bottom left says after its name. (mended world zone), when an old save is opened: nil, or [zone' what to say] if the game has lost what it was for, zone' being nil if it is to go. The tool that paints it is one more entry, see tools/zoning"]
   :zone-pane    [#{:settings} "What can be set of a zone of the kind :id, in its pane: (settings world zone [x y w]) -> {:h how high, :parts [part ...]}, see sim.ui.kit. A click changes it with command/change-zone!"]
   :tools        [#{:ids :tool} "Tools that come of content, so that a def of anybody's has its own: (ids) -> the ids of all, (tool id) -> what one would plug in at :tool, or nil if the id is none of these"]
   :tool         [#{:in :label :icon :drag?} "A tool in category :in of the build menu, see sim.tools. A building needs none: its def says :architect"]
   :pane         [#{:pane} "A pane of the interface: (pane frame) -> a pane, several or nil, on the screens in the set :on, #{:play} if not given. (ahead world), if given, asks beforehand and beside the game what takes long and is kept; see sim.ui.scene. One that a building :opens is as wide as :w, and lies at `layout/bottom-left`"]
   :image        [#{:draw} "The picture graphics/<id>.png, see sim.art.forge"]
   :link         [#{:there? :open!} "What a text or a button can lead to besides panes, tools and topics: (there? id), is it one of yours, and (open! id) shows it"]
   :hitbox       [#{:areas} "Areas of the map that F5 shows with their names: (areas world) -> [{:area [x y w h] :label :color [r g b]} ...]"]
   :minimap      [#{:color :px :tiles} "Dots on the minimap, at the cells (tiles world); :color is the name of one in sim.ui.panel"]
   :layer        [#{:at :draw} "Something to draw on the map, (draw frame), see sim.screens.play for :at and the frame. (dispose!), if given, frees what it holds on the graphics card when the window closes; (rehearse world), if given, is worlds to be drawn once behind the loading screen, with what this one may not have yet"]

   :function     [#{:call} "Any public function of the game, by its name, a symbol. Nobody adds one, they are there: this is for `wrap!`, with :call"]})

(defonce ^:private plugged
  ;; {point {:own      {id entry}, as they were plugged in
  ;;         :wraps    {id of an entry {id wrap}}
  ;;         :holds    {id of an entry id of the wrap that is there in its place}, where several would be
  ;;         :later    #{id of an entry that came while *wait?*, so with a mod}
  ;;         :by-id    {id entry}, wrapped
  ;;         :in-order [entry ...], the same}}
  (atom {}))

(defn entries
  "Everything plugged in at `point`, in order. The same object until something is added."
  [point]
  (get-in @plugged [point :in-order] []))

(defn entry
  "What is plugged in at `point` as `id`, or nil."
  [point id]
  (get-in @plugged [point :by-id id]))

(def ^:const ^:private after-the-core 1000)

(def ^:private about-a-wrap "What a wrap says of itself. All else in it is a function." [:id :order :owner :label :instead?])
(defn- functions [wrap] (apply dissoc wrap about-a-wrap))

(defn- lacks
  "The first of the functions that `wrap` changes which `entry` has not, or nil."
  [entry wrap]
  (first (remove #(fn? (get entry %)) (sort (keys (functions wrap))))))

(defn- round
  "`f` round `before`: a function of what `before` takes."
  [f before]
  (fn
    ([] (f before))
    ([a] (f before a))
    ([a b] (f before a b))
    ([a b c] (f before a b c))
    ([a b c & more] (apply f before a b c more))))

(defn- wrapped
  "`entry` with those of `wraps` round it that fit. What is there in its place comes first, if it is the only one or `holds`."
  [entry wraps holds]
  (let [fit     (sort-by (juxt :order :id) (remove #(lacks entry %) wraps))
        instead (filter :instead? fit)
        one     (if (next instead) (first (filter #(= holds (:id %)) instead)) (first instead))]
    (reduce (fn [entry wrap] (reduce-kv (fn [e k f] (update e k #(round f %))) entry (functions wrap)))
            (merge entry (functions one))
            (reverse (remove :instead? fit)))))

(defn- worked-out [{:keys [own wraps holds] :as at-point}]
  (let [by-id (reduce-kv (fn [m id all] (cond-> m (contains? m id) (update id wrapped (vals all) (get holds id)))) (or own {}) wraps)]
    (assoc at-point :by-id by-id :in-order (vec (sort-by (juxt :order :id) (vals by-id))))))

(defn- set-point!
  "Let `f` change what is at `point`, and work it out again."
  [point f]
  (swap! plugged update point (comp worked-out f)))

;; ---------------------------------------------------------------------------
;; Functions of the game
;;
;; What is wrapped round one takes its place in its var, and what was there comes back when nobody wraps it any more. So one
;; that nobody touches costs nothing at all.
;; ---------------------------------------------------------------------------

(def ^:dynamic *wait?*
  "Is more still to come? Then no function is changed yet, or whoever is loaded later could be handed the changed one and
   whoever came sooner not. `in-place!` when all are there."
  false)

(def ^:dynamic *called*
  "What something that a mod wraps is called now, of what it is called there: mods are bound to outlive names (sim.renames)."
  identity)

(defonce ^:private ^java.util.Map stand-ins
  ;; stand-in -> what it stands in for
  (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))

(defn original "What the function `f` was before anything was wrapped round it, or `f` itself." [f] (if-let [was (.get stand-ins f)] (recur was) f))

(defn- no-function
  "Why the function `sym` cannot be wrapped, in words that come after \"it changes sim.x/y, \", or nil if it can."
  [sym plugged]
  (let [^clojure.lang.Var v (when (and (qualified-symbol? sym) (find-ns (symbol (namespace sym)))) (find-var sym))
        f       (when (and v (.isBound v)) (original (.getRawRoot v)))
        home    (symbol (str (when (qualified-symbol? sym) (namespace sym))))
        [at id] (when (fn? f)
                  ;; one that a mod handed over is still called by the rest of the game
                  (first (for [[point {:keys [own later]}] plugged :when (not= :function point), {:keys [id owner] :as e} (vals own)
                               :when (and (or (= home owner) (not (contains? later id))) (some #(identical? f %) (vals e)))]
                           [point id])))]
    (cond (nil? v)                                "and there is none"
          (:private (meta v))                     "which is private to its file"
          (or (:macro (meta v)) (not (fn? f)))    "which is no function"
          at                                      (str "which comes in at " at " as " id ": wrap that")
          (= 'sim.plug home)                      "which holds all this together")))

(defn- number-tag [x] (when (instance? clojure.lang.IObj x) (#{'long 'double} (:tag (meta x)))))

(defn- typed
  "The form of one arity of a stand-in that takes and gives plain numbers where `args` do, and calls `f`."
  [f args]
  (let [names (mapv #(if (= '& %) % (with-meta (gensym "a") (when-let [tag (number-tag %)] {:tag tag}))) args)
        call  (if (some #{'&} names) `(apply ~f ~@(remove #{'&} names)) `(~f ~@names))
        tag   (number-tag args)]
    (list (with-meta names (when tag {:tag tag})) (if tag (list (symbol "clojure.core" (name tag)) call) call))))

(defn- stand-in
  "A function that calls `f`, to be called as what is in `v` now is: whoever has been compiled to hand it a plain long goes on so."
  [v f]
  (let [arglists (:arglists (meta v))]
    (if (some #(or (number-tag %) (some number-tag %)) arglists)
      (let [g (gensym "f")]
        ((binding [*ns* (the-ns 'sim.plug)] (eval `(fn [~g] (fn ~@(map #(typed g %) arglists))))) f))
      (fn
        ([] (f))
        ([a] (f a))
        ([a b] (f a b))
        ([a b c] (f a b c))
        ([a b c & more] (apply f a b c more))))))

(defn- set-root! [^clojure.lang.Var v f]
  (when-not (identical? f (.getRawRoot v)) (alter-var-root v (constantly f))))

(declare in-place!)

(defn- put! [sym call]
  (let [^clojure.lang.Var v (find-var sym), was (original (.getRawRoot v)), f (stand-in v call)]
    (.put stand-ins f was)
    (remove-watch v ::again)
    (set-root! v f)
    ;; whoever loads the file again brings a new one, and that is wrapped as the old one was
    (add-watch v ::again (fn [_ _ _ now] (when-not (identical? f now) (in-place!))))))

(defn- take-away! [sym]
  (when-let [^clojure.lang.Var v (when (find-ns (symbol (namespace sym))) (find-var sym))]
    (when (contains? (.getWatches v) ::again)
      (remove-watch v ::again)
      (set-root! v (original (.getRawRoot v))))))

(defonce ^:private changed (atom #{}))   ; the names of the functions with a stand-in

(defn in-place!
  "Have every function of the game be what is wrapped round it, and those that nobody wraps what they were."
  []
  (when-not *wait?*
    (let [{:keys [wraps]} (:function @plugged)
          now  (into {} (for [[sym all] wraps :when (and (seq all) (nil? (no-function sym @plugged)))]
                          [sym {:id sym :order after-the-core :owner (symbol (namespace sym))
                                :call (original (.getRawRoot ^clojure.lang.Var (find-var sym)))}]))]
      (when (or (seq now) (seq @changed))
        (set-point! :function #(assoc % :own now))
        (let [{:keys [by-id]} (:function @plugged)
              others (into {} (remove (fn [[sym {:keys [call]}]] (identical? call (:call (now sym))))) by-id)]
          (run! take-away! (remove others @changed))
          (doseq [[sym {:keys [call]}] others] (put! sym call))
          (reset! changed (set (keys others)))))))
  nil)

(defn- check-point! [point]
  (when-not (points point) (throw (ex-info (str "There is no point " point " to plug into") {:point point}))))

(defn- check-owner! [had owner point id]
  (when-let [other (:owner had)]
    (when (not= owner other)
      (throw (ex-info (str id " at " point " belongs to " other ", so " owner " cannot take it") {:point point :id id})))))

(defn add!
  "Plug `entry` in at `point`. Returns its :id."
  [point {:keys [id] :as entry}]
  (check-point! point)
  (when (= :function point) (throw (ex-info (str id " cannot be added at :function, as functions are there already: wrap one") {:point point :id id})))
  (let [missing (remove #(if (vector? %) (some (partial contains? entry) %) (contains? entry %)) (conj (first (points point)) :id))
        owner   (ns-name *ns*)]
    (when (seq missing)
      (throw (ex-info (str "What " owner " plugs in at " point " lacks " (vec missing)) {:point point :entry entry})))
    (set-point! point (fn [at-point]
                        (check-owner! (get-in at-point [:own id]) owner point id)
                        (cond-> (assoc-in at-point [:own id] (merge {:order after-the-core} entry {:owner owner}))
                          *wait?* (update :later (fnil conj #{}) id))))
    id))

(defn add-all!
  "Plug all of `more` in at `point`, numbered 10, 20, 30... in the order given."
  [point more]
  (doseq [[i entry] (map-indexed vector more)]
    (add! point (merge {:order (* 10 (inc (long i)))} entry))))

(defn wrap!
  "Change what the entry `target` at `point` does, whoever brought it, and whether it is there yet or not; or, at :function,
   what the function of that name does. `wrap` has
     :id        its own name
     :give ...  under the name of each function of the entry that it changes, a function that gets the one that was there and
                then all that this would get: (give before world pawn ctx)
     :order     of several round one entry, that with the lowest number is asked first, and has the others as its `before`;
                then by :id. 1000 if not given
     :instead?  true if it does not go by what was there. Then its functions get no `before`, and take the place of the entry's
                own, under all that others put round it. Of several such none holds, but the one that is chosen (`hold!`)
     :label     for :instead?, what comes of it, in a few words, as the player may have to choose: \"Nobody eats on a fast day\"
   Returns its :id."
  [point target {:keys [id instead? label] :as wrap}]
  (check-point! point)
  (let [owner  (ns-name *ns*)
        target (*called* target)
        fault! (fn [& words] (throw (ex-info (apply str "What " owner " wraps round " target " at " point " " words) {:point point :id id})))]
    (cond (nil? id)                                    (fault! "lacks an :id")
          (empty? (functions wrap))                    (fault! "changes nothing: it has no function, as :give")
          (not-every? fn? (vals (functions wrap)))     (fault! "has a " (some (fn [[k f]] (when-not (fn? f) k)) (functions wrap)) " that is not a function")
          (and instead? (not (string? label)))         (fault! "is there in its place, and has to say what comes of that, as :label \"Nobody eats on a fast day\""))
    (set-point! point (fn [at-point]
                        (check-owner! (get-in at-point [:wraps target id]) owner point id)
                        (assoc-in at-point [:wraps target id] (merge {:order after-the-core} wrap {:owner owner}))))
    (when (= :function point) (in-place!))
    id))

(defn wraps
  "All there are: [{:point :target :id :owner :order :instead? :label ...} ...]. If what one changes is not there to be changed,
   :lacks says what that is, the entry or a function of it, and :why, as \"and there is none\"."
  []
  (for [[point {:keys [own wraps]}] (sort-by key @plugged), [target all] (sort-by (comp str key) wraps), wrap (sort-by (juxt :order :id) (vals all))
        :let [entry (get own target), k (when entry (lacks entry wrap)), function? (= :function point)]]
    (cond-> (assoc wrap :point point :target target)
      (nil? entry) (assoc :lacks (if function? (str target) (str target " at " point))
                          :why   (or (when function? (no-function target @plugged)) "and there is none"))
      k            (assoc :lacks (str "a function " k " of " target " at " point) :why "and there is none"))))

(defn names-at
  "What there is to be wrapped at `point`: for whoever wrote `target`, which is not there, and meant another one."
  [point target]
  (if (= :function point)
    (when-let [n (some-> target namespace symbol find-ns)] (map #(symbol (str n) (str %)) (keys (ns-publics n))))
    (map :id (entries point))))

(defn hold!
  "Of wraps that would each be there in the place of an entry, let those in `chosen` hold, {[point target] id}, and no other."
  [chosen]
  (let [by-point (reduce-kv (fn [m [point target] id] (assoc-in m [point target] id)) {} chosen)]
    (swap! plugged (fn [all]
                     (reduce (fn [all point]
                               (if (= (by-point point) (get-in all [point :holds]))
                                 all
                                 (assoc all point (worked-out (assoc (all point) :holds (by-point point))))))
                             all (keys all)))))
  (in-place!))

(defn parts
  "Whose each function is that is plugged in: [{:what point :id :owner :f} ...], entries and what is wrapped round them."
  []
  (for [[point {:keys [own wraps]}] @plugged, {:keys [id owner] :as e} (concat (when-not (= :function point) (vals own)) (mapcat vals (vals wraps)))
        [_ f] e :when (fn? f)]
    {:what point :id id :owner owner :f f}))

(defn plugged-in
  "All that is plugged in now, to go back to it later (`back-to!`)."
  []
  @plugged)

(defn back-to!
  "Let what was plugged in `before` be all there is."
  [before]
  (reset! plugged before)
  (in-place!))

(defn take-out!
  "Unplug all that the namespaces `owners` have plugged in, entries and wraps."
  [owners]
  (let [theirs? (comp owners :owner val)
        others  (fn [m] (not-empty (into {} (remove theirs?) m)))
        without (fn [{:keys [own wraps] :as at-point}]
                  (if (some theirs? (concat own (mapcat val wraps)))
                    (let [own   (others own)
                          wraps (not-empty (into {} (keep (fn [[id all]] (when-let [all (others all)] [id all]))) wraps))
                          later (not-empty (into #{} (filter #(contains? own %)) (:later at-point)))]
                      (when (or own wraps)
                        (worked-out (cond-> (dissoc at-point :own :wraps :later :holds) own (assoc :own own) wraps (assoc :wraps wraps) later (assoc :later later)))))
                    at-point))]
    (swap! plugged (fn [all] (into {} (keep (fn [[point at-point]] (when-let [left (without at-point)] [point left]))) all))))
  (in-place!))

(defn remove!
  "Unplug `id` from `point`, an entry or a wrap: for the REPL and for tests."
  [point id]
  (set-point! point (fn [at-point] (-> at-point (update :own dissoc id) (update :wraps update-vals #(dissoc % id)))))
  (when (= :function point) (in-place!)))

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
