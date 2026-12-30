(ns sim.defs
  "The Def database: immutable game CONTENT, loaded from EDN at namespace-load,
   kept strictly separate from mutable game STATE (the world atom).

   Per docs/rimworld-engine-internals.md §3 this split is what makes our
   save/load a strict win over RimWorld's: defs NEVER enter the world map and
   are NEVER saved. State references a def by keyword (`:material :wood`, a
   `:grass` grid cell); the def is resolved here at *use* time.

   The registry is a `defonce` atom (like sim.schedule's system registry and
   the world atom): its identity survives `:reload`, but a top-level `(load!)`
   repopulates it from EDN on every load — so editing a def file and reloading
   picks the change up live. Defs being immutable-after-load is why reading them
   from this global inside the pure `tick` is morally a constant read, not
   mutable global state (see CLAUDE.md).

   A SYSTEM brings content of its own with `add-content!`, and changes that of others with
   `add-patches!`: {category {id {key value}}} is laid over what is there, see sim.changes. So a
   campfire can come to say that one can cook on it, and its file is not touched. A mod (sim.mods)
   does the same. IN WHICH ORDER they were added makes no difference: what is there follows from
   what was brought and by whom."
  (:require
   [clojure.edn        :as edn]
   [clojure.java.io    :as io]
   [clojure.spec.alpha :as s]
   [clojure.string     :as str]
   [sim.changes        :as changes]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Specs — one per def category. Checked at load; a bad entry fails fast with
;; an explain-str message naming the offending key.
;; ---------------------------------------------------------------------------

(s/def ::char      char?)
(s/def ::path-cost  (s/and number? #(<= 0.0 (double %))))   ; extra ticks to step into the cell, whoever walks
(s/def ::avoid-cost ::path-cost)                            ; terrain: counted when planning a route, not when walking it
(s/def ::passable? boolean?)
(s/def ::weight    (s/and number? pos?))
(s/def ::decay      (s/and number? #(<= 0.0 (double %) 1.0)))
(s/def ::seek-below (s/and number? #(<= 0.0 (double %) 1.0)))
(s/def ::color (s/coll-of (s/and number? #(<= 0.0 (double %) 1.0))
                          :kind vector? :count 3))

;; mining content lives on the rock terrain def (:stone): work to break it, the
;; stone it yields, and the floor it leaves. ::yield is shared with thing-defs.
(s/def ::mine-work  (s/and int? pos?))
(s/def ::mine-floor keyword?)
(s/def ::drop-chance (s/and number? #(< 0.0 (double %) 1.0)))   ; of a mined cell giving its :yield
(s/def ::opaque?    boolean?)                   ; rock fog: vision-blocking interior (sim.fog)
(s/def ::underground? boolean?)                 ; found only inside a mountain, so it is dark there (sim.gloom)
(s/def ::known?     boolean?)                   ; rock fog: but no secret to the colony, nor what is behind it
(s/def ::hides?     boolean?)                   ; rock fog: cannot be seen past, though it is no rock
(s/def ::holds-roof? boolean?)                  ; terrain or building: a support for the roof (sim.roof-support)
(s/def ::fertility  (s/and number? #(<= 0.0 (double %))))   ; how well plants grow in it; ordinary soil 1.0
;; ground decoration (sim.render.ground), all render-only content baked into the
;; terrain cache: green-pulled patch noise, edge-blend rank, and a decal table.
(s/def ::mottle?        boolean?)
(s/def ::blend-priority int?)                   ; higher paints its fringe over lower; absent = hard edge
(s/def ::waves          (s/and number? #(<= 0.0 (double %) 1.0)))   ; moving water, and how strong its waves are
(s/def ::wears          (s/and number? #(<= 0.0 (double %) 1.0)))   ; how much of a trail shows on it (trails.trails)
(s/def ::dirties?       boolean?)               ; boots get dirty on it (dirt.dirt)
(s/def ::lay-work       (s/and int? pos?))      ; ticks of labor to make another ground into it (groundwork.groundwork)
(s/def ::bed            keyword?)               ; terrain: what grows on it, and nothing else does; crop: the ground it wants
(s/def ::holds-snow?    boolean?)               ; does snow stay on it (snow.snow), true if not given
(s/def ::density        (s/and number? #(<= 0.0 (double %) 1.0)))   ; expected decals per cell
(s/def ::graphics       (s/coll-of keyword? :kind vector? :min-count 1))
(s/def ::clutter        (s/keys :req-un [::density ::graphics]))
(s/def ::terrain-entry  (s/keys :req-un [::passable?]
                                :opt-un [::path-cost ::avoid-cost ::char ::color ::graphic ::mine-work ::yield ::drop-chance ::mine-floor ::opaque?
                                         ::known? ::hides? ::underground? ::holds-roof? ::fertility
                                         ::mottle? ::blend-priority ::clutter ::waves ::wears ::dirties? ::holds-snow?
                                         ::reacts ::soaked? ::lay-work ::bed ::label]))
(s/def ::material-entry (s/keys :opt-un [::weight ::char ::reacts]))
(s/def ::seek-below-night ::seek-below)          ; rest: the threshold after dark
(s/def ::feed-below     ::seek-below)            ; food: others bring it to the bedridden from here
(s/def ::raw-below      ::seek-below)            ; food: hungry enough to eat it :raw?
(s/def ::refill         (s/and number? pos?))    ; rest: gained per rare tick asleep in a full-quality bed
(s/def ::share          (s/and number? #(<= 0.0 (double %) 1.0)))
(s/def ::slow           (s/and (s/coll-of (s/tuple ::share ::share) :kind vector?)
                               #(apply < (map first %))))   ; [below factor], lowest first
(s/def ::start          (s/tuple ::share ::share))          ; a new colonist's level, lowest and highest
(s/def ::hidden?        boolean?)                           ; not shown to the player
(s/def ::need-entry     (s/keys :req-un [::decay]
                                :opt-un [::seek-below ::seek-below-night ::feed-below ::raw-below ::refill
                                         ::slow ::start ::hidden?]))

(s/def ::kind        keyword?)                 ; open: adding :building is a data edit
(s/def ::ticker-type #{:never :rare :long})    ; closed: the scheduler's bands
(s/def ::move-ticks  (s/and number? pos?))
(s/def ::needs       (s/map-of keyword? (s/and number? #(<= 0.0 (double %) 1.0))))
(s/def ::material    keyword?)                 ; item thing-def -> materials.edn stuff ref
(s/def ::traits       (s/coll-of keyword? :kind set?))
(s/def ::skills       (s/map-of keyword? number?))
(s/def ::blocks-path? boolean?)
(s/def ::portal?      boolean?)                ; door: passable, but its own region (rooms boundary)
(s/def ::open-ticks   (s/and number? pos?))    ; door: ticks to swing fully open
(s/def ::size         (s/tuple (s/and int? pos?) (s/and int? pos?)))   ; building footprint [w h]
(s/def ::work-to-build (s/and int? pos?))                              ; construction: ticks of labor to finish a blueprint
(s/def ::cost         (s/map-of keyword? (s/and int? pos?)))           ; construction: material-keyword -> unit count (one item per unit)
;; --- plants: growing, coming up wild and being harvested (sim.flora, sim.job :chop) ---
(s/def ::grow-days      (s/and number? pos?))                          ; days of growing from nothing to full grown
(s/def ::fertility-min  ::fertility)                                   ; the poorest soil it grows in
(s/def ::fertility-sensitivity (s/and number? #(<= 0.0 (double %) 1.0)))   ; how much of the soil's :fertility tells
(s/def ::cluster-radius (s/and number? pos?))                          ; wild: "near one of its kind", in cells
(s/def ::cluster-weight (s/and number? pos?))                          ; wild: how much likelier it is there
(s/def ::wild           (s/keys :req-un [::share] :opt-un [::cluster-radius ::cluster-weight]))
;; --- crops: sown by hand (farming.farming, sim.job :sow) ---
(s/def ::sow-work       (s/and int? pos?))                             ; ticks of labor to sow one cell
(s/def ::needs-dark?    boolean?)                                      ; it grows under a roof, and only while it is dark there
(s/def ::sow-min-skill  (s/int-in 0 21))                               ; the Plants level it takes
(s/def ::frost-kills    (s/and (s/tuple number? number?) #(<= (double (first %)) (double (second %)))))
(s/def ::blocks-sowing? boolean?)                                      ; nothing can be sown beside it
(s/def ::blocks-roof?   boolean?)                                      ; must go before its cell can be roofed
(s/def ::yield        (s/map-of keyword? (s/and int? pos?)))           ; harvest: material-keyword -> unit count dropped
(s/def ::harvest-from (s/and number? #(<= 0.0 (double %) 1.0)))        ; harvest: :growth up to which it yields nothing
(s/def ::regrows-from (s/and number? #(< 0.0 (double %) 1.0)))         ; harvest: it is picked, not felled, and left at this :growth
(s/def ::delicate?    boolean?)                                       ; harvest: the unskilled may spoil it
(s/def ::work-to-chop (s/and int? pos?))                              ; harvest: ticks of chop labor to fell a tree
(s/def ::standable?   boolean?)   ; plant: one may stop in it, and store things there, whatever its :path-cost
(s/def ::gather-spot? boolean?)   ; building: people with nothing to do drift to it
(s/def ::standing?    boolean?)   ; render: join the y-sorted body pass (sim.render.zsort)
(s/def ::nutrition    (s/and number? pos?))   ; food: share of a full stomach in one unit
(s/def ::raw?         boolean?)               ; food: eaten only under the need's :raw-below
(s/def ::appeal       int?)                   ; food: how many cells further somebody goes for it
(s/def ::after-eating keyword?)               ; food: the memory it leaves, a thoughts.edn id
(s/def ::keeps-days   (s/and number? pos?))   ; item: days until it has spoiled; absent = for ever
(s/def ::work-to-deconstruct (s/and int? pos?))   ; building: to take it down; absent = :work-to-build
(s/def ::refund       (s/and number? #(<= 0.0 (double %) 1.0)))   ; building: share of its :cost given back then
(s/def ::stack-limit  (s/and int? pos?))      ; item: most units on one cell
(s/def ::holds-out    (s/and number? pos?))   ; how much damage it takes; absent = it takes none (sim.damage)
(s/def ::category     keyword?)   ; item: where it stands in the list of stock (sim.stock); open, like ::kind
(s/def ::label        string?)
;; --- buildings that DO something. Any building with the key plays the part, so a new
;; bed or bench is a data edit.
(s/def ::in        keyword?)                                           ; the category of the build menu
(s/def ::order     number?)                                            ; its place there
(s/def ::by        #{:line :span})                                     ; dragging builds one on every cell, or one along all of them
(s/def ::about string?)              ; what it is good for, for the build menu
(s/def ::one-of    string?)                                            ; several share a place in the menu, the name of that,
(s/def ::choice    string?)                                            ; and what this one is called there
(s/def ::architect (s/keys :req-un [::in ::order] :opt-un [::by ::one-of ::choice]))     ; the player can build it; the icon is :icon/<its id>, see `sign`
(s/def ::from-start?   boolean?)                                       ; buildable with no research (sim.research)
(s/def ::found-only?   boolean?)                                       ; nobody can build it: it was here before (sim.places)
(s/def ::open-work     (s/and int? pos?))                              ; a container: ticks to open it
(s/def ::on            (s/coll-of keyword? :kind set?))                ; the terrains it can be built on; absent = all one can walk on
(s/def ::says          string?)
(s/def ::when          keyword?)
(s/def ::ask-first     (s/keys :req-un [::says] :opt-un [::when]))     ; what the player is asked before it is taken down (sim.orders)
(s/def ::opens         keyword?)                                       ; the pane that opens when it is chosen (sim.ui.layout)
(s/def ::bench-for     keyword?)                                       ; the work type done at it
(s/def ::sleep-quality (s/and number? pos?))                           ; a bed: how fast one rests in it
(s/def ::heal-per-day  (s/and number? pos?))                           ; a bed: extra wound points healed a day lying in it

;; --- light emission: content read at USE time by the drawing (sim.render.lighting), and by
;; Phase D's smoke emitter, never copied onto an instance (nothing about a lit
;; thing changes per instance, so it has no business on every entity map).
(s/def ::radius    (s/and number? pos?))                          ; glow reach in CELLS
(s/def ::intensity (s/and number? #(< 0.0 (double %) 2.0)))       ; additive strength at full darkness
(s/def ::flame?    boolean?)                                      ; a fire: it flickers
(s/def ::smoke     (s/and number? pos?))                          ; how thickly it smokes, 1 = a campfire
(s/def ::light     (s/keys :req-un [::radius ::color] :opt-un [::intensity ::flame? ::smoke ::at-most]))
(s/def ::glow      ::light)                                         ; of a field that is ripe, many plants together (fungus.fungus)
;; --- warmth (sim.heat): so many :degrees on its cell every 10 ticks, while the cells round it are
;; colder than :until.
(s/def ::degrees   number?)
(s/def ::until     number?)
(s/def ::heat      (s/keys :req-un [::degrees ::until]))
(s/def ::holds     (s/and number? pos?))
;; --- how it takes the elements (sim.elements), on a thing, a material, or the ground
(s/def ::catches   (s/and number? #(<= 0.0 (double %))))
(s/def ::lights-at number?)
(s/def ::covers    ::share)                    ; ground: on how much of it there is something to burn
(s/def ::reacts    (s/keys :opt-un [::catches ::lights-at ::covers ::holds-out]))
(s/def ::soaked?   boolean?)                   ; ground: water
(s/def ::units     number?)
(s/def ::wet       (s/keys :req-un [::units]))
;; --- fuel (fuel.fuel): what it burns, how much of it it :holds, and goes through :per-day; the :graphic is
;; what it looks like while it does not burn. It burns :in-use? only, while somebody works at it, or all the time.
(s/def ::in-use?   boolean?)
(s/def ::fuel      (s/keys :req-un [::material ::holds ::per-day] :opt-un [::graphic ::in-use?]))
(s/def ::cave      (s/keys :req-un [::share ::group ::radius]))   ; a plant of caves (caves.caves)

(s/def ::thing-entry (s/keys :req-un [::kind ::ticker-type]
                             :opt-un [::label ::about ::architect ::from-start? ::found-only? ::on ::ask-first ::opens ::open-work ::bench-for ::sleep-quality ::heal-per-day ::nutrition ::raw? ::appeal ::after-eating ::keeps-days ::stack-limit
                                      ::move-ticks ::needs ::material ::traits ::skills ::graphic ::blocks-path? ::path-cost ::gather-spot? ::portal? ::open-ticks ::size ::standing? ::light ::heat ::wet ::reacts ::fuel ::cost ::work-to-build ::work-to-deconstruct ::refund ::category
                                      ::holds-out ::holds-roof? ::blocks-roof? ::blocks-sowing?
                                      ::sow-work ::sow-min-skill ::frost-kills ::bed ::needs-dark? ::glow
                                      ::grow-days ::fertility-min ::fertility-sensitivity ::wild ::cave ::yield ::harvest-from ::regrows-from ::delicate? ::work-to-chop ::standable?]))

;; --- graphic defs: sprite selection as content (the render-side axis) ---
(s/def ::image       string?)
(s/def ::draw-size   (s/tuple (s/and number? pos?) (s/and number? pos?)))
(s/def ::draw-offset (s/tuple number? number?))
(s/def ::grid        (s/tuple pos-int? pos-int?))        ; [cols rows] of equal cells in the image
;; How one of those cells is chosen (sim.render.graphic/cell-index).
(s/def ::pick        #{:seed :links :stack :stage :time :opened})
(s/def ::steps       (s/tuple pos-int? pos-int?))        ; :stack: from how many on it is a few, and a pile
(s/def ::foot ::share)                                   ; how far up its cell it touches the ground
(s/def ::sprout-size ::share)                            ; a plant: how big a sprout is drawn, to a grown one
(s/def ::fps         (s/and number? pos?))
;; Does this decal bear nectar? The ambient-life layer (sim.render.particles)
;; anchors butterflies at :nectar? clutter, so which art attracts them is
;; CONTENT, not a naming convention baked into render code.
(s/def ::nectar?     boolean?)
(s/def ::whole?      boolean?)                  ; one picture for the whole footprint
(s/def ::cover       keyword?)                  ; the graphic drawn over a bed's sleeper
(s/def ::graphic     keyword?)                  ; a thing/terrain def's graphic ref
(s/def ::facings     (s/map-of #{:south :east :north :west} (s/keys :req-un [::image])))

(s/def ::graphic-entry
  (s/and (s/keys :req-un [::image]
                 :opt-un [::draw-size ::draw-offset ::grid ::pick ::steps ::foot ::sprout-size ::fps ::facings ::nectar?
                          ::whole? ::cover])
         #(= (contains? % :grid) (contains? % :pick))))   ; a grid needs a chooser, and only a grid does

;; --- pawn-generation content: names, traits, skills, backstories (sim.pawngen) ---
(s/def ::names      (s/coll-of string? :kind vector? :min-count 1))
(s/def ::name-pool  (s/keys :req-un [::names]))

;; (::label is defined with the thing-defs above.)
(s/def ::scale        keyword?)   ; traits on one scale exclude each other
(s/def ::damage-factor (s/and number? pos?))   ; the share of a blow that gets through
(s/def ::mood-offset  (s/and number? #(<= -1.0 (double %) 1.0)))
(s/def ::stat-offsets (s/map-of keyword? number?))
(s/def ::trait-entry  (s/keys :req-un [::label ::weight]
                              :opt-un [::scale ::mood-offset ::stat-offsets ::damage-factor]))

(s/def ::governs     (s/coll-of keyword? :kind set?))
(s/def ::speed       (s/tuple (s/and number? pos?) (s/and number? pos?)))        ; at level 0, and per level
(s/def ::capacities  (s/map-of keyword? (s/and number? #(<= 0.0 (double %) 1.0))))  ; body capacity -> weight
(s/def ::xp          (s/and number? pos?))
(s/def ::by-level    (s/coll-of (s/and number? #(<= 0.0 (double %) 1.5)) :kind vector? :min-count 1))
(s/def ::success     (s/keys :req-un [::by-level ::capacities]))
(s/def ::skill-entry (s/keys :req-un [::label] :opt-un [::governs ::speed ::capacities ::xp ::success]))

(s/def ::slot            #{:childhood :adulthood})
(s/def ::title           string?)
(s/def ::skill-gains     (s/map-of keyword? int?))
(s/def ::ideas           (s/coll-of keyword? :kind vector?))   ; research nodes this person has an idea about
(s/def ::backstory-entry (s/keys :req-un [::slot ::title] :opt-un [::skill-gains ::ideas]))

;; --- memory thoughts: stored, decaying mood memories (sim.mood) ---
(s/def ::duration (s/and int? pos?))                                   ; thought lifetime in ticks
(s/def ::stack-limit pos-int?)                                          ; how many of it add up (absent: 1)
(s/def ::stack-falloff (s/and number? #(<= 0.0 (double %) 1.0)))              ; what each weighs against the one before
(s/def ::says     string?)                                             ; what explains it to the player
(s/def ::thought-entry (s/keys :req-un [::label ::mood-offset] :opt-un [::duration ::stack-limit ::stack-falloff ::says]))

;; --- bodies + hediffs (sim.health) ---
(s/def ::coverage    (s/and number? pos?))
(s/def ::hp          pos-int?)
(s/def ::tags        (s/coll-of keyword? :kind set?))
(s/def ::part-entry  (s/keys :req-un [::label ::coverage ::hp]
                             :opt-un [::tags ::vital? ::inside ::core? ::skin? ::top? ::bleed]))
(s/def ::bleed       (s/and number? #(not (neg? (double %)))))   ; how much faster a wound here bleeds
(s/def ::vital?      boolean?)
(s/def ::inside      keyword?)                                   ; an organ: the part around it
(s/def ::core?       boolean?)
(s/def ::skin?       boolean?)
(s/def ::top?        boolean?)
(s/def ::parts       (s/map-of keyword? ::part-entry))
(s/def ::body-entry  (s/keys :req-un [::parts]))
(s/def ::pain-per-sev  (s/and number? #(not (neg? (double %)))))
(s/def ::bleed-per-day (s/and number? #(not (neg? (double %)))))
(s/def ::on-skin       keyword?)
(s/def ::overkill      (s/tuple number? number?))
(s/def ::per-day       (s/and number? pos?))
(s/def ::from          ::share)
(s/def ::consciousness (s/and number? #(<= -1.0 (double %) 0.0)))
(s/def ::moving        ::consciousness)
(s/def ::manipulation  ::consciousness)
(s/def ::pain          ::share)
(s/def ::at-most       ::share)
(s/def ::hunger        (s/and number? #(not (neg? (double %)))))
(s/def ::stages        (s/and (s/coll-of (s/keys :req-un [::from ::label]
                                                 :opt-un [::hunger ::consciousness ::moving ::manipulation ::pain ::at-most])
                                         :kind vector? :min-count 1)
                              #(apply < (map :from %))))
(s/def ::death-letter  keyword?)
(s/def ::hediff-entry  (s/keys :req-un [::label]
                               :opt-un [::pain-per-sev ::bleed-per-day ::on-skin ::overkill
                                        ::per-day ::stages ::death-letter ::says]))

;; --- letters: stored event notifications (sim.letters) ---
(s/def ::body     string?)
(s/def ::envelope #{:good :neutral :threat})
(s/def ::short    string?)                                              ; in a list: "{subject} died"
(s/def ::advice   string?)
(s/def ::pauses?  boolean?)                                             ; the game stops when it comes
(s/def ::letter-entry (s/keys :req-un [::label] :opt-un [::body ::advice ::envelope ::short ::pauses?]))

;; --- storyteller pacing + incident pool (sim.storyteller) ---
(s/def ::curve        (s/coll-of (s/tuple number? number?) :kind vector? :min-count 2))   ; [x y] points, x rising
(s/def ::mtb-ticks    pos-int?)
(s/def ::factor       (s/and number? (complement neg?)))
(s/def :sim.defs.clock/kind keyword?)                                   ; the rest is for sim.rhythm to say
(s/def :sim.defs.clock/of   #{:danger :calm})
(s/def :sim.defs.clock/size (s/tuple ::factor ::factor))
(s/def ::clocks       (s/coll-of (s/keys :req-un [:sim.defs.clock/kind] :opt-un [:sim.defs.clock/of :sim.defs.clock/size])
                                 :kind vector? :min-count 1))
(s/def ::taste        (s/map-of keyword? ::factor))
(s/def ::bends        (s/map-of keyword? keyword?))
(s/def ::newcomer-least  ::factor)
(s/def ::rest-after-loss nat-int?)
(s/def ::patience        ::factor)
(s/def ::who     string?)                                               ; what the player reads of them
(s/def ::rule    string?)
(s/def ::arrives string?)
(s/def ::leaves  string?)
(s/def ::settle-ticks pos-int?)
(s/def ::wanted-by-colonists ::curve)
(s/def ::newcomer-share      ::curve)
(s/def ::usual?      boolean?)                                          ; the one a new game has, if the player says nothing
(s/def ::storyteller-entry
  (s/keys :req-un [::label ::who ::rule ::clocks ::wanted-by-colonists ::newcomer-share ::settle-ticks]
          :opt-un [::taste ::bends ::newcomer-least ::rest-after-loss ::patience ::arrives ::leaves ::order ::usual?]))
(s/def ::newcomer?     boolean?)
(s/def ::min-refire    pos-int?)
(s/def ::answer-within pos-int?)
(s/def ::contents      (s/map-of keyword? (s/and number? pos?)))
(s/def ::budget        (s/tuple (s/and number? pos?) (s/and number? pos?)))
(s/def ::stack         (s/tuple pos-int? pos-int?))
(s/def ::max-stacks    pos-int?)
(s/def ::lasts         (s/tuple pos-int? pos-int?))
(s/def ::end-letter    keyword?)
(s/def ::danger        #{:great :lesser})
(s/def ::by-size       (s/map-of keyword? ::curve))
(s/def ::mildly        (s/keys :req-un [:sim.defs.mildly/below :sim.defs.mildly/letter]))
(s/def :sim.defs.mildly/below  (s/and number? pos?))
(s/def :sim.defs.mildly/letter keyword?)
(s/def ::not-during    (s/coll-of keyword? :kind set?))
(s/def :sim.defs.own-rate/from nat-int?)
(s/def ::own-rate      (s/keys :req-un [:sim.defs.own-rate/from ::mtb-ticks]))
(s/def ::incident-entry
  (s/and (s/keys :req-un [::label]
                 :opt-un [::weight ::own-rate ::newcomer? ::min-refire ::answer-within ::contents ::budget ::stack
                          ::max-stacks ::lasts ::end-letter ::not-during ::danger ::by-size ::mildly])
         #(not= (contains? % :weight) (contains? % :own-rate))))   ; in the common draw, or by a clock of its own

;; --- scripts: what an area on the map sets off (sim.trigger). Which actions there are is
;; for sim.trigger/act to say.
(s/def ::do        keyword?)
(s/def ::does      (s/coll-of (s/keys :req-un [::do]) :kind vector? :min-count 1))
(s/def ::fires     #{:entered :seen})
(s/def ::gone-when #{:seen :roofless})
(s/def ::under-roof? boolean?)
(s/def ::fact      (s/keys :req-un [::kind]))
(s/def ::script-entry (s/keys :req-un [::fires ::does] :opt-un [::gone-when ::under-roof? ::fact]))

;; --- places: what a new map has that nobody of the colony put there (sim.places) ---
(s/def ::span      (s/and (s/tuple nat-int? nat-int?) #(apply <= %)))
(s/def ::sides     ::span)
(s/def ::caskets   ::span)
(s/def ::standing  (s/and (s/tuple ::share ::share) #(apply <= %)))
(s/def ::floor     ::share)
(s/def ::planted   ::share)
(s/def ::roofed?   boolean?)
(s/def ::grave?    boolean?)
(s/def ::sealed?   boolean?)
(s/def ::notes     string?)
(s/def ::soil      keyword?)
(s/def ::wall      keyword?)
(s/def ::plants    (s/coll-of keyword? :kind vector? :min-count 1))
(s/def ::sizes     (s/coll-of ::size :kind vector? :min-count 1))
(s/def ::sleepers  (s/map-of #{:empty :well :hurt :dead} pos?))
(s/def ::rolls     pos-int?)
(s/def ::crate     (s/keys :req-un [::contents ::budget ::stack ::max-stacks ::rolls] :opt-un [::notes]))
(s/def ::script    keyword?)
(s/def ::around    nat-int?)
(s/def ::scripts   (s/coll-of (s/keys :req-un [::script ::around]) :kind vector? :min-count 1))
(s/def ::place-entry
  (s/or :sealed (s/and #(:sealed? %)
                       (s/keys :req-un [::sizes ::wall ::caskets ::sleepers ::crate ::scripts] :opt-un [::sealed?]))
        :ruin   (s/and #(not (:sealed? %))
                       (s/keys :req-un [::sides ::standing ::floor ::scripts]
                               :opt-un [::roofed? ::soil ::plants ::planted ::grave? ::crate]))))

;; --- looks: the parts and colors a colonist is composed from (sim.look rolls,
;; sim.art.person draws). Path strings are checked by the art tests, not here.
(s/def ::layer  keyword?)
(s/def ::rgb    (s/tuple (s/int-in 0 256) (s/int-in 0 256) (s/int-in 0 256)))
(s/def ::gender #{:male :female})
(s/def ::widths (s/tuple pos? pos? pos?))
(s/def ::marks  (s/or :part (s/coll-of vector?) :garment (s/map-of #{:south :east :north} (s/coll-of vector?))))
(s/def ::shape  string?)
(s/def ::view   (s/or :path string? :drawing (s/keys :opt-un [::shape ::marks])))
(s/def ::south  ::view)
(s/def ::east   ::view)
(s/def ::north  ::view)
(s/def ::brim   number?)                                               ; a hat: how far down hair is under it
(s/def ::grow   number?)                                               ; how much wider it is than the body,
(s/def :sim.defs.look/from number?)                                    ; which it covers from here
(s/def :sim.defs.look/to   number?)                                    ; to here,
(s/def ::flare  number?)                                               ; how much wider still below the waist
(s/def ::open   (s/map-of #{:south :east :north} string?))             ; what is cut away
(s/def ::pattern keyword?)
(s/def ::look-entry
  (s/keys :req-un [::layer]
          :opt-un [::weight ::gender ::rgb ::widths ::marks ::south ::east ::north ::brim ::flare ::open ::pattern ::grow
                   :sim.defs.look/from :sim.defs.look/to]))

;; --- research (sim.research). What one def says about ANOTHER (does the unlocked
;; thing exist, do prerequisites loop) is sim.research-checks' job, not a spec's.
(s/def ::question string?)
(s/def ::tier-entry (s/keys :req-un [::label ::question]))
(s/def ::tier     pos-int?)
(s/def ::points   pos-int?)
(s/def ::requires (s/coll-of keyword? :kind vector?))
(s/def ::unlocks  (s/coll-of keyword? :kind vector?))
(s/def ::deed     keyword?)
(s/def ::hint     string?)
(s/def ::story    string?)
(s/def ::how      string?)
(s/def ::count    pos-int?)
(s/def ::idea     (s/keys :req-un [::deed ::hint ::story ::count]))
(s/def ::research-entry
  (s/keys :req-un [::label ::tier ::points ::unlocks] :opt-un [::requires ::idea ::how]))

;; --- the sides people are on (entity/faction). The colony itself needs no def.
;; :label is what ONE of them is called, and what the player reads below their name; :plural is
;; all of them, :about a word on who they are. :dress is what every one of them wears, laid
;; over their own look (sim.look key -> looks.edn id). :goods is what they have a lot of and
;; may give away, item -> the worth of one in silver. :peaceful? ones want nothing of ours.
(s/def ::plural        string?)
(s/def ::about         string?)
(s/def ::dress         (s/map-of keyword? keyword?))
(s/def ::goods         ::contents)
(s/def ::peaceful?     boolean?)
(s/def ::faction-entry (s/keys :req-un [::label] :opt-un [::plural ::about ::dress ::goods ::peaceful?]))

;; --- what the interface explains (sim.ui.says) ---
(s/def ::topic-entry (s/keys :req-un [::title ::says]))

;; --- single tuning numbers that belong to no one thing ---
(s/def ::value      number?)
(s/def ::rule-entry (s/keys :req-un [::value]))

(def ^:private entry-spec
  "Category -> the spec each of its entries must satisfy."
  {:terrain   ::terrain-entry
   :material  ::material-entry
   :need      ::need-entry
   :thing     ::thing-entry
   :thought   ::thought-entry
   :graphic   ::graphic-entry
   :name-pool ::name-pool
   :trait     ::trait-entry
   :skill     ::skill-entry
   :backstory ::backstory-entry
   :storyteller ::storyteller-entry
   :incident    ::incident-entry
   :letter    ::letter-entry
   :script    ::script-entry
   :place     ::place-entry
   :body      ::body-entry
   :hediff    ::hediff-entry
   :look      ::look-entry
   :research  ::research-entry
   :tier      ::tier-entry
   :rule      ::rule-entry
   :faction   ::faction-entry
   :topic     ::topic-entry})

;; ---------------------------------------------------------------------------
;; Default content sources. Category -> ordered resource paths; later files win
;; via merge. The seq is the seam for future mod packs (append their dirs).
;; ---------------------------------------------------------------------------

(def default-sources
  {:terrain   ["defs/terrain.edn"]
   :material  ["defs/materials.edn"]
   :need      ["defs/needs.edn"]
   :thing     ["defs/things.edn"]
   :thought   ["defs/thoughts.edn"]
   :graphic   ["defs/graphics.edn"]
   :name-pool ["defs/names.edn"]
   :trait     ["defs/traits.edn"]
   :skill     ["defs/skills.edn"]
   :backstory ["defs/backstories.edn"]
   :storyteller ["defs/storytellers.edn"]
   :incident    ["defs/incidents.edn"]
   :letter      ["defs/letters.edn"]
   :body      ["defs/bodies.edn"]
   :hediff    ["defs/hediffs.edn"]
   :look      ["defs/looks.edn"]
   :research  ["defs/research.edn"]
   :tier      ["defs/tiers.edn"]
   :rule      ["defs/rules.edn"]
   :topic     ["defs/topics.edn"]
   :script    ["defs/scripts.edn"]
   :place     ["defs/places.edn"]})

(def ^:const ^:private default-decay
  "Fallback decay rate for a need lacking a def (keeps decay graceful, never 0)."
  0.0125)

;; ---------------------------------------------------------------------------
;; The registry. defonce so the atom identity survives reloads; the top-level
;; (load!) at the bottom repopulates it from EDN on every ns load.
;; ---------------------------------------------------------------------------

(defonce ^:private db (atom {}))

;; ---------------------------------------------------------------------------
;; Loading + validation
;; ---------------------------------------------------------------------------

(defonce ^:private added
  ;; what systems brought along: {:content {path from} :patches {path from} :specs {category spec}}, for `from` see add-content!
  (atom {:content {} :patches {} :specs {}}))

(defonce ^:private said (atom {}))           ; {:picks :trusted}, what the player wants where mods disagree, see sim.changes
(defonce ^:private of-changes (atom {}))     ; {:unmet :clashes :decided} of the last load!

(defn- absolute? [path] (.isAbsolute (io/file path)))

(defn- with-pictures
  "`content` from the `file` of a mod (sim.mods), with the pictures that lie in the mod named by their full path."
  [content ^java.io.File file]
  (let [root  (first (filter #(.isFile (io/file % "mod.edn")) (take-while some? (iterate #(.getParentFile ^java.io.File %) (.getParentFile file)))))
        found (fn [image] (let [f (io/file root image)] (if (and root (.isFile f)) (.getPath f) image)))
        full  (fn [x] (cond-> x (string? (:image x)) (update :image found)))]
    (cond-> content
      (map? (:graphic content))
      (update :graphic update-vals (fn [g] (cond-> (full g) (map? (:facings g)) (update :facings update-vals full)))))))

(defn- read-resource
  "Read a single EDN map from a resource on the classpath, or from a file if the path is absolute, with `how` on top if
   it is written in another way. Throws if missing."
  [resource-path & [{:keys [how readers]}]]
  (if-let [r (if (absolute? resource-path)
               (let [f (io/file resource-path)] (when (.exists f) f))
               (io/resource resource-path))]
    (cond-> (try (edn/read-string {:readers (or readers {})} (slurp r))
                 (catch Exception e (throw (ex-info (str resource-path " cannot be read: " (ex-message e)) {:resource resource-path} e))))
      how                       (how)
      (absolute? resource-path) (with-pictures r))
    (throw (ex-info (str "Def resource not found on classpath: " resource-path)
                    {:resource resource-path}))))

(def ^:dynamic *code-to-come?*
  "True while a mod is being loaded, as its content comes before its code: it may have entries of a category that only the
   code will speak for (add-category!). Whoever sets this calls load! afterwards, and then there has to be one."
  false)

(defn- validate-category!
  "Validate every entry in `m` against its category spec. Returns `m` on
   success; throws ex-info (with the spec's explain-str) on the first bad entry."
  [category m]
  (let [spec (or (entry-spec category)
                 (get-in @added [:specs category])
                 (when *code-to-come?* any?)
                 (throw (ex-info (str "There is no category " category " of defs") {:category category :key (ffirst m)})))]
    (doseq [[k entry] m]
      (when-not (s/valid? spec entry)
        (throw (ex-info (str "Invalid " category " def " k ": " (s/explain-str spec entry))
                        {:category category :key k :entry entry}))))
    m))

(defn load-sources!
  "Reset the registry from `sources`: a map of category -> seq of already-read
   entry-maps. Within a category the maps are merged left-to-right (later wins —
   the mod seam). Each merged entry is spec-validated; an invalid entry throws
   before the registry is touched. Returns the new registry."
  [sources]
  (reset! db
          (reduce-kv (fn [acc category maps]
                       (assoc acc category
                              (validate-category! category (apply merge maps))))
                     {} sources)))

(defn- read-all [path-map]
  (update-vals path-map #(mapv read-resource %)))

(defn- with-content
  "`sources` with those in the content file at `path` added."
  [sources [path from]]
  (reduce-kv (fn [m category entries]
               (when-let [taken (some (fn [had] (some #(when (contains? had %) %) (keys entries))) (m category))]
                 (throw (ex-info (str path " has a " category " " taken ", but there is one already")
                                 {:path path :category category :id taken})))
               (update m category (fnil conj []) entries))
             sources
             (read-resource path from)))

(defn- by-whom
  "The files `brought`, {path from}, in an order that hangs on what they are called, or for mods on what the mod is, and
   never on what came first."
  [brought]
  (sort-by (fn [[path {:keys [name mod?]}]] [(boolean mod?) (absolute? path) (if mod? name "") path]) brought))

(defn- wrong
  "Why `entry` cannot be the def `id` of `category`, or nil."
  [category id entry]
  (let [spec (or (entry-spec category) (get-in @added [:specs category]) any?)]
    (when-not (s/valid? spec entry) (str "Invalid " category " def " id ": " (s/explain-str spec entry)))))

(defn- changed
  "[content told] with the patches in the files `brought` laid over the content, see sim.changes."
  [[content told] brought]
  (if (empty? brought)
    [content told]
    (let [changes (for [[path {:keys [name needs] :as from}] (by-whom brought)]
                    {:by name :needs (set needs) :says (read-resource path (assoc from :readers changes/readers))})
          {:keys [content] :as laid} (changes/laid content changes @said wrong)]
      [content (merge-with into told (dissoc laid :content))])))

(defn load!
  "Reset the registry from EDN resources. No-arg loads the bundled defs; the
   1-arg form takes a category -> resource-paths map (e.g. to add mod files).
   With no argument also what systems brought (add-content!), and then what they change
   (add-patches!). Returns the new registry."
  ([] (let [{:keys [content patches]} @added
            {ours false, of-mods true} (group-by (comp boolean :mod? val) patches)
            all            (update-vals (reduce with-content (read-all default-sources) (by-whom content)) (partial apply merge))
            ;; what the game itself changes is how it is, before any mod changes it
            [content told] (reduce changed [all {:unmet [] :clashes [] :decided []}] [ours of-mods])
            loaded         (load-sources! (update-vals content vector))]
        (reset! of-changes told)
        loaded))
  ([path-map] (load-sources! (read-all path-map))))

(defn brought
  "Everything that systems and mods have brought so far. To go back to it later, see `back-to!`."
  []
  @added)

(defn back-to!
  "Forget what was brought since `before` (`brought`)."
  [before]
  (reset! added before)
  (load!)
  nil)

(defn- bring! [f & args]
  (let [before (brought)]
    (apply swap! added f args)
    (try (load!)
         (catch Throwable e (reset! added before) (throw e))))
  nil)

(defn add-content!
  "Load the content of a system as well, now and at every load!: the resource at `path` is a
   map {category {id entry}}. An id that somebody else has already is an error. `from` says whose it is, {:name :mod? :how}:
   the name of the mod or part of the game, whether it is a mod of the player's, and (how map), which makes such a map of
   one that is written otherwise (sim.plain)."
  ([path] (add-content! path {:name (str (ns-name *ns*))}))
  ([path from] (bring! assoc-in [:content path] from)))

(defn add-patches!
  "Lay what is in the files `patches`, {path from}, over the content, now and at every load!, see sim.changes. `from` is as for
   add-content!, with :needs, the names of all that it builds on. Those of mods come over the game as it is with those of
   its own. What they are about and is not there is in `unmet`, and what they disagree about in `clashes`."
  [patches]
  (bring! update :patches merge patches))

(defn add-patch!
  "Lay the patch at `path` over the content. It belongs to the namespace *ns*."
  [path]
  (add-patches! {path {:name (str (ns-name *ns*))}}))

(defn unmet
  "[{:by :category :id} ...]: what patches would change, and is not there."
  []
  (:unmet @of-changes []))

(defn clashes
  "[{:at :wants} ...]: what patches disagree about, so that it is as it was, see sim.changes."
  []
  (:clashes @of-changes []))

(defn decided
  "[{:at :wants :holds} ...]: what patches disagree about, and is settled by what the player said (`choose!`)."
  []
  (:decided @of-changes []))

(defn choose!
  "Let `what`, {:picks {path name} :trusted #{name}}, settle what mods disagree about, now and at every load!."
  [what]
  (let [before @said]
    (reset! said (or what {}))
    (try (load!) (catch Throwable e (reset! said before) (throw e))))
  nil)

(defn brought-by
  "The name of whoever brought the def `id` of `category` (add-content!), or nil if it is the game's own or is not there."
  [category id]
  (some (fn [[path from]] (when (contains? (get (read-resource path from) category) id) (:name from))) (:content @added)))

(defn remove-content!
  "Undo add-content! or add-patch!: for the REPL and for tests."
  [path]
  (swap! added #(-> % (update :content dissoc path) (update :patches dissoc path)))
  (load!)
  nil)

(defn spec-of
  "The spec that each entry of `category` satisfies."
  [category]
  (or (entry-spec category) (get-in @added [:specs category])))

(defn categories "All categories of defs there are." [] (keys @db))

(defn added-categories "Those that systems have brought (add-category!)." [] (keys (:specs @added)))

(defn read-content "What is in the content file at `path`, {category {id entry}}." [path] (read-resource path))

(defn add-keys!
  "Let content that somebody else has the spec of have more keys: `specs`, {key spec}, in the maps at `path`, which begins
   with the category: [:incident], [:script :does]. For whoever reads such keys. Nothing is refused for want of
   this, but the check over all content (sim.content-check) reports a key that nobody has spoken for."
  [path specs]
  (swap! added update-in [:keys path] merge specs)
  nil)

(defn added-keys "{key spec} that others have added at `path`." [path] (get-in @added [:keys path]))

(defn add-leads!
  "Say what it is that `leads` lead to: {path what}, for the check over all content (sim.content-check), which reports an id
   that leads nowhere. See there for how both are written."
  [leads]
  (swap! added update :leads merge leads)
  nil)

(defn added-leads [] (:leads @added))

(defn add-category!
  "Let there be defs of `category`, each of which must satisfy `spec`. For a system with a
   kind of content that nobody had before; read it with `entry` and `all`."
  [category spec]
  (swap! added assoc-in [:specs category] spec)
  nil)

;; ---------------------------------------------------------------------------
;; Lookups — use-time reads. Graceful fallback so a dangling reference degrades
;; rather than crashes (terrain mirrors the old sim.tile/terrain-info default).
;; ---------------------------------------------------------------------------

(defn ids
  "The set of def ids (keys) registered under `category`; empty set if unknown."
  [category]
  (set (keys (get @db category))))

(defn content
  "All there is, {category {id entry}}: the same object until content is loaded anew. So what
   is worked out from defs may be kept for as long as this is."
  []
  @db)

(defn entry
  "Def `k` of `category`, or nil."
  [category k]
  (get-in @db [category k]))

(defn terrain
  "Terrain def for `k`; unknown keys fall back to the :grass entry."
  [k]
  (let [t (:terrain @db)]
    (or (get t k) (get t :grass))))

(def ^:private default-color
  "Neutral grey for a terrain def lacking a :color (graceful, never crashes)."
  [0.5 0.5 0.5])

(defn terrain-color
  "Base [r g b] color for terrain `k`. Unknown terrain falls back to grass
   (via `terrain`); a def with no :color falls back to neutral grey."
  [k]
  (:color (terrain k) default-color))

(defn material
  "Material def for `k`, or nil."
  [k]
  (get-in @db [:material k]))

(defn need
  "Need def for `k`, or nil."
  [k]
  (get-in @db [:need k]))

(defn need-decay
  "What need `k` loses per rare tick at `level`: its rate (the default one for a need with
   no def), or the share of it that its :slow bands leave."
  ^double [k level]
  (let [{:keys [decay slow]} (need k)
        band (first (filter (fn [[below _]] (< (double level) (double below))) slow))]
    (* (double (or decay default-decay))
       (double (or (second band) 1.0)))))

(defn thing
  "Thing-def (construction template) for type `k`, or nil. Unlike the terrain/
   material use-time lookups (which fall back), a nil here means an undefined
   type: callers that CONSTRUCT from a def-id treat it as an error (see
   sim.entity/make-thing's fail-fast)."
  [k]
  (get-in @db [:thing k]))

(defn sign
  "The graphic that stands for the building `k` on a button: :icon/wall for :wall, or :drum/icon-big for :drum/big, if there
   is one, else how it looks."
  [k]
  (let [icon (if-let [mod (namespace k)] (keyword mod (str "icon-" (name k))) (keyword "icon" (name k)))]
    (if (entry :graphic icon) icon (:graphic (thing k)))))

(defn thing-label
  "What the player reads for thing `k`: the def's :label, else its id in words."
  ^String [k]
  (or (:label (thing k))
      (str/capitalize (str/replace (name k) "-" " "))))

(defn thought
  "Memory-thought def for `k`, or nil. A use-time read (sim.mood): an unknown
   thought contributes no mood and never expires-by-duration, so a dangling
   reference degrades rather than crashes."
  [k]
  (get-in @db [:thought k]))

(defn graphic
  "Graphic def for `k`, or nil. A use-time render-path read: a missing graphic
   degrades in the layer (skip / fallback), never crashes (contrast make-thing's
   construction fail-fast)."
  [k]
  (get-in @db [:graphic k]))

(defn all
  "The whole {id -> entry} map registered under `category` (nil if unknown).
   Used by sim.pawngen to enumerate/filter a category (e.g. backstories by slot)."
  [category]
  (get @db category))

(defn look
  "Colonist part or color `k` (sim.look), or nil."
  [k]
  (get-in @db [:look k]))

(defn name-pool
  "Name pool `k` (:male/:female/:family) -> {:names [...]}, or nil."
  [k]
  (get-in @db [:name-pool k]))

(defn trait
  "Trait def for `k`, or nil."
  [k]
  (get-in @db [:trait k]))

(defn skill
  "Skill def for `k`, or nil."
  [k]
  (get-in @db [:skill k]))

(defn backstory
  "Backstory def for `k`, or nil."
  [k]
  (get-in @db [:backstory k]))

(defn storyteller
  "Storyteller (pacing) def for `k`, or nil. A nil storyteller means the
   director never fires (a quiet sandbox), so a dangling ref degrades."
  [k]
  (get-in @db [:storyteller k]))

(defn incident
  "Incident def for `k`, or nil."
  [k]
  (get-in @db [:incident k]))

(defn letter
  "Letter def for `k`, or nil. A use-time read (sim.letters): an unknown def
   degrades to a neutral envelope and empty body, so a dangling ref shows a
   bland letter rather than crashing."
  [k]
  (get-in @db [:letter k]))

(defn script
  "Script `k` (scripts.edn), or nil: what an area on the map sets off."
  [k]
  (get-in @db [:script k]))

(defn place
  "Place `k` (places.edn), or nil: a ruin or a vault of a new map."
  [k]
  (get-in @db [:place k]))

(defn research
  "Research node `k` (research.edn), or nil."
  [k]
  (get-in @db [:research k]))

(defn tier
  "Research tier `n` (tiers.edn), or nil."
  [n]
  (get-in @db [:tier n]))

(defn rule
  "The tuning number `k` (rules.edn); 0.0 when there is none."
  ^double [k]
  (double (get-in @db [:rule k :value] 0.0)))

(defn body
  "Body def (part table) for body-type `k`, or nil."
  [k]
  (get-in @db [:body k]))

(defn hediff
  "Hediff (health-diff kind) def for `k`, or nil. A use-time read: an unknown
   hediff contributes no pain and no bleeding, so a dangling ref degrades."
  [k]
  (get-in @db [:hediff k]))

;; ---------------------------------------------------------------------------
;; Populate at load. Define-before-use: everything above must exist first
;; (clj -M compiles top-to-bottom in one pass — see CLAUDE.md cold-start note).
;; ---------------------------------------------------------------------------

(load!)
