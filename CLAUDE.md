# sim, RimWorld-style colony simulation

Clojure 1.12 on JVM. Desktop-only. The core is in `src/sim`, namespaces `sim.*`.
FEATURES are in `builtin`, one folder each, written as mods are (`builtin/own-mods.md`): namespace `<folder>.<file>`, with their
content, pictures and tests beside them. Nothing in `src` may name one, and one names another only if its `mod.edn` `:needs` it
(`sim.layers-test`). A new feature is a new folder there. If the core cannot do what it needs, add a point to the core first.

## Core rules follow RimWorld

For any core rule or behavior (healing, needs, mood, work, combat...) RimWorld's own is
the default. Look the real one up before writing or tuning a number, and keep rates per
DAY: its day is 60,000 ticks and ours 30,000, and both last about 1000 real seconds. Say
where we differ and why.

## Loop & timing model (vocabulary, use these terms)

- **Game loop**: the textbook per-frame cycle `input → update → render`. We
  SPLIT it across two threads (world atom = hand-off), so no single namespace
  *is* "the game loop":
  - **Render/frame loop**: libGDX thread (`sim.render.gdx`): input + draw,
    every frame. Always runs; never paused.
  - **Sim clock**: `sim.clock`: the UPDATE step only, advancing world-state
    at a fixed 30 Hz. Pausable.
- **Simulation / tick**: one fixed-timestep world update,
  `sim.simulation/tick` (pure `world → world'`). The sim clock drives it.
  `tick` = `advance-clock → schedule/run` (see tick bands below).
- **Tick bands & staggering**: `sim.schedule` tiers updates into `:normal`
  (every tick), `:rare` (125 ticks ~4.2s), `:long` (1000 ticks ~33s), keyed by
  each entity's `:ticker-type`. Rare/long use a physical bucket index in
  `(:schedule world)` so only ~1/interval of a band runs per tick (true
  O(active)). Pawns are `:ticker-type :never`, ticked every tick by normal
  systems; their needs/idle work self-throttle via `schedule/due?`. The index
  is DERIVED, not persisted; `schedule/reindex` rebuilds it on load. (RimWorld's
  TickManager model, see `docs/rimworld-engine-internals.md` §1.1.)
- **sim-time vs real-time**: pause freezes *sim-time* (pawns/jobs/needs);
  *real-time* (render, input, menus) keeps running. Whatever moves IN the world is
  animated by `clock/world-ms` (the tick count in milliseconds) and so stops on pause and
  hurries at a higher speed, as in RimWorld: flames, smoke, butterflies, the sky. Only
  what belongs to the player's screen (alert pulse, double click, camera, menus) lives on
  the wall clock.
- **Liveness vs sim-time**: `running?` (clock thread alive: `start!`/`stop!`)
  is a different axis from `paused?` (clock advancing: `pause!`/`resume!`).
- **Screens (implemented):** `sim.app` is the app state machine ABOVE the clock
  (`@app` holds `:screen`): MainMenu -> Worldgen (async generation on a future) ->
  Play, plus a PauseMenu overlay. `next-app-state` is the pure, unit-tested
  transition fn; the effectful wrappers own `clock/start!`/`stop!` and the libGDX
  input-processor swap, so "program started" is not "simulation running." Screens
  live in `sim.screens.*`; `sim.core` boots at MainMenu with the clock stopped.
  See `docs/screens-design.md`.
  A save is opened behind the same screen (`app/open-save!`), and goes past `settle!`, which places three
  new colonists.
  Before a colony is shown, `sim.screens.rehearsal` draws it behind the loading screen at every zoom,
  by day and by night and with a dig, on copies of the world: whatever is slow the first time
  (compiling, first pictures) is slow there. So `app/settle!` makes the world ready, and `begin!` shows it.
  A layer with looks that come only later in a game (weather) says so with `:rehearse`.

## What's working

- **Layer 1, core sim.** Tiles (linearized grid), pawns with needs/skills,
  8-directional A* pathfinding (octile heuristic, diagonal ×√2 cost, no
  corner-cutting), `:go-to` jobs. Pawns GLIDE between cells (sub-cell movement
  timing, see the movement decision below), not teleport. 30 Hz fixed-timestep
  tick loop; rendering is fully decoupled (see below).
- **Layer 2, items + haul jobs.** `:haul` job is a 4-phase FSM
  (`:go-to-item → :pickup → :go-to-dest → :drop`). `job/advance` returns a
  *world* (not pawn) so jobs can mutate multiple entities atomically.
- **Layer 2.5, debug log.** `sim.log` namespace; `(:log world)` is a
  bounded ring (500 entries). Logged at chokepoints: every event, every
  pickup/drop, every `mark-state` terminal transition. Lives in the world
  so it travels with `save-game!`.
- **Rendering, libGDX, our own smooth art.** `sim.render.gdx` owns the window (own
  thread + GL context) and reads `@sim.world/world` every frame. Pure layer
  fns compose under one SpriteBatch. `tile-size` is 32 world units; art is drawn at
  128 px per tile and sampled Linear + mipmaps. All layers anchor at the tile's
  bottom-left with a `(height-1-y)` flip, matching `sim.input/screen->tile` so
  clicks hit the right tile. Dual `OrthographicCamera`, world cam pans/zooms,
  a camera in units for the interface.
- **How finely things are drawn follows from the REAL pixels a tile covers**
  (`sim.render.detail`: every level and its limit, one place, pure, with a dead band so that
  nothing flickers). At 128 (the closest zoom on a normal screen) to 42: SHARP GROUND, pieces
  painted near the camera (`sim.render.sharp`), over the picture of the whole map, which has 32.
  Under 18 soft edges fade; under 13 it is FAR: goods, plants and buildings come from pictures of
  whole blocks (`sim.render.far`), and only what moves or burns is drawn one by one. Colonists
  have pictures in three sizes. All levels are made by the SAME painters, so new art needs
  nothing for them. Two rules keep that true: what is drawn of a thing that lies still must follow
  from `scenery/look`, and a cell of ground may read at most two cells out (`dirty-rects`).
- **Art is code and data, never a hand-edited PNG** (`art` skill: style, kit, loop).
  Shapes are vectors shaded by ONE rule (`sim.art.ink/part!`). Three paths:
  (a) OBJECTS: `sim.art.things` draws, `sim.art.forge` builds `graphics/*.png`
  (committed; a test fails when they are stale). A graphic def's `:grid` + `:pick`
  chooses the cell: `:seed` by position, `:links` by joined neighbours
  (`sim.render.walls`), `:stack` by count, `:stage` by how far a plant is, `:time` for
  animation. `:whole?` is one
  picture over a building's whole footprint (bench, bed); `:cover` names the graphic
  drawn over a bed's sleeper.
  (c) MOUNTAINS: `sim.render.rock` computes rock pixels from the map itself (blur
  the rock cells, cut at a threshold), so staircases of cells become slopes and no
  stretch repeats. Baked with the ground; `ground/surface` paints open ground under it.
  (b) COLONISTS: `sim.look` rolls a look (a map of `looks.edn` ids, STORED on the
  pawn as `:look`, seeded from identity and never from the pawngen stream);
  `sim.art.person` composes it; `sim.render.people` caches it in atlas pages at a
  few ms per frame at most. The colonist bar's portrait is the head of the same
  image, and a corpse is the same person lying down. No asset packs.
- **Debug overlay (dev).** `render.layers.debug` is a gated layer drawn LAST in
  the world block: for each pawn with a job path it draws the *remaining* route
  (sliced at `:path-index`) as cyan segments + an amber goal marker, reusing the
  1×1 pixel texture. Gated by a `:debug?` flag in `sim.ui-state`; toggled by the
  backtick key or `(debug!)` in the REPL. It's a pure VIEW of `(:path,
  :path-index)`, it NEVER trims the stored `:path`. Geometry (`path->segments`,
  `remaining-path`) is pure + unit-tested headless (`sim.debug-layer-test`); the
  `draw` GL calls stay untested like the other layers.
- **Tile inspect + entity selection.** A pure, headless-tested `sim.inspect`
  core (`describe-tile`, `selectable-at`) backs two dumb views: the note
  at the bottom left (`sim.ui.cell-note`), written on the map without a pane, showing the hovered tile
  as concept lines (terrain `Grass 87%`, the walking speed there, / `Stone (impassable)`, then one line
  per selectable entity), and a world-space selection box
  (`sim.render.layers.selection`, drawn between pawns and the debug overlay).
  Left-click cycles through what is under the mouse, of any kind. Same pure-core /
  untested-`draw` split as the debug layer.
  WHAT YOU SEE IS WHAT YOU HIT: a person is hit by their DRAWN body, never by their `:pos`
  cell. `sim.render.body` alone knows where that is, in every pose, and drawing, clicking,
  hover, the selection box and the hitbox overlay (`F5`) all ask it; `person/body-box` is
  the body in the picture, and a test holds it against what is really drawn. People come
  first in the cycle, then whatever else is on the cell, by id. OURS, not RimWorld's: it
  also takes a pawn up to a whole cell away; we allow 4 screen pixels (`ui/click-slack`).
- **Choosing several, giving orders, drafting.** `:chosen` in `sim.ui-state` is a vector of ids, all
  of ONE kind (`choosing/kinds`); `ui/selected` is the one id if there is exactly one, else nil. A box (left-drag), Shift and a
  double click choose (`sim.choosing`). What can be done with them stands in a row beside the pane: the
  point `:action` (`sim.actions`; a key per entry, and what cannot be done now says why). A right click
  asks the point `:command`; `:for-one? true` is work for the nearest who can, `:spread? true` gives each
  a cell of their own. A right-drag is a line, with pale figures; they come from the rule the order goes by
  (`command/lined-up`). `sim.formation`: no two on one cell, never behind a wall, into a fire, or where
  somebody drafted stands; the dark shows nothing, but a click there sends one in to look.
  DRAFTED (`draft.draft`, `:drafted {:since tick}`) is a STATE after all others: it gives the job `:stand` and
  no work, food or sleep. A reflex holds for them only if it says `:even-drafted?` (getting out of a fire).
  It ends when they fall, break down or brawl, after 5,000 ticks without an order, and, OURS, at no food or
  rest at all. "Are they free?" is `think/state-of`; "do they take orders?" is `think/obeys?`.
- **Input, RimWorld grammar.** `sim.input` proxies an InputAdapter:
  left-click cycles selection through what is under the mouse (people by their drawn
  body, then the rest of the tile by id; an empty spot clears), right-click disarms an
  active tool, else orders the chosen people, else steps back
  one level toward the default view (`ui/back-out`: tool, open pane, selection). Double-clicking a colonist chip centers the camera
  on them at `ui/standard-zoom` (where the game starts). Clicks on the map and orders wait for the button
  to go UP, as they may become a box or a line, but what a click is meant for is settled when it goes DOWN. Mouse-move records the
  hovered tile and the point in it (`ui/set-hover!`) for the note, none over a pane, middle-drag pans, WASD/arrows pan (polled per frame), the wheel
  zooms over the map and scrolls over a pane, `N` steps through what needs the player,
  backtick (`) toggles the debug overlay. `sim.command` is the one namespace
  that touches BOTH the world and ui-state atoms. (Space→pause is injected to
  avoid an `input→clock` dep; backtick→debug and mouse-move→hover call `ui/…`
  directly since `input` already depends on `ui-state`, inject only to cut NEW
  edges.)
- **Pause + lifecycle.** The loop boots PAUSED. A button on the
  bottom bar and the space key toggle pause, both just flip an atom.
  The window runs on the MAIN thread (all platforms), so closing it stops the
  loop and exits the process, window-life = process-life, under `:run` and
  `:repl` alike. The terminal renderer (`sim.render`) still exists for REPL
  path-viz but no longer runs inside the loop.
- **Layer 3, autonomy + content (the survival loop).** Pawns run themselves through a
  data think-tree (`sim.think`): a STATE they cannot help, else a reflex, else work by
  their priorities, else a stroll near home. Needs are content (`needs.edn`) and fall on
  the rare band: food 1.6 a day, slower once hungry; rest 0.95 a day. Reservations
  (`sim.reservation`) keep two pawns off the same target. A meal is ONE helping: the
  `:take` op (`entity/pick-up`) splits it off the stack, and the rest is free again at
  once. Eating with no table (there are none yet) costs a little mood.
- **Foods.** `:food` is the packaged meal (0.9 of a stomach, keeps for ever), `:berries`
  are 0.05 each, `:raw?`, and spoil. Food is whatever has `:nutrition` (`job/food?`): never
  test for `:material :food`. `think/food-for` chooses for whoever will EAT it: raw food
  only below `:raw-below` (12%), then the nearest, give or take `:appeal` and what is about
  to spoil. `:keeps-days` dates a new stack (`:spoils-at`, a tick; merged stacks average it),
  and `simulation/spoil-system` throws it out on the `:long` band. `larder.larder` puts that tick
  off in the cold: slower under 10 degrees where it lies, not at all from 0 down. `:after-eating` is a
  memory a food leaves: raw crops cost 7 points of mood for a day, berries none. NOT built:
  cooking, hunting, food poisoning. Wild berries feed about three people on a 160x160 map.
- **Farming (`farming.farming`, RimWorld's rules).** A growing zone is sown with its `:crop`,
  harvested when that is full grown, and sown again, without orders: work type `:grow`,
  harvest before sowing. A crop is any plant def with `:sow-work` (rice, potato, corn,
  strawberry; also `:sow-min-skill`, `:frost-kills`), so a new one is a def with a graphic,
  named in some node's `:unlocks`. `:sow` reserves the CELL; the harvest is the `:chop` job
  with `:unasked? true`, and takes whatever is ripe there, not only the crop. Another plant on
  the cell, or a `:blocks-sowing?` tree beside it, is cleared first (`:clears? true`), unless
  the zone says `:cut? false`; anybody may fell the tree, but only the skilled sow. Below
  Plants 8 a harvest can be lost, above it gives more (`skill/success` goes past 1).
  OURS, not RimWorld's: crops wait for the node Planting (asked in `sim.command` only, when a
  zone is painted or its crop chosen), and nothing is sown under a roof (no lamps yet).
  32 cells of rice feed one colonist; a field sown on day 2 is harvested on day 6.
  COLD goes by the temperature outside (`sim.weather`): 14 on an ordinary day, 7 more or less by
  the hour; at the worst of an ordinary cold snap -5 in the afternoon and -19 before dawn. Growth stops from 6 down to 0,
  nothing is sown at 0 or below, and each crop dies somewhere between -1 and -4, as real ones do (OURS; RimWorld's from -10 down): 2 to 4 hours after the letter
  (`flora/frost-system`, one letter per snap): a full snap takes the field.
- **Groundwork (`groundwork.groundwork`, content in `groundwork.edn`): work turns one ground into another.** The player
  marks cells for a kind of it, builders see to them after all else there is to build, for no material. A new floor
  is an entry (`:makes`, `:needs-roof?`) and a terrain that says `:lay-work`; its tool, mark and button come of that,
  and NO `if` NAMES ONE. `:smooth` makes smooth walls and floors of rock (RimWorld's work: 3,250 and 1,400 ticks);
  whoever wakes in a room with nothing rough left in it is glad of it (OURS: there is no beauty yet).
  Which orders can be done is asked of the world (`open-orders`), and only that is drawn, told or worked on, so no mark
  shows what nobody has seen. An order whose cell changed is forgotten. NOT built: taking a floor up again.
- **The field in the dark (`fungus.edn`, `fungus.fungus`).** `:fungal-floor` is laid under any roof, and a zone on it grows
  cellar caps: 6 mushrooms in 6 days, known from the start, about 32 cells a person (plan for 40). A crop with `:bed` goes by the
  ground laid for it and not by fertility; `:needs-dark?` ones by `light/standing-glow` (a torch in a hand does not count).
  Light and cold only STOP it, and cold is that of its own cell: a hut at -19 outside grows with one fire
  behind a wall, and waits without. Ripe ones glow, 4x4 cells as one light, `:at-most` 0.2, less than what stops their
  neighbours. OURS: RimWorld wants research first and light kills it there. `zone/bed` keeps soil and floor in zones apart.
- **Items lie one stack to a cell**, at most `:stack-limit` units (75 wood or stone, 10
  meals, 1 corpse). The picture says one, some, or full (`:steps` in `graphics.edn`; a test
  keeps it equal to the limit). Put things down ONLY through `entity/place` (ops `place-op`,
  `drop-op`): it joins stacks and spills to the nearest cells with room. A pawn carries 75
  units times the use of their hands. `:haul` claims the item AND the destination cell.
- **Zones + placement mode.** `:zones` is saved world state: `:kind :stockpile` (goods are
  brought there), or what a system plugs in at `:zone`, as farming does `:growing`, with its settings at `:zone-pane`. Painted by left-DRAG with a tool of the build menu's Zones tab,
  erased with SHIFT, `Esc`/right-click puts the tool away. A stroke
  extends the selected zone if it touches that, and starts a new one if not. Every zone hangs
  together: one cut in two becomes two. A thing that `:blocks-path?` takes its cells out of
  any zone when it is ordered (`command/add-blueprint`), and none is painted under one. A click selects a zone after whatever stands on the cell
  (`ui/selected-zone`; an entity or a zone is selected, never both) and opens
  `sim.ui.zone-pane`.
- **Buildings + reachability (the spatial spine, Stages 1-2).** Walls are `:building`
  entities (a `:thing` def with `:kind :building`, `:blocks-path? true`), placed
  one at a time in `B` build mode (a hover cursor shows validity; shift-click marks a
  building to be taken down, which is work and gives back half; a blueprint goes at once;
  `Esc`/right-click exits). Below Construction 8 a building can be botched: the work and
  about half the material are lost. A derived, memoized PathGrid
  (`sim.pathgrid`, INFINITY at blockers; see the movement decision for its two layers) is what `sim.pathfinding` and the `sim.regions` reachability cache
  READ, so a wall built at runtime reroutes pawns and can wall off a goal (O(1)
  `reachable?` rejection). Pawns mid-walk replan via step-validation (`walk-toward`
  nils `:path` when the next cell is now blocked). `F1`/`F2` toggle transparent
  region / pathgrid debug overlays. Stage 2 (a chunked incremental region
  graph with O(1) component reachability) is now in; next is rooms (Stage 3).
- **Fog of war (RimWorld's mountain model).** The colony starts at the middle of the map and
  has SEEN all open land that joins on to it, walkable or not. `sim.fog/fogged?` is true for
  a cell neither seen nor the face of rock beside a seen one: the inside of a mountain, and
  any cave sealed in it, which is seen all at once when somebody breaks in. Worked out from
  the terrain (`sim.derived`), so nothing is stored. Nothing may be built, grown,
  dropped or zoned on a fogged cell. A dig plan takes unseen cells as well as rock
  (`gloom/diggable?`), since a hole in it would show the cave; marks on cells that turn out open
  show no more. The give-mine reachability gate digs the reachable rim first, revealing inward.
  The debug overlays leave fogged cells out for the same reason.
- **What was here before (`places.places`, content in `places.edn`).** A new map has 3 to 7
  ruins in the open (storehouse, study, garden, grave, a house that has not fallen yet) and
  one vault shut up in the rock. OURS: RimWorld's ancient danger is on some maps only, ours on
  every big one; and there are no hostile sleepers, mechanoids or insects, for want of combat.
  A place never cuts anybody off, and what a vault holds is not on the map until it has been
  seen (it waits in the trigger), or counts and the minimap would give it away. Things that
  nobody can build say `:found-only? true`.
- **Trigger areas (`triggers.triggers`; the scripts are content of whoever has the place, `:script`).** `(:triggers world)`, plain saved
  data: a rectangle, and the name of a script that fires ONCE when a colonist walks in
  (`:entered`, looked for once a second) or the middle of the place comes to light (`:seen`).
  What a script does is a list of actions, each an entry at the point `:scripted`: a letter, a memory,
  a research idea, things brought on to the map, a cave-in. `F5` shows every area and its name.
  So a new event at a place is EDN; a new KIND of event is one entry. The house with
  `:under-roof?` falls on whoever walks in unaware, but never on somebody who is there under
  the player's No Roof order (`careful?`), and it is over once the inside is open.
  Nobody strolls into it of their own accord (`think/unsafe?`, the point `:unsafe`).
- **Opening things.** Crates and caskets carry `:holds` (`entity/sealed?`) and are opened only
  on order: the Open tool, a right-click with a colonist selected, or before they are taken
  down. Work type `:basic`, job `:open`, no skill. It enqueues `:opened`, and `places.finds` hands
  out goods and notes (an idea for something not known yet), or wakes a whole vault at once:
  the well ask to stay, the hurt die in 8 hours unless taken in, the dead are dead. Whoever
  asks is in the letter (`:joiner`, `:at`) and not of the colony: `letters/waiting` lets them
  be drawn and named where they are, and a click on them opens their letter.
- **Letters that stop the game.** `:pauses? true` in `letters.edn`, for a danger the player can
  still do something about. `sim.clock` pauses in the very tick the letter came.
- **Wild plants.** Nothing seeds anything. Every cell of soil has a number of wild plants
  that belong on it (terrain `:fertility`, `:plant-density` in `rules.edn`), and an empty one
  sooner or later gets one. `sim.flora/wild-plant` chooses what, from every thing def that
  says `:wild {:share :cluster-radius :cluster-weight}` (with `:grow-days`, `:fertility-min`,
  `:fertility-sensitivity`); worldgen asks it for every cell once, `refill-system` for a few
  cells every hour. So a new plant is a def, and it has to be `:kind :tree` and
  `:ticker-type :rare`. Plants grow by day only (`grow-system`), and never under a roof. A
  160x160 map has about 1,240 trees; an oak takes 47 days, and a felled forest is back in 60.
  A plant with `:regrows-from` (the `:berry-bush`) is PICKED: it stays, bare, and is ripe again
  some days later. `flora/order` says which order it takes, `:harvest` or `:chop`; both set the
  `:chop?` mark and share the `:chop` job and work type (labelled "Plants"). One order is one
  picking; only clearing a site (`:clears?`) takes a bush away. `:standable?` ones do not
  stop anybody from standing, or a stack from lying, in them.
- **Worn trails (`trails.trails`, content in `trails.edn`).** Grass wears down where people walk and
  grows back when they stop, in at most 17 days. Strolls do not count (`job/stroll?`). OURS, RimWorld has none. ONLY TO LOOK AT, by
  decision: no speed, no route, no plant depends on it, so that roads the player builds one day
  keep their whole reward. `(:trails world)` is `{cell [steps tick]}`; fading is worked out when
  read. Ground wears if its terrain def says `:wears`. Never write wear into the grid.
- **Dirt indoors (`dirt.dirt`, content in `dirt.edn`).** Boots take it up on ground that is
  `:dirties?` and lose it step by step under a roof and on the doorstep, so a floor is dirtiest
  behind the door and along the ways people really take. `(:dirt world)` is
  `{cell {:at tick :by {[dx dy] units}}}`: by the step it came with, which is what prints are
  drawn from. RimWorld's amounts and its score for a room (-5 a unit over the cells); OURS: averages
  for its dice, and any indoor ground takes it, as nobody can lay a floor yet. `dirt.marks/marks` says which
  mark lies where; the pictures and the layer are stand-ins. The note at the
  bottom left says how dirty a room is (point `:tile-note`). NOT built: cleaning, minding it, trash, blood.
- **Where people walk (`traffic.traffic`, content in `traffic.edn`).** Every step of ours is counted
  on its cell, work and strolls apart (half of all steps are strolls), and half of it is
  forgotten in five days. Plain whole numbers in `(:traffic world)`, saved, today's folded into the
  past one row a tick. OURS, RimWorld has none. The player sees it with the Traffic button or `F6`:
  "People" is every step, "Ways" only those that lead somewhere; the note says how many a
  day. EVENTS ask it where to put things, by the point `:place`: cargo comes down where people
  pass a hundred times a day, so that somebody is there within the day in 82 to 87 cases of 100
  (17 before), and anywhere open where nobody has walked yet. For dangers there is
  `traffic/out-of-reach` (so many ticks on foot from anywhere we live or work); nobody asks it
  yet, as there is no combat. NEAR IS NOT REACHABLE: visits are counted in a square, which knows
  nothing of walls, so every place named is also measured on foot, from cells people really step on
  and can still get to. Worn trails must NOT read this map: they are only to look at.
- **Who has begun a step** is looked up once a tick (`movement/walkers`) and handed to all who
  plugged in at `:step`: trails, dirt, traffic, footsteps. Never look for it again in a system.
- **Living Colonists: identity, stats, skills, mood, mental breaks.** Pawns are PEOPLE.
  `sim.pawngen` rolls a deterministic identity (name/gender/age/backstory/traits/
  skills+passions) from the defs. `sim.stats` derives numbers as pure `base + trait
  offsets`, times the body part capacity that carries them.
  SKILLS (`sim.skill`, all numbers in `skills.edn`): each has a speed line (1.0 at level 8,
  Medicine 10), how much of it hangs on hands and eyes, and xp per tick of work. Past
  4,000 xp in a day a colonist learns a fifth, and skills fade from level 10 up, unless the terms
  of the game say otherwise.
  MOOD is two numbers: `mood/target` (pure: base 0.32 + situational thoughts + memories +
  traits) and the stored `:mood`, which drifts toward it over hours. SITUATIONAL thoughts
  are code detectors over current state; MEMORIES are stored (`:thoughts [{:def :age}]`),
  aged on the rare band, dropped at `:duration`, and add up to `:stack-limit` with a
  falloff. A new kind of skilled job needs an entry at `:work/skilled` (loved work cheers).
  BREAKS (`breakdowns.breakdowns`): three lines at 1, 4/7 and 1/7 of `:mental-break-threshold` (0.35),
  each with a mean time to breaking; nobody breaks within 1000 ticks of going under a line,
  nor in bed, nor again within 7500 waking ticks. It lasts 16 to 24 hours, or until they
  fall asleep; no orders, no work, food only below 5% and bed only below 15% rest; and it
  ends in `:catharsis`. Fed, with beds: about none. Without: about one per
  colonist in two weeks.
  All of it shows in the pane of a colonist (`sim.ui.colonist-pane` + the pure
  `sim.detail`): Skills / Mood / Health / Gear, and what systems add; Gear is a stub. An entry
  with `:shown? (fn [world pawn])` is there only for some: strangers show no needs.
- **Roofs + indoors (the shelter layer).** A stored, saved `:roof-grid` (`nil`/`:thin`/
  `:thick`, mirroring the tile grid; see the decision below). Worldgen roofs rock by its
  height: open at the rim, then thin, then overhead mountain (`:thick`). AUTO-ROOF
  (`sim.roof-plan`): a closed room of at most 320 cells with at least one wall or door of
  ours is covered whole, walls and doors included. Roofs go up in 3x3 patches (`:build-roof`,
  a Build giver; no xp). Player controls: Roof Area + No Roof tools (Zones tab of the
  build menu); No Roof suppresses auto-roof and has thin roof taken down (`:remove-roof`); thin roof
  that this leaves loose comes away with it and hurts nobody (`roof-support/take-down`).
  SHELTER is a question about a room: `sim.rooms/indoors?` is true in a closed one with less
  than a quarter of it open to the sky. How warm it is goes by the cell and not by this.
  `roof/roofed?` answers for one cell (what falls, what grows).
  COLLAPSE: a roof that loses its hold falls. Thin roof wounds those below, 15 to 30 points on
  whatever is uppermost. Overhead mountain kills whoever is there, buries the cell in
  `:collapsed-rocks` and stays overhead.
  SEEING IT: a light shade lies under every roof but not on what holds it
  (`sim.render.roof-shade`), and hovering a cell names its roof. The overlay (`F4`, the Roof
  button, and by itself with a roof tool in hand) is RimWorld's green, darker under an overhead
  mountain, and orange where a roof is still to come down.

- **Heat (`sim.heat`, content in `heat.edn`).** Every cell has a temperature, `(:heat world)`, whole
  thousandths of a degree, saved, one step every 10 ticks (0.3 ms on 250x250). Ask
  `heat/degrees`; outside is `weather/degrees`. RimWorld has one number for a room; OURS is by the
  cell with its rates, so a closed room settles where it does there, but it is warmest by the fire,
  an open door is felt, and nothing has to know what a room is. Through a shut door and a wall a
  little gets out, through rock hardly any; through the roof some, where there is none much, under
  an overhead mountain nothing (15 degrees at the start; what is above 15 the mountain takes away, slowly). WHAT GIVES WARMTH plugs in at `:heat`
  (`:gives (fn [world] [{:cell :degrees :until} ...])`; a building needs only `:heat` in its def);
  below nothing it would cool. `sim.field` is the flow itself and knows nothing of warmth: smoke can use it.
  Who stands on this (`exposure`, `refuge`, `larder`) ASKS `sim.heat`, as one asks `sim.light`.
  FUEL (`fuel.fuel`): what says `:fuel` in its def burns it. A campfire holds 20 wood, burns 10 a day and
  goes out (`:out?`: no light, no warmth); below a third somebody hauls more, unasked, and in a
  frost before they eat or sleep. OURS: torches need none.
  PEOPLE (`exposure.exposure`, `exposure.edn`, RimWorld's numbers): 8.4 to 26 suits everybody, as there are no
  clothes; beyond it they mind, and from 10 degrees beyond it they get `:hypothermia` or `:heatstroke`,
  which weakens, lays low at 62% and kills at 100. At -19 that takes about a day.
  WHERE THEY GO (`refuge.refuge`): from 20% (RimWorld: 35%) they drop what they do and go to the best warm
  place, stay until they are over it (the very hungry eat first, up to 50%), leave a freezing bed for a warm floor (`:unfit-bed`), and spend
  idle time by a fire. Warm places are looked for once per heat step for all (`refuge/havens`). A warm cave helps only those who know it: nobody flees to where none of ours has been.
  A cold snap KILLS a colony without a warm room within 2 days (in the open, by level: gentle and mild all live, lenient
  1.9 days, fair 1.4, hard 1.1, cruel 0.9), so its letter stops the game. With one fire in the house all live at every level. One campfire in a closed 7x5 room holds 23 degrees at -19 and all live.
  Seen with `F7`, in the note of a cell, on the bottom bar, in the Health tab, and by alerts.
  HOT AIR RISES (`:rising`, OURS): under the open sky half of what is more than 20 degrees over the
  outside goes with every step, so a grass fire warms nobody's winter; a roofed room is an oven.
  NOT built: clothes, frostbite, coolers, smoke that chokes.
- **Elements (`sim.elements`): how things act on each other.** Warmth (`sim.heat`), wet (`fire.wet`),
  flame (`fire.fire`), and whatever comes to be one. THREE RULES: elements change things, elements change
  each other, and a thing never changes a thing, it gives off an element. So a spell, a bomb or a
  leaking pipe is one entry, and no `if` names it. LASTING: the points `:heat` and `:wet`, or that key in
  a building's def. AT ONCE: `(elements/pour world cells {:warmth -500 :wet 300 :flame 0.6})`, the op
  `td/pour-op` in a job; a blow at a fire is `{:flame -0.32}`. How a thing takes them is `:reacts` in its
  def, its material's or the terrain's: `:catches` (1 is wood; none does not burn), `:lights-at`. A new
  element is an entry at `:element`, what it does in that moment one at `:reaction`.
  `sim.elements-test` plugs in a fireball, a frost bomb, a pipe and rain: keep it so.
- **Damage (`sim.damage`, `repair.repair`).** `:holds-out` in a thing def is what it takes (RimWorld's hit
  points), `:damage` on the entity what is gone, absent while whole. ONE writer, `damage/harm`
  (`td/harm-op`); what has had enough is removed and announced, `:destroyed`. Builders mend, unasked, for
  no material. Combat is meant to use it.
- **Fire (`fire.fire`, content in `fire.edn`).** `fire/grown` is the whole rule: the next size from this
  size, how well it burns, the degrees of its cell and how wet that is. `(:fires world)` is `{cell size}`,
  0.1 to 1.75, looked at every 75 ticks by turns. A fire gives warmth back at `:heat`, harms what is on
  its cell, and from size 1 throws sparks, downwind more often, two cells far and never three. So a
  burning room heats up until the rest of it lights by itself, an open door cools it, and in a hard
  frost a spark dies; nothing of that is written down anywhere. Walls burn, and the roof falls by the
  rules of `sim.roof-collapse`. Burnt ground, `(:burnt world)`, is black and cannot burn for 6 days.
  LIT BY: the event `:struck`, a torch dropped by who falls down (1 in 4), heat. Campfires are safe.
  RimWorld's numbers at 14 degrees in still air; OURS: cold and wet, heat by the cell, wind, burning walls.
  PEOPLE (`fire.burning`): `(:burning pawn)` is a fire on them, by the same rule. They drop everything and
  roll; air over 176 degrees burns too. Nobody goes into either of their own accord: the point `:shun`
  says where, `pathgrid/shuns?`. Whoever CHOOSES a target for somebody asks `regions/goes-to?`, never
  only `reachable?`, or they choose what burns again and again and stand about.
  FIGHTING (`fire.firefighting`): the first work type. Within 10 cells of a building or zone of ours
  people drop their work or wake up for it, one to a fire, never into burning air. OURS: no home area.
  THE PLAYER (`fire.blaze`): a letter that stops the game and says what lit it, an alert, and a letter of
  what it took. Speed on 250x250: 400 fires 0.2 ms a tick, none 0.003.
  Try it: `(fire!)` lights what is under the mouse, `(pour! {:warmth -500 :wet 300} 2)` is a frost bomb.
- **One game, many maps (`sim.maps`).** The atom holds the map in view and, beside it, what is the GAME's: the clock,
  letters, research, the record, relationships, the storyteller. The other maps wait under `(:elsewhere world)`, `{id map}`. So every
  system sees one world with one map in it, as ever, and none has to know that there are others. Every key of the world is
  somebody's: a system says `:of :game` at `:state` if its own is the game's, else it is the map's; `sim.maps-test` asks
  for all of them. `tick` lends the game's part to one live map after the other, by id. WHICH MAP IS IN VIEW NEVER
  CHANGES WHAT HAPPENS. A map with nobody of ours on it stands still, and is brought up to now when somebody comes back, by the
  point `:catch-up`: a system that goes on without people (growing, spoiling, melting) says there what so many ticks have
  done. `maps/move` takes somebody to another map with all that they are. NOT built: ways for the player to get to another map.
- **Seeds.** `:rng-seed` is the game's and `:ground-seed` the map's. `rng/for-game` rolls who people are and what comes to
  them, `rng/for-map` what belongs to a place; `sim.written-rules-test` wants one of the two for every roll.
- **Saves.** By itself once a day at dawn and whenever the player leaves (menu, window, another colony), five of these for
  each colony; those by hand stay until deleted. `sim.save` is a world in a file, `sim.saves` the files (world, `.edn` with what the list says,
  `.png`), `sim.keeping` when and by whom: a thread of its own, waited for only when the process ends. After a crashed
  tick nothing is saved. What could not be written (a full disk) is kept for every game that was left, and can be tried again. ONLY
  `sim.core` turns it on (`keeping/turn-on!`), under `:run` and `:repl` alike: tests and scripts leave nothing in the player's folder, and `-Dsim.saves=...` names another one. `save/version` is raised by hand when a colony of before could
  not go on: `sim.save-test` holds the keys that belong to it and fails when there is another. `save/open` is strict and has a sentence for
  the player, `save/load!` makes of an old file what it can. No rule may read `:game-id`.
- **Weather (`sim.weather`, content in `weather.edn`).** One kind at a time, each turning into the next in
  about a minute, so ask how much of something there is (`weather/blend`, `falls`, `falling`, `snowing`, `wind`), never
  which kind it is (`weather/parts` has both and their shares): NO `if` NAMES A KIND. A new one is an entry in EDN: what `:falls` and how that looks,
  `:pace`, `:wind`, `:strikes`, `:dims`, `:haze`, `:within` (only over one part of the map); `test/defs/ash.edn` is one. What comes next is drawn by
  RimWorld's weights times what everybody has to say (point `:weather-odds`; an incident with
  `:brings {:snow 5}` does it that way), and when those have turned against it, it is over sooner. Anybody puts one on by the event `:weather`.
  In 200 days: 11 storms, rain 11% of the time, fog 6%; snow only in a cold snap, as there are no seasons.
  Rain soaks whoever is out in it (a memory) and slows them (`outdoors.outdoors`); those with nothing to do keep under a roof.
  SNOW (`snow.snow`) lies by the cell, `(:snow world)`, melts by `sim.heat`, so round a fire it goes first, and is slow to walk
  in (point `:underfoot`). OURS: a step presses down twenty times as much, so ways stay open.
  LIGHTNING (`lightning.lightning`) is the event `:struck`; whoever announces one has the bolt with it. It sets alight what burns (`fire.fire`).
  Incidents: `:flashstorm` (one part of the map) and `:heat-wave` (17 warmer; OURS comes in any season). In the open all
  live through that, at 9% heatstroke; a room in the rock stays at 23 or less while it is 38 outside.
  Outside is what has no roof over the cell. NOT built: sounds.
  WHERE IT MEETS FIRE: rain is an entry at `:wet`, lying snow counts as wet (`wet/share`), sparks go with the wind, and
  a great fire (`fire/danger`) makes whatever falls 15 times as likely, by `:weather-odds`.
  A closed room on fire is no refuge from cold or rain and has no bed to go to (`fire/burning-room?`): whoever
  chooses a place for somebody because it is warm or dry asks that. `sim.fire-and-weather-test` holds it.
- **Health: body parts, wounds, capacities, bleeding, downed, dead, tend.** Plain pawn
  fields: `:health [{:def :cut :part :left-leg :severity 7.0 :age 250 :tended? false}
  ...]` + `:blood` 0..1 + `:malnutrition` 0..1 (each absent = pristine, the fast path every
  derived read guards on). MALNUTRITION is a state of the whole body and never a wound: it
  grows 0.45 a day at exactly 0 food, weakens by the `:stages` in `hediffs.edn` and kills at 1
  (`health/starving?`, `malnutrition-stage`, `starving-to-death?`). Whatever else is wrong with the
  whole body is `:conditions {id 0..1}` and content: a hediff with `:stages` (what it takes off the
  capacities, `:at-most`, `:pain`) and a `:death-letter`. `health/ailments` is all of it as noticed.
  A cold snap gives EVERYBODY a condition at once, so what `capacity` does for somebody without
  wounds has to stay cheap.
  Parts are `bodies.edn` (`:inside`, `:core?`, `:skin?`, `:top?`, `:vital?`, `:bleed`),
  kinds of wound `hediffs.edn` (`:overkill`, `:on-skin`, pain and bleeding per point).
  A part that is gone is ONE `{:def :missing}` entry in place of its wounds and never
  heals: ask `health/wounded?` or `health/needs-tending?`, never `(seq (:health pawn))`.
  CAPACITIES are pure (`health/capacity`): consciousness = brain less pain, blood loss, and
  failing heart or lungs; moving and manipulation = limbs x consciousness. `sim.stats`
  and `sim.skill` multiply them in, so a shot leg is a slow pawn with zero wiring.
  Damage enters via `apply-damage` (seeded, by coverage; an optional predicate aims it).
  DEAD: head, torso, brain, heart or both lungs gone, no consciousness, no blood, or 150
  points in all. DOWNED: consciousness under 0.3, moving 0.15 or less, or pain 0.8 or more.
  `health-system` runs RimWorld's rules, all per day: a cut bleeds 6% of all blood per
  point until bandaged or 1.5 to 3 days old; under 10% a day in total, blood comes back
  instead; 8 points of healing are SHARED by all wounds (one at random each due), +4 lying
  down, +4 more in a bed, +4 to 12 for one bandaged wound by its `:tend-quality`; the
  starving heal nothing. DEATH drops a `:corpse` ITEM and ENQUEUES `:pawn-died`; grief is
  an event CONSUMER in sim.simulation (keeps health below mood in the require graph).
  The body keeps its cell, and a stack that lay there moves beside it.
  TREATMENT is three work types, the first columns after Fire: Patient (a wound to dress and a doctor
  free: lie down and wait; on the bare ground only for as long as one can still come,
  `think/give-up-waiting-system`), Doctor (`give-tend` only takes somebody LYING DOWN; one wound
  per 300 Medicine-scaled ticks, worst first), Bed rest (stay in a real bed until healed,
  unless somebody else is waiting for a doctor). Lying up is the `:sleep` job with
  `:patient? true`. `:tend` reserves the PATIENT. Doctors also FEED the bedridden and
  RESCUE: the downed are carried to the nearest free bed, at 60% speed, before they are
  treated or fed. BLEEDING TO DEATH comes before food and sleep, for the patient and for a
  doctor who is up: they are bandaged where they lie and carried afterwards, where RimWorld
  wants the bed first. A sleeping doctor is not woken for it, as in RimWorld: the player
  sends them. Somebody carried keeps a `:pos` beside `:carried-by`, unlike an item. NOT
  built: medicine, infection, scars, peg legs.
- **Storyteller spine (the event director).** `sim.storyteller` looks every 600 ticks whether
  something is due and draws WHAT (seeded weights in `incidents.edn`; newcomers as often as the
  colony's size asks for, through `sim.curve`), then ENQUEUES `{:type :incident :incident id :times factor}`;
  what happens is plugged in at `:incident` under the same id, `(happen world size)`, so decision and effect are
  separately testable. World state: `:storyteller` + `:active-incidents [{:def :since :until :hard}]`.
  Incidents: `:wanderer-joins` (someone ASKS by letter: `welcome` / `turn-away`, or it
  lapses), `:resource-drop` (cargo pods worth 150 to 600 silver, in stacks, near one open
  spot that people pass, if traffic knows one), `:cold-snap` (`sim.weather` puts it in degrees), `:heat-wave`,
  `:flashstorm`. Every roll derives from `(:rng-seed, clock, salt)`, so same-seed
  runs replay the same story. A dangling def degrades to a quiet sandbox.
  An incident with `:own-rate {:from :mtb-ticks}` instead of a `:weight` is rolled for by itself:
  a new system adds its beats without making the others rarer.
  A STORYTELLER IS CONTENT (`storytellers.edn`): CLOCKS, a TASTE and one BENT RULE; no code names one, and
  `test/defs/lighthouse.edn` is one in EDN alone. A new KIND of clock is a method of `sim.rhythm/beat`. In 60 days:
  the Clerk (Cassandra) 5.8 dangers, trouble and rest by turns; the Drunk (Randy) 8.7, at half to one and a half
  times their size, never more than 13 days apart; the Grandmother (the mod Alfred Ancient, on Phoebe's clock) 3,
  about five people, skills never fade.
  OURS, not RimWorld's: no danger in anybody's first two days; a death is followed by a rest from all dangers, where RimWorld
  makes raids smaller; the Clerk rests 7 days, not 6, and the cycle brings weather, as there are no raids yet.
- **The terms of a game (`sim.terms`, content in `terms.edn` and `difficulty.edn`).** Whoever goes by a number that
  the player may turn asks `(terms/value world :harvest)` and never learns who settled it: the difficulty (RimWorld's
  six levels and values), the storyteller (`:bends`), or a rule of the house, which has the last word. NO `if` NAMES A
  STORYTELLER OR A LEVEL. A new level or rule is EDN; a new term is an entry and the line that asks for it, and
  `sim.terms-test` wants every one used. At 100% all is as without. Worldgen asks for none, so a seed is one map for everybody.
  HOW BAD A DANGER IS (`sim.danger`): incidents with `:danger :great` or `:lesser` have a SIZE, the difficulty's
  `:threats` times what the storyteller makes of this one; `:by-size` turns that into hours and degrees. Raiders are
  meant to take theirs from there too. OURS: RimWorld's weather is the same at every level.
  ANY OF IT CAN CHANGE in the middle of a game (`command/change-terms!`, `storyteller/change`): what happened stays, what
  was planned was only ever worked out from the clocks and goes, what has begun keeps its size, one letter.
  THE PAGE (`sim.ui.terms-pane`) is the same before a game and in one: a draft until it is confirmed. Its strips of sixty days
  are the real director at work on a small colony (`sim.sixty-days`), so they cannot say anything else than the game does.
- **Relationships (`social.social`, content in `social.edn`).** Colonists within 6 cells and in
  sight talk about ten times a day each, which stops nobody from anything. Which kind of talk
  it is hangs on how the two fit (`opinion/fit`) and on what the speaker thinks of the other.
  What one remembers is stored on the pawn (`:social :about`), by the other's id, with their
  name (they may be dead) and the TICK, never an age. An OPINION, -100 to 100 and one way only,
  is worked out from it and never stored; over 20 is a friend, under -20 a rival. It touches
  mood (insults, praise, a friend's death), and being nursed or carried to bed is remembered.
  A BRAWL is one entry in `(:brawls (:social world))` for the two of them, so it starts and ends
  for both; it is a `:think/state`, and a blow is an event. A new kind of talk, feeling or
  dislike is EDN; a new subject is a line in `:about` or `:when`.
  OURS, not RimWorld's: unkind words are commoner (a colony of six would see no brawl in
  weeks), a brawl ends before a blow that could kill, and the fit shows in the opinion.
  NOT built: love, family, prisoners.
- **The record (`sim.record`, content in `facts.edn`): who did what, and BECAUSE OF WHAT.** `(:record world)`,
  plain saved data: facts with :who, :to whom, when, and `:because`, the ids of older facts. NO RULE OF THE GAME ASKS IT:
  with and without it a seed plays the same game (`sim.record.written-test` holds that). Whoever KNOWS something writes it
  there and then, by `note` (once, or counted), `begin` and `over` (what goes on), and `add` (more of a fact that is
  there); what nobody knows for certain is left out, and nobody guesses later. Only what concerns one of ours.
  CAUSES ARE HANDED ON: a wound has `:from`, a grief memory too, a blow says its `:because`, a thought at `:mood` may say
  `:from`. So "crushed" leads to the roof, the wall, and whoever took it away (`sim.record.hands`).
  THE PLAYER SEES IT in the Life tab, and in the letters of a death and a breakdown, which say what happened to this
  person, by whose hand, who was close by, how far the fire or the food was, and who will miss them.
  A new kind of fact is an entry in `facts.edn` (`:line` in a life, `:told` as a cause, `:says` in a letter) and the line
  of code that writes it. 40 facts a person are kept and 60 of the colony, those that weigh most, and all causes of those (`tidied`, once a day).
- **Travelers (`travelers.travelers`, content in `travelers.edn`).** Three peoples (`:faction` defs)
  cross the map or come to sit for some hours. A group is a PARTY (`sim.party`), saved in
  `(:travelers world)`, with ONE plan for all of them and a stage (`:coming :staying :leaving`);
  a pawn of it only knows `:travel {:party id :meals n}` and has the mind `:traveler`. They wait
  for the slowest, eat what they brought and sleep on the ground; cold, a death or somebody
  downed sends them home; walled in, they ask by letter to be let out.
  OURS, not RimWorld's: they come to a CAMPFIRE if there is one, and tell a tale to whoever of
  ours is near and awake, which cheers and may hold an idea for research. NOT built: trade,
  goodwill, sitting down. Raiders are meant to be a party with another plan.
- **Visual fidelity arc, Phases A-B (kill the grid, add depth).**
  Phase A: `sim.render.ground` (pure, headless-tested) bakes two-octave tint
  jitter (sampled at cell CORNERS and blended across, so no cell shows),
  `:blend-priority` ragged edges (higher terrain creeps over lower through the
  `:ground/edge`/`:ground/corner` masks; stone/wall stay hard), and seeded per-terrain
  `:clutter` decal scatter into the FBO terrain cache (and, close up, into the sharp pieces); `terrain-cache/invalidate!` + `(recache!)` make
  `(reload-defs!)` re-bake live. Phase B: standing entities (anything whose
  thing def opts in with `:standing?`: pawns, trees, built buildings, the new
  1x2-tile `:sunflower` flora) draw in ONE depth-sorted pass (`sim.render.zsort`,
  screen-y desc, id-asc tie-break, packed into one long) so pawns pass behind/in front of tall sprites;
  blob shadows + additive glows share a runtime radial texture; pure
  `sim.calendar` (30000 ticks/day) drives the `sim.render.daynight` tint
  (night, warm dawn/dusk); the buildable
  `:campfire` carries `:light {:radius :color :intensity}`, read at USE time from
  the def (never stamped on the instance) and enumerated by `sim.light`. The tint, the roof
  shade and the glow are ONE pass since: `sim.render.layers.lighting`.
- **Ambient life.** `sim.render.particles` (pure) +
  its GL layer: render-only butterflies (max 12, moved by `clock/world-ms`, so
  they stop on pause, and hide from rain; NEVER sim entities) hover/flit between `:nectar?`-flagged
  clutter decal positions derived live from `ground/clutter-at` (density scales
  with bloom density); alpha fades with daynight darkness (they roost at night).
  Campfire smoke is POOL-FREE: puffs are a closed-form function of (origin,
  now-ms, seed, wind) over emitters from `sim.render.light/lights`, the reservation
  discipline applied to particles. Particles draw after the standing pass, are
  lit like bodies, and lie below designations. Playtests (A4/B6/C/D live checks) still
  pending in one in-app session; known polish list lives in the arc memory.
- **The interface: one kit, drawn at the size the player chooses.** Timeless and neutral:
  charcoal, light for what is chosen, color only for good news, a warning or danger, and a sign
  or a word always says the same. RimWorld is where it starts, not its limit.
  A PANE IS DATA. `(pane frame)`, plugged in at the point `:pane`, gives a list of parts with
  their places, made with `sim.ui.kit`. `sim.ui.panel` draws them, `sim.ui.scene` finds the one
  under the mouse, and `sim.ui.measure` (in the tests) looks for faults, so what is seen,
  clicked and checked is one thing. Never draw or hit-test by hand. The five rules stand in the
  docstring of `sim.ui.kit`: read it before you make a pane.
  UNITS (`sim.ui.size`, the one place that knows the window): a pane is given the room in units,
  y down from the top, everything on a grid of 4, which is whole pixels at every size. 75 to 200%
  in steps of 25, or Auto (the largest that leaves 1600x900). What leaves less than 960x600 is not
  offered. A new size is on trial and goes back by itself; `Ctrl+0` goes to Auto. Kept in
  `settings.edn` beside the saves (`sim.settings`), never in the world, like the terms chosen last. The map and its camera know
  nothing of it.
  TEXT is 14, 16 or 20 units, regular or bold, made at the size in pixels it is drawn at
  (`sim.render.fonts`, `fonts/README.md`). `sim.text` measures it without a window, from
  `text-widths.edn`. Text never shrinks: it is scrolled, folded or cut with three dots.
  WHERE THINGS ARE (`sim.ui.layout`): the bar along the bottom, one pane at a time above it at the
  left (all 228 high, so nothing jumps), stock at the top left, people at the top middle, and at
  the right the little map, the overlays and the list.
  THE LIST (`sim.ui.side-list`) has four groups: Needs you, Under way, News, Suggestions. It folds
  from the bottom up; Needs you never folds for want of room. Bleeding comes first, then starving,
  breaking down, and being idle last. `N` goes through what needs the player and is the only thing
  that moves the camera without a click on a place.
  EXPLANATIONS open under a resting mouse and can be stepped into, two deep. The words are content:
  `:says` of an alert or a thought, and `topics.edn`, where `[words](link)` leads to a topic, a pane,
  a tool or a node, and `{beds}` is counted as it opens (`sim.ui.says`).
  A pane sees the world ten times a second, at once when paused or after a click, and is made
  again only if something it goes by has changed. Say with `:also` what else that is.
  Panes take turns, half a millisecond a frame, so a new look at the world is spread; and what is slow
  to ask of a large colony goes under `:ahead` (alerts, stock): it is asked on another thread, and
  the panes see that world once the answer is there.
- **Letters and alerts.** An ALERT is a derived condition that clears itself (`sim.alerts`, the point
  `:alert`; of severity `:advice` it is a suggestion); a LETTER records that something HAPPENED and stays
  until it is put away, so letters are world state (`:letters` + `:next-letter-id`, plain saved
  data). `sim.letters` has ONE writer (`post`: id mint, tick stamp, log entry) plus
  `dismiss`/`by-id` and use-time def reads (`title`/`body`/`envelope` from `letters.edn`; `:short`
  is the title for a narrow line; `:params` are filled in first, then temperatures; dangling def -> neutral envelope, empty body). Producers ride
  existing seams (a letter with a `:fact` is told from the record, `sim.record.words/said`): the storyteller's incidents (a wanderer waits INSIDE the letter as `:joiner`,
  until `:expires`), the `:pawn-died` listener (the event carries `:name` because the pawn entity
  is gone by then), and `breakdowns/start-break`. One that asks something is under Needs you, the
  others under News; a right click puts news away. The open letter (`sim.ui.letter-pane`) is
  `:modal?`: nothing beside it can be hit, and a click there shuts it.
- **The little map.** The FBO terrain cache is already a mipmapped texture of the whole map, so
  this is ONE extra blit of it (`terrain-cache/snapshot`). Pure: `map-rect`,
  `world->mini`/`mini->world`, `tile-center-px`, `clamp-rect`. DOTS are the point `:minimap`:
  a new layer (threats, wildlife) is one entry. A click takes the camera there.
- **Names under people** (`sim.ui.pawn-labels`): each living colonist's drawn feet through a pure
  `world->screen`, written with the camera of the interface, so they stay sharp at any zoom, each on a
  plate. No two cover each other: `sim.render.names` (PURE) leaves the later one out until there is room, and
  the chosen and who is under the mouse always have theirs. Past zoom 3 only those and who is in trouble. The name of the colony is rolled by worldgen from `:colony` in names.edn.
- **Stock and its change in a day (`sim.stock`).** Food is one line in meals, the rest one line per
  kind. The change needs counts of a day ago: thirteen small ones, two hours apart, saved under
  `:stock`; it is the only thing the interface keeps in the world.

- **Research (`research.research`) and sleep.** THE RULE: no filler.
  Every node in `research.edn` unlocks something real, so a new system arrives as a
  node; `research.checks` proves the tree is sound (a building nobody can ever
  unlock, a loop, an idea that waits for a deed nothing counts) and the suite runs it.
  A building is buildable from the start (`:from-start?` in `things.edn`) or some
  node's `:unlocks` names it. The core only asks `lock/by`, what has to come first (the point
  `:lock`), and `command/can-place?` is the ONE place that enforces it; the
  build menu only shows it (dimmed, "research Stonework first"). State is plain saved
  data in `(:research world)`. Work is done at a bench (`:bench-for :research`; the
  bench is the reservation target, so one seat) by the `:research` work type.
  IDEAS: a deed the colony did or suffered (the point `:deed`; whoever sees it done says so by
  `moment/deed-ops`; never read from `sim.log`) or a backstory's `:ideas` takes 30%
  off one node, once. An idea belongs to a colonist: a letter and a `:had-idea` memory.
  SLEEP (`sim.rest`): tired under 30% rest, or merely not fresh at night (22:00 to 06:00;
  tick 0 is 06:00 of day 1), a colonist goes to their OWN bed (`:own-bed`, the one they last
  lay in), else a free one, else lies down on the ground, which is Carpentry's deed. At no
  rest at all they may collapse any time (`simulation/collapse-system`). `:sleep-quality`
  sets how fast one rests and how rested one can get. Asleep (`rest/asleep?`) is not lying
  down (`health/lying?`): a rested patient lies awake. Memories come of sleeping on the
  ground or outside and of footsteps in the same room (`:disturbed-sleep`).
  Points and deeds are written with the `:tally-world` op: adding commutes, so many
  pawns may add in one tick with no reservation.

- **One world atom.** `defonce`'d in `sim.world`. A change that takes a while (a tick, an order to many) goes through
  `world/in-turn!`, or the clock wins against it again and again and the window stands still. Survives REPL reload,
  recompile code, world state persists. The whole REPL-driven workflow
  hinges on this.
- **Pure tick function.** `(sim.simulation/tick world) → world'`. The
  sim clock atomically swaps with this. No mutable state inside sim code.
  *One deliberate exception:* `tick` (and pathfinding) transitively read the
  immutable Def DB (`sim.defs`, a global atom). Because defs never change after
  load, this is morally a constant read, determinism holds (same-seed runs stay
  identical). See the content/state split below.
- **Content/state split (the Def DB).** Game CONTENT lives in `sim.defs`, a
  `defonce` registry loaded from `resources/defs/*.edn` at namespace-load,
  spec-validated, repopulated on every reload (edit EDN + `(reload-defs!)` lands
  live; the atom identity is stable like the world atom). It is **never in the
  world map and never saved**, `sim.save` doesn't touch it. This is `docs/
  rimworld-engine-internals.md` §3's two rules: (1) state references content by
  *keyword* (`:material :wood`, a `:grass` grid cell), never by embedding, so the
  world stays an acyclic map nippy writes directly; (2) immutable defs separate
  from mutable state ⇒ tiny saves, forward-compatible saves, trivial mod merging,
  zero cyclic-graph pain. Migrated content (use-time reads only): terrain
  (`sim.tile` wrappers delegate to `defs/terrain`), materials (`defs/material`),
  need-decay rates (`defs/need-decay`). Lookups have a graceful fallback (unknown
  terrain → grass), so a dangling reference degrades, not crashes. **Seam closed
  (was "Seam left"):** construction-time content (pawn starting `:needs`,
  `:ticker-type`, `:move-ticks`) is now def-driven via the `:thing` category
  (`resources/defs/things.edn`): `sim.entity/make-thing` reads a per-type
  template and the `make-*` constructors are thin wrappers. The feared
  defs-before-entities load-order coupling was a non-issue, `sim.defs` depends on
  nothing in `sim`, so the require graph loads defs before any construction
  (`sim.entity` → `sim.defs`). Entities carry a `:def` back-ref; construction
  fails fast on an unknown def-id (use-time lookups still degrade).
- **Systems PLUG IN (`sim.plug`), the core never names one.** A new system is a folder
  in `builtin` with a `mod.edn`, and no list has to hear of it. (`sim.systems` and `sim.ui.systems` list only what the core
  itself stands on.) Read the docstring of `sim.plug` before you start one: it has the
  steps, the rules and the table of POINTS: `:state`, `:tick/normal|rare|long`, `:step`, `:event`,
  `:incident`, `:place`, `:think/state|reflex|idle|view`, `:unfit-bed`, `:job`, `:work/type|giver|skilled`, `:command`, `:action`,
  `:mood`, `:alert`, `:doing`, `:under-way`, `:detail-tab`, `:tile-note`, `:pane`, `:main-tab`, `:architect`, `:tool`,
  `:image`, `:minimap`, `:layer`, `:light`, `:heat`, `:weather-odds`, `:underfoot`, `:wet`, `:element`, `:reaction`, `:shun`,
  `:stat`, `:worldgen`, `:catch-up`, `:zone`, `:lock`, `:link`, `:deed`, `:one-of-us`, `:scripted`... The core's own parts come in by the same door. Order is a NUMBER (the core's
  are 10, 20, 30...), never the order of loading; an id belongs to the file that added it.
  To change what somebody else's entry DOES, wrap it (`plug/wrap!`): the function gets the one that was there as `before`, any
  number can do so to one entry, and none has to know of another. What is no entry, any PUBLIC FUNCTION of the game, is wrapped
  by its name at `:function` (`'sim.skill/success`): what is wrapped stands in the var until nobody wraps it any more. That does
  not reach a function that was handed over as a value, so what is handed over at a point is refused there, and a function
  that mods may want to change should be public and called by its name. Two mods with `:instead? true` on one entry disagree, and are settled on the page of mods.
  Only `rhythm/beat` is a multimethod instead. If a system needs
  something the core cannot do, add a point to the core, not the system. `sim.plug-test`
  plugs a pretend system into every point; keep it that way when you add one.
  Still closed (one file for all): the bases in `sim.stats`, the ops of
  `sim.tick-delta`, what the note of a cell and the colonist bar say of a plugged-in state.
  PROVEN by building Relationships and Travelers at the same time, by two builders who did not
  see each other's code: no line in conflict, and one collision, a core function
  (`detail/tabs`) that one of them gave another argument. So: change what a core function takes
  or returns in a commit of its own, early, and no core test may list ALL entries of a point.
  What neither could see is how the two MEET (a brawler was told a tale, a patient waited for a
  doctor who was brawling): `sim.together-test` asks that. To know whether somebody is free to
  do as they like ask `think/state-of`, never `:mental-state` or `downed?` alone.
- **Light, the dark, caves, torches.** Three questions, one namespace each, all pure.
  `sim.light`: how light a cell is for the RULES (RimWorld's numbers: dark under 0.3, a lamp at
  most 0.5, straight lines of sight). `sim.gloom`: whether anybody KNOWS what is inside a
  mountain (a cell 3 or more steps from daylight is `hidden?` until one of ours, awake, has had it in sight
  with a light on it, or been within 3 cells of it, `gloom/eyesight`; a light alone or a stranger's torch tells nobody
  anything; that is kept in `(:seen (:gloom world))`). `sim.fog`: what is shut up in rock altogether.
  Every tool, click, label and dot asks `gloom/hidden?` or `out-of-sight?`, which cover the fog
  too: ask only the fog, and a dragged plan shows a cave by the hole in it.
  ANYTHING MAY SHINE: plug `{:id :lights (fn [world] [light ...])}` in at the point `:light`
  (a building needs only `:light` in its def). It is then drawn, throws shadows, shows the dark to who looks
  and counts for speed, without a word to any of them. `:carrier` makes it go with a pawn.
  `torches.torches` (`torches.edn`): in the dark people walk and work a fifth slower and mind it after
  a while (RimWorld). OURS: a torch in a free hand, for nothing, that makes work a tenth slower and shows what nobody knows.
  Who lights one is the term `:torches`, a rule of the house: never, always, or, as is usual, when in the dark with a
  way that leads on to a cell nobody knows, so known ground is walked and dug in the dark. The action Torch goes before it, until
  they sleep; strangers always carry theirs. `:torch` is a lamp that stands, advised where much work is done in the dark. `caves.caves` (`caves.edn`): tunnels in every mountain with room, roofed but for the
  mouth, with mushrooms that glow until picked and a crate at the end of the longest.
  A factor on speed is the point `:stat` (`stats/stat-now`); a pass of worldgen is `:worldgen`.
- **Sides and minds.** `:faction` on a pawn is its side, absent for ours; `:mind` decides
  which states, reflexes and pastimes it has, absent for a colonist. Only a colonist works.
  `entity/pawns` is EVERYBODY (who is hurt, who stands in the way), `entity/colonists` is ours
  (work, mood, alerts, the bar, who may be ordered about). Ask for the one you mean.
- **Events have any number of listeners** (point `:event`; the list of events is in
  `sim.events`). One system tells another something this way and in no other.
- **Scheduler, not a uniform tick.** `tick` = `advance-clock → schedule/run`.
  Per-tick work is what is plugged in at `:tick/normal`, `:tick/rare` and `:tick/long`
  (the core's in `sim.simulation`, with their order), not a hand-written pipeline. New
  bucketed entity kinds = a `:ticker-type`. `entity/add-entity`/`remove-entity` are the
  index chokepoint (they call `schedule/register`/`unregister`), keep ALL
  entity lifecycle flowing through them so the bucket index can't drift.
- **Kind-indexed entity queries (a second derived index).** Alongside the
  scheduler's bucket index, `(:kinds world)` is a per-kind SORTED-SET of ids
  (`{:pawn #{…} :item #{…} :tree #{…}}`). `entity/pawns|items|trees` read it, so a
  kind query is O(of-that-kind), not an O(all-entities) `(filter (vals :entities))`
  (it was run 3× per tick + per render layer per frame, nested in O(items×pawns)
  deliberation). Same contract as the scheduler index: maintained at the
  `add-entity`/`remove-entity` chokepoint (`index-kind`/`unindex-kind`), DERIVED,
  never the source of truth, stripped on save, rebuilt on load by
  `entity/reindex-kinds`. SORTED sets, not hash sets, so the queries iterate
  ASCENDING BY ID: deterministic per-kind iteration with no per-call sort, the
  precondition for parallel job execution (every worker must see entities in the
  same order). `all-entities` stays `vals`-order (its consumers sort if they need
  to). The counter for ids is in the world, as `:next-entity-id`.
- **Job-as-data, and a kind of job is ONE entry.** `(plug/add! :job {:id :repair :go-on repair-delta :claims (reservation/under :building-id)})`:
  how it goes on in a tick, and what nobody else may have meanwhile. `job/advance-delta` and `reservation/reserved-targets` ask it.
- **AI is four plugged-in lists, not a cond.** `sim.think` walks, first valid leaf wins:
  STATES (downed, mental break: the first that holds decides ALONE, even when it has
  nothing for them), REFLEXES (bleeding to death, on call for somebody who is, hungry,
  tired), for a colonist the work types by priority then column (fire, patient, doctor, bed rest, basic, build,
  grow, mine, plants, haul, research; within build: roofs, clear, construct, deliver,
  deconstruct), and a pastime (a stroll near home). `deliberate` is pure
  `(world,pawn) -> job-or-nil`; `sim.ai/redeliberate` routes the job through
  `sim.job/assign` (AUTO, so the reservation gate applies). A pawn without a job
  deliberates EVERY tick, so the next job starts in the tick the last one ended, unless
  `:idle-until` lies ahead (a pause between strolls, a wait after a job that failed); an
  interrupt that clears a job also clears `:idle-until`. So a giver must never scan all
  pawns, items or trees itself: add a delay to `think/context`. `sim.written-rules-test` holds
  that for items and trees, and that no rule of the game rolls without a seed or asks the wall
  clock, and that only `sim.ui.panel` mixes colors, menu screens included.
- **`advance` returns a *world*, not a pawn.** Pickup/drop need to touch
  both the pawn AND the item; returning a world makes that natural. Don't
  revert this, every job since haul depends on it.
- **Movement is grid-faithful but glides (RimWorld's model).** Pawns always *logically*
  occupy an integer cell; the smoothness is a render lie. `sim.movement/walk-toward`
  advances one tick. The step in flight, `:move {:from :to :elapsed :cost}`, is on the
  PAWN, not in the job: a step always finishes, whatever becomes of the job. Rules:
  (1) **`:pos` flips to the destination cell at move START** (the pawn occupies the cell it
  is ENTERING; so a mid-move pawn is selectable on its *leading* cell). (2) **Speed is in
  TICKS, never wall-clock**: `movement/step-cost` = the walker's own pace (`:move-ticks` /
  `:move-speed`, x √2 on a diagonal) + the flat `:path-cost` of the cell entered, which is
  that of the dearest thing in it, never a sum. The part of a tick left over goes into the
  next step. (3) **Only render lerps** (`sim.render.interp/draw-pos`). (4) A walker checks
  20 cells ahead at each step and replans when the way is blocked.
  THE PATHGRID HAS TWO LAYERS: `for-world` is passability (grid + buildings; regions, rooms
  and roof support hang on it), `for-walking` adds trees, planning costs and where one may
  stop. Trees never go into the first, or felling one would rebuild the regions. Planning
  and walking cost differ on purpose: avoiding water and waiting at doors count only when
  planning; loose items and half-built sites only when walking. Walls block; campfire,
  bench and bed are climbed over but nobody stops on them.
- **Player override pattern.** Player commands set `:priority :forced
  :source :player` on the job (the `job/forced-by-player` override). Auto-
  assignment later will check these.
- **Placement mode (reusable drag-rectangle).** `sim.ui-state/:mode`
  (`:select` or the id of the tool in hand) gates input, dispatched
  through `sim.tools`;
  `sim.input` no longer hand-branches each mode. In zoning mode a left-DRAG
  paints a rectangle (`Esc`/right-click cancels), and SHIFT+left-DRAG
  ERASES cells (`zone/remove-cells`, dropping emptied zones; preview turns red).
  The erase-ness is decided by whether Shift is held at drag-START and stored as
  `:erase?` in the drag, so it's stable for the whole gesture (RimWorld's
  pick-the-tool-then-drag feel). The in-progress rect lives in ui-state `:drag`
  (a preview, VIEW state, never saved); the
  committed result is a stockpile zone in the WORLD (`:zones`, saved). Same
  world-vs-view split as `:chosen`/`:hover`. The drag/commit core is
  payload-agnostic, `sim.zone/cells-in-rect` + the mode machinery are what a
  future building-placement tool reuses; only the "what to create" differs
  (`sim.zone/add-stockpile` filters to in-bounds/passable/unzoned cells). Pure
  model + geometry are headless-tested; the input-proxy drag and the GL fill are
  the untested edges.
- **Selection is broader than commands.** ANYTHING can be chosen, but verbs are
  kind-gated: `right-click!` orders only our people, and an `:action` says whom it is `:for`.
  A tool and a button for the same thing share its rule (`sim.orders`). Select-then-act, RimWorld-style.
- **One assignment chokepoint.** ALL job assignment routes through
  `sim.job/assign` (pure `world → world`: sets the job + logs `:job/assigned`).
  Player clicks, REPL helpers, and future auto-assignment all call it, so the
  set-job/log side effects can't drift between callers. The log entry is
  derived from the job map, so new job types log for free. An order may cut into another
  job, so a forced `assign` first puts down what the pawn carries, goods or a patient.
- **Reservations are a DERIVED query, not stored state.** `sim.reservation`
  answers "who claims target X" purely from the pawns' active jobs, each job
  encodes its target (`reserved-targets`: `:haul` → `[item-id]`; `:go-to` →
  nothing). `claimant` returns the LOWEST-id active claimer via `(apply min …)`
  (deterministic regardless of iteration order, and now `(entity/pawns)` yields
  pawns id-sorted via the `:kinds` index anyway, so the min is belt-and-
  suspenders); `can-reserve?` is true if unclaimed or self.
  **Release is a non-event:** a cleared job's claim just vanishes, so there is no
  release fn to call and no "phantom reservation" bug class. Two enforcement
  points: (1) `sim.job/assign` refuses an AUTO (non-forced) job whose target is
  claimed by another pawn (logs `:job/blocked`); forced player orders override
  (player is boss). (2) the haul `:pickup` phase guards on `can-reserve?` so a
  same-tick race can't double-grab. Invariant, **reserve what you'll write**:
  one-claimant-per-target makes pawn writes disjoint, which is the precondition
  for parallelizing job execution later (the runtime stand-in for ECS archetype
  write-analysis). The future parallel-assignment path is propose→reconcile over
  `claimant`, NOT lock-based CAS (which would be non-deterministic). `sim.reservation`
  depends only on `sim.entity` (it interprets jobs but never requires `sim.job`,
  keeping the graph acyclic).
- **Render layers are pure projections.** A layer = `(draw world batch)`.
  Compositor walks them in order. Z-order replaces ASCII precedence as
  the "what shows on top" mechanic.
- **Liveness vs. activity are separate axes.** `running?` (is the loop thread
  alive, `start!`/`stop!`, heavyweight, joins the thread) is distinct from
  `paused?` (should the live loop advance, `pause!`/`resume!`, just an atom
  write). The pause button/space take the atom-write path so they never block
  the GL thread on a thread-join.
- **Rendering is decoupled from the loop.** `sim.clock` ONLY advances the sim;
  the libGDX thread renders independently off the same atom. Pausing resets
  nothing, it just skips `drain-ticks`. `prev` keeps advancing every
  iteration, so a resume does NOT fast-forward through banked wall-time.
- **UI eats the click first.** Every click, drag and turn of the wheel is offered to
  `sim.ui.scene` before it can become a world command, the input-side mirror of "the panes are
  drawn last". That holds for the right button too. A new pane gets it for nothing.
- **Solid rects = a 1×1 white texture**, tinted and stretched through the
  existing SpriteBatch, no second renderer, no begin/end juggling. It backs the
  panes, the debug overlay and the selection box; it was
  the on-ramp to 32px sprites.
- **Hot-reload rides on var late-binding.** Direct `ns/fn` calls on the GL
  thread (layers, commands) re-resolve their var each frame, so reloads land
  live. Two captured-once exceptions: values injected into the input proxy
  (wrap them as `(fn [p b] (scene/click! p b))`), and the `run-loop!` body
  itself (loop edits need `(restart!)`, not just `:reload-all`).
- **Derived numbers are pure, never stored.** `sim.stats`, `sim.health/capacity` and
  `mood/target` are `(world/pawn) -> number`, recomputed on read (the `sim.reservation`
  discipline, one layer up): nothing to keep in sync, nothing to save, can't go stale. The
  exception is `:mood`, which has to remember where it was to drift. Grow a registry only
  when a value gains a real consumer (the value-per-cost rule).
- **Derived maps are kept and MENDED (`sim.derived`), and nobody says what changed.** Who can
  walk where, regions, rooms, fog, what holds a roof, gloom, the roof plan: each names what it
  is made from as a vector and goes through `derived/kept`. That compares the inputs with
  those of the last time (they are immutable, and what two of them share is skipped), and the
  map does the few cells that differ again in a copy. More than 400 cells, another size or other
  content is a full build, by the same code. Hand on the old object when the result is the same
  (`or-same`), as the maps above are kept by that. A new map gets one line in
  `sim.mending-test`, which makes random changes and compares with a map made anew. A map costs
  about 100 ns to ask for: for a loop over all cells fetch the array ONCE
  (`roof-support/holders`), never ask cell by cell. One mined cell on 250x250 costs about 1 ms over
  all of them, and the drawing side keeps its own the same way (`fog/fogged-cells`,
  `rock/outline`, `contact/cover`, `water/waves`, `lighting/dim-map`): the whole frame is about 10.
  Of a picture of the whole map only the rows that differ go to the graphics card.
- **Memory thoughts: plain pawn state + one writer + refresh-not-stack.** A memory
  thought is `{:def :age}` on the pawn's `:thoughts`; the def (`thoughts.edn`) holds
  the `:mood-offset` + `:duration`. ALL writes go through `sim.mood/add-thought`
  (append up to the def's `:stack-limit`, then the oldest starts over), called from BOTH
  execution models: a job emits a `:think` op, never the whole list, because whoever feeds
  somebody writes to them too; world-threading `breakdowns.breakdowns` calls it directly.
  Aging is a rare-band system (`age-thoughts`), same cadence as needs decay. State
  is plain, so it saves for free.
- **Mental breaks are a true interrupt.** `breakdowns.breakdowns` owns WHEN (a rare-band roll while
  mood is under a line: flips `:mental-state`, drops what is carried, clears the job); the
  state `:mental-break` of the think-tree owns WHAT (strolls and nothing else).
  The trigger runs BEFORE `advance-jobs`/`redeliberate`, so there is no idle gap. No new job
  type; clearing the job releases the reservation.
- **The tabs of a colonist are a registry over a row vocabulary.** `sim.detail` is the PURE content:
  each tab is a `(world pawn) -> [row ...]` over the few kinds of row its docstring lists;
  `sim.ui.colonist-pane` makes parts of them. Tabs are the point `:detail-tab`.
- **Roofs are STORED, not derived (the one exception to the pure-projection rule).**
  fog/regions/pathgrid/rooms are pure projections of the grid; the roof grid is NOT,
  because mining a rock cell leaves its roof overhead, so roof state diverges from terrain
  the moment you mine. It lives in the world (`:roof-grid`) and saves with it. Only the
  auto-roof PLAN (`sim.roof-plan`), the support field (`sim.roof-support`) and `indoors?`
  are pure functions on top.
- **What holds a roof says so in content; collapse fires ONLY on removal.** `:holds-roof?`
  terrain and built things (rock, fallen rock, walls, doors) hold what lies within 6.9 cells
  and is joined to them edge to edge through roof. Being in the way is not enough: a
  campfire or deep water holds nothing. Because `sim.roof-plan` offers only SUPPORTED cells, a
  pawn never builds roof that would fall (and a hall too wide to support keeps an open
  middle), so the ONLY way roof becomes unsupported is a holder vanishing. That makes the
  normal-band `sim.roof-collapse` scan a no-op in steady state and a cave-in the signature of
  over-mining. Determinism holds: sorted collapse order, seeded damage.

## Clojure gotchas we've already paid for

- **Only `^long` and `^double` are primitive arg hints.** `^int`, `^short`,
  etc. throw *"Only long and double primitives are supported"* at compile
  time. For Java interop methods with `int` params, drop the hint and let
  proxy box.
- **Primitive-hinted fns cap at 4 args.** Error: *"fns taking primitives
  support only 4 or fewer args"*. Drop primitive hints from the arg list
  and re-bind inside the body with `(let [x (long x)] ...)` to keep
  primitive math in the hot loop without exceeding the arity limit.
- **Don't use `^double` on a `def`.** It tries to resolve `double` as a
  type → collides with `clojure.core/double` (the fn). Use `^:const` for
  typed numeric constants and coerce explicitly with `(double v)` where
  needed.
- **Source order matters at cold start.** `clj -M:repl` compiles
  top-to-bottom in one pass. `:reload` is forgiving because vars from the
  previous load still exist. Define functions *before* their callers in
  source order; reach for `(declare ...)` only when there's a real
  mutual recursion.
- **`:reload` vs `:reload-all`.** `:reload` recompiles only the named ns.
  `:reload-all` walks the require graph. After multi-file edits, do
  `(require 'user :reload-all)`, it's the canonical "reload everything"
  one-liner.
- **`defmulti` is `defonce`-like.** Reload doesn't reset dispatch tables.
  `defmethod` re-registers in place. If you ever rename a dispatch value,
  the old methods linger, `(.removeMethod multi old-key)` to clean up.

## Environment notes (Windows specifics)

- **Windows console is CP-1252.** Cannot render `█`, `…`, etc. Use ASCII
  fallbacks (`#`, `...`) in any string that hits stdout.
- **JDK 24 removed `-XX:+ZGenerational`.** ZGC is now generational by
  default. Don't add the flag to `:jvm-opts`.
- **Maven `:classifier` is no longer supported in deps.edn.** Use
  `groupId/artifactId$classifier` in the lib name. Example:
  `com.badlogicgames.gdx/gdx-platform$natives-desktop`.
- **libGDX 1.13.1 pins LWJGL 3.3.3, which predates JDK 24's JNI version**
  → `[LWJGL] Unsupported JNI version detected` warning. Fix: override all
  six LWJGL modules (lwjgl, -glfw, -jemalloc, -openal, -opengl, -stb) plus
  their `$natives-windows` to 3.4.1 in deps.edn. ALL modules must share one
  version, mixing 3.3.x and 3.4.x crashes at runtime.
- **`--enable-native-access=ALL-UNNAMED`** is in `:run`/`:repl` jvm-opts to
  silence the JDK native-load restriction warning (libGDX loads .dll via
  `System.load`). Will become a hard error in a future JDK.
- **deps.edn changes need a full REPL restart**, not `:reload-all`, the
  classpath is fixed at JVM launch.
- **Clojure CLI from the official PowerShell installer registers a PS
  module, not a binary on PATH.** External tools (Zed, IntelliJ, CI)
  can't find `clojure.cmd`. Fix: `scoop install deps.clj` for a real
  binary shim on PATH.
- **`clojure.pprint` / `clojure.repl` aren't auto-loaded.** Add them to
  `dev/user.clj`'s `:require` block explicitly.

## REPL workflow

Boot: `clj -M:repl` (dev paths + helpers loaded). The window opens on the
MAIN thread (uniform on all platforms; required by macOS), and a
`clojure.main` REPL runs on a daemon background thread reading the same
terminal. On macOS compose the `:mac` alias: `clj -M:mac:repl`.

```clojure
(in-ns 'user)               ;; the helper namespace
(reset-world!)              ;; fresh world
(spawn-pawn! "Test" [5 10])
(go!)                       ;; start engine + resume (window already open)
(status)                    ;; loop/paused/tick/counts at a glance
(pause!) (resume!)          ;; or click the in-window button / press space
(debug!)                    ;; toggle path overlay (or press backtick in-window)
(reload-defs!)              ;; reload content from resources/defs/*.edn (no ns reload)
(new-mod! "Drum")           ;; a new mod in the folder `mods`, loaded at once
(reload-mods!)              ;; load all mods again, as F8 does
(check-mods!)               ;; does a day play the same each time, also with a save on the way?
(tick! 100)                 ;; manual step, works even while paused
(quit!)                     ;; close the window = exit the process
```

Window-life = process-life: the window launches with the process and closing
it (or `(quit!)`) exits. So there is no `(go!)`/`(halt!)` window spawn/kill,
`go!` now just starts+resumes the sim clock, `halt!` stops it (window stays).

After editing source: `(require 'user :reload-all)`, preserves the world
atom via `defonce`. Layers, commands and panes reload live. **But edits to
`run-loop!` itself need `(restart!)`**, the running clock thread holds the
old compiled loop body until `start!` respawns it.

`clj -M:run` is "run only" (no REPL). Closing the window exits the process.

## Testing & tooling

- **Run the suite:** `clojure -M:test` (the cognitect test-runner over `test/`).
  It compiles every test ns, so it also catches compile errors in their requires.
- **Headless compile-check a GL-dependent ns** (e.g. after editing `sim.input`,
  which the suite may not load): `clojure -e "(require 'sim.input :reload)"`. This
  compiles the libGDX-importing proxy WITHOUT opening a window; reflection
  warnings print here too. `sim.input` itself has NO automated test (it's the GL
  proxy edge), so smoke-test placement/select/order in the app after touching it.
- **No `timeout` on macOS** (`zsh: command not found: timeout`). Just run the
  command; don't prefix `timeout`.
- **Em dashes: existing code is grandfathered, your edits are not.** Many existing
  docstrings/comments contain U+2014; the `block-em-dash.sh` PreToolUse hook
  rejects any NEW write that adds one. When you MOVE or edit that text (e.g.
  extracting a fn with its docstring), strip the em dashes to ASCII first or the
  Write/Edit is blocked.
- **clj-kondo is not on PATH** here; verify lint findings by inspection.

## Open questions / not yet decided

- **Items in `:entities` vs separate `:items` map.** Currently unified. UPDATE:
  the `:kinds` index (per-kind sorted-set of ids) makes kind queries O(of-kind)
  over the unified map, so the *performance* motive to split has largely
  evaporated; revisit only if a kind needs a genuinely different storage shape.
- **Carried items have `:pos nil`.** No visual indicator that a pawn is
  carrying something. Could add `@s` rendering when carrying, deferred
  until libGDX layers are in place.
- **Job action abstraction.** Haul defmethod is verbose because every
  branch threads through `entity/update-entity`. A `[updated-pawn
  mutations]` shape might emerge once we have a 3rd job type. UPDATE: `:eat`
  (the 3rd type) landed and reused the existing helpers (`walk-toward`,
  `next-phase`, `mark-state`, `set-job`) cleanly, no refactor needed for
  walk-to-target-then-act jobs. The question stays open for a genuinely
  different shape (mining = modify terrain; building = create an entity).
- **Path caching vs. replanning.** A `:go-to` path is computed once and followed
  via `:path-index`. It's primed eagerly at assignment (`job/assign` →
  `prime-path`) so the route lives in world state immediately, the overlay
  draws it the instant the order is given, even while PAUSED (no tick has run).
  `walk-toward`'s lazy `(nil? path)` branch is the fallback: it recomputes
  whenever `:path` is nil (haul nils it per *phase* via `next-phase`; future
  dynamic obstacles will nil it for a free recompute). Correct ONLY while the
  grid is NO LONGER static mid-walk: player-built walls are the first runtime
  walkability change, so *step-validation* is LIVE: before entering the next cell,
  `walk-toward` checks it (and, for a diagonal, both corner cells) against the
  `sim.pathgrid` PathGrid and nils `:path` when a wall has appeared, so the existing `(nil? path)` branch replans for FREE.
  Passability is the derived PathGrid (terrain + building blockers) that
  `find-path` and `sim.regions` both read. Do NOT add recompute-every-
  tick (A* is now the array-backed implementation in
  `sim.pathfinding`, fast, ~2-12× the old map-based scan, but a full replan
  every tick is still wasteful). **Stages 1-2 of the reachability work are DONE:**
  `sim.regions` labels passable cells into connected components and `find-path`
  short-circuits to nil in O(1) when start/goal are passable but in different
  components (~15,700× on the 120×120 split-grid worst case: 1.69ms → 108ns warm).
  Stage 2 made it a CHUNKED region graph (12×12 chunks, cross-chunk adjacency, a union-find
  component layer), mended by chunk (`sim.derived`): a mined cell costs 0.2 ms on 250×250.
  STILL deferred: hierarchical pathing (HPA*) for big maps. This is
  RimWorld's model (regions + reachability cache + per-step path validation).
- **GLFW restart-in-same-JVM is now moot.** The unified main-thread model
  removed the window spawn / `(go!)`-reopens-window path, so the old "can we
  restart libGDX in one REPL session?" question no longer applies,
  window-life = process-life, and a fresh run is a fresh JVM.
- **Not yet drawn:** furniture, animals, weapons
  in hand.
- **Terrain render perf: the FBO cache.** `sim.render.terrain-cache` renders terrain+fog into an
  offscreen FrameBuffer once (32 px a tile), with mipmaps for far away, and blits ONE quad per
  frame. 128 px a tile would be 32,000 pixels for a map of 250, more than a texture can have, so
  close up `sim.render.sharp` lays finer pieces over it. The minimap, the water's shore and the
  trails read this one.
  Invalidation is grid IDENTITY (the pathgrid trick: `tile/set-tile` returns a
  new grid); a miss diffs the two grids and repaints only a 5x5 patch per changed
  cell (`dirty-rects`), so mining shows within a frame; their mipmaps are mended too, by drawing. A cell's picture must
  therefore read at most TWO cells out and never spill past its border. A new map,
  a content reload or 256+ changes bake in full; a map-size change reallocs.
  Two-call API for the GL begin/end nesting rule: `ensure!` BEFORE the world
  batch begins, `draw` inside it. Water bakes as plain color,
  and what moves on it is drawn over the blit every frame (`sim.render.layers.water`).

## Files to know

- `src/sim/plug.clj`: where systems plug in: `points` (the table), `add!`/`add-all!`,
  `entries`, `entry`, `view` (a value derived from a point, worked out once).
  `src/sim/mod_folder.clj`: reads a `mod.edn`, and loads the parts in `builtin`. `src/sim/mods.clj`: mods of the player, in the
  folder `mods`; one with a fault is left out whole. NOBODY EVER SORTS MODS: the same mods are the same game whatever their folders
  are called (`sim.mods-test`), so nothing may hang on who was loaded first. All that a mod brings is called after it, `:drum/play`.
  `src/sim/changes.clj`: PURE: what mods change of content of others, settled at once: `#add`, `#times`, `#without`, who has the last word,
  and what they disagree about, which the player is asked once on the title screen (`sim.ui.mods-notice`).
  `src/sim/reload.clj`: all mods loaded again while a colony is played, with F8, the Mods page or `(reload-mods!)`: taken out (`mods/again!`), loaded from
  their files, and the world put through the door of a save (`save/again`). ALL OR NOTHING: with a fault in a mod that was there, or a throw in 125 ticks
  of trial, everything is as before. After a crash it lets time go on. `src/sim/mod_check.clj`: plays a day three times, once with saves on the way, and
  says what differs. `src/sim/mod_start.clj`: a new mod to begin with. A mod that changes a var of ours by force (`alter-var-root`) is left out.
  `src/sim/renames.clj`: PURE: what a mod says has another name now (`:renamed`, `:was` in its `mod.edn`), put into old saves and into what other mods
  say. No version is asked for: an old name is never given to anything new. What a system remembers in another SHAPE it puts right at the point `:once`. `src/sim/plain.clj`: a mod in one file, in plain words. `src/sim/pastime.clj`:
  ways to spend free time, as content.
- `src/sim/events.clj`: the queue, `handle` (every listener in turn), the list of events.
- `src/sim/defs.clj`: the Def DB: `defonce` content registry loaded from
  `resources/defs/*.edn` at ns-load, spec-validated. Lookups `terrain`/
  `material`/`need`/`need-decay`/`thing`/`thought`/`trait`/`skill`/`backstory`/
  `name-pool`/`ids`; `load!`/`load-sources!` (the mod seam), `add-content!`/`add-category!` (what a system brings). NOT in the world; NOT saved.
- `resources/defs/{terrain,materials,needs,things,thoughts,traits,skills,backstories,names}.edn`:
  game content (move-cost/passable?/opaque?/char; weight/char; per-need decay; per-type
  construction templates; memory-thought mood-offset+duration; trait stat/mood offsets +
  conflicts; skill labels; backstories; name pools). Edit + `(reload-defs!)` to retune.
- `src/sim/world.clj`: the atom + initial-state shape (incl. the derived
  `:schedule` and `:kinds` indexes)
- `src/sim/maps.clj`: PURE: whose is what (`of-core`, `owners`), `view`, `on` (do something on another map), `lend`/`own`,
  `live?`, `awake` (catching up), `add`, `move`, `colonists` (of all maps).
- `src/sim/save.clj`, `saves.clj`, `keeping.clj`: see Saves. `src/sim/ui/saves_pane.clj`: the page of all saves.
  `src/sim/render/photo.clj`: the small picture of a save, read from the graphics card some frames after it was taken.
- `src/sim/simulation.clj`: the pure tick function + the core's band systems, in their order,
  and who grieves for whom (listeners of `:pawn-died`)
- `src/sim/schedule.clj`: tick-band scheduler: bucket math, the derived bucket
  index, `run`/`run*`, `reindex`
- `src/sim/clock.clj`: the simulation clock. A tick that throws stops it and leaves the last
  good world in `saves/crash-<tick>.npy` (`crash`; the player is told by
  `src/sim/ui/crash_notice.clj`): `(sim.save/load! "crash-<tick>")` and one tick throws the
  same again. Fixed-timestep tick driver, which
  runs slow under overload rather than banking owed ticks;
  `start!`/`stop!` (liveness, one stop flag PER thread), `pause!`/`resume!`/`toggle-pause!` (sim-time)
- `src/sim/job.clj`: `advance-delta`, the core's kinds of job (plugged in at the end), `assign` (+ `prime-path`:
  eager go-to pathing at assign time), job constructors, state predicates, and the
  FSM transitions (`mark-state`/`next-phase`/`mark-in-progress`). The gliding
  movement core was extracted OUT to `sim.movement`; the kinds of job call
  `movement/walk-toward`. Keep job to FSM + assignment.
- `src/sim/movement.clj`: the gliding core shared by every walk-to-target job:
  `step-cost`, `plan` (a route from where a step in flight will end), `glide` (one tick of
  it), `walk-toward` (glide, start the next step, or replan). Depends on
  entity/pathfinding/pathgrid.
- `src/sim/pathfinding.clj`: 8-directional A*: `find-path` over `pathgrid/for-walking`;
  octile heuristic, no diagonal past a blocked cell or a door (`:no-cut`, one rule for A*,
  regions and movement). State in primitive arrays that each thread keeps from search to
  search (`Buffers`; cells are marked by search number, nothing is cleared), a binary heap
  ordered by a total `(f, idx)` key. Returns nil at once via `sim.regions` when start and
  goal are in different components.
- `src/sim/derived.clj`: the tool all derived maps share: `of-world` (one result for each of the last two
  worlds, for drawing), `kept` (the last few results, each with
  what it was made from), `changed` (which cells differ between two inputs), `standing` (what
  stands where, the same object while no map can tell the difference), `or-same`, `each-cell`,
  `beside`, `round`. Reads fields of Clojure's vectors to skip what two share; `sim.derived-test` holds it.
- `src/sim/differs.clj`: PURE: `each`: which entries of one map are another object in the next one, by
  walking only what the two do not share: some twenty of ten thousand entities in microseconds.
- `src/sim/regions.clj`: PURE CHUNKED region graph (RimWorld's reachability
  cache): `of-pathgrid` floods 12×12 chunks into per-chunk-canonical region NODES
  (neighbors by the SAME 8-dir + corner rule A* uses, size, door?, outer?), and `label`
  union-finds them into COMPONENTS so `reachable?` is an O(1) compare. Made from the PathGrid's
  `:open`, `:portals` and `:deep`: a change floods its own chunk and relinks those round it.
  `reachable?` (takes a world), `region-at`/`count-regions` (NODE count, not
  component count), `each-region`, `each-cell`; `of-grid` is a terrain-only convenience. NOT
  in the world, NOT saved. Deferred: HPA*.
- `src/sim/pathgrid.clj`: the derived per-cell arrays, in two layers (see the movement
  decision): `for-world` (`passable?`/`step-open?`) from terrain + buildings, and
  `for-walking` (`plan-cost`/`walk-cost`/`standable?`) with the trees.
- `src/sim/reservation.clj`: PURE derived reservation queries
  (`reserved-targets`, `claimant`, `can-reserve?`) over pawns' active jobs; no
  stored state, release is automatic. Never requires `sim.job`. For a caller
  checking MANY targets, build `claims` once (one O(pawns) pass: target ->
  lowest-claimant) and filter with `reservable?`, instead of `can-reserve?` per
  candidate (which re-scans all pawns). `claim` adds one pawn to that map; the
  idle-pawn pass uses it to share ONE map per tick (see `think/context`).
- `src/sim/zone.clj`: PURE zones + rectangle geometry: `cells-in-rect`, `paint` (the one way
  to make or extend one), `add-stockpile`, `remove-cells`, `change`, `remove-zone`, `zone-at`,
  `stockpile-cells`, `label`.
- `builtin/farming/farming.clj`: PURE: `crops`, `known-crops`, `first-crop`, `to-harvest`, `to-sow`,
  `in-the-way`, `wants?` (what a sower asks every tick), `summary` (for the pane). `pane.clj`: the settings of a field.
- `builtin/groundwork/groundwork.clj`: `becomes`, `maker` (what can be made of a cell as things are), `open-orders`, `mark`, `unmark`,
  the job, its giver, waking. `ui/groundwork_tools.clj`: a tool for each kind. `render/layers/groundwork.clj`: the marks.
- `src/sim/weather.clj`: PURE: `degrees` (outside), `parts`, `blend`, `coming-down`, `wind`, `odds`, `put-on`, `shown` (the
  kind to call it by), `growth-factor`. `builtin/outdoors/outdoors.clj`: `out?`, who gets wet and slow.
  `builtin/snow/snow.clj`: `depth`, `stage`, `snow-system` (a 167th of the cells every 5 ticks), `tread`.
  `builtin/lightning/lightning.clj`: `lightning-system`, the last strikes, the flashstorm.
- `src/sim/field.clj`: PURE: `field`, `cells`, `flow`: a whole number for every cell that flows to its
  neighbours, by `:side` and `:up` shares of 4096. The numbers lie in an `IntBuffer`, so that worlds stay
  equal by content; never write to one a world holds.
- `src/sim/heat.clj`: `degrees`, `step`, `sources`, `shares` (derived, kept), `heat-system`.
- `builtin/fuel/fuel.clj`: `ticks-left`, `units-left`, `room`, `burn-system`, the `:refuel` job, its giver, its
  reflex in a frost, the alert.
- `builtin/exposure/exposure.clj`: `discomfort`, `harmful?`, `suffer`, `exposure-system`, the moods.
  `builtin/refuge/refuge.clj`: `havens`, `best-haven`, the `:shelter` job, its reflexes and alerts.
  `builtin/larder/larder.clj`: `pace`, `keep-system`.
- `src/sim/elements.clj`: `pour`, `reacts`, `round` (the cells of a burst), `given-by-buildings`.
  `builtin/fire/wet.clj`: `share` (0 dry to 1 soaked), `wet-system`.
- `src/sim/damage.clj`: `harm`, `share`, `holds-out`. `builtin/repair/repair.clj`: the `:repair` job.
- `builtin/fire/fire.clj`: PURE `grown`, `spark-catches`, `heat-lights`; `size`, `burns?`, `fuel` (what burns on a
  cell), `danger` (for the storyteller and the weather), `fire-system`, the gathered lights: the fires
  of 4x4 cells shine as one, as only 128 lights are drawn.
- `builtin/fire/burning.clj`: catching fire, `:roll-about`, `:get-out`. `builtin/fire/firefighting.clj`: `to-fight`,
  the `:fight-fire` job, `alarm-system`. `builtin/fire/blaze.clj`: the letters and the alert.
- `src/sim/render/film.clj`: something thin over many cells, from one byte a cell and a few lines of
  GLSL: trails, burnt ground, glowing air. `render/flames.clj`: PURE: flames and sparks at a moment, no
  particle is kept. `render/layers/fire.clj` draws them.
- `src/sim/ui/zone_pane.clj`: the pane of the selected zone; its settings are the point `:zone-pane`.
- `src/sim/render/layers/zones.clj`: zone floor overlay + live drag preview (pure rect
  geometry + untested GL fill); composed just above terrain.
- `src/sim/think.clj`: the pure walker (`deliberate`), the core's states, reflexes, work types
  and givers, and `work-types`/`default-priorities` for the Work pane.
  Givers take `(world pawn ctx)`: `ctx` (`think/context`) holds the O(pawns) views
  (claims, patients) built ONCE per tick by `simulation/redeliberate-idle-system`
  and advanced with `note-assigned`. A giver must never scan all pawns itself if
  `ctx` can carry the answer: that made the pass quadratic (87% of a 1000-pawn tick).
- `src/sim/ai.clj`: `advance-job-delta` (job execution, every tick; finishes a step in
  flight, lays down the downed, clears a finished job), `idle?` (is it time to look for
  something to do) + `redeliberate` (walks `sim.think`, then `job/assign`s the result)
- `src/sim/log.clj`: debug log helpers (append/recent/of-type/for-pawn)
- `src/sim/inspect.clj`: PURE tile inspection: `describe-tile` (concept-line
  strings incl. a pawn mood line), `selectable-at` (what a click takes: people by drawn
  body, then the tile's things by id). Headless-tested.
- `src/sim/pawngen.clj`: PURE deterministic colonist generation (`generate`/`pawn`):
  rolls name/gender/age/backstory/traits/skills+passions over a seeded `sim.rng`
  stream, so a same-seed colony reproduces. Draws over SORTED def ids.
- `src/sim/stats.clj`: PURE derived pawn stats (`stat`): `base + Σ trait offsets`, times a
  capacity, floored, never stored: `:move-speed` (sim.movement), `:work-speed-global`
  (sim.skill/work-speed, which adds hands and eyes per skill), `:mental-break-threshold`.
- `src/sim/skill.clj`: skill-scaled work, xp and fading, pure math over `:skills` and
  `skills.edn`: `governing` (work type -> skill), `level-factor`, `work-speed` (what every
  work site adds per tick), `build-success` (botching), `gain-xp` (passion, the daily cap,
  levels), `fade`. NO entry = neutral 1.0. Job sites emit xp via `job/work-xp-delta`; a
  level-up logs `:skill/level-up`. `:haul` is ungoverned.
- `src/sim/mood.clj`: `target` (pure) and `mood` (the stored one, else the target),
  `drift` (one rare step between them), `active-thoughts` (all that weighs on them now),
  `memory-thoughts`/`add-thought`/`age-thoughts`. Above defs/health/roof/skill.
- `builtin/breakdowns/breakdowns.clj`: `mental-break-system`, `depths`/`break-line`/`break-risk` (the
  three lines, also read by the alerts), `should-break?`, `start-break`, `break-label`. `told.clj`: what the player hears of it.
- `src/sim/health.clj`: Phase 2 health: derived capacities (`capacity`/`pain`/
  `bleed-rate`/`downed?`/`dead?`, all guarded by the `impaired?` fast path),
  `apply-damage` (seeded part pick + merge + vital-kill), `kill` (corpse +
  `:pawn-died` event), `tend-quality`/`tend-worst`, `lying?`, `health-system` (normal band, rare-due,
  impaired-only). Content: `bodies.edn` (flat coverage table) + `hediffs.edn`.
  Below sim.mood/sim.stats in the require graph (they read it, not vice versa).
- `src/sim/terms.clj`: PURE: `value` (what everybody asks), `choice`, `usual`, `sound`, `played-by` (a game not
  begun), `in-force` (which option of a rule holds), `settled`, and `tellers`/`levels`/`rules`/`shown` for the page.
- `src/sim/danger.clj`: PURE: `grade`, `size`, `by-size`. `src/sim/rhythm.clj`: PURE: the kinds of clock, `beat` and `due`.
  `src/sim/sixty_days.clj`: PURE: `with`, what sixty days bring under a choice, kept for each.
- `src/sim/storyteller.clj`: the event director: `beats`, `spared?`, `newcomer-chance`,
  `pick-incident`, `storyteller-system`, `change`, what the core's incidents do,
  `ask-to-join`/`welcome`/`turn-away` (the letter of somebody who waits for a yes, at the
  map's edge or `:at` a cell, maybe `:hurt?`), `active?` (is an incident lingering).
- `builtin/social/social.clj`: plugs relationships in: specs, gratitude, grief by opinion, founders,
  daily forgetting. `builtin/social/opinion.clj`: PURE: `fit`, `remember`, `forget`, `reasons`,
  `opinion`, `standing`, `circle`, `thoughts`. `social/talk.clj`: `talk-system` (one round a
  second, neighbours by 6-cell squares; who sees whom is `light/sees?`), `weight`, `talk`. `social/words.clj`: the
  sentence told of a talk, and the last 12 each colonist keeps. `social/brawl.clj`: `chance`,
  `start`, `foe`, the `:brawl` job, how it ends, the alert. `social/tab.clj`: PURE rows of the
  tab. `render/layers/speech.clj`: bubbles, dust and blows,
  lines to friends and rivals. `art/social.clj`: the pictures.
- `src/sim/party.clj`: a group of strangers with one plan: `come-in`, `way`, `gathered?`,
  `call-off`, the `:depart` job. `builtin/travelers/plans.clj`: PURE: where they go in, stop, sit
  and leave. `builtin/travelers/travelers.clj`: the two incidents, `look-after` (one party's stages), what
  they do meanwhile (their `:think` entries), tale and present.
- `builtin/triggers/triggers.clj`: `trigger-system`, `act` (one action of a script). `areas.clj`: their shapes under `F5`.
  `src/sim/area.clj`: rectangles: `cells`, `grow`, `inside?`, `middle`.
- `builtin/places/places.clj`: PURE: `settle` (worldgen's pass), `put-ruin`, `put-vault`.
- `builtin/places/finds.clj`: what containers hold (`roll-goods`, `roll-sleepers`) and the
  listener of `:opened`. `src/sim/cargo.clj`: `roll`, goods for so much silver.
- `builtin/trails/trails.clj`: `worn` (0 to 1 for a cell), `wear-down` (who begins a step wears the
  cell; what has healed is forgotten once a day). `render/layers/trails.clj` draws it: a film
  after the water (`wear`), looked at anew every 250 ticks.
- `builtin/dirt/dirt.clj`: `ways` and `units` (what lies on a cell), `cleanliness`, `describe`,
  `doorsteps`, `tread-in`. `builtin/dirt/marks.clj`: PURE: `marks` (all on one cell, from its
  ways), `floor` (all cells, looking only at what changed). `render/layers/dirt.clj` draws them,
  `art/dirt.clj` is their pictures.
- `builtin/traffic/traffic.clj`: `count-steps`, and PURE questions: `steps`, `visits` (steps a day within 8
  cells), `heat` (both for the whole map), `haunts` (beds, people, and the busy cells they
  step on), `far` (ticks on foot from those), `spots` (by
  a range of walk and of visits), `within-sight`, `out-of-reach`, `crossings`, `ways`. Its memos hang
  on the identity of what they were made from, never on time, or an overlay could change the
  story. `render/layers/traffic.clj`: the overlay: PURE `level` (by doublings), `picture` (one pixel
  a cell, anew every 250 ticks), `opacity` (thin from close by); one quad.
- `src/sim/distance.clj`: PURE: `from`, ticks on foot from the nearest of many cells to every cell
  of the map, by the costs that planning uses; 1.4 ms on 160x160.
- `src/sim/text.clj`: PURE: `width`, `wrap`, `cut`, `about` (15k), `signed`: text measured in units without a
  window; `go-by!` takes the widths of the letters really made.
- `src/sim/curve.clj`: `at`, a value on a line through `[from to]` points; for content curves.
- `src/sim/record.clj`: PURE: `note`, `begin`, `over`, `add`; `of`, `causes`, `now`, `latest`, `tidied`. Requires only
  `sim.defs`. `record/system.clj`: what the record hears of by events, friends and rivals (once a day), the tidying.
  `record/words.clj`: PURE: everything said of it: `life`, `came-of`, `said` (a new kind of letter is a method of
  `paragraphs`). `record/hands.clj`: who took away what held a roof. `record/death.clj`: what stood round a death.
  Tests share `test/sim/record/camp.clj`.
- `src/sim/letters.clj`: the letter feed: stored event notifications
  (`:letters`, saved), `post` (the one writer) / `dismiss` / `by-id` / `halts?` +
  def-resolving `title`/`titles`/`body`/`envelope` (letters.edn).
- `src/sim/holdings.clj`: how much there is of everything, kept and mended from world to world: ask it
  and never walk over all items.
- `src/sim/stock.clj`: `rows` (what there is, and the change in a day) and the counts it keeps.
- `src/sim/people.clj`: PURE: the People table: its tabs, columns and order.
- `src/sim/doing.clj`: PURE: what somebody is doing in a few words; the point `:doing`, by job type or state.
- `src/sim/under_way.clj`: PURE: work that takes a while and how far it is; the point `:under-way`.
- `src/sim/settings.clj`: what the player chose for themselves, in `settings.edn`: size, temperatures, the terms played last.
- `src/sim/temperature.clj`: how a temperature is WRITTEN: Fahrenheit, or Celsius if the player chose that (Menu, Interface).
  The world, all content and the REPL are in Celsius. Never write a degree sign by hand: `temperature/text`, and in a text
  that is content `{-2.5°}`, in Celsius, which `says` and `letters/body` fill in.
- `src/sim/detail.clj`: PURE: what the tabs of a colonist say, as rows. Headless-tested.
- `src/sim/choosing.clj`, `actions.clj`, `orders.clj`, `formation.clj`: PURE: what a box or a click takes; the
  buttons for the chosen; the marks on one plant or building; places and who goes where.
- `src/sim/command.clj`: player commands; the one bridge between the world
  and ui-state atoms. left-click = cycle-select; right-click = move order
  (ours only: the point `:command`, `:open` first and `:go` last); `can-place?`, `build!`,
  `build-line!`, `build-span!`
- `src/sim/input.clj`: InputAdapter proxy (mouse/keys → commands + pause +
  backtick→debug + `F1`..`F7`→region/pathgrid/rooms/roof/hitbox/traffic/heat overlays (also a
  row of signs at the right, `sim.ui.overlay-row`) + mouse-move→hover, `F8` loads the mods again).
  Placement modes are NOT hand-branched here anymore: a `tool-keys` map enters a
  mode and the left-press/drag/commit/cancel all dispatch through the `sim.tools`
  registry; the proxy is untouched by a new one.
- `src/sim/tools.clj`: what the player can hold (RimWorld's Designators): the point `:tool`,
  plus one tool `:build/<def>` for every thing def that says `:architect {:in :order :by}`, so a
  new building gets its button from its def alone. `:drag?` true is a rectangle
  gesture (`:on-commit [start current erase?]`), false a click
  (`:on-click [tx ty shift?]`). `:select` is the default fall-through, not a tool.
- `src/sim/ui_state.clj`: camera + `:chosen` (ids of one kind) + `:hover` + `:mode` +
  `:detail-tab` + `:open` (which pane, `open-pane`/`open-pane!`) + `:debug?`/`:debug-regions?`/`:debug-pathgrid?` view-state (plain
  data); `chosen`/`choose!`, `selected`/`select!`, `hover`/`set-hover!`, `detail-tab`/`set-detail-tab!`,
  `debug?`/`toggle-debug!` (+ the region/pathgrid toggles)
- `src/sim/ui/`: `size` (units), `kit` (the parts, PURE), `panel` (draws them; all colors), `scene`
  (which panes, the mouse, scrolling, explanations; pure but for its last part), `layout` (where
  panes lie, PURE), `signs`, `says` and `go` (explanations and links). Then one file per pane:
  `bottom_bar`, `stock_pane`, `colonist_bar`, `minimap`, `overlay_row`, `side_list`, `cell_note`,
  `build_pane`, `people_pane`, `work_pane`, `colonist_pane`, `chosen_pane`, `action_row`, `zone_pane`,
  `letter_pane`, `crash_notice`, `reload_notice`, `size_pane`, `terms_pane`, `saves_pane`, `menu_pane`, `mods_notice` (the question where mods disagree) and `mods_pane` (all they disagree about, to change at any time).
- `test/sim/ui/measure.clj`: `faults`: every pane in every room and size: nothing outside, nothing
  covered, no text cut or on other text, whole pixels. `test/sim/ui/panes_test.clj` asks it for all
  panes and proves with a planted fault that it would find one; `colony.clj` is a small colony
  with one of every trouble. A new pane is measured by being plugged in; its own test asks for
  its content (`colony/pane`, `words`, `click!`).
- `src/sim/render/pace.clj`: WHEN a frame begins: on a Mac right after a refresh of the display the
  window is on (CVDisplayLink), and on faster screens every so many refreshes that 60 a second are
  reached. Then vsync and the limit of libGDX are OFF: two limiters that do not know each other
  dropped or doubled up to 8 pictures a second. Elsewhere it is both, as before. Sums are PURE.
- `src/sim/render/nap.clj`: while the screen sleeps (only a Mac says so) the clock is paused and no
  frame is drawn; awake again, the game stays paused until the player lets it go on.
- `src/sim/render/frames.clj`: how long the last 600 frames took and how many came late, said by the
  debug overlay (backtick).
- `src/sim/render/patches.clj`: PURE `covering`, and `draw!`: a layer over the whole map (water,
  trails, snow) is drawn only in the patches of 8 cells that have some of it; `shader` for those.
  `picture`: a texture with one pixel a cell. `layers/tint.clj`: colored cells (zones, orders, roof plans), those in view only.
- `src/sim/render/gdx.clj`: libGDX window, layer compositor, the panes, input wiring;
  `src/sim/screens/play.clj` draws the layers in order and says where the point `:layer` comes in
- `src/sim/render/sprites.clj`: every graphic image, cut into cells and packed into an
  atlas with repeated edges (no seams between joined walls); `draw-graphic!` is the
  one blit, taking a map of what the caller knows (`:seed :links :count :now-ms ...`)
- `src/sim/render/detail.clj`: PURE: `levels`, by the pixels a tile covers; `now`, those of this frame.
- `src/sim/render/blocks.clj`: PURE: what lies and stands where, by blocks of 16 cells, brought up to each
  new world by `differs`: `each-on` (a shelf, in some cells), `everywhere`. A block that is the same
  object holds the same things. Whoever draws asks this and never walks over all entities.
- `src/sim/render/ahead.clj`: WHICH world a frame draws. A new one is first looked at on a thread of its
  own (`look-at!`: what a layer wants to know of a world, PURE, kept by `derived/of-world` for two
  worlds), and the frame draws the one before until that is done, mostly for one frame, at most 100 ms.
  So a layer that has much to work out per world plugs a `look-at!` in and keeps the drawing thread free.
  When the clock stands the world is drawn at once.
- `src/sim/render/crowd.clj`: PURE: everybody of a world as fields (`Person`: where drawn, pose, facing), worked
  out once for all layers. `bodies.clj`: PURE: what stands in the picture, far to near (`in-frame`): people from
  the crowd, all else kept by block with its key and shadow. The RULES of the order are in `zsort.clj`, and
  `sim.render.bodies-test` holds the one against the other after random changes.
- `src/sim/render/quads.clj`: the batch everything is drawn with: a SpriteBatch to whoever draws, but it holds
  eight textures at a time, so that the depth sort does not mean thousands of draw calls (5,400 a frame
  with 1,000 people, now 50). A shader for it is made with `quads/corner` and `quads/paint`; any other
  works too, one texture at a time. An array of corners may have 4,000 pictures at most.
- `src/sim/render/pieces.clj`: PURE: which pieces of sharp ground are wanted, in what order, in which
  place, and what of them is due when cells change. `sharp.clj` paints them, a few ms a frame.
- `src/sim/render/scenery.clj`: PURE: what is in the far picture of a block, and which pictures no longer
  hold (`caught-up`), by the LOOK of a thing: a tree that grew by less than a pixel is the same.
  Once begun it is kept up at any zoom, or an hour close up would all be due at the first look from afar.
  `far.clj` paints them. `sim.scenery-test` holds them against pictures made anew.
- `src/sim/render/workers.clj`: the threads that work out pixels beside the game.
- `src/sim/render/layers/goods.clj`: stacks and the soft edges under them, their corners kept by block.
- `src/sim/render/graphic.clj`: PURE: `cell-index`, `cell-seed`, `links`, `draw-rect`,
  `facing-for`
- `src/sim/render/{people,walls}.clj`: composed colonists (each in the size that is
  needed, on pages of its own size, west being east mirrored; `tidy!` BEFORE any batch begins); what a wall cell joins to
- `src/sim/render/rock.clj` + `layers/rock.clj`: PURE mountain pixels (outline, front
  face, slabs, fog edge) as a function of map position; the layer uploads them, bake only
- `src/sim/look.clj` + `resources/defs/looks.edn`: what a colonist looks like
- `src/sim/art/{ink,person,things,forge}.clj`: the drawing side, Java2D, no GL
- `src/sim/render/terrain_cache.clj`: the FBO terrain cache: `ensure!` (alloc/
  re-render on grid-identity miss, BEFORE batch begin; says which cells it painted) + `draw` (blit one
  v-flipped quad). Owns a FrameBuffer + its own SpriteBatch in a defonce atom
  (GL thread only). Bakes terrain AND rock fog under one invalidation key.
- `src/sim/render/interp.clj`: PURE render-time `draw-pos`: lerps a gliding
  pawn's DRAWN position between cells (the only place tick-progress becomes a
  float; render-only, never stored). Used by the pawns + selection layers.
- `src/sim/render/water.clj` + `layers/water.clj`: moving water. Any terrain with `:waves` (0 to 1)
  has it. PURE: `waves` (one byte a cell, none on fogged cells), `movement` (how far the web
  of light and the gusts have got, by `clock/world-ms`, wrapped in double precision so that long games do not
  jerk). The layer is one quad right after the baked ground, under zones and goods, so nothing
  that lies in water ripples; night and firelight come after it. The shore is read from the
  colors of the baked ground: what is not bluer than red and green gets no waves.
- `src/sim/render/layers/{terrain,items,pawns}.clj`: pure sprite-draw layers
  (`pawns` draws at `interp/draw-pos`, so walkers glide)
- `src/sim/render/body.clj`: PURE: `pose`, where the picture goes in each pose, `rect` (the
  body as drawn), `under` (the people at a point, nearest first).
- `src/sim/render/layers/debug_hitboxes.clj`: `F5`, all that can be clicked on, by its real
  shape, and every trigger area with its name. A new kind of shape is one entry in `shapes`.
- `src/sim/render/layers/selection.clj`: world-space selection box; pure
  `selection-box-rects` (world-pixel based; follows the glide via `draw-pos`) +
  the GL `draw`
- `src/sim/render/layers/debug.clj`: gated debug overlay (pawn paths); pure
  `path->segments` / `remaining-path` + the GL `draw`
- `src/sim/render/layers/buildings.clj`: draws `:building` entities (the wall
  sprite), above items and below pawns
- `src/sim/render/layers/build_cursor.clj`: single-cell hover indicator in
  `:build` mode (pure `cell-rect` + untested GL fill, tinted by `can-build-wall?`)
- `src/sim/render/layers/{debug_regions,debug_pathgrid}.clj`: gated transparent
  overlays: per-region tint (`F1`) and blocked-cell wash (`F2`); pure
  `region->color` + untested GL fill
- `src/sim/fog.clj`: PURE fog of war (`seen`, `fogged?`), `fogged-cells` (for whoever asks about
  many), one flood from the map centre, and from then on only from a cell that opened; one that closes means a new flood.
- `src/sim/flora.clj`: plants: `plant-at`, `climbed-cells`, `blocking-roofs` (what hangs only on
  where they stand is kept until one comes or goes), `soil`, `wild-plant` (what comes up on a cell),
  `days-to-grow`, `held-up` (dark, cold), `mature?`, `ripe?`, `ripeness`, `stage`, `crop?`,
  `order`, `grow-system` and `frost-system` (rare band), `refill-system` (hourly).
- `src/sim/worldgen.clj`: the pipeline: base, clearing, way-out (one can always walk from the
  start to the map's edge), roof, places, scatter (stone, plants, `:supplies`), name.
- `src/sim/render/layers/fog.clj`: opaque-dark overlay over the fogged cells in the
  cull bounds (pure `fogged-cells` + untested GL fill). Drawn just above terrain.
  Also baked into `sim.render.snapshot` (same layer order) for headless eyeballing.
- `src/sim/roof.clj`: the STORED, SAVED roof grid (`nil`/`:thin`/`:thick`, mirroring the tile
  grid) + `roofed?` for one cell. Depends on tile.
- `src/sim/rooms.clj`: rooms from the region graph (doors divide, deep water is no wall):
  `room-at`, `enclosed?`, `indoors?` (the shelter signal),
  `each-cell`. Made from the region nodes alone, without a look at the cells.
- `src/sim/roof_plan.clj`: PURE auto-roof planner: `pending-cells` (closed rooms + manual
  area, minus no-roof, minus roofed), `ready-cells` (those that would hold: the work on
  offer), `patch` (the 3x3 one job covers), `removal-cells`. The
  closed rooms are kept until rooms or holders change.
- `src/sim/roof_support.clj`: PURE support field: `holds?`, `in-reach?`, `supported?`,
  `unsupported-roof-cells`, `take-down`, `holders` (the array, for whoever asks about many cells).
- `src/sim/roof_collapse.clj`: the cave-in (normal-band system, self-throttled): what falls,
  whom it hits, and the one letter that names them and what is buried. Whoever bleeds to
  death from the blow thinks again ONCE, there (`think-again`), never per tick: a job
  cleared on every tick freezes anybody the bleeding reflex has no place for.
- `src/sim/render/roof_shade.clj`: PURE: `shaded?`, `levels` (the shade), `sampled` (a picture of the
  whole map with a sample every half cell, mended), `overlay`. Drawn by `layers/lighting.clj`.
- `src/sim/render/layers/heat.clj`: the heat overlay: PURE `picture` (one pixel a cell); one quad.
- `src/sim/render/layers/roof.clj`: the roof overlay (`shown?`);
  `src/sim/render/layers/roof_designation.clj`: roof-area (tan) / no-roof (red) tints.
- `src/sim/ui/overlay_row.clj`: the row of signs for the overlays a player needs; backtick and F1 to F7 are
  their keys, and F1 and F5 have no sign.
- `src/sim/render.clj`: terminal renderer (REPL path-viz only now)
- `src/sim/render/ground.clj`: PURE Phase A ground math: `jitter-color` (two-
  octave tint), `blend-edges` (grid-space compass; each renderer maps it to its
  own y-direction), `clutter-at` (seeded 0-2 decals/cell). Headless-tested.
- `builtin/research/`: `research.clj` (what the colony knows, ideas, `locked-by`), `bench.clj` (the job, who takes it, the
  advice), `checks.clj` (the rules of the whole tree), `pane.clj`, `research.edn` (nodes, and the question each tier asks).
  Single tuning numbers are `:rule` in the content of whoever has them, the core's in `rules.edn` (`defs/rule`).
- `src/sim/lock.clj`: `by`, `label`: what has to come first before a thing can be built or sown. `src/sim/moment.clj`:
  `deed-ops`, `deed-done`, `one-of-us`: what others have to hear of in the very tick it happens.
- `src/sim/rest.clj`: who is tired, asleep or about to collapse, what a bed gives, what
  counts as sleeping outside, whom footsteps disturb, how long the wounded stay down
  (`keeps-to-bed?`). Choosing a bed is `think/bed-for`; sleeping, and lying up wounded, is
  the `:sleep` job.
- `src/sim/calendar.clj`: PURE sim-time calendar (30000 ticks/day, tick 0 is 06:00 of day
  1; `tick-of`, `day-fraction`, `hour`, `day`, `night?`); read by sleep, the tint, the bottom bar.
- `src/sim/render/zsort.clj`: PURE y-sort core (`standing?`/`sort-key`/
  `standing-entities`, by the blocks in view), `size` (how large a plant is drawn) and `shadow-rect` (the blob under it,
  its MIDDLE at the drawn foot; `:foot` in a graphic moves it). Frames take theirs from `bodies.clj`;
  `layers/standing.clj` is its GL edge.
- `src/sim/render/sight.clj`: PURE: how far a light gets in 1024 directions, as the bytes of one
  row of a texture (wall, its thickness, body); a mountain ends where it is DRAWN to
  (`rock/outline`), not at the side of a cell, or its shadow comes loose. `dark.clj`: PURE: how the inside of a mountain looks: a pixel is so much open,
  known and unknown, which make 1; unknown is black at any zoom and hour, known is grey, pale and cool where one of ours makes it out, or lit, and
  people are lifted from the floor. `lighting.clj`: PURE: the dim map (shade, known, unknown),
  the lights, bodies and eyes of a frame. `layers/lighting.clj`: the shaders and buffers. The light
  is worked out ONCE for each pixel: `light_tiles.clj` (PURE) says which lights reach a small square of the
  screen, the strongest first, and the shader adds up those, until the pixel is as bright as it can get. Of
  each it asks the row (soft shadows, sharp at the feet), and only where
  `sight/nearest` says that something can be in the way; one run fills both buffers, light on the ground
  and on bodies. The ground is painted into a picture beside the screen (`below!`) and comes on to it
  dimmed and lit in ONE pass (`over-ground!`): never go over the whole screen again for one more effect.
  Bodies are lit while the batch draws them, so nobody lies in their own shadow (`on-bodies!`,
  `plain!`; `on-pictures!` for the far pictures). `ensure!` comes before the batch. At most 128 lights.
  A row is made again only when its light, a wall or a body near it moved, by several threads when
  there are many. After a dig, walls and shade follow one frame later, so that no frame has it all.
- `src/sim/render/sky.clj`: PURE: what the weather looks like: `tint` (the hour, clouds and a strike as one color, asked
  by the light), `coming-down`, `haze`, `bolt`. `layers/sky.clj` draws it at `:air`, with shaders that ask the light what lies
  under a roof and what a fire lights (`lighting/shader-in-the-air`, `in-the-air!`). A drop is a triangle that finds its own place from the
  time: never ask every pixel of the screen whether something falls there, that cost ten times as much.
  `layers/snow.clj`: snow on the ground. `endless.clj`: noise as a small picture that repeats, for shaders.
- `src/sim/render/{daynight,light}.clj`: the color of the hour; which lights are in sight.
  `layers/{shadows,torch}.clj`: the blob under a plant and the soft edge round furniture, goods and people, the torch
  in a hand.
- `src/sim/render/contact.clj`: PURE: ambient occlusion, the dark edge on the ground beside what
  stands on it. Walls and doors: `cover` (one byte a cell), blurred per pixel in the ground shader
  of `layers/lighting.clj`. Furniture, stacks and people: where they touch the ground
  (`furniture-box`, `stack-box`, `person-box`), measured from the picture, so a new def needs
  nothing. Rock paints its own (`rock.clj`). Outside of the map counts as a wall, and is one plain dark.
- `src/sim/alerts.clj`: PURE: what is wrong, the worst first, run once for each world however many
  panes ask; `trouble`, the worst one somebody has.
- `src/sim/render/fonts.clj`: the letters, made anew for each size and density of screen.
- `src/sim/render/particles.clj` + `layers/particles.clj`: pure ambient-particle
  core (flower-anchored butterflies, closed-form smoke: `:smoke n` in a light, 1 is a campfire) + the
  GL layer (16px early-out, 48x48 anchor window memo).
- `dev/user.clj`: REPL helpers (`go!`/`halt!`/`restart!`, `status`,
  spawn-*, assign-*, log, `debug!`, `recache!`, `spawn-flora!`,
  `set-clock!`/`time-of-day!`, `weather!`, `incident!`, `fire!`, `pour!`, `snap-ui!`, `art!`, etc.)

## Planning docs convention

Design specs and implementation plans are kept outside of the repo and are never tracked. The
tracked `docs/` holds only reference material: `rimworld-engine-internals.md`, `screens-design.md`,
`debug-layer-design.md`, `original-deep-research.md`.
