# sim, RimWorld-style colony simulation

Clojure 1.12 on JVM. Desktop-only. The project lives in `sim/` with `sim.*`
namespaces (the directory rename happened early, never use `colony.*`).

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
  *real-time* (render, input, future animations/menus) keeps running. Anything
  that must animate while paused (sprite frames, camera tweens, menus) lives on
  real-time, not the clock.
- **Liveness vs sim-time**: `running?` (clock thread alive: `start!`/`stop!`)
  is a different axis from `paused?` (clock advancing: `pause!`/`resume!`).
- **Screens (implemented):** `sim.app` is the app state machine ABOVE the clock
  (`@app` holds `:screen`): MainMenu -> Worldgen (async generation on a future) ->
  Play, plus a PauseMenu overlay. `next-app-state` is the pure, unit-tested
  transition fn; the effectful wrappers own `clock/start!`/`stop!` and the libGDX
  input-processor swap, so "program started" is not "simulation running." Screens
  live in `sim.screens.*`; `sim.core` boots at MainMenu with the clock stopped.
  See `docs/screens-design.md`.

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
  64 px per tile and sampled Linear + mipmaps. All layers anchor at the tile's
  bottom-left with a `(height-1-y)` flip, matching `sim.input/screen->tile` so
  clicks hit the right tile. Dual `OrthographicCamera`, world cam pans/zooms,
  fixed UI cam for the HUD.
- **Art is code and data, never a hand-edited PNG** (`art` skill: style, kit, loop).
  Shapes are vectors shaded by ONE rule (`sim.art.ink/part!`). Three paths:
  (a) OBJECTS: `sim.art.things` draws, `sim.art.forge` builds `graphics/*.png`
  (committed; a test fails when they are stale). A graphic def's `:grid` + `:pick`
  chooses the cell: `:seed` by position, `:links` by joined neighbours
  (`sim.render.walls`), `:stack` by count, `:time` for animation. `:whole?` is one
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
  core (`describe-tile`, `selectable-at`) backs two dumb GL views: a bottom-
  right hover panel (`sim.ui.inspect-panel`, UI cam) showing the hovered tile
  as concept lines (terrain `Grass 100%` / `Stone (impassable)`, then one line
  per selectable entity), and a world-space selection box
  (`sim.render.layers.selection`, drawn between pawns and the debug overlay).
  Left-click cycles `:selected` through a tile's selectable entities (any kind,
  not just pawns); selection is the substrate future right-click action menus
  will read. Same pure-core / untested-`draw` split as the debug layer.
- **Input, RimWorld grammar.** `sim.input` proxies an InputAdapter:
  left-click cycles selection through a tile's selectable entities
  (pawns/items/trees, by id; empty tile clears), right-click disarms an
  active tool, else issues a forced `:go-to` to a selected PAWN, else steps back
  one level toward the default view (`ui/back-out`: selection, open build
  category, Architect strip). Double-clicking a colonist chip centers the camera
  on them at `ui/standard-zoom` (where the game starts), mouse-move records the
  hovered tile (`ui/set-hover!`) for the inspect panel, middle-drag pans, wheel zooms, WASD/arrows pan (polled per frame),
  backtick (`) toggles the debug overlay. `sim.command` is the one namespace
  that touches BOTH the world and ui-state atoms. (Space→pause is injected to
  avoid an `input→clock` dep; backtick→debug and mouse-move→hover call `ui/…`
  directly since `input` already depends on `ui-state`, inject only to cut NEW
  edges.)
- **Pause + lifecycle.** The loop boots PAUSED. An in-window button
  (`sim.ui.hud`) and the space key toggle pause, both just flip an atom.
  The window runs on the MAIN thread (all platforms), so closing it stops the
  loop and exits the process, window-life = process-life, under `:run` and
  `:repl` alike. The terminal renderer (`sim.render`) still exists for REPL
  path-viz but no longer runs inside the loop.
- **Layer 3, autonomy + content (the survival loop).** Pawns now run
  themselves: a data think-tree (`sim.think`) picks behavior, eat when hungry
  (walk to nearest reservable food, consume it, refill `:food`), else haul a
  loose item to a stockpile, else wander.
  Needs decay on the rare band; the hunger threshold and decay rates are content
  (`resources/defs/*.edn`, loaded by `sim.defs`). Reservations
  (`sim.reservation`) keep two pawns off the same target. A meal is ONE helping: the
  `:take` op (`entity/pick-up`) splits it off the stack, and the rest is free again at
  once. Verified end-to-end:
  a hungry pawn seeks, eats, and goes back to wandering. Job types: `:go-to`,
  `:haul`, `:eat`. Auto-haul DONE: the `give-haul` think-tree leaf gathers loose
  items (grounded, not already stockpiled, reservable) into the nearest stockpile
  cell. NOT yet built: a work-priority matrix (give-haul is forward-compatible,
  it re-homes into a `:hauling` WorkGiver registry unchanged; see the spec).
- **Stockpile zoning + placement mode.** `Z` enters zoning mode; left-DRAG
  paints a stockpile rectangle, SHIFT+left-DRAG erases cells, `Esc`/right-click
  exits. Zones are saved world state (`sim.zone`, `:zones`); the live drag
  rectangle is view state. The drag-rectangle core is reusable for future
  building placement. Pawns don't USE stockpiles yet (that's the haul leaf).
- **Buildings + reachability (the spatial spine, Stages 1-2).** Walls are `:building`
  entities (a `:thing` def with `:kind :building`, `:blocks-path? true`), placed
  one at a time in `B` build mode (a hover cursor shows validity; shift-click
  deconstructs; `Esc`/right-click exits). A derived, memoized PathGrid
  (`sim.pathgrid`: a per-cell cost `double-array`, terrain move-cost with INFINITY
  at blockers) is what `sim.pathfinding` and the `sim.regions` reachability cache
  READ, so a wall built at runtime reroutes pawns and can wall off a goal (O(1)
  `reachable?` rejection). Pawns mid-walk replan via step-validation (`walk-toward`
  nils `:path` when the next cell is now blocked). `F1`/`F2` toggle transparent
  region / pathgrid debug overlays. Stage 2 (a chunked incremental region
  graph with O(1) component reachability) is now in; next is rooms (Stage 3).
- **Rock fog of war (RimWorld's mountain model).** Natural rock (`:stone`, flagged
  `:opaque? true` in `terrain.edn`) hides its buried interior: `sim.fog/fogged?` is
  true for an opaque cell with NO open 8-neighbor, so the exposed rock FACE stays
  visible and the interior reads as solid black (`render.layers.fog`, drawn just
  above the rock, whose pixels carry the dark on raggedly over the face). It is a
  PURE function of the
  grid (no stored fog, no flood fill): mining a face to open floor reveals the next
  layer on the very next frame, because `tile/set-tile` returns a fresh grid.
  Mining is permissive (you may paint a dig plan over fog); the give-mine
  reachability gate digs the reachable rim first, revealing inward. KNOWN LEAK: a
  fully-enclosed pocket of OPEN terrain inside a mountain shows through (the local
  rule only looks one cell out); a region-reachability fog would close it, deferred.
- **Living Colonists (Phase 1 of the story-generator roadmap, COMPLETE): identity,
  stats, skill XP, mood, mental breaks.** Pawns are now PEOPLE, not tokens.
  `sim.pawngen` rolls a deterministic identity (name/gender/age/backstory/traits/
  skills+passions from the `names`/`traits`/`skills`/`backstories` defs).
  `sim.stats` derives numbers (`:move-speed`, `:work-speed-global`) as pure
  `base + trait offsets` (movement + construction read them). `sim.skill` closes
  the loop: every work tick trains the governing skill (skills.edn `:governs`
  inverted; passion multiplies gain), levels feed work speed back (0.5x..1.5x),
  and a passion level-up throws the `:passion-leveled` thought. `sim.mood` is a pure 0..1 aggregate (like stats, never
  stored): `clamp(base + situational offsets + memory-thought offsets + trait
  shift)`. SITUATIONAL thoughts are code detectors over current state (Hungry/
  Starving today); MEMORY thoughts are stored, decaying mood memories of past
  events (`:thoughts [{:def :age}]` on the pawn, resolved against `thoughts.edn`,
  aged on the rare band, dropped at `:duration`) -- `:ate-food` and `:catharsis`
  ship. `sim.mental` runs MENTAL BREAKS: a mood at/below threshold risks a seeded
  rare-band break that interrupts work and makes the pawn wander aimlessly, ending
  in a `:catharsis` thought. All of it surfaces in the new tabbed **details pane**
  (`sim.ui.detail-pane` + the pure `sim.detail`): selecting a pawn opens Bio /
  Needs / Health / Gear / Social tabs; Bio + Needs are live (identity, need bars,
  mood meter, thought list, break banner), Health/Gear/Social are stub tabs that
  Phases 2-4 fill. See `.context/specs/2026-06-26-living-colonists.md` and
  `2026-06-27-pawn-details-pane-design.md`.
- **Roofs + indoors/outdoors (the shelter layer).** A stored, saved `:roof-grid`
  (`nil`/`:thin`/`:thick`, mirroring the tile grid) is AUTHORITATIVE state, not a
  projection: mining a rock cell leaves its `:thick` roof overhead, so roof DIVERGES
  from terrain (the fog `revealed`-mask reasoning). `sim.roof` exposes
  `roofed?`/`indoors?`/`outdoors?`, the shelter signal that supersedes the wall-based
  `sim.rooms/enclosed?`; worldgen seeds `:thick` over natural rock. Auto-roof
  (`sim.roof-plan`): enclosed rooms roof themselves (a sealed house becomes indoors)
  via a `:build-roof` Construction WorkGiver. Player controls: Roof Area + No Roof
  designators (Architect Zone tab); No Roof suppresses auto-roof and tears down via
  `:remove-roof`. Support + collapse (`sim.roof-support`/`sim.roof-collapse`): a roof
  needs a holder (wall/rock = a PathGrid blocker) within 6 cells, so pending-roof
  intersects the SUPPORTED set (no unbuildable roof; a too-large room keeps an open
  courtyard center), and removing a holder (deconstruct/mine) caves in stranded roof
  with rubble + a `:roof-collapse` mood hit. An `F4` overlay plus a top-right
  toggle-button row (`sim.ui.overlay-toggles`, exposing the path/region/grid/room/roof
  overlays as RimWorld-style buttons) surface it. See
  `.context/specs/2026-06-27-roofs-and-roofing-design.md`.

- **Health (Phase 2 MVP): body parts, hediffs, capacities, bleeding, downed,
  dead, tend.** State is two plain pawn fields: `:health [{:def :cut :part
  :left-leg :severity 7.0 :age 250 :tended? false} ...]` + `:blood` 0..1 (absent =
  pristine, the fast path every derived read guards on). The part table
  (`bodies.edn`, a FLAT coverage table) and hediff kinds (`hediffs.edn`,
  pain/bleed per severity) are content. CAPACITIES are pure derived
  (`sim.health/capacity`): consciousness = brain less blood loss (in steps; past
  60% lost everybody is out), moving/manipulation =
  limbs x consciousness; `sim.stats` MULTIPLIES them into `:move-speed`/
  `:work-speed-global`, so a shot leg is a slow pawn with zero new movement
  wiring. Damage enters via `apply-damage` (seeded coverage-weighted part pick;
  a destroyed vital kills); `health-system` (normal band, per-pawn rare due,
  impaired-only) runs RimWorld's rules, all per day: a cut bleeds 6% of all blood
  per point until bandaged or 1.5 to 3 days old; under 10% a day in total, blood
  comes back instead; 8 points of healing are SHARED by all wounds (one at random
  each due), +4 lying down, +4 more in a bed, +4 to 12 for one bandaged wound by
  its `:tend-quality`; the starving heal nothing. Each hit is its own wound. DEATH drops a `:corpse` ITEM (haulable, `:material
  :corpse` never matches a bill) and ENQUEUES `:pawn-died`; the colony-wide
  `:colonist-died` grief thought is an event CONSUMER in sim.simulation (keeps
  health below mood in the require graph; Phase 4 social fallout = another
  consumer). DOWNED (consciousness < 0.3 or moving < 0.15) is a true interrupt:
  the `sim.ai` gate drops carried + clears the job any tick it fires, and the
  think-tree's topmost reflex parks the pawn in a self-completing `:downed` job.
  TREATMENT is three work types, the first columns: Patient (a wound to dress and a
  doctor free: lie down and wait, in a bed or right there), Doctor (`give-tend`
  only takes somebody LYING DOWN; the `:tend` job walks to an adjacent stand and
  dresses one wound per 300 Medicine-scaled ticks, worst first), Bed rest (stay in a
  real bed until healed, unless somebody else is waiting for a doctor). Lying up is
  the `:sleep` job with `:patient? true` (`rest/keeps-to-bed?`). `:tend` reserves the
  PATIENT (write-disjointness under the parallel reconcile) and trains Medicine.
  Doctors also FEED the bedridden (`rest/to-feed?`; a patient in bed gets up to eat only
  once starving) and RESCUE: the downed are carried to the nearest free bed, at 60% speed,
  before they are treated or fed. Somebody carried keeps a `:pos` (their carrier's, one tick
  behind) beside `:carried-by`, unlike an item. The `:downed` job holds and reserves their
  bed. NOT built: medicine, infection, scars. Roof collapse now deals seeded `:crush`
  damage (the reserved hook). Pain feeds mood (In pain / In severe pain bands);
  the details pane's Health tab is live (capacities/blood/pain/injury list).
- **Storyteller spine (the event director).** `sim.storyteller` decides WHEN a
  story beat fires (content pacing in `storytellers.edn`: grace period, mean-time-
  between, min-interval; seeded MTB roll per 600-tick check) and WHAT (seeded
  weighted pick over `incidents.edn`), then ENQUEUES `{:type :incident ...}`;
  execution is `events/handle :incident` defmethods, so decision and effect are
  separately testable and every incident logs through the existing event pipeline.
  The system registers FIRST on the normal band (before `::process-events`), so a
  beat executes the same tick it fires; self-throttled like roof-collapse. World
  state: `:storyteller {:def :last-incident}` + `:active-incidents [{:def :until}]`
  (lingering incidents), plain saved data. Three MVP incidents: `:wanderer-joins`
  (a `pawngen` colonist walks in at a passable map edge), `:resource-drop` (cargo
  pods: a material stack on a passable OUTDOOR cell), `:cold-snap` (lingering;
  sim.mood's Chilled detector docks outdoor pawns -0.10 while active, the first
  consumer of the roof layer's indoors/outdoors signal). Determinism: every roll
  derives from `(:rng-seed, clock, salt)`, so same-seed runs replay the same
  incident timeline. A dangling storyteller def degrades to a quiet sandbox.
- **Visual fidelity arc, Phases A-B (kill the grid, add depth).**
  Phase A: `sim.render.ground` (pure, headless-tested) bakes two-octave tint
  jitter (sampled at cell CORNERS and blended across, so no cell shows),
  `:blend-priority` ragged edges (higher terrain creeps over lower through the
  `:ground/edge`/`:ground/corner` masks; stone/wall stay hard), and seeded per-terrain
  `:clutter` decal scatter into the FBO terrain cache, so the per-frame cost is
  still one quad; `terrain-cache/invalidate!` + `(recache!)` make
  `(reload-defs!)` re-bake live. Phase B: standing entities (anything whose
  thing def opts in with `:standing?`: pawns, trees, built buildings, the new
  1x2-tile `:sunflower` flora) draw in ONE depth-sorted pass (`sim.render.zsort`,
  screen-y desc, id-asc tie-break) so pawns pass behind/in front of tall sprites;
  blob shadows + additive glows share a runtime radial texture; pure
  `sim.calendar` (30000 ticks/day) drives the `sim.render.daynight` tint
  (alpha-overlay night, warm dawn/dusk, glows scaled by darkness); the buildable
  `:campfire` carries `:light {:radius :color :intensity}`, read at USE time from
  the def (never stamped on the instance) and enumerated by `sim.render.light`.
- **Visual fidelity arc, Phases C-D (the UI + ambient life).** Phase C:
  `sim.render.fonts` generates FreeType faces (12/15/20, HiDPI supersampled)
  and degrades to the default BitmapFont until a TTF lands in `fonts/ui.ttf`
  (deps.edn carries gdx-freetype; a deps change needs a full JVM restart).
  `sim.ui.panel` is THE panel vocabulary (theme + pure geometry + chrome +
  buttons + tooltips): ALL widgets draw through it, and the invariant is
  grep-able: zero bespoke `(Color. ...)` in `src/sim/ui/` outside `panel.clj`.
  `sim.ui.layout` owns columns + reserved corner bands (colonist bar centers
  when it fits, clamps into the top band otherwise). New widgets: `sim.alerts`
  (pure detector registry: downed/needs-tending/starving/no-doctor/mental-break/
  low-food; starving reuses mood's `:starving` id, no-doctor consults
  pawn-priorities) behind a top-right alert stack; a mood-tinted colonist bar
  (portrait `draw-face!` seam reserved); a bottom-right environment cluster
  (calendar date/time, FPS/TPS) with the time controls beneath it; the architect
  bar is icon-READY (`:icon` ids + `icon-button!` with text fallback + hover
  tooltips; icon art not yet forged). Phase D: `sim.render.particles` (pure) +
  its GL layer: render-only butterflies (max 12, real-time `now-ms`, animate
  while paused, NEVER sim entities) hover/flit between `:nectar?`-flagged
  clutter decal positions derived live from `ground/clutter-at` (density scales
  with bloom density); alpha fades with daynight darkness (they roost at night).
  Campfire smoke is POOL-FREE: puffs are a closed-form function of (origin,
  now-ms, seed) over emitters from `sim.render.light/lights`, the reservation
  discipline applied to particles. Particles draw after the standing pass,
  BELOW tint/glow, below designations. Playtests (A4/B6/C/D live checks) still
  pending in one in-app session; known polish list lives in the arc memory.
- **UI campaign Wave 1 (the reference-screenshot decomposition).** The modded-
  RimWorld reference shot is decomposed into 12 named components (spec:
  `.context/specs/2026-07-29-ui-decomposition-campaign.md`; waves 2-4 = letter
  stack, minimap, main-tab-bar registry + portraits). Wave 1 shipped five pure
  projections over existing data, one commit each: (1) top-left resource
  readout: `sim.readout` (pure, tested) tallies items by `:def` under a new
  `:category` key on item thing defs (use-time read, unknown -> :misc);
  `sim.ui.resource-readout` draws FRAMELESS shadowed rows (the new
  `panel/shadow-text!` primitive) with collapsible category headers
  (view-state set in ui-state). (2) colony plate: worldgen's `name-pass`
  seeds `:colony-name` from a `:colony` pool in names.edn (rng salt 2000);
  `sim.ui.colony-plate` chips it left of the colonist bar, skips when the top
  band is tight; `draw-emblem!` is the reserved seam. (3) pawn name labels:
  `sim.ui.pawn-labels` projects each living colonist's interp'd sprite
  bottom-center through a pure `world->screen` and draws UI-cam text, so
  labels stay crisp at any zoom and glide with the pawn; hard cutoff past
  zoom 3; drawn FIRST in the UI block so panels cover labels. (4) tile
  inspect: `describe-tile` adds Indoors/Outdoors (first UI consumer of the
  roof shelter signal) + Stockpile-zone sub-lines; the hover panel is now
  frameless shadowed text, sub-line hierarchy carried by the note color
  (right alignment erases indentation). (5) alerts: click now also CENTERS
  the camera (`jump-target`, the tile->world-pixel Y-flip in one tested fn;
  `click!` takes tile-size from the processor ctx) and critical accent bars
  breathe on a 900ms real-time sine (float `setColor`, zero allocation,
  animates under pause).
- **UI campaign Wave 2: the letter stack (alerts' stored counterpoint).** An
  ALERT is a derived condition that clears itself; a LETTER records that
  something HAPPENED and persists until acknowledged, so letters are world
  state (`:letters` + `:next-letter-id`, plain saved data). `sim.letters` has
  ONE writer (`post`: id mint, tick stamp, 30-cap FIFO drop-oldest, log entry;
  the job/assign discipline) plus `dismiss`/`by-id` and use-time def reads
  (`title`/`body`/`envelope` from `letters.edn`, the new `:letter` def
  category; dangling def -> neutral envelope, empty body). Producers ride
  existing seams and post through the chokepoint: the storyteller's three
  incident executors (wanderer targets the new pawn id via mint-at-add
  recovery), the `:pawn-died` consumer (the event carries `:name` because the
  pawn entity is gone by then), and `mental/start-break`. UI:
  `sim.ui.letter-stack` (right-edge envelope pills, NEWEST AT BOTTOM stacking
  up from a 35%-height baseline; gold/blue/red accents via `panel/
  envelope-color`) opens `sim.ui.letter-dialog`, a MODAL centered panel
  (title/wrapped body/Jump-to + Dismiss + Close; dismiss = world write through
  `command/dismiss-letter!`; Jump-to reuses `alert-stack/jump-target`). Modal
  means BOTH buttons: the dialog draws last + its `click!` runs first for
  LEFT, and since RIGHT never enters `on-ui-click`, the input proxy closes the
  dialog on right-click instead of leaking a move order. The three stacked-
  pill widgets share one pure `panel/hit-index`.
- **UI campaign Wave 3: the minimap.** The FBO terrain cache is already a
  mipmapped texture of the whole map, so the minimap base image is ONE extra
  blit of the same cache (`terrain-cache/snapshot`), not a second render
  path. `sim.ui.minimap` owns a 164px `:minimap` slot in the top-right
  column (toggles above, alerts below). Pure core (headless-tested):
  `map-rect` (aspect-fit), `world->mini`/`mini->world` (the world-pixel <->
  panel bridge, no tile math), `tile-center-px` (the render Y-flip),
  `clamp-rect` (viewport rectangle at the map edge). DOTS are a provider
  registry (the alert-detector pattern): buildings slate, living pawns
  white; a new layer (threats/wildlife/blueprints) is one entry. Click warps
  the camera (`ui/center-camera!`); drag-to-pan deferred because
  touchDragged does not flow through `on-ui-click`.
- **UI campaign Wave 4: the command frame (tab bar + icons).**
  (a) `sim.ui.main-tabs`: a tab REGISTRY (`{:id :label :icon :open?
  :on-click}`) drawn ON the bottom HUD bar: Architect toggles the build menu
  (now a true flyout: its category row LIFTED just above the bar, drawn/
  clicked only while the tab is open), Work toggles the grid pane (its old
  top-left button is gone; the pane geometry is unchanged), Menu opens the
  pause menu. The freed top-left corner belongs to the resource readout
  (`layout/reserved-top` :left widened 80 -> 140; colonist-bar wrap tests
  re-derived). A future Research/Schedule tab is one registry entry + pane.
  (b) icons: `sim.art.things/icons`, one `graphics/icon-*.png` each.
  Search + a top-right settings gear were folded into the Menu tab /
  parked (search needs a text-input widget).

- **Research and sleep (the first two nodes of the tree).** THE RULE: no filler.
  Every node in `research.edn` unlocks something real, so a new system arrives as a
  node; `sim.research-checks` proves the tree is sound (a building nobody can ever
  unlock, a loop, an idea that waits for a deed nothing counts) and the suite runs it.
  A building is buildable from the start (`:from-start?` in `things.edn`) or some
  node's `:unlocks` names it. `command/can-place?` is the ONE enforcement point; the
  build menu only shows it (dimmed, "research Stonework first"). State is plain saved
  data in `(:research world)`. Work is done at a bench (`:bench-for :research`; the
  bench is the reservation target, so one seat) by the `:research` work type.
  IDEAS: a deed the colony did or suffered (`research/deeds`, counted by
  `research/deed-op`, never read from `sim.log`) or a backstory's `:ideas` takes 30%
  off one node, once. An idea belongs to a colonist: a letter and a `:had-idea` memory.
  SLEEP (`sim.rest`): tired by day, or merely not fresh after dark, a colonist takes a
  free bed; with none they work until rest hits 0 and drop where they stand, which is
  Carpentry's deed. The place's `:sleep-quality` sets both how fast one rests and how
  rested one can get (bare ground is `:ground-sleep` in `rules.edn`). Reflex order in
  `sim.think`: downed, breaking, exhausted, hungry, tired.
  Points and deeds are written with the `:tally-world` op: adding commutes, so many
  pawns may add in one tick with no reservation.

- **One world atom.** `defonce`'d in `sim.world`. Survives REPL reload,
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
- **Scheduler, not a uniform tick.** `tick` = `advance-clock → schedule/run`.
  Per-tick work is registered band systems (`schedule/register-system!`), not a
  hand-written pipeline. New periodic work = a system on a band; new bucketed
  entity kinds = a `:ticker-type`. `entity/add-entity`/`remove-entity` are the
  index chokepoint (they call `schedule/register`/`unregister`), keep ALL
  entity lifecycle flowing through them so the bucket index can't drift. The
  registry is a `defonce` atom; `register-system!` replaces by name, so reloads
  re-register idempotently.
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
  to). Still provisional: the entity-id counter is a process-global atom; it folds
  into the world with the eventual column-store (decide the id scheme once there).
- **Job-as-data with multimethod dispatch.** `(defmulti job/advance ...)`,
  dispatch on `(:type job)`. New job types are pure `defmethod` adds,
  zero touches elsewhere. Job types so far: `:go-to`, `:haul`, `:eat`.
- **AI is a DATA think-tree, not a cond.** `sim.think` holds a priority tree
  (`default-tree`) walked depth-first, first valid leaf wins (RimWorld's
  `ThinkNode_Priority`). Nodes reference predicates/job-givers by KEYWORD,
  resolved via the `preds`/`givers` registries, so the tree is inert data
  (EDN-ready, moddable later) while behavior lives in code. `deliberate` is pure
  `(world,pawn) -> job-or-nil`; `sim.ai/redeliberate` routes the job through
  `sim.job/assign` (AUTO, so the reservation gate applies). Adding a behavior =
  add a node + register one giver; the walker never changes. Current leaves: eat
  (hungry pawn → nearest reservable food → consume, refill `:food` to 1.0), haul
  (idle pawn → nearest reservable loose item → nearest stockpile cell, between
  eat and wander in priority), and wander (go-to a random nearby cell). The
  hunger threshold is content (`needs.edn :food :seek-below`). The reflex slot now
  carries `in-mental-break?` ABOVE `hungry?` (mid-job interrupts, via `sim.mental`),
  and the WorkType priority matrix shipped. NOT yet built: a `PrioritySorter`
  (float-ranked children).
- **`advance` returns a *world*, not a pawn.** Pickup/drop need to touch
  both the pawn AND the item; returning a world makes that natural. Don't
  revert this, every job since haul depends on it.
- **Movement is grid-faithful but glides (RimWorld's model).** Pawns always
  *logically* occupy an integer cell; the smoothness is a render lie. The
  movement core lives in `sim.movement` (extracted from `sim.job`; the `advance`
  defmethods call `movement/walk-toward`). `walk-toward` is a sub-cell progress
  accumulator: a `:move {:from :to :elapsed
  :cost}` record in the job tracks the segment in flight, `:elapsed` climbs one
  tick per `advance`, and the cell completes when `:elapsed >= :cost`. Three
  load-bearing rules: (1) **`:pos` flips to the destination cell at move START**
  (the pawn occupies the cell it is ENTERING, reservation/collision honesty;
  consequence: a mid-move pawn is selectable on its *leading* cell). (2) **Speed
  is denominated in TICKS, never wall-clock**, `segment-cost = max(1, round(
  move-ticks × pathfinding/traversal-cost))`, the SAME currency A* minimizes, so
  the route chosen is the fastest to walk, and a future clock tick-rate
  multiplier scales speed/needs/bands together for free (the deferred speed-
  settings seam). (3) **The progress FLOAT lives only in render** (`sim.render.
  interp/draw-pos` lerps `:from → :pos` by `:elapsed/:cost` with the Y-flip),
  the sim stays integer-tick, so same-seed runs are bit-identical. There is NO
  speed gate in `sim.ai/advance-job` (the old 15-tick `moves-this-tick?`
  complected walk-speed with deliberation cadence, deleted; advance runs every
  tick). `:move`/`:move-ticks` are plain world state, so they save for free; old
  saves load settled.
- **Player override pattern.** Player commands set `:priority :forced
  :source :player` on the job (the `job/forced-by-player` override). Auto-
  assignment later will check these.
- **Placement mode (reusable drag-rectangle).** `sim.ui-state/:mode`
  (`:select` default | `:zone-stockpile` | `:build`) gates input, dispatched
  through the `sim.tools` registry (one tool spec per mode, see Files to know);
  `sim.input` no longer hand-branches each mode. In zoning mode a left-DRAG
  paints a rectangle (`Z` enters, `Esc`/right-click cancels), and SHIFT+left-DRAG
  ERASES cells (`zone/remove-cells`, dropping emptied zones; preview turns red).
  The erase-ness is decided by whether Shift is held at drag-START and stored as
  `:erase?` in the drag, so it's stable for the whole gesture (RimWorld's
  pick-the-tool-then-drag feel). The in-progress rect lives in ui-state `:drag`
  (a preview, VIEW state, never saved); the
  committed result is a stockpile zone in the WORLD (`:zones`, saved). Same
  world-vs-view split as `:selected`/`:hover`. The drag/commit core is
  payload-agnostic, `sim.zone/cells-in-rect` + the mode machinery are what a
  future building-placement tool reuses; only the "what to create" differs
  (`sim.zone/add-stockpile` filters to in-bounds/passable/unzoned cells). Pure
  model + geometry are headless-tested; the input-proxy drag and the GL fill are
  the untested edges.
- **Selection is broader than commands.** `:selected` holds ANY selectable
  entity id (pawn/item/tree), set by left-click cycle-select. But verbs are
  kind-gated: `right-click!` only orders pawns, a non-pawn selection is
  ignored, never stamped with a dead job (the move-order guard). Widening
  `:selected` past "pawn id" is exactly why that guard exists; future context
  actions dispatch on the selected kind. Select-then-act, RimWorld-style.
- **One assignment chokepoint.** ALL job assignment routes through
  `sim.job/assign` (pure `world → world`: sets the job + logs `:job/assigned`).
  Player clicks, REPL helpers, and future auto-assignment all call it, so the
  set-job/log side effects can't drift between callers. The log entry is
  derived from the job map, so new job types log for free.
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
- **UI eats the click first.** A left click is offered to `sim.ui.hud` before
  it can become a world command, the input-side mirror of "HUD draws last"
  z-order. Every future widget reuses this ordering.
- **Solid rects = a 1×1 white texture**, tinted and stretched through the
  existing SpriteBatch, no second renderer, no begin/end juggling. It backs the
  HUD bar, the debug overlay, the selection box, and the inspect panel; it was
  the on-ramp to 32px sprites.
- **Hot-reload rides on var late-binding.** Direct `ns/fn` calls on the GL
  thread (layers, commands) re-resolve their var each frame, so reloads land
  live. Two captured-once exceptions: values injected into the input proxy
  (wrap them as `(fn [x y] (hud/click! x y))`), and the `run-loop!` body
  itself (loop edits need `(restart!)`, not just `:reload-all`).
- **Derived numbers are pure, never stored.** `sim.stats` and `sim.mood` are both
  `(world/pawn) -> number`, recomputed on read (the `sim.reservation` discipline,
  one layer up): nothing to keep in sync, nothing to save, can't go stale. A stat
  is `base + Σ trait offsets`; mood is `clamp(base + situational + memory + trait)`.
  Grow a registry only when a value gains a real consumer (the value-per-cost rule).
- **Memory thoughts: plain pawn state + one writer + refresh-not-stack.** A memory
  thought is `{:def :age}` on the pawn's `:thoughts`; the def (`thoughts.edn`) holds
  the `:mood-offset` + `:duration`. ALL writes go through `sim.mood/add-thought`
  (refresh the timer if the def is already present, else append), called from BOTH
  execution models: the delta-shaped `:eat` job emits an `:assoc-in [:thoughts]` op
  computed from world-so-far, and world-threading `sim.mental` calls it directly.
  Aging is a rare-band system (`age-thoughts`), same cadence as needs decay. State
  is plain, so it saves for free.
- **Mental breaks are a true interrupt via the reserved reflex slot.** `sim.mental`
  owns WHEN (a rare-band trigger: seeded roll while mood is low, flips a
  `:mental-state` flag, drops any carried item, clears the job); the think-tree's
  reflex slot owns WHAT (`in-mental-break?` above `hungry?` routes a flagged pawn to
  the wander giver, preempting even eating). The trigger runs BEFORE
  `advance-jobs`/`redeliberate`, so the cleared job and the reflex reassignment land
  the same tick (no idle gap). No new job type; the break IS "keep wandering while
  flagged." Clearing the job auto-releases the reservation (release is a non-event).
- **The details pane is a tab registry over a row vocabulary.** `sim.detail` is the
  PURE content core: each tab is a `(world/pawn) -> [row ...]` producer over a tiny
  vocabulary (`:text`/`:header`/`:note`/`:bar`); `sim.ui.detail-pane` is the dumb GL
  interpreter (the `sim.inspect`/`inspect-panel` split, but selection-driven and it
  CONSUMES clicks for tab switches). Tabs are DATA (`detail/tabs`), so a later phase
  fills a stub (Health/Gear/Social) by swapping ONE `:rows` fn, the shell untouched.
- **Roofs are STORED, not derived (the one exception to the pure-projection rule).**
  fog/regions/pathgrid/rooms are pure projections of the grid; the roof grid is NOT,
  because mining a rock cell leaves its `:thick` roof overhead, so roof state diverges
  from terrain the moment you mine. It lives in the world (`:roof-grid`) and saves with
  it, like a player-knowledge fog mask. Only the auto-roof PLAN (`sim.roof-plan`) and
  the support field (`sim.roof-support`) are pure functions on top. `indoors? =
  roofed?` supersedes the wall-based `sim.rooms/enclosed?` for shelter (a walled
  unroofed courtyard is OUTDOORS; a mined-out mountain interior is INDOORS).
- **Roof support reuses the PathGrid; collapse fires ONLY on removal.** A roof holder
  (wall or rock) is exactly a PathGrid IMPASSABLE cell, so `sim.roof-support` floods a
  support field from the pathgrid blockers (memoized on PathGrid identity, no new
  state). Because `sim.roof-plan/pending-cells` intersects the SUPPORTED set, a pawn
  never builds roof that would fall (and a room too big to support keeps an open
  courtyard center), so the ONLY way roof becomes unsupported is a holder vanishing.
  That makes the normal-band `sim.roof-collapse` scan a no-op in steady state and a
  cave-in the signature of over-mining: it clears stranded roof, drops rubble, and
  rattles pawns under it with a `:roof-collapse` memory thought (the mood system was
  already the consequence channel). It logs `:crushed` pawn ids for the Phase 2 health
  crush-damage hook. Determinism holds: sorted collapse order, no new RNG.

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
(tick! 100)                 ;; manual step, works even while paused
(quit!)                     ;; close the window = exit the process
```

Window-life = process-life: the window launches with the process and closing
it (or `(quit!)`) exits. So there is no `(go!)`/`(halt!)` window spawn/kill,
`go!` now just starts+resumes the sim clock, `halt!` stops it (window stays).

After editing source: `(require 'user :reload-all)`, preserves the world
atom via `defonce`. Layers, commands, and the HUD reload live. **But edits to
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
  tick (A* is now the array-backed `java.util.PriorityQueue` implementation in
  `sim.pathfinding`, fast, ~2-12× the old map-based scan, but a full replan
  every tick is still wasteful). **Stages 1-2 of the reachability work are DONE:**
  `sim.regions` labels passable cells into connected components and `find-path`
  short-circuits to nil in O(1) when start/goal are passable but in different
  components (~15,700× on the 120×120 split-grid worst case: 1.69ms → 108ns warm).
  Stage 2 upgraded the flat labeling to a CHUNKED region graph (12×12 chunks,
  cross-chunk adjacency, a union-find component layer) with INCREMENTAL rebuild via
  PathGrid cost-diff (re-flood only the dirty chunks), behind the unchanged
  `reachable?`/`region-at` interface. `build-graph` was then optimized (HashMap
  edge accumulator + allocation-free inlined corner rule) so the incremental
  rebuild is ~3ms on 200×200 (was ~10ms). STILL deferred: hierarchical pathing
  (HPA*) for big maps, a fully incremental `build-graph` (border-scoped relink so
  it is O(dirty) not O(cells)), and rooms (Stage 3: enclosure detection). This is
  RimWorld's model (regions + reachability cache + dirty-on-build + per-step path
  validation).
- **GLFW restart-in-same-JVM is now moot.** The unified main-thread model
  removed the window spawn / `(go!)`-reopens-window path, so the old "can we
  restart libGDX in one REPL session?" question no longer applies,
  window-life = process-life, and a fresh run is a fresh JVM.
- **Not yet drawn:** terrain ANIMATION (water is still), furniture, animals, weapons
  in hand, and a UI font (default BitmapFont until `fonts/ui.ttf` lands).
- **Terrain render perf: the FBO cache SHIPPED (LOD retired from the terrain
  path).** `sim.render.terrain-cache` renders terrain+fog into an offscreen
  FrameBuffer once (full bounds, full detail), regenerates mipmaps (clean
  far-zoom), and blits ONE quad per frame: O(1) AND full fidelity at every zoom.
  Invalidation is grid IDENTITY (the pathgrid trick: `tile/set-tile` returns a
  new grid); a miss diffs the two grids and repaints only a 5x5 patch per changed
  cell (`dirty-rects`), so mining shows within a frame. A cell's picture must
  therefore read at most TWO cells out and never spill past its border. A new map,
  a content reload or 256+ changes bake in full; a map-size change reallocs.
  Two-call API for the GL begin/end nesting rule: `ensure!` BEFORE the world
  batch begins, `draw` inside it. `sim.render.cull` + the terrain layer's
  detail?/block params are KEPT (entity culling later; the cache passes
  true/1/full-bounds). Water bakes its static frame, matching the live layer;
  terrain ANIMATION would need to re-key or bypass the cache. NEEDS one visual
  playtest (the Y-flip is handled via a v-flipped TextureRegion, the classic
  FBO gotcha; verify terrain is right-side-up and mining reveals live).

## Files to know

- `src/sim/defs.clj`: the Def DB: `defonce` content registry loaded from
  `resources/defs/*.edn` at ns-load, spec-validated. Lookups `terrain`/
  `material`/`need`/`need-decay`/`thing`/`thought`/`trait`/`skill`/`backstory`/
  `name-pool`/`ids`; `load!`/`load-sources!` (the mod seam). NOT in the world; NOT saved.
- `resources/defs/{terrain,materials,needs,things,thoughts,traits,skills,backstories,names}.edn`:
  game content (move-cost/passable?/opaque?/char; weight/char; per-need decay; per-type
  construction templates; memory-thought mood-offset+duration; trait stat/mood offsets +
  conflicts; skill labels; backstories; name pools). Edit + `(reload-defs!)` to retune.
- `src/sim/world.clj`: the atom + initial-state shape (incl. the derived
  `:schedule` and `:kinds` indexes)
- `src/sim/simulation.clj`: the pure tick function + band-system defs/registration
- `src/sim/schedule.clj`: tick-band scheduler: bucket math, the derived bucket
  index, the band→systems registry, `run`/`run*`, `reindex`
- `src/sim/clock.clj`: the simulation clock (fixed-timestep tick driver), which
  runs slow under overload rather than banking owed ticks;
  `start!`/`stop!` (liveness, one stop flag PER thread), `pause!`/`resume!`/`toggle-pause!` (sim-time)
- `src/sim/job.clj`: defmulti `advance`, haul phases, `assign` (+ `prime-path`:
  eager go-to pathing at assign time), job constructors, state predicates, and the
  FSM transitions (`mark-state`/`next-phase`/`mark-in-progress`). The gliding
  movement core was extracted OUT to `sim.movement`; the `advance` defmethods call
  `movement/walk-toward`. Keep job to FSM + assignment.
- `src/sim/movement.clj`: the gliding movement core, shared by every walk-to-target
  job: `segment-cost` (ticks to cross a cell), `walk-toward` (the sub-cell progress
  accumulator) + `start-segment`/`step-or-replan`/`next-cell-passable?`, and
  `set-job` (the shared pawn-job mutation helper job's FSM transitions also call,
  hence it lives in this lower layer). Depends on entity/pathfinding/pathgrid.
- `src/sim/pathfinding.clj`: 8-directional A*: `find-path` + `traversal-cost`
  (the unified terrain×√2-diagonal cost A* and movement share); octile heuristic,
  corner rule. Internals are primitive-array state (g/came-from/closed) + a
  `java.util.PriorityQueue` open set ordered by a total `(f, idx)` key; `traversal-
  cost` stays the public cost currency. octile consistency needs `move-cost ≥ 1.0`
  (enforced by `defs ::move-cost`). Reads the shared `sim.pathgrid` cost array
  (terrain + building blockers, no per-search snapshot) and short-circuits to nil
  via `sim.regions` before A* when start/goal are in different connected components.
- `src/sim/regions.clj`: PURE CHUNKED region graph (RimWorld's reachability
  cache): `of-pathgrid` floods 12×12 chunks into per-chunk-canonical region NODES,
  links cross-chunk adjacency (the SAME 8-dir + corner-rule A* uses, read from a
  `sim.pathgrid` cost array), and union-finds the nodes into COMPONENTS so
  `reachable?` is an O(1) component compare. Memoized by PathGrid IDENTITY in a
  size-1 `defonce` atom; a miss re-floods only the chunks whose costs changed
  (diff vs the cached cost array), then rebuilds the graph + components.
  `reachable?` (takes a world), `region-at`/`count-regions` (NODE count, not
  component count); `of-grid` is a terrain-only convenience. Cache CANNOT go stale
  (a new PathGrid identity → rebuild; the diff is exhaustive), so no false
  negatives. Depends on `sim.pathgrid` + `sim.tile`; NOT in the world, NOT saved.
  Deferred: border-incremental relink (an O(dirty) `build-graph`) and HPA*.
- `src/sim/pathgrid.clj`: derived per-cell traversal-cost `double-array`
  (`build`/`for-world`/`cost`/`passable?`): terrain move-cost with INFINITY at
  blocking buildings. A MEMOIZED PROJECTION keyed on `[grid, (:kinds :building)]`
  identity (size-1 `defonce`), so NO save/world/chokepoint wiring; reads the world
  by raw `get-in`, requires only `sim.tile`. Pathfinding + regions read it.
- `src/sim/reservation.clj`: PURE derived reservation queries
  (`reserved-targets`, `claimant`, `can-reserve?`) over pawns' active jobs; no
  stored state, release is automatic. Depends only on `sim.entity`. For a caller
  checking MANY targets, build `claims` once (one O(pawns) pass: target ->
  lowest-claimant) and filter with `reservable?`, instead of `can-reserve?` per
  candidate (which re-scans all pawns). `claim` adds one pawn to that map; the
  idle-pawn pass uses it to share ONE map per tick (see `think/context`).
- `src/sim/zone.clj`: PURE stockpile-zone model + rectangle geometry
  (`cells-in-rect`, `add-stockpile`, `stockpile-cells`, `cell-zoned?`). `:zones`
  is plain saved world state. The drag-rect core is reusable for future
  placement (buildings).
- `src/sim/render/layers/zones.clj`: stockpile floor overlay + live drag
  preview (pure rect geometry + untested GL fill); composed just above terrain.
- `src/sim/think.clj`: the DATA think-tree + pure walker (`deliberate`) +
  pred/giver registries + `default-tree`. Idle behavior selection lives here.
  Givers take `(world pawn ctx)`: `ctx` (`think/context`) holds the O(pawns) views
  (claims, patients) built ONCE per tick by `simulation/redeliberate-idle-system`
  and advanced with `note-assigned`. A giver must never scan all pawns itself if
  `ctx` can carry the answer: that made the pass quadratic (87% of a 1000-pawn tick).
- `src/sim/ai.clj`: `advance-job` (job execution, every tick, NO speed gate;
  speed lives in `movement/segment-cost`) + `redeliberate` (idle choice: walks
  `sim.think` then `job/assign`s the result; rare-throttled by the caller)
- `src/sim/log.clj`: debug log helpers (append/recent/of-type/for-pawn)
- `src/sim/inspect.clj`: PURE tile inspection: `describe-tile` (concept-line
  strings incl. a pawn mood line), `selectable-at` (entities on a tile, sorted by
  id). Headless-tested.
- `src/sim/pawngen.clj`: PURE deterministic colonist generation (`generate`/`pawn`):
  rolls name/gender/age/backstory/traits/skills+passions over a seeded `sim.rng`
  stream, so a same-seed colony reproduces. Draws over SORTED def ids.
- `src/sim/stats.clj`: PURE derived pawn stats (`stat`): `base + Σ trait offsets`,
  floored, never stored. `:move-speed` (feeds `sim.movement`) + `:work-speed-global`
  (feeds construction/mining via `sim.skill/work-speed`) today; grow per consumer.
- `src/sim/skill.clj`: skill XP + skill-scaled work speed, pure math over the pawn's
  `:skills` map: `governing` (inverts skills.edn `:governs`, work type -> skill),
  `level-factor` (0.5..1.5, level 10 = 1.0; NO entry = neutral 1.0, so bare template
  pawns stay bit-identical), `work-speed` (stat x factor, what the 5 work sites add
  per tick), `gain-xp` (passion-multiplied, levels at `xp-to-level`, remainder
  carries, caps at 20). Job sites emit xp via `job/work-xp-delta` every work tick;
  a level-up logs `:skill/level-up` and a PASSION level-up adds the
  `:passion-leveled` thought. `:haul` is ungoverned (trains nothing).
- `src/sim/mood.clj`: PURE derived mood (`mood` -> 0..1) + thought machinery:
  `situational` (code detectors, Hungry/Starving), `active-thoughts`,
  `memory-thoughts`/`add-thought`/`age-thoughts` (the stored decaying `:thoughts`).
  Depends only on `sim.defs`. Never stored.
- `src/sim/mental.clj`: mental breaks: `mental-break-system` (rare-band trigger +
  countdown), `should-break?` (seeded roll while mood low), `start-break` (interrupt:
  drop carried + clear job + flag), `break-label`. Sets `:mental-state` on the pawn;
  the `sim.think` reflex routes the behavior.
- `src/sim/health.clj`: Phase 2 health: derived capacities (`capacity`/`pain`/
  `bleed-rate`/`downed?`/`dead?`, all guarded by the `impaired?` fast path),
  `apply-damage` (seeded part pick + merge + vital-kill), `kill` (corpse +
  `:pawn-died` event), `tend-quality`/`tend-worst`, `lying?`, `health-system` (normal band, rare-due,
  impaired-only). Content: `bodies.edn` (flat coverage table) + `hediffs.edn`.
  Below sim.mood/sim.stats in the require graph (they read it, not vice versa).
- `src/sim/storyteller.clj`: the event director: `due?` (grace/min-interval/seeded
  MTB), `pick-incident` (seeded weighted), `storyteller-system` (normal-band,
  self-throttled to 600 ticks, enqueues), `events/handle :incident` executors
  (wanderer-joins/resource-drop/cold-snap), `active?` (lingering-incident query).
  Pacing + pool are content (`storytellers.edn`/`incidents.edn`).
- `src/sim/letters.clj`: the letter feed: stored event notifications
  (`:letters`, saved), `post` (the one writer) / `dismiss` / `by-id` +
  def-resolving `title`/`body`/`envelope` (letters.edn). GL edges:
  `sim.ui.letter_stack` (pills) + `sim.ui.letter_dialog` (modal).
- `src/sim/readout.clj`: PURE resource-readout content: `counts` (per-category
  item tallies by :def, :category from the thing def) + `rows-model` (flatten
  vs the collapsed set). `sim.ui.resource-readout` is its GL edge.
- `src/sim/detail.clj`: PURE details-pane content: per-tab `(world pawn) -> [row]`
  producers over the `:text`/`:header`/`:note`/`:bar` row vocabulary, plus the `tabs`
  registry (Bio/Needs live, Health/Gear/Social stubs). Headless-tested.
- `src/sim/command.clj`: player commands; the one bridge between the world
  and ui-state atoms. left-click = cycle-select; right-click = move order
  (pawns only); `can-build-wall?`/`build-wall!`/`deconstruct-wall!` (build mode)
- `src/sim/input.clj`: InputAdapter proxy (mouse/keys → commands + pause +
  backtick→debug + `F1`/`F2`/`F3`/`F4`→region/pathgrid/rooms/roof overlays (also a
  top-right toggle-button row, `sim.ui.overlay-toggles`) + mouse-move→hover).
  Placement modes are NOT hand-branched here anymore: a `tool-keys` map enters a
  mode and the left-press/drag/commit/cancel all dispatch through the `sim.tools`
  registry. Add a tool = a `tools/by-mode` entry + one `tool-keys` line; the proxy
  is untouched.
- `src/sim/tools.clj`: the interaction-tool (RimWorld Designator) registry.
  `by-mode` maps a ui-state `:mode` to a tool spec: `:drag?` true (a rectangle
  gesture, `:on-commit [start current erase?]`) or false (a click gesture,
  `:on-click [tx ty shift?]`), the handlers calling `sim.command` verbs. Placement
  behavior is DATA, so a new verb (mine/chop/floor) is a registry entry, not edits
  across sim.input. `:select` is the default fall-through, not a tool.
- `src/sim/ui_state.clj`: camera + `:selected` (any kind) + `:hover` + `:mode` +
  `:detail-tab` + `:debug?`/`:debug-regions?`/`:debug-pathgrid?` view-state (plain
  data); `selected`/`select!`, `hover`/`set-hover!`, `detail-tab`/`set-detail-tab!`,
  `debug?`/`toggle-debug!` (+ the region/pathgrid toggles)
- `src/sim/ui/hud.clj`: HUD widgets: bounds + draw + click (the pause button)
- `src/sim/ui/inspect_panel.clj`: bottom-right hover inspect panel (GL view of
  `sim.inspect`; untested `draw`)
- `src/sim/ui/detail_pane.clj`: bottom-left SELECTION detail pane (RimWorld's
  inspect pane): tab buttons + the active tab's rows for the selected pawn. Pure
  geometry (`layout`/`hit-tab`) headless-tested; `draw`/`click!` are the GL edge.
  One fixed size (`max-rows`, the longest Bio) so the tabs never move; longer content
  ends in "+N more".
  Reads `ui/selected` + `ui/detail-tab`; CONSUMES tab-switch clicks (unlike the
  hover panel). Content comes from the pure `sim.detail`.
- `src/sim/render/gdx.clj`: libGDX window, layer compositor, HUD draw, input wiring
- `src/sim/render/sprites.clj`: every graphic image, cut into cells and packed into an
  atlas with repeated edges (no seams between joined walls); `draw-graphic!` is the
  one blit, taking a map of what the caller knows (`:seed :links :count :now-ms ...`)
- `src/sim/render/graphic.clj`: PURE: `cell-index`, `cell-seed`, `links`, `draw-rect`,
  `facing-for`
- `src/sim/render/{people,walls}.clj`: composed colonists (atlas pages; `tidy!` frees
  textures BEFORE any batch begins); what a wall cell joins to
- `src/sim/render/rock.clj` + `layers/rock.clj`: PURE mountain pixels (outline, front
  face, slabs, fog edge) as a function of map position; the layer uploads them, bake only
- `src/sim/look.clj` + `resources/defs/looks.edn`: what a colonist looks like
- `src/sim/art/{ink,person,things,forge}.clj`: the drawing side, Java2D, no GL
- `src/sim/render/terrain_cache.clj`: the FBO terrain cache: `ensure!` (alloc/
  re-render on grid-identity miss, BEFORE batch begin) + `draw` (blit one
  v-flipped quad). Owns a FrameBuffer + its own SpriteBatch in a defonce atom
  (GL thread only). Bakes terrain AND rock fog under one invalidation key.
- `src/sim/render/interp.clj`: PURE render-time `draw-pos`: lerps a gliding
  pawn's DRAWN position between cells (the only place tick-progress becomes a
  float; render-only, never stored). Used by the pawns + selection layers.
- `src/sim/render/layers/{terrain,items,pawns}.clj`: pure sprite-draw layers
  (`pawns` draws at `interp/draw-pos`, so walkers glide)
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
- `src/sim/fog.clj`: PURE rock fog of war (`fogged?`): an opaque (`tile/opaque?`)
  cell with no open 8-neighbor is buried interior. Derived projection of the grid
  like pathgrid/regions: never saved, self-invalidates on `tile/set-tile`. Depends
  only on `sim.tile`.
- `src/sim/render/layers/fog.clj`: opaque-dark overlay over the fogged cells in the
  cull bounds (pure `fogged-cells` + untested GL fill). Drawn just above terrain.
  Also baked into `sim.render.snapshot` (same layer order) for headless eyeballing.
- `src/sim/roof.clj`: the STORED, SAVED roof grid (`nil`/`:thin`/`:thick`, mirroring
  the tile grid) + `roofed?`/`indoors?`/`outdoors?` (the shelter signal). Authoritative
  state, NOT a projection (roof diverges from terrain when you mine). Depends on tile.
- `src/sim/roof_plan.clj`: PURE auto-roof planner: `pending-cells` (enclosed rooms +
  manual area, minus no-roof, minus roofed, minus UNSUPPORTED) and `removal-cells`
  (thin roof inside a no-roof area). `enclosed-cells` memoized on rooms-index identity.
  Depends on roof/rooms/roof-support.
- `src/sim/roof_support.clj`: PURE support field, a 6-step flood from the PathGrid's
  IMPASSABLE cells (walls + rock are the holders), memoized on PathGrid identity;
  `supported?` / `unsupported-roof-cells`.
- `src/sim/roof_collapse.clj`: the cave-in (normal-band system, self-throttled): clears
  stranded roof, drops stone rubble, rattles crushed pawns with a `:roof-collapse`
  thought; logs `:crushed` ids for the future health crush-damage hook.
- `src/sim/render/layers/roof.clj`: `F4` roof overlay (thick = slate, thin = tan);
  `src/sim/render/layers/roof_designation.clj`: roof-area (tan) / no-roof (red) tints.
- `src/sim/ui/overlay_toggles.clj`: top-right overlay toggle-button row
  (paths/regions/grid/rooms/roof); the backtick/F1-F4 keys stay as shortcuts. Pure
  `button-rects`/`hit-id` core (headless-tested), GL `draw`/`click!` edge.
- `src/sim/render.clj`: terminal renderer (REPL path-viz only now)
- `src/sim/render/ground.clj`: PURE Phase A ground math: `jitter-color` (two-
  octave tint), `blend-edges` (grid-space compass; each renderer maps it to its
  own y-direction), `clutter-at` (seeded 0-2 decals/cell). Headless-tested.
- `src/sim/ui/main_tabs.clj`: the bottom main-tab registry (Architect/Work/
  Research/Menu) on the HUD bar; `sim.ui.build-menu` is its Architect flyout,
  `sim.ui.work-tab` its Work pane.
- `src/sim/research.clj` + `research_checks.clj`: what the colony knows, ideas, deeds,
  `locked-by`, and the whole-tree rules. Content: `research.edn` (nodes), `tiers.edn`
  (the question each tier asks), `rules.edn` (single tuning numbers, `defs/rule`).
  `src/sim/ui/research_tab.clj` is the tab: pure `tiers`/`layout`, GL `draw`/`click!`.
- `src/sim/rest.clj`: who is tired, asleep or spent, what a bed gives, and
  `run-out-system`; how long the wounded stay down (`keeps-to-bed?`). Choosing a bed is
  `think/nearest-bed`; sleeping, and lying up wounded, is the `:sleep` job.
- `src/sim/calendar.clj`: PURE sim-time calendar (30000 ticks/day; `day-fraction`
  `hour`/`day`/`night?`); consumed by the day/night tint and (Phase C) the HUD.
- `src/sim/render/zsort.clj`: PURE y-sort core (`standing?`/`sort-key`/
  `standing-entities`/`shadow-rect`); `layers/standing.clj` is its GL edge.
- `src/sim/render/{daynight,light}.clj` + `layers/{daynight,glow,shadows}.clj`:
  tint curve, light-emitter enumeration (`:light` on thing defs), and the
  overlay/additive/shadow passes (glow draws AFTER the tint, scaled by darkness).
- `src/sim/ui/panel.clj` + `src/sim/ui/layout.clj`: the UI vocabulary (theme,
  pure geometry, chrome, buttons, tooltips) and the column/corner-band layout
  registry; every widget draws through them, no bespoke colors elsewhere.
- `src/sim/alerts.clj` + `src/sim/ui/{alert_stack,colonist_bar,environment}.clj`:
  pure alert detectors + the C-phase widgets (GL edges on the panel vocabulary).
- `src/sim/render/fonts.clj`: FreeType font lifecycle (BitmapFont fallback when
  `fonts/ui.ttf` is absent); `fonts/README.md` documents the drop-in.
- `src/sim/render/particles.clj` + `layers/particles.clj`: pure ambient-particle
  core (flower-anchored butterflies, closed-form campfire smoke) + the
  real-time GL layer (16px early-out, 48x48 anchor window memo).
- `dev/user.clj`: REPL helpers (`go!`/`halt!`/`restart!`, `status`,
  spawn-*, assign-*, log, `debug!`, `recache!`, `spawn-flora!`,
  `set-clock!`/`time-of-day!`, `snap-ui!`, `art!`, etc.)

## Planning docs convention

All planning docs are personal and gitignored under `.context/`: design
**specs** in `.context/specs/`, implementation **plans** in `.context/plans/`.
None of it is tracked in the repo. The tracked `docs/` holds only durable
reference material (`rimworld-engine-internals.md`, `screens-design.md`,
`debug-layer-design.md`, `original-deep-research.md`), never specs or plans.

## Output style preference

The user is on mobile and prefers learning-mode responses with `★ Insight`
blocks for 2–3 educational points specific to the work just done. Lean on
the architectural "why", they're learning Clojure mid-stream and value
understanding tradeoffs over watching me code.
