# Parts of the game that are written as mods are

One folder for each, with a `mod.edn`, its code, its content, its pictures and its tests. Nothing in `src` knows any
of them by name: they plug themselves in (`sim.plug`), and take the same doors as a mod that somebody else wrote.
`sim.mod-folder` loads them, before any mod of the player's.

    torches/
      mod.edn            its name, which others it needs, and the files, in the order in which they are loaded
      torches.edn        its content
      torches.clj        the rules:            the namespace is torches.torches, <folder>.<file>
      layer.clj          what is drawn:        under :screen, loaded only where there may be a window
      art.clj            what draws pictures:  under :art, for the forge only
      graphics/          the pictures that come of it
      torches_test.clj   its tests

Three rules hold them apart, and `sim.layers-test` watches over them:

1. Nothing in `src` requires anything in here.
2. A part requires another one only if its `mod.edn` says that it `:needs` it.
3. To take a part out of the game, take its folder away, and those that need it.

What stays in `src` is what others stand on: the map, people, work, items, building, health, heat and weather. Of
farming, research, ruins, breakdowns, fire and the rest it only knows the doors that they come in by. Where two parts
have something for each other, one of them says it under `:with` in its `mod.edn`, and it counts only if both are there.
