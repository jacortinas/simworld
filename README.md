# simworld

A colony simulation in the spirit of RimWorld, written in Clojure and drawn entirely by code.
A few people land in the wild with some food and wood. They look after themselves, more or less.
You decide what gets built, who does what, and whom to let in.

![Three colonists with torches in a cave with glowing mushrooms; what they have not seen yet is black](docs/pictures/into-the-dark.jpg)

This is a fun open source project in the middle of being built. It can be played, it changes every week, and
saved games may stop working from one day to the next.

## What there is

- **People, not units.** Everybody has a past, traits, skills, moods, friends and people they
  cannot stand. They talk, fall out, brawl and break down.
- **Bodies.** Wounds sit on body parts, bleed, hurt, and slow down what that part is for. Others
  carry the hurt to bed, bandage and feed them.
- **Heat, cold and fire.** Every cell of the map has a temperature. A burning room heats up until
  the rest of it lights by itself, an open door cools it, and a hard frost kills a colony that has
  no warm room.
- **Weather.** Rain, snow, fog, wind, and lightning that sets things alight.
- **Work.** Building, mining, farming, hauling, research, doctoring and fighting fires, by
  priorities you set for each person.
- **Life in the rock.** Dig a hall, cut its walls smooth and grow mushrooms on its floor. What
  nobody has seen yet is black, and it takes a torch to find out what is in there.
- **Roofs that fall** when you dig away what holds them, caves, ruins, and a vault shut up in the
  rock.
- **Storytellers.** The Clerk, the Drunk and the Grandmother each decide in their own way what
  happens next. You can change storyteller and difficulty in the middle of a game.
- **Letters that know what happened.** The game keeps a record of who did what, and because of
  what, so a death comes with its story.

| | |
|---|---|
| ![Five colonists round a campfire at night, beside a lake](docs/pictures/night-by-the-lake.jpg) | ![Lightning strikes beside the camp and sets the grass alight](docs/pictures/thunderstorm.jpg) |
| The first night | Lightning beside the camp |
| ![A timber house in the snow at night; two are asleep in it, one is outside and freezing](docs/pictures/first-house.jpg) | ![A hall dug into the rock, full of mushrooms, beside a room with a fire](docs/pictures/mushroom-hall.jpg) |
| A house, a cold snap, and no fire inside | Mushrooms in a hall dug into the rock |
| ![Four of five people chosen and drafted, with a row of things they can be told to do](docs/pictures/drafted.jpg) | ![A letter that tells how a colonist froze to death, and their life](docs/pictures/death-letter.jpg) |
| Four people drafted | How Greer Quill died, and lived |

Not built yet: fighting off raiders, animals, cooking, clothes, medicine, trade, and a world beyond
the one map.

## Run it

You need a JDK (24 is what [`.mise.toml`](.mise.toml) names) and the
[Clojure CLI](https://clojure.org/guides/install_clojure).

```bash
clojure -M:mac:run     # macOS
clojure -M:run         # Windows
```

It is developed on a Mac. Linux needs the LWJGL natives for it added to `deps.edn` first.

| Key | |
|---|---|
| space, `1` `2` `3` | pause, and three speeds |
| left click, right click | choose; send the chosen there |
| left drag, `Shift`, double click | choose several: a box, one more, all of that kind in view |
| right drag | line the chosen people up |
| `R` `T` | draft the chosen people; have them carry a torch |
| `W` `A` `S` `D`, middle drag, wheel | move the camera, zoom |
| `N` | go to the next thing that needs you |
| `F4` `F6` `F7` | roofs, where people walk, how warm it is |
| `Esc` | put the tool away, or open the menu |

Everything else is in the bar along the bottom.

## How it is made

The whole world is one immutable value, and one tick is a pure function from world to world:

```clojure
(sim.simulation/tick world) ; => the world a thirtieth of a second later
```

- **The same seed plays the same game,** which makes a rare bug something one can run again.
- **It is saved as it is.** The value that runs the game is the save file.
- **It can be changed while it runs.** Start it with `clojure -M:mac:repl`, load a namespace again,
  and the next picture uses the new code with the colony still alive.
- **Content is data.** Plants, buildings, wounds, weather, incidents and storytellers are EDN in
  [`resources/defs`](resources/defs).
- **Systems plug in.** Fire, travelers or relationships are files of their own that the core does
  not know by name. [`sim.plug`](src/sim/plug.clj) lists the places where they connect.
- **Systems meet through elements.** Warmth, wet and flame change things; things never change each
  other directly. So whoever adds a leaking pipe need not think of campfires.
- **All pictures come from code.** Colonists, trees and mountains are vector shapes in
  [`src/sim/art`](src/sim/art) and light is worked out on the graphics card, so there is no asset
  pack in here.

The tests need no window:

```bash
clojure -M:test
```

[`CLAUDE.md`](CLAUDE.md) holds the working notes, long and detailed: every decision, and why. It is
written for the coding assistant this is built with, and it is the best map of the code for people
too. [`docs`](docs) has older background reading.

## RimWorld, credits and license

The rules start from those of [RimWorld](https://rimworldgame.com), and the code says where they
differ. This project is not affiliated with Ludeon Studios or endorsed by them, and contains none of
RimWorld's code or art. If you like this kind of game, buy theirs: it is wonderful.

Code and pictures are under the [MIT License](LICENSE): use them, change them, build your own game
with them. Only the font is somebody else's: PT Sans, under the
[SIL Open Font License](fonts/OFL.txt). See [CREDITS](CREDITS.md).
