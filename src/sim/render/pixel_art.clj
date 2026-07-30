(ns sim.render.pixel-art
  "Author pixel-art sprites as text grids -> PNG (Java2D, no GL). A sprite is a
   vector of strings; each char maps to a palette color [r g b] / [r g b a] (0-255),
   and a space or an unmapped char is transparent. Each char becomes a `scale` x
   `scale` block, so a 16x16 grid at scale 2 is a 32x32 sprite (the tile size).

   This is the asset-authoring counterpart to sim.render.snapshot: hand-made
   sprites for things the 32rogues sheet does not cover, loaded through the graphic
   defs (resources/defs/graphics.edn :image path). The SOURCE OF TRUTH is the grid
   in `sprites` here (tracked); the PNG is a generated, committed artifact the game
   loads. Edit a sprite + (regenerate!) to rewrite its PNG; the def needs no code
   change (point its :image at the path).

   Two kinds of registry entry share this pipeline:
     HAND    {:rows :palette :scale :path}   a typed grid, for singular things
     PINNED  {:gen :args :seed :scale :path} a sim.render.artgen generator call,
             for a FAMILY of things; the seed is pinned, so the same PNG is
             emitted forever and a good roll is committable.
   `resolve-sprite` collapses the second to the first, so everything downstream
   (rendering, the contact sheet, the well-formedness test) sees one shape."
  (:require
   [sim.render.artgen :as artgen])
  (:import
   (java.awt Color)
   (java.awt.image BufferedImage)
   (java.io File)
   (javax.imageio ImageIO)))

(set! *warn-on-reflection* true)

(defn rows->image
  "Render text `rows` to a BufferedImage. Width = the longest row; each char is a
   `scale` x `scale` block colored via `palette` (char -> [r g b] or [r g b a],
   0-255). A space or a char absent from the palette is transparent."
  ^BufferedImage [rows palette scale]
  (let [cols  (long (reduce max 0 (map count rows)))
        nrows (long (count rows))
        s     (long scale)
        img   (BufferedImage. (* cols s) (* nrows s) BufferedImage/TYPE_INT_ARGB)
        g     (.createGraphics img)]
    (dotimes [y nrows]
      (let [^String row (nth rows y)]
        (dotimes [x (count row)]
          (when-let [[r gg b a] (palette (.charAt row x))]
            (.setColor g (Color. (int r) (int gg) (int b) (int (or a 255))))
            (.fillRect g (* x s) (* y s) s s)))))
    (.dispose g)
    img))

(defn write-sprite!
  "Render `rows`/`palette` at `scale` and write a PNG to `path` (creating parent
   dirs). Returns the absolute path."
  [rows palette scale path]
  (let [f (File. ^String path)]
    (when-let [p (.getParentFile f)] (.mkdirs p))
    (ImageIO/write (rows->image rows palette scale) "png" f)
    (.getAbsolutePath f)))

;; ---------------------------------------------------------------------------
;; Authored sprites. Each is a 16x16 grid at scale 2 (a 32x32 PNG, one tile).
;; ---------------------------------------------------------------------------

(def ^:private door-palette
  {\F [58 36 18]      ; dark frame / outline
   \W [150 98 52]     ; door wood
   \w [116 72 36]     ; recessed / shadowed wood
   \h [184 130 80]    ; lit wood edge
   \o [226 200 96]})  ; brass handle

;; A face-on wooden door: full frame, a lit left edge, two recessed panels, and a
;; brass handle on the right between them.
(def ^:private door-rows
  ["FFFFFFFFFFFFFFFF"
   "FhWWWWWWWWWWWWwF"
   "FhWwwwwwwwwwwwwF"
   "FhWwhhhhhhhhwwwF"
   "FhWwhWWWWWWhwwwF"
   "FhWwhWWWWWWhwwwF"
   "FhWwhhhhhhhhwwwF"
   "FhWWWWWWWWWWowwF"
   "FhWWWWWWWWWWowwF"
   "FhWwhhhhhhhhwwwF"
   "FhWwhWWWWWWhwwwF"
   "FhWwhWWWWWWhwwwF"
   "FhWwhWWWWWWhwwwF"
   "FhWwhhhhhhhhwwwF"
   "FhWwwwwwwwwwwwwF"
   "FFFFFFFFFFFFFFFF"])

;; ---------------------------------------------------------------------------
;; Ground clutter decals. 8x8 grids at scale 1, so each is an 8px sprite, a
;; QUARTER of a 32px tile: small enough that 0-2 per cell reads as scatter rather
;; than as content, and drawn at 1 art pixel per screen pixel like the 32rogues
;; tiles (matching pixel density is what keeps a hand-made asset from looking
;; pasted in). The 32rogues sheets carry only full-tile flora (crops, mushrooms),
;; hence authoring these here; a bought decal pack later swaps the :image paths
;; and the terrain :clutter tables keep their :clutter/* ids.
;;
;; Each is drawn by sim.render.layers.terrain/draw-clutter at a seeded sub-cell
;; offset, optionally mirrored, and BAKED into the terrain cache.
;; ---------------------------------------------------------------------------

(def ^:private tuft-palette
  {\D [42 78 36]       ; blade shadow / base
   \G [78 132 56]      ; blade body
   \L [128 182 74]})   ; lit tip

(def ^:private tuft-a-rows
  ["........"
   "....L..."
   "..L.G..."
   "..G.G.L."
   "..G.G.G."
   "...DGD.."
   "...DD..."
   "........"])

(def ^:private tuft-b-rows
  ["........"
   "........"
   ".L...L.."
   ".G.L.G.."
   ".G.G.G.."
   "..DGD..."
   "...D...."
   "........"])

;; One 4-petal bloom shape, recolored per variant: the cheapest possible variety,
;; and it keeps every flower reading as the same species of plant.
(def ^:private bloom-rows
  ["........"
   "..PPP..."
   "..PCP..."
   "..PPP..."
   "...S...."
   "..DS...."
   "...D...."
   "........"])

(def ^:private white-bloom-palette
  {\P [242 242 232] \C [238 202 88] \S [78 132 56] \D [42 78 36]})

(def ^:private yellow-bloom-palette
  {\P [246 214 96] \C [232 148 58] \S [78 132 56] \D [42 78 36]})

(def ^:private pink-bloom-palette
  {\P [228 130 178] \C [246 214 96] \S [78 132 56] \D [42 78 36]})

(def ^:private pebble-palette
  {\h [188 188 192]    ; lit top
   \S [152 152 158]    ; body
   \s [112 112 120]})  ; shadow side

(def ^:private pebble-a-rows
  ["........"
   "........"
   "...hh..."
   "..hSSs.."
   "..sSss.."
   "...ss..."
   "........"
   "........"])

(def ^:private pebble-b-rows
  ["........"
   "..hS...."
   "..Ss...."
   "........"
   ".....hS."
   ".....Ss."
   "........"
   "........"])

;; ---------------------------------------------------------------------------
;; The registry. Hand grids above, pinned generator calls below (see the ns
;; docstring for the two entry shapes).
;;
;; Every generated entry is at :scale 1, native density: 1 art pixel = 1 screen
;; pixel at zoom 1, matching the 32rogues tiles. The door's scale 2 is legacy and
;; is the reason mixed-density art looks pasted in; do not copy it.
;; ---------------------------------------------------------------------------

(def sprites
  "Registry of authored sprites: name -> a HAND entry {:rows :palette :scale :path}
   or a PINNED generator entry {:gen :args :seed :scale :path}. Run (regenerate!)
   to (re)write every PNG. Add a sprite here, then point its graphic def's :image
   at the path."
  {:door           {:rows door-rows     :palette door-palette          :scale 2 :path "graphics/door.png"}
   :clutter-tuft-a {:rows tuft-a-rows   :palette tuft-palette          :scale 1 :path "graphics/clutter-tuft-a.png"}
   :clutter-tuft-b {:rows tuft-b-rows   :palette tuft-palette          :scale 1 :path "graphics/clutter-tuft-b.png"}
   :clutter-bloom-white  {:rows bloom-rows :palette white-bloom-palette  :scale 1 :path "graphics/clutter-bloom-white.png"}
   :clutter-bloom-yellow {:rows bloom-rows :palette yellow-bloom-palette :scale 1 :path "graphics/clutter-bloom-yellow.png"}
   :clutter-bloom-pink   {:rows bloom-rows :palette pink-bloom-palette   :scale 1 :path "graphics/clutter-bloom-pink.png"}
   :clutter-pebble-a {:rows pebble-a-rows :palette pebble-palette :scale 1 :path "graphics/clutter-pebble-a.png"}
   :clutter-pebble-b {:rows pebble-b-rows :palette pebble-palette :scale 1 :path "graphics/clutter-pebble-b.png"}

   ;; Generated: ground-decal wildflowers (8x8, a quarter tile like the blooms).
   ;; No outline at this size: a 1px ring would eat the 5px head.
   :clutter-flower-pink
   {:gen :flower-stalk :seed 7
    :args {:width 8 :height 8 :petals 4 :outer-r 2.9 :disc-r 0.7 :leaves 1
           :outline? false :petal :bloom-pink :center :bloom-yellow}
    :scale 1 :path "graphics/clutter-flower-pink.png"}
   :clutter-flower-white
   {:gen :flower-stalk :seed 19
    :args {:width 8 :height 8 :petals 5 :outer-r 3.0 :disc-r 1.0 :leaves 1
           :outline? false :petal :bloom-white :center :bloom-yellow}
    :scale 1 :path "graphics/clutter-flower-white.png"}

   ;; Generated: mid-scale wildflowers (16x24, half a tile wide and three
   ;; quarters tall) for the flora slot between decals and full-tile plants.
   :flora-wildflower-yellow
   {:gen :flower-stalk :seed 5
    :args {:width 16 :height 24 :petals 8 :outer-r 5.4 :disc-r 2.0 :leaves 2
           :petal :bloom-yellow :center :seed-head}
    :scale 1 :path "graphics/flora-wildflower-yellow.png"}
   :flora-wildflower-pink
   {:gen :flower-stalk :seed 13
    :args {:width 16 :height 24 :petals 8 :outer-r 5.4 :disc-r 2.0 :leaves 2
           :petal :bloom-pink :center :bloom-yellow}
    :scale 1 :path "graphics/flora-wildflower-pink.png"}

   ;; Generated: the 1x2-tile sunflower (Phase B's multi-tile flora), anchored at
   ;; its base cell.
   :sunflower {:gen :sunflower :seed 3 :args {} :scale 1 :path "graphics/sunflower.png"}

   ;; Generated: campfire. One seed per flame frame, so a layer can flicker
   ;; between them on the wall clock with no engine animation support.
   :campfire   {:gen :campfire :seed 3  :args {} :scale 1 :path "graphics/campfire.png"}
   :campfire-b {:gen :campfire :seed 11 :args {} :scale 1 :path "graphics/campfire-b.png"}
   :campfire-c {:gen :campfire :seed 23 :args {} :scale 1 :path "graphics/campfire-c.png"}

   ;; Generated: the two ambient-life butterfly frames (8x8).
   :butterfly-a {:gen :butterfly :seed 0 :args {:frame :up}  :scale 1 :path "graphics/butterfly-a.png"}
   :butterfly-b {:gen :butterfly :seed 0 :args {:frame :out} :scale 1 :path "graphics/butterfly-b.png"}

   ;; Generated: campfire smoke puffs (16x16, half a tile). Three lobe rolls, so a
   ;; rising column is not one shape stamped four times.
   :smoke-a {:gen :smoke-puff :seed 2  :args {} :scale 1 :path "graphics/smoke-a.png"}
   :smoke-b {:gen :smoke-puff :seed 17 :args {} :scale 1 :path "graphics/smoke-b.png"}
   :smoke-c {:gen :smoke-puff :seed 29 :args {} :scale 1 :path "graphics/smoke-c.png"}

   ;; Generated: the UI icon set (14x14) for the main tabs and architect items
   ;; (the Wave 4 command frame). One :icon generator, one glyph per entry;
   ;; the ids match the :icon/* graphic ids the widgets already reference.
   :icon-tab-architect {:gen :icon :args {:glyph :tab-architect} :scale 1 :path "graphics/icon-tab-architect.png"}
   :icon-tab-work      {:gen :icon :args {:glyph :tab-work}      :scale 1 :path "graphics/icon-tab-work.png"}
   :icon-tab-menu      {:gen :icon :args {:glyph :tab-menu}      :scale 1 :path "graphics/icon-tab-menu.png"}
   :icon-wall          {:gen :icon :args {:glyph :wall}          :scale 1 :path "graphics/icon-wall.png"}
   :icon-wood-wall     {:gen :icon :args {:glyph :wood-wall}     :scale 1 :path "graphics/icon-wood-wall.png"}
   :icon-door          {:gen :icon :args {:glyph :door}          :scale 1 :path "graphics/icon-door.png"}
   :icon-campfire      {:gen :icon :args {:glyph :campfire}      :scale 1 :path "graphics/icon-campfire.png"}
   :icon-stockpile     {:gen :icon :args {:glyph :stockpile}     :scale 1 :path "graphics/icon-stockpile.png"}
   :icon-roof-area     {:gen :icon :args {:glyph :roof-area}     :scale 1 :path "graphics/icon-roof-area.png"}
   :icon-no-roof       {:gen :icon :args {:glyph :no-roof}       :scale 1 :path "graphics/icon-no-roof.png"}
   :icon-chop          {:gen :icon :args {:glyph :chop}          :scale 1 :path "graphics/icon-chop.png"}
   :icon-mine          {:gen :icon :args {:glyph :mine}          :scale 1 :path "graphics/icon-mine.png"}
   :icon-deconstruct   {:gen :icon :args {:glyph :deconstruct}   :scale 1 :path "graphics/icon-deconstruct.png"}})

(defn resolve-sprite
  "Normalize a registry entry to {:rows :palette :scale :path}: a hand entry passes
   through, a pinned {:gen :args :seed} entry runs its generator (with :seed folded
   into the args, so a generator reads one map). One shape downstream means the
   renderer, the contact sheet and the tests never branch on entry kind."
  [{:keys [gen args seed] :as entry}]
  (if gen
    (merge entry (artgen/generate gen (assoc args :seed (or seed 0))))
    entry))

(defn regenerate!
  "Write every registered sprite's PNG (resolving generator entries first).
   Returns the paths written. Run from the project root (paths are relative,
   matching where the game loads assets)."
  []
  (mapv (fn [[_ entry]]
          (let [{:keys [rows palette scale path]} (resolve-sprite entry)]
            (write-sprite! rows palette scale path)))
        sprites))
