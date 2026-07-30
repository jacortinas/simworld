(ns sim.render.palette
  "The forge's master palette: named MATERIAL RAMPS shared by every hand grid and
   every generator in sim.render.artgen.

   A ramp is [shadow body light], each an [r g b] triple (0-255), and every ramp is
   HUE-SHIFTED rather than merely brightened: shadows are pulled cool (toward blue),
   lights warm (toward yellow). Shading by lightness alone is the single most
   recognizable tell of amateur pixel art, so the shift is baked into the data
   instead of being re-decided per sprite.

   Why code and not resources/defs EDN: this is AUTHORING infrastructure, not game
   content. The game never reads it (it loads PNGs through graphics.edn); only the
   art pipeline does. Nothing here is in the world map and nothing is saved.

   Provenance: the first ramps are SEEDED FROM the already-shipped hand palettes in
   sim.render.pixel-art (door wood, tuft foliage, the three bloom sets, pebble
   stone), so forged art matches the art already on screen by construction rather
   than by eye. Ramps are added when a real consumer needs one (the value-per-cost
   rule), never speculatively.

   Outlines are per FAMILY, not per ramp: a very dark, hue-tinted color (never pure
   black), so a bush and a flower stem share one silhouette weight.")

(set! *warn-on-reflection* true)

(def ramps
  "Material ramps: key -> [shadow body light], each [r g b] 0-255.

   :foliage      stems, leaves, grass blades (from the shipped tuft decals)
   :bark         trunks, logs, firewood (cooler and darker than built wood)
   :wood-built   sawn/planed wood (from the shipped door)
   :bloom-white  :bloom-yellow :bloom-pink   petals (from the shipped bloom decals)
   :seed-head    a sunflower's disc: dark warm brown-olive, reads at 1x
   :stone        pebbles, rubble (from the shipped pebble decals)
   :fire         flame mass: deep red -> orange -> pale yellow core
   :smoke        pale grey puffs, kept HIGH-KEY: smoke is lit gas, and a mid-grey
                 puff reads as a pebble (it did, on the first pass)
   :ui-slate     UI glyphs and chrome"
  {:foliage      [[42 78 36]    [78 132 56]   [128 182 74]]
   :bark         [[54 40 28]    [92 68 44]    [128 98 64]]
   :wood-built   [[116 72 36]   [150 98 52]   [184 130 80]]
   :bloom-white  [[196 200 212] [242 242 232] [255 255 246]]
   :bloom-yellow [[198 148 50]  [246 214 96]  [255 240 158]]
   :bloom-pink   [[172 82 130]  [228 130 178] [246 180 212]]
   :seed-head    [[46 32 22]    [86 60 34]    [124 92 48]]
   :stone        [[112 112 120] [152 152 158] [188 188 192]]
   :fire         [[178 52 22]   [240 138 34]  [252 224 122]]
   :smoke        [[152 154 158]  [196 198 202] [232 234 238]]
   :ui-slate     [[46 52 64]    [86 96 116]   [136 148 172]]
   ;; tool heads / fittings on the UI icons: pulled BLUE of :stone so an axe
   ;; head never reads as a rock at 14px
   :steel        [[74 86 108]   [140 152 174] [206 216 236]]
   ;; colonist portrait skin tones (the portrait generator picks one per pawn)
   :skin-light   [[168 116 92]  [224 172 138] [248 210 176]]
   :skin-tan     [[128 82 58]   [184 128 90]  [222 168 124]]
   :skin-dark    [[70 46 34]    [116 78 54]   [160 112 80]]})

(def outlines
  "Family -> outline color. One weight, one darkness band per family, so sprites
   from different generators still read as one hand. Tinted toward the family's own
   hue (never [0 0 0]: pure black punches a hole in a lit scene)."
  {:foliage [24 44 22]
   :bark    [32 24 16]
   :wood    [58 36 18]      ; the shipped door's frame color
   :bloom   [96 52 74]
   :stone   [70 70 80]
   :fire    [92 26 12]
   :ui      [26 30 38]})

(defn ramp
  "The [shadow body light] triple for `k`. Throws on an unknown key: unlike a
   use-time content lookup (which degrades), a missing ramp is an authoring typo
   and should fail loudly at art-generation time, not paint a hole."
  [k]
  (or (ramps k) (throw (ex-info "unknown ramp" {:ramp k :known (sort (keys ramps))}))))

;; The three steps by name. Generators read these instead of indexing a ramp, so
;; a call site says WHICH light level it means.
(defn shadow [k] (nth (ramp k) 0))
(defn body   [k] (nth (ramp k) 1))
(defn light  [k] (nth (ramp k) 2))

(defn outline
  "The outline color for `family`. Throws on an unknown family, same reasoning as
   `ramp`."
  [family]
  (or (outlines family)
      (throw (ex-info "unknown outline family"
                      {:family family :known (sort (keys outlines))}))))

(defn ramp-chars
  "Map three chars to one ramp's three steps: (ramp-chars \"dgl\" :foliage) ->
   {\\d shadow \\g body \\l light}. The unit a sprite palette is assembled from, so
   a grid's palette declaration collapses to ramp references and a RECOLOR is the
   same call against a different ramp key (the bloom trick, generalized)."
  [chars ramp-key]
  (let [[cs cb cl] (seq chars)
        [s b l]    (ramp ramp-key)]
    {cs s cb b cl l}))

(defn palette-of
  "Assemble a sprite palette from ramp bindings plus an outline family:
     (palette-of {\"dgl\" :foliage, \"qpP\" :bloom-pink} \\# :bloom)
   -> a char -> [r g b] map ready for pixel-art/rows->image. Bindings are
   char-triple -> ramp key; `outline-char` (nil to omit) takes the family color."
  ([bindings] (palette-of bindings nil nil))
  ([bindings outline-char family]
   (cond-> (reduce-kv (fn [m chars ramp-key] (merge m (ramp-chars chars ramp-key)))
                      {} bindings)
     outline-char (assoc outline-char (outline family)))))
