(ns sim.render.portraits
  "Runtime colonist portraits: the GL edge of artgen/portrait. Every other
   forged sprite is a PINNED registry asset committed as a PNG, but a colonist
   is minted at runtime, so their face is generated on demand: a deterministic
   seed derived from the pawn's IDENTITY (name + gender + age, the fields
   pawngen rolled) feeds artgen/portrait, and the grid is rasterized once into
   a small texture.

   The cache is keyed by the SEED, not the pawn id: same identity, same face,
   forever, and a REPL world reset that re-mints ids cannot serve a stale
   face (a colliding seed would mean an identical identity, whose face SHOULD
   match). GL-thread only, like sim.render.sprites; dispose! from gdx's
   dispose."
  (:require
   [sim.render.artgen :as artgen]
   [sim.rng           :as rng])
  (:import
   (com.badlogic.gdx.graphics Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d TextureRegion)))

(set! *warn-on-reflection* true)

(defonce ^:private cache (atom {}))   ; seed -> TextureRegion

(defn portrait-seed
  "Pure: the deterministic portrait seed for `pawn`, from the identity fields
   pawngen stamps. Clojure string/keyword hashes are Murmur3 (stable across
   JVMs), so a save reloaded next week wears the same faces."
  ^long [pawn]
  (rng/derive-seed (long (hash (str (:name pawn))))
                   (long (hash (:gender pawn)))
                   (long (:age pawn 30))))

(defn- rgba ^long [[r g b a]]
  (bit-or (bit-shift-left (long r) 24)
          (bit-shift-left (long g) 16)
          (bit-shift-left (long b) 8)
          (long (or a 255))))

(defn- grid->region
  "Rasterize {:rows :palette} into a Nearest-filtered TextureRegion. Pixmap row
   0 is the TOP row, matching the grid convention, so no flip is needed."
  ^TextureRegion [{:keys [rows palette]}]
  (let [h  (count rows)
        w  (count (first rows))
        pm (Pixmap. (int w) (int h) Pixmap$Format/RGBA8888)]
    (doseq [[y ^String row] (map-indexed vector rows)
            [x ch]          (map-indexed vector row)]
      (when-let [color (palette ch)]
        (.drawPixel pm (int x) (int y) (unchecked-int (rgba color)))))
    (let [t (doto (Texture. pm)
              (.setFilter Texture$TextureFilter/Nearest Texture$TextureFilter/Nearest))]
      (.dispose pm)
      (TextureRegion. t))))

(defn region-for
  "The cached portrait TextureRegion for `pawn`, generating it on first sight.
   GL thread only (texture creation)."
  ^TextureRegion [pawn]
  (let [seed (portrait-seed pawn)]
    (or (get @cache seed)
        (let [region (grid->region (artgen/portrait {:seed seed :gender (:gender pawn)}))]
          (swap! cache assoc seed region)
          region))))

(defn dispose!
  "Dispose every cached portrait texture and empty the cache."
  []
  (doseq [[_ ^TextureRegion region] @cache]
    (.dispose (.getTexture region)))
  (reset! cache {}))
