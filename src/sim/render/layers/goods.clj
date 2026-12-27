(ns sim.render.layers.goods
  "What lies flat on the ground: goods, by whole blocks (sim.render.blocks), and the dead.

   Goods are many and lie still. So the corners of all pictures of a block, and of the soft edges
   under them, are worked out once and kept until something in that block is another object; a
   frame only hands them to the batch. The dead are few, and drawn from the same pictures as
   people, which may move in memory, so they are drawn one by one.

   They stay BELOW the depth-sorted bodies: an item lies on the floor and has no silhouette to
   occlude with, so sorting it against people would only let a foot vanish behind a berry.

   GL thread only."
  (:require
   [sim.defs                  :as defs]
   [sim.render.blocks         :as blocks]
   [sim.render.body           :as body]
   [sim.render.contact        :as contact]
   [sim.render.graphic        :as graphic]
   [sim.render.interp         :as interp]
   [sim.render.layers.items   :as items]
   [sim.render.layers.shadows :as shadows]
   [sim.render.sprites        :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (java.util ArrayList)))

(set! *warn-on-reflection* true)

(def ^:const ^:private steps "In how many steps the soft edges fade." 16)

(defonce ^:private kept (atom nil))   ; {:from [size art tile-size] :blocks object-array of {:goods :things :edges :step}}

(defn- edge-bits
  "The color of a soft edge at `step` of `steps`."
  ^double [step]
  (let [^Color c shadows/box-color]
    (Color/toFloatBits (.-r c) (.-g c) (.-b c) (float (* (.-a c) (/ (double step) (double steps)))))))

(defn- quads
  "The corners of `pictures`, [region [x y w h]] each, by their texture: [[texture floats] ...]."
  [pictures bits]
  (vec (for [[texture some-of] (group-by (fn [[^TextureRegion r _]] (.getTexture r)) pictures)
             :let [out (float-array (* 20 (count some-of)))]]
         (do (dorun (map-indexed (fn [i [region rect]] (sprites/write-quad! out (* 20 (long i)) region rect bits)) some-of))
             [texture out]))))

(defn- edges-of
  "The corners of the soft edges round `boxes`."
  ^floats [boxes ^Texture corner tile-size]
  (let [boxes  (vec boxes)
        out    (float-array (* 20 9 (count boxes)))
        bits   (float (edge-bits steps))
        patch  (double-array contact/patch-numbers)
        region (TextureRegion. corner)]
    (dotimes [b (count boxes)]
      (contact/put-patches! patch (nth boxes b) tile-size)
      (dotimes [i 9]
        (let [k (* 8 i)
              n (fn ^double [^long j] (aget patch (+ k j)))]
          ;; as SpriteBatch has it: v0 is that of the lower side
          (.setRegion region (float (n 4)) (float (n 7)) (float (n 6)) (float (n 5)))
          (sprites/write-quad! out (* 20 (+ i (* 9 b))) region [(n 0) (n 1) (n 2) (n 3)] bits))))
    out))

(defn- worked-out [goods tile-size height]
  (let [seen (for [e (sort-by :id (vals goods))
                   :let [gr     (defs/graphic (:graphic e))
                         which  {:count (:count e 1)}
                         region (when gr (sprites/graphic-region gr which))]
                   :when region]
               {:region region
                :rect   (graphic/draw-rect gr (interp/draw-pos e tile-size height) tile-size)
                :part   (sprites/drawn (:graphic e) which)})]
    {:goods  goods
     :things (quads (map (juxt :region :rect) seen) Color/WHITE_FLOAT_BITS)
     :edges  (edges-of (map #(contact/stack-box (:rect %) (:part %) tile-size) seen) (sprites/corner) tile-size)
     :step   (long-array [steps])}))      ; what they are written in now

(defn- blocks-in-view
  "What is kept for the blocks of `index` in view that have goods in them."
  [index bounds tile-size]
  (let [from [(:size index) (sprites/made) (defs/content) tile-size]
        ^objects all (:blocks (if (= from (:from @kept))
                                @kept
                                (reset! kept {:from from :blocks (object-array (count (:blocks index)))})))]
    (keep (fn [n]
            (let [goods (:goods (nth (:blocks index) n))
                  was   (aget all n)]
              (cond
                (nil? goods)                    (aset all n nil)
                (identical? goods (:goods was)) was
                :else                           (aset all n (worked-out goods tile-size (second (:size index)))))))
          (blocks/numbers index bounds))))

(defn- fade!
  "Have the soft edges of `block` at `step`."
  [{:keys [^floats edges ^longs step]} to]
  (when-not (= (aget step 0) (long to))
    (let [bits (float (edge-bits to))]
      (loop [i 2] (when (< i (alength edges)) (aset edges i bits) (recur (+ i 5)))))
    (aset step 0 (long to))))

(defn draw
  "All that lies flat in the cells `bounds`: first the soft edges, as strong as `strength` (0 to
   1), then the things. The goods can be left out, where a picture has them (sim.render.far)."
  [world ^SpriteBatch batch tile-size bounds strength goods?]
  (when (sprites/made)
    (let [height (:height (:grid world))
          index  (blocks/of world)
          dead   (let [found (ArrayList.)] (blocks/each-on index :dead (mapv + bounds [-1 -1 1 1]) #(.add found %)) (vec found))
          step   (Math/round (* (double steps) (double strength)))
          ^Texture corner (sprites/corner)
          shown  (when goods? (vec (blocks-in-view index bounds tile-size)))]
      (when (pos? step)
        (doseq [block shown]
          (let [^floats edges (:edges block)]
            (fade! block step)
            (.draw batch corner edges (int 0) (alength edges))))
        (shadows/draw-boxes! batch (map #(contact/person-box (body/lying-rect (interp/draw-pos % tile-size height) tile-size) true tile-size) dead)
                             strength tile-size))
      (doseq [block shown [^Texture texture ^floats corners] (:things block)]
        (.draw batch texture corners (int 0) (alength corners)))
      (doseq [e dead] (items/draw-one batch e tile-size height)))))
