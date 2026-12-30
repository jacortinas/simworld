(ns sim.screens
  "What each screen draws and how it listens to the player.

   draw-screen is a multimethod keyed on the :screen of sim.app; every screen has a file of its
   own that adds its method. sim.render.gdx calls it in every frame with
     {:batch :pixel :world-cam :ui-cam :tile-size
      :world  the world, a value
      :app    the value of sim.app/app}

   The interface of a screen is the panes that are plugged in for it (sim.ui.scene). A screen
   that has nothing else draws them with `draw-panes!` and listens with `make-processor`; what
   listens is built once there is a window and kept in sim.app/processors."
  (:require
   [sim.reload   :as reload]
   [sim.ui.scene :as scene]
   [sim.ui.size  :as size])
  (:import
   (com.badlogic.gdx Gdx Input$Buttons Input$Keys InputAdapter)
   (com.badlogic.gdx.graphics Color GL20 OrthographicCamera)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils GLFrameBuffer)))

(set! *warn-on-reflection* true)

(defmulti draw-screen
  "Draw the screen, with the ctx of the namespace docstring."
  (fn [screen _ctx] screen))

(defn draw-panes!
  "Draw the panes of `screen`. `now-ms` is the time that moves pictures."
  [{:keys [^SpriteBatch batch ^OrthographicCamera ui-cam world tile-size]} screen now-ms]
  (.setProjectionMatrix batch (.combined ui-cam))
  (.begin batch)
  (scene/draw! batch screen world tile-size now-ms (System/currentTimeMillis))
  (.end batch))

(defn after-a-fault!
  "Something threw in the middle of a picture: let whoever draws next find everything as at the start of a frame. What
   draws into a buffer or with a batch of its own ends that itself, whatever happens."
  [{:keys [^SpriteBatch batch]}]
  (GLFrameBuffer/unbind)
  (let [g Gdx/graphics gl Gdx/gl]
    (.glViewport gl 0 0 (.getBackBufferWidth g) (.getBackBufferHeight g))
    (.glDisable gl GL20/GL_SCISSOR_TEST)
    (.glActiveTexture gl GL20/GL_TEXTURE0)
    (when (.isDrawing batch)
      (try (.end batch) (catch Throwable _)))                     ; what it still had to draw may be the fault
    (.setShader batch nil)
    (.enableBlending batch)
    (.setBlendFunction batch GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA)
    (.setColor batch Color/WHITE)
    (.glClear gl GL20/GL_COLOR_BUFFER_BIT)))

(defn make-processor
  "Gives the panes of a screen the mouse. (on-escape) is what the Esc key does; F8 loads the mods again."
  [on-escape]
  (proxy [InputAdapter] []
    (keyDown [keycode]
      (condp = (int keycode)
        Input$Keys/ESCAPE (do (if @size/trial (size/back!) (on-escape)) true)
        Input$Keys/F8     (do (reload/now!) true)
        false))
    (touchDown [x y _pointer button]
      (condp = (int button)
        Input$Buttons/LEFT  (scene/click! (size/at-px x y) :left)
        Input$Buttons/RIGHT (scene/click! (size/at-px x y) :right)
        nil)
      true)
    (touchDragged [x y _pointer] (scene/drag! (size/at-px x y)) true)
    (touchUp [_x _y _pointer _button] (scene/release!) true)
    (scrolled [_amount-x amount-y] (scene/wheel! (size/mouse) amount-y) true)))
