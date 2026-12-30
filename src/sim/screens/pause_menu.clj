(ns sim.screens.pause-menu
  "The :pause-menu screen: the stopped game under a veil, and a menu over it."
  (:require
   [sim.app          :as app]
   [sim.clock        :as clock]
   [sim.keeping      :as keeping]
   [sim.mods         :as mods]
   [sim.plug         :as plug]
   [sim.screens      :as screens]
   [sim.ui-state     :as ui]
   [sim.ui.menu-pane :as menu-pane]
   [sim.ui.mods-pane  :as mods-pane]
   [sim.ui.saves-pane :as saves-pane]
   [sim.ui.terms-pane :as terms-pane]
   [sim.world        :as world]))

(set! *warn-on-reflection* true)

(defn- save-option
  "The button that saves the game, and says whether that is done."
  []
  (merge {:label "Save" :do #(keeping/by-hand! @world/world)}
         (cond
           (keeping/crashed?)       {:cannot? true :tip "The game has stopped, and would stop again at once."}
           (not (keeping/playing?)) {:cannot? true :tip "This colony was not begun from the title screen."}
           :else (case (keeping/by-hand @world/world)
                   :saving {:label "Saving" :cannot? true}
                   :saved  {:label "Saved" :cannot? true :tip "Nothing has happened since."}
                   nil))))

(plug/add! :pane
  {:id :pause-menu :order 100 :on #{:pause-menu}
   :pane (fn [{:keys [room ui world]}]
           (when-not (:menu-page ui)
             (menu-pane/menu :pause-menu room :veil "Menu"
                             [{:label "Go on"             :do #(app/resume-from-pause-menu!)}
                              (save-option)
                              (saves-pane/option)
                              {:label "Storyteller and rules" :do #(terms-pane/open! world)}
                              {:label "Interface"         :do #(ui/open-menu-page! :interface)}
                              (mods-pane/option)
                              {:label "Quit to main menu" :do #(app/quit-to-menu!)}
                              {:label "Quit"              :do #(app/quit-game!)}])))
   :also (fn [_] [(select-keys (save-option) [:label :tip]) (count (keeping/all-saves)) (mods/disagreements)])})

(defmethod screens/draw-screen :pause-menu [_ ctx]
  (screens/draw-screen :play (assoc ctx :still? true))
  (screens/draw-panes! ctx :pause-menu (clock/world-ms (:world ctx))))

(defn- back! []
  (if (ui/menu-page) (ui/open-menu-page! nil) (app/resume-from-pause-menu!)))

(defn make-processor [] (screens/make-processor back!))
