(ns sim.screens.pause-menu
  "The :pause-menu screen: the stopped game under a veil, and a menu over it."
  (:require
   [sim.app          :as app]
   [sim.clock        :as clock]
   [sim.plug         :as plug]
   [sim.screens      :as screens]
   [sim.ui-state     :as ui]
   [sim.ui.menu-pane :as menu-pane]
   [sim.ui.terms-pane :as terms-pane]))

(set! *warn-on-reflection* true)

(plug/add! :pane
  {:id :pause-menu :order 100 :on #{:pause-menu}
   :pane (fn [{:keys [room ui world]}]
           (when-not (:menu-page ui)
             (menu-pane/menu :pause-menu room :veil "Menu"
                             [{:label "Go on"             :do #(app/resume-from-pause-menu!)}
                              {:label "Storyteller and rules" :do #(terms-pane/open! world)}
                              {:label "Interface"         :do #(ui/open-menu-page! :interface)}
                              {:label "Quit to main menu" :do #(app/quit-to-menu!)}
                              {:label "Quit"              :do #(app/quit-game!)}])))})

(defmethod screens/draw-screen :pause-menu [_ ctx]
  (screens/draw-screen :play (assoc ctx :still? true))
  (screens/draw-panes! ctx :pause-menu (clock/world-ms (:world ctx))))

(defn- back! []
  (if (ui/menu-page) (ui/open-menu-page! nil) (app/resume-from-pause-menu!)))

(defn make-processor [] (screens/make-processor back!))
