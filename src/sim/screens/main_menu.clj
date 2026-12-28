(ns sim.screens.main-menu
  "The :main-menu screen: a new colony, whose terms one chooses first, how the interface looks, or the way out."
  (:require
   [sim.app          :as app]
   [sim.plug         :as plug]
   [sim.screens      :as screens]
   [sim.ui-state     :as ui]
   [sim.ui.menu-pane :as menu-pane]
   [sim.ui.terms-pane :as terms-pane]))

(set! *warn-on-reflection* true)

(plug/add! :pane
  {:id :main-menu :order 100 :on #{:main-menu}
   :pane (fn [{:keys [room]}]
           (menu-pane/menu :main-menu room :night "sim"
                           [{:label "New colony" :do #(terms-pane/open!)}
                            {:label "Interface"  :do #(ui/open-menu-page! :interface)}
                            {:label "Quit"       :do #(app/quit-game!)}]))})

(defmethod screens/draw-screen :main-menu [_ ctx]
  (screens/draw-panes! ctx :main-menu 0))

(defn make-processor [] (screens/make-processor #(ui/open-menu-page! nil)))
