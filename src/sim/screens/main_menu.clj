(ns sim.screens.main-menu
  "The :main-menu screen: the colony one left last, a new one, whose terms one chooses first, any other that is
   saved, how the interface looks, the mods, or the way out."
  (:require
   [sim.app          :as app]
   [sim.keeping      :as keeping]
   [sim.plug         :as plug]
   [sim.screens      :as screens]
   [sim.ui-state     :as ui]
   [sim.mods         :as mods]
   [sim.ui.menu-pane :as menu-pane]
   [sim.ui.mods-pane :as mods-pane]
   [sim.ui.saves-pane :as saves-pane]
   [sim.ui.terms-pane :as terms-pane]))

(set! *warn-on-reflection* true)

(plug/add! :pane
  {:id :main-menu :order 100 :on #{:main-menu}
   :pane (fn [{:keys [room]}]
           (let [save     (keeping/to-continue)
                 writing? (keeping/writing?)]
             (menu-pane/menu :main-menu room :night "sim"
                             (cond->> [{:label "New colony" :do #(terms-pane/open!)}
                                       (saves-pane/option)
                                       {:label "Interface"  :do #(ui/open-menu-page! :interface)}
                                       (mods-pane/option)
                                       {:label "Quit"       :do #(app/quit-game!)}]
                               (or save writing?)
                               (cons {:label "Continue" :on? true :do #(app/open-save! nil)
                                      :tip  (or (saves-pane/warning save)
                                                (when (some :undrawn? (keeping/all-saves))
                                                  "Not the last one, perhaps: what could not be drawn is left out. It is under Load."))
                                      :note (if writing? "Your colony is being saved" (saves-pane/in-short save))})))))
   :also (fn [_] [(keeping/to-continue) (keeping/writing?) (count (keeping/all-saves)) (mods/disagreements)])})

(defmethod screens/draw-screen :main-menu [_ ctx]
  (screens/draw-panes! ctx :main-menu 0))

(defn make-processor [] (screens/make-processor #(ui/open-menu-page! nil)))
