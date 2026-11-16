;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.compact-bar-test
  "The bar over the canvas of a tablet in a narrow window: its buttons
  open the panels of the workspace and show the one open, and Escape
  closes it unless a field takes the key."
  (:require
   [app.main.data.workspace.compact :as dwc]
   [app.main.store :as st]
   [app.main.ui.workspace.compact-bar :as cb]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [okulary.core :as l]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(t/deftest a-button-shows-and-toggles-its-panel
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (let [emitted (atom [])
            button  #(.querySelector document (str "[data-panel=" % "]"))]
        (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
          (thd/render! root (mf/html
                             [:*
                              [:> @#'cb/panel-button* {:side :left :open :left
                                                       :icon "layers" :label "Layers"}]
                              [:> @#'cb/panel-button* {:side :right :open :left
                                                       :icon "settings" :label "Design"}]]))
          (t/is (= "true" (.getAttribute (button "left") "aria-pressed")) "the open one is pressed")
          (t/is (= "false" (.getAttribute (button "right") "aria-pressed")))
          (thd/click! window (button "right"))
          (t/is (= [::dwc/toggle-panel] (map ptk/type @emitted)))
          (t/is (= :right (dwc/get-panel (ptk/update (first @emitted) {:workspace-local {:compact-panel :left}})))
                "the other panel opens"))))))

(defn- key-event
  "A keydown of `key` on `target`, noting whether it was stopped."
  [key target stopped]
  #js {:key key
       :target target
       :preventDefault (fn [] (swap! stopped conj :default))
       :stopPropagation (fn [] (swap! stopped conj :propagation))})

(t/deftest escape-closes-the-panel-open
  (let [emitted (atom [])
        stopped (atom #{})]
    (with-redefs [st/state (l/atom {:workspace-local {:compact-panel :right}})
                  st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
      (#'cb/on-escape (key-event "Escape" #js {:tagName "DIV"} stopped))
      (t/is (= [::dwc/close-panel] (map ptk/type @emitted)))
      (t/is (= #{:default :propagation} @stopped)
            "before the shortcuts of the workspace clear the selection")

      (reset! emitted [])
      (#'cb/on-escape (key-event "Escape" #js {:tagName "INPUT"} (atom #{})))
      (t/is (empty? @emitted) "a field takes it first")

      (#'cb/on-escape (key-event "a" #js {:tagName "DIV"} (atom #{})))
      (t/is (empty? @emitted) "another key"))

    (with-redefs [st/state (l/atom {:workspace-local {}})
                  st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
      (#'cb/on-escape (key-event "Escape" #js {:tagName "DIV"} (atom #{})))
      (t/is (empty? @emitted) "no panel open: the shortcuts get it"))))
