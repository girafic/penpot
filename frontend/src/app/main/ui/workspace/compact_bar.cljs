;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.compact-bar
  "On a tablet in a narrow window (see `touch/compact-workspace?`), the
  bar over the canvas whose buttons open the panels of the workspace
  over it, one at a time (see `app.main.data.workspace.compact`).
  Escape closes the one open."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.main.data.workspace.compact :as dwc]
   [app.main.store :as st]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.util.globals :as g]
   [app.util.i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [rumext.v2 :as mf]))

(defn- typing?
  "Whether `target` takes the keys typed: Escape there leaves it first."
  [^js target]
  (let [tag (some-> target .-tagName .toLowerCase)]
    (or (= "input" tag)
        (= "textarea" tag)
        (true? (some-> target .-isContentEditable)))))

(defn- on-escape
  "Escape, not typed into a field, closes the panel open, before the
  shortcuts of the workspace get it (they would clear the selection)."
  [^js event]
  (when (and (kbd/esc? event)
             (some? (dwc/get-panel @st/state))
             (not (typing? (.-target event))))
    (.preventDefault event)
    (.stopPropagation event)
    (st/emit! dwc/close-panel)))

(mf/defc panel-button*
  {::mf/private true}
  [{:keys [side open icon label]}]
  (let [on-click (mf/use-fn
                  (mf/deps side)
                  #(st/emit! (dwc/toggle-panel side)))
        pressed? (= side open)]
    [:button {:class (stl/css-case :panel-button true
                                   :pressed pressed?)
              :aria-pressed pressed?
              :data-panel (name side)
              :on-click on-click}
     [:> icon* {:icon-id icon :size "m"}]
     [:span {:class (stl/css :panel-label)} label]]))

(mf/defc compact-bar*
  "The bar; `open` is the panel open (see `dwc/get-panel`)."
  [{:keys [open]}]
  (mf/with-effect []
    (.addEventListener g/global "keydown" on-escape true)
    #(.removeEventListener g/global "keydown" on-escape true))

  [:div {:class (stl/css :compact-bar)
         :role "toolbar"
         :aria-label (tr "workspace.touch.panels")}
   [:> panel-button* {:side :left
                      :open open
                      :icon i/layers
                      :label (tr "workspace.sidebar.layers")}]
   [:> panel-button* {:side :right
                      :open open
                      :icon i/settings
                      :label (tr "workspace.options.design")}]])
