;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.compact-bar
  "On a tablet in a narrow window (see `touch/compact-workspace?`), the
  bar over the canvas: the headers of both sidebars (the menu and the
  file on the left; the people, the zoom, comments, history, play and
  share on the right). The sidebars float over the canvas as panels,
  one at a time, opened by the buttons of the touch bar (see
  `app.main.data.workspace.compact`); Escape closes the one open."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.main.data.workspace.compact :as dwc]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.workspace.left-header :refer [left-header*]]
   [app.main.ui.workspace.right-header :refer [right-header*]]
   [app.util.globals :as g]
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
             (seq (dwc/get-panels @st/state))
             (not (typing? (.-target event))))
    (.preventDefault event)
    (.stopPropagation event)
    (st/emit! dwc/close-panels)))

(mf/defc compact-bar*
  "The bar."
  [{:keys [file layout page-id]}]
  (let [project (mf/deref refs/project)]
    (mf/with-effect []
      (.addEventListener g/global "keydown" on-escape true)
      #(.removeEventListener g/global "keydown" on-escape true))

    [:div {:class (stl/css :compact-bar)}
     ;; the menu opens under its button, at the end of the header (see
     ;; `main_menu.scss`), as it does in the sidebar
     [:div {:class (stl/css :bar-left)}
      [:> left-header* {:file file
                        :fit-names true
                        :layout layout
                        :project project
                        :class (stl/css :bar-header)}]]
     [:div {:class (stl/css :bar-right)}
      [:> right-header* {:file-id (:id file)
                         :fit true
                         :class (stl/css :bar-header)
                         :layout layout
                         :page-id page-id}]]]))
