;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.timeline.keying-options
  "How an edit keys the properties it changes that are animated already
  (see `dwa/keying`), in a popover over the arrow beside REC in the
  toolbar of the timeline: always, as After Effects, or only while
  recording, as Blender."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.main.data.workspace.animation :as dwa]
   [app.main.store :as st]
   [app.main.ui.ds.controls.radio-buttons :refer [radio-buttons*]]
   [app.main.ui.ds.foundations.assets.icon :as i]
   [app.main.ui.ds.foundations.typography :as t]
   [app.main.ui.ds.foundations.typography.text :refer [text*]]
   [app.main.ui.hooks :as hooks]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private ref:keying
  (l/derived dwa/keying st/state))

(defn keying-hint
  "What the keying `mode` does, as the options say it."
  [mode]
  (if (= :rec-only mode)
    (tr "workspace.animation.keying-rec-only-hint")
    (tr "workspace.animation.keying-always-hint")))

(mf/defc keying-options*
  "The keying options, above `anchor` (the client rect of the button that
  opened them), over the sidebars (in a portal); `on-close` closes them."
  {::mf/private true}
  [{:keys [anchor on-close]}]
  (let [mode        (mf/deref ref:keying)
        container   (hooks/use-portal-container :popup)
        popover-ref (mf/use-ref nil)

        ;; the focus back on the popover, so that Escape closes it still
        on-mode
        (mf/use-fn
         (fn [value]
           (st/emit! (dwa/set-keying (keyword value)))
           (some-> (mf/ref-val popover-ref) (dom/focus!))))

        ;; the keys of the timeline wait meanwhile
        on-key-down
        (mf/use-fn
         (mf/deps on-close)
         (fn [event]
           (dom/stop-propagation event)
           (when (kbd/esc? event)
             (on-close))))]

    ;; focused, so Escape closes it at once; closed, the focus goes back
    ;; to what opened it
    (mf/with-effect []
      (let [opener (dom/get-active)]
        (some-> (mf/ref-val popover-ref) (dom/focus!))
        #(some-> opener (dom/focus!))))

    (mf/portal
     (mf/html
      [:*
       [:div {:class (stl/css :backdrop) :on-pointer-down on-close}]
       [:div {:class (stl/css :popover)
              :ref popover-ref
              :role "dialog"
              :aria-label (tr "workspace.animation.keying-options")
              :tab-index -1
              :style #js {"top" (dm/str (:top anchor) "px")
                          "left" (dm/str (+ (:left anchor) (/ (:width anchor) 2)) "px")}
              :on-key-down on-key-down}
        [:> text* {:as "span" :typography t/headline-small :class (stl/css :title)}
         (tr "workspace.animation.keying-options")]

        [:div {:class (stl/css :row)}
         [:> text* {:as "span" :typography t/body-small :class (stl/css :label)}
          (tr "workspace.animation.keying-label")]
         [:> radio-buttons* {:name "keying"
                             :selected (name mode)
                             :extended true
                             :options [{:id "keying-always"
                                        :value "always"
                                        :label (tr "workspace.animation.keying-always")}
                                       {:id "keying-rec-only"
                                        :value "rec-only"
                                        :label (tr "workspace.animation.keying-rec-only")}]
                             :on-change on-mode}]
         [:> text* {:as "p" :typography t/body-small :class (stl/css :hint)}
          (keying-hint mode)]]]])
     container)))

(mf/defc keying-button*
  "The arrow beside REC that opens the keying options (see
  `keying-options*`)."
  []
  (let [anchor* (mf/use-state nil)
        anchor  (deref anchor*)

        on-open
        (mf/use-fn
         (fn [event]
           (let [rect (dom/get-bounding-rect (dom/get-current-target event))]
             (reset! anchor* {:top (:top rect) :left (:left rect) :width (:width rect)}))))

        on-close
        (mf/use-fn #(reset! anchor* nil))]
    [:*
     [:button {:type "button"
               :class (stl/css-case :keying-btn true :active (some? anchor))
               :title (tr "workspace.animation.keying-options")
               :aria-haspopup "dialog"
               :aria-expanded (some? anchor)
               :on-click on-open}
      [:> i/icon* {:icon-id i/arrow-down :size "s"}]]
     (when (some? anchor)
       [:> keying-options* {:anchor anchor :on-close on-close}])]))
