;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.main.data.common :as dcm]
   [app.main.data.helpers :as dsh]
   [app.main.data.persistence :as dps]
   [app.main.data.plugins :as dpl]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.compact :as dwc]
   [app.main.features :as features]
   [app.main.fonts :as fonts]
   [app.main.refs :as refs]
   [app.main.router :as-alias rt]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.product.loader :refer [loader*]]
   [app.main.ui.hooks :as hooks]
   [app.main.ui.hooks.resize :refer [use-resize-hook use-resize-observer]]
   [app.main.ui.modal :refer [modal-container*]]
   [app.main.ui.workspace.canvas-window :as cw]
   [app.main.ui.workspace.colorpicker]
   [app.main.ui.workspace.compact-bar :refer [compact-bar*]]
   [app.main.ui.workspace.components-debugger :refer [components-debugger*]]
   [app.main.ui.workspace.context-menu :refer [context-menu*]]
   [app.main.ui.workspace.coordinates :as coordinates]
   [app.main.ui.workspace.file-restored-modal]
   [app.main.ui.workspace.libraries]
   [app.main.ui.workspace.nudge]
   [app.main.ui.workspace.palette :refer [palette*]]
   [app.main.ui.workspace.phone :refer [phone-follow*]]
   [app.main.ui.workspace.plugins]
   [app.main.ui.workspace.prototype-preview :refer [prototype-preview*]]
   [app.main.ui.workspace.sidebar :refer [sidebar*]]
   [app.main.ui.workspace.sidebar.history :refer [history-toolbox*]]
   [app.main.ui.workspace.timeline :refer [timeline*]]
   [app.main.ui.workspace.tokens.export]
   [app.main.ui.workspace.tokens.export.modal]
   [app.main.ui.workspace.tokens.import]
   [app.main.ui.workspace.tokens.import.modal]
   [app.main.ui.workspace.tokens.management.forms.modals]
   [app.main.ui.workspace.tokens.management.forms.rename-node-modal]
   [app.main.ui.workspace.tokens.remapping-modal]
   [app.main.ui.workspace.tokens.settings]
   [app.main.ui.workspace.tokens.themes.create-modal]
   [app.main.ui.workspace.touch-bar :refer [touch-bar*]]
   [app.main.ui.workspace.viewport :refer [viewport*]]
   [app.main.ui.workspace.webgl-unavailable-modal]
   [app.util.debug :as dbg]
   [app.util.dom :as dom]
   [app.util.i18n :as i18n :refer [tr]]
   [app.util.touch :as touch]
   [goog.events :as events]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private ref:canvas-window
  (l/derived dwa/canvas-window refs/workspace-animation))

(def ^:private ref:canvas-window-hidden
  (l/derived dwa/canvas-window-hidden? refs/workspace-animation))

(def ^:private ref:compact-panels
  (l/derived dwc/get-panels st/state))

(defn- use-compact?
  "Whether the workspace floats its panels over the canvas (see
  `touch/compact-workspace?`), as the window turns or resizes: a render
  only when it changes, and none at all on a desktop."
  []
  (let [primary-coarse? (mf/with-memo [] (touch/primary-coarse?))
        phone?          (mf/with-memo [] (touch/phone?))]
    (hooks/use-window-rule #(touch/compact-workspace? % primary-coarse? phone?)
                           (and primary-coarse? (not phone?)))))

(defn- use-panels-on-demand
  "On a tablet in a narrow window (`compact`): the panel that shows what
  was asked for opens, the layers, assets or tokens on the left as the
  user switches to them (also by a shortcut), the comments and the
  history on the right; and none is left open once the panels dock
  again."
  [compact layout drawing-tool]
  (let [left-section (cond
                       (contains? layout :layers) :layers
                       (contains? layout :assets) :assets
                       (contains? layout :tokens) :tokens)
        comments?    (= drawing-tool :comments)
        history?     (contains? layout :document-history)
        first-left   (mf/use-ref true)]

    (mf/with-effect [left-section]
      (if (mf/ref-val first-left)
        (mf/set-ref-val! first-left false)
        (when compact
          (st/emit! (dwc/open-panel :left)))))

    (mf/with-effect [comments? history?]
      (when (and compact (or comments? history?))
        (st/emit! (dwc/open-panel :right))))

    (mf/with-effect [compact]
      (when-not compact
        (st/emit! dwc/close-panels)))))

(defn- use-timeline-visible?
  "Whether the animation timeline is docked under the workspace."
  [layout]
  (let [animation? (features/use-feature "animation/v1")]
    (and animation?
         (contains? layout :animation-timeline)
         (not (contains? layout :hide-ui)))))


(defn- use-panel-height
  "The height of a panel floating over the canvas of a tablet, which a
  finger drags by its bottom edge (see `panel-resizer*`), kept for the
  file under `key`: all of the `room` at first, never more (the window
  lower, turned, it shrinks with it)."
  [key room]
  (let [{:keys [size set-size] :as resize}
        (use-resize-hook key room dwc/panel-min-height room :y false nil)]
    (mf/with-effect [size room set-size]
      (when (> size room)
        (set-size room)))
    resize))

(mf/defc workspace-content*
  {::mf/private true}
  [{:keys [file layout page wglobal compact scroll-store]}]
  (let [palete-size (mf/use-state nil)
        selected    (mf/deref refs/selected-shapes)
        page-id     (get page :id)

        vport       (mf/deref refs/workspace-vport)
        {:keys [options-mode]} wglobal


        ;; FIXME: pass this down to viewport and reuse it from here
        ;; instead of making an other deref on viewport for the same
        ;; data
        drawing
        (mf/deref refs/workspace-drawing)

        colorpalette?  (:colorpalette layout)
        textpalette?   (:textpalette layout)
        hide-ui?       (:hide-ui layout)
        timeline?      (use-timeline-visible? layout)
        in-window?     (mf/deref refs/canvas-in-window)
        ;; the canvas in a small window over the maximized timeline, with
        ;; neither its toolbar nor its rulers
        pip?           (and timeline? in-window?)
        ;; where its window is: where the user left it, or as they drag it
        stored-frame   (mf/deref ref:canvas-window)
        ;; hidden, it stays where it is, out of sight
        hidden?        (mf/deref ref:canvas-window-hidden)
        drag-frame*    (mf/use-state nil)
        [vw vh]        (hooks/use-window-size)
        frame          (when pip?
                         (cw/clamp-frame (or (deref drag-frame*) stored-frame (cw/start-frame vw vh))
                                         vw vh))

        on-frame-change
        (mf/use-fn #(reset! drag-frame* %))

        on-frame-commit
        (mf/use-fn
         (mf/deps vw vh)
         (fn [frame resized?]
           (reset! drag-frame* nil)
           (st/emit! (dwa/set-canvas-window (cw/clamp-frame frame vw vh) (when resized? :now)))))

        on-resize
        (mf/use-fn
         (mf/deps vport)
         (fn [resize-type size]
           (when (and vport (not= size vport))
             (st/emit! (dw/update-viewport-size resize-type size)
                       (dw/sync-wasm-workspace-viewport)))))

        on-resize-palette
        (mf/use-fn
         (fn [size]
           (reset! palete-size size)))

        node-ref (use-resize-observer on-resize)

        panels   (mf/deref ref:compact-panels)

        ;; the widths of the panels floating over the canvas of a tablet
        ;; (`compact`): a finger drags their inner edge (see
        ;; `panel-resizer*`), each kept for the file
        left-panel
        (-> (use-resize-hook :compact-left-panel (get-in dwc/panel-widths [:left :default])
                             (get-in dwc/panel-widths [:left :min]) dwc/panel-max-width :x false nil)
            (update :size (partial dwc/panel-size :left)))

        right-panel
        (-> (use-resize-hook :compact-right-panel (get-in dwc/panel-widths [:right :default])
                             (get-in dwc/panel-widths [:right :min]) dwc/panel-max-width :x true nil)
            (update :size (partial dwc/panel-size :right)))

        ;; and their heights: a finger drags their bottom edge
        panel-room   (dwc/panel-room vh (contains? layout :rulers))
        left-height  (use-panel-height :compact-left-panel-height panel-room)
        right-height (use-panel-height :compact-right-panel-height panel-room)]

    (use-panels-on-demand compact layout (get drawing :tool))

    ;; the window gone while dragged, it shows next where it was left
    (mf/with-effect [pip? hidden?]
      (when (or (not pip?) hidden?)
        (reset! drag-frame* nil)))

    [:*
     (when (and ^boolean compact (not ^boolean hide-ui?))
       [:> compact-bar* {:file file
                         :layout layout
                         :page-id page-id}])

     (when (not ^boolean hide-ui?)
       [:> palette* {:layout layout
                     :compact compact
                     :on-change-size on-resize-palette}])

     [:section
      {:key (dm/str "workspace-" page-id)
       :class (stl/css-case :workspace-content true :pip pip? :pip-hidden (and pip? hidden?))
       :style (if-let [{:keys [x y w h]} (some-> frame cw/canvas-box)]
                #js {"left" (dm/str x "px")
                     "top" (dm/str y "px")
                     "width" (dm/str w "px")
                     "height" (dm/str h "px")}
                ;; the touch bar keeps clear of the panels open
                (when compact
                  (dwc/panel-style (:size left-panel) (:size right-panel) panels)))
       :ref node-ref}

      [:section {:class (stl/css :workspace-viewport)}
       (when (dbg/enabled? :coordinates)
         [:> coordinates/coordinates* {:is-colorpalette colorpalette?}])

       (when (dbg/enabled? :history-overlay)
         [:div {:class (stl/css :history-debug-overlay)}
          [:button {:on-click #(st/emit! dw/reinitialize-undo)} "CLEAR"]
          [:> history-toolbox*]])

       [:> viewport*
        {:file file
         :page page
         :wglobal wglobal
         :selected selected
         :layout (cond-> layout pip? (conj :hide-ui))
         :palete-size
         (when (and (or colorpalette? textpalette?) (not hide-ui?))
           @palete-size)}]

       ;; the keys a finger has no keyboard for, above the palette; over
       ;; the maximized timeline outside the window of the canvas, which
       ;; would cut it (see below)
       (when-not ^boolean pip?
         [:> touch-bar* {:panels (when compact panels)
                         :compact compact
                         :palette-size (when (and (or colorpalette? textpalette?) (not hide-ui?))
                                         @palete-size)}])]]

     (when ^boolean timeline?
       [:> timeline*])

     ;; the window around the canvas over the maximized timeline, with
     ;; what moves, resizes and hides it; none while it is hidden
     (when (and (some? frame) (not hidden?))
       [:> cw/canvas-window* {:frame frame
                              :on-change on-frame-change
                              :on-commit on-frame-commit}])

     ;; the touch bar over the maximized timeline and the window of the
     ;; canvas, in front of them all, as wide as the window
     (when ^boolean pip?
       [:> touch-bar* {:compact compact
                       :over-all true}])

     (when-not hide-ui?
       [:> sidebar* {:layout layout
                     ;; FIXME
                     :file-id (get file :id)
                     :page-id page-id
                     :file file
                     :scroll-store scroll-store
                     :selected selected
                     :section options-mode
                     :drawing-tool (get drawing :tool)
                     :compact compact
                     :panels panels
                     :left-panel left-panel
                     :right-panel right-panel
                     :left-height left-height
                     :right-height right-height}])

     ;; the prototype in a window over it all (Shift + Space)
     [:> prototype-preview* {:file-id (get file :id)}]

     ;; the board selected, for a view mode on a phone
     [:> phone-follow* {:page page :selected selected}]]))

(mf/defc workspace-loader*
  {::mf/private true}
  []
  [:> loader*  {:title (tr "labels.loading")
                :class (stl/css :workspace-loader)
                :overlay true
                :file-loading true}])

(defn- make-team-ref
  [team-id]
  (l/derived (fn [state]
               (let [teams (get state :teams)]
                 (get teams team-id)))
             st/state))

(defn- make-file-ref
  [file-id]
  (l/derived (fn [state]
               ;; NOTE: for ensure ordering of execution, we need to
               ;; wait the file initialization completly success until
               ;; mark this file availablea and unlock the rendering
               ;; of the following components
               (when (= (get state :current-file-id) file-id)
                 (let [files (get state :files)
                       file  (get files file-id)]
                   (-> file
                       (dissoc :data)
                       (assoc ::has-data (contains? file :data))))))
             st/state
             =))

(defn- make-page-ref
  [file-id page-id]
  (l/derived (fn [state]
               (let [current-page-id (get state :current-page-id)]
                 ;; NOTE: for ensure ordering of execution, we need to
                 ;; wait the page initialization completly success until
                 ;; mark this file availablea and unlock the rendering
                 ;; of the following components
                 (when (= current-page-id page-id)
                   (dsh/lookup-page state file-id page-id))))
             st/state))

(mf/defc workspace-inner*
  {::mf/private true}
  [{:keys [page-id file-id file layout wglobal compact]}]
  (let [page-ref      (mf/with-memo [file-id page-id]
                        (make-page-ref file-id page-id))
        page          (mf/deref page-ref)

        ;; NOTE: lives here because the sidebar unmounts on every page
        ;; switch (the loader replaces `workspace-content*` until the
        ;; new page is ready), so the scroll positions must outlive it
        scroll-store* (mf/use-var {})]

    (mf/with-effect []
      (let [focus-out #(st/emit! (dw/workspace-focus-lost))
            key       (events/listen js/window "blur" focus-out)]
        (partial events/unlistenByKey key)))

    (mf/with-effect [file-id page-id]
      (st/emit! (dw/initialize-page file-id page-id))
      (fn []
        (st/emit! (dw/finalize-page file-id page-id))))

    ;; Edits outside motion mode carry the animation of what they change
    ;; along (in motion mode, the timeline dock records them).
    (mf/with-effect []
      (st/emit! (dwa/start-design-edits))
      #(st/emit! (dwa/stop-design-edits)))

    (if (some? page)
      [:> workspace-content* {:file file
                              :page page
                              :wglobal wglobal
                              :layout layout
                              :compact compact
                              :scroll-store scroll-store*}]
      [:> workspace-loader*])))

(mf/defc workspace*
  {::mf/wrap [mf/memo]}
  [{:keys [team-id project-id file-id page-id layout-name]}]

  (let [layout           (mf/deref refs/workspace-layout)
        wglobal          (mf/deref refs/workspace-global)
        timeline?        (use-timeline-visible? layout)
        compact?         (use-compact?)

        team-ref         (mf/with-memo [team-id]
                           (make-team-ref team-id))
        file-ref         (mf/with-memo [file-id]
                           (make-file-ref file-id))

        team             (mf/deref team-ref)
        file             (mf/deref file-ref)

        file-loaded?     (get file ::has-data)

        file-name        (:name file)
        permissions      (:permissions team)

        read-only?       (mf/deref refs/workspace-read-only?)
        read-only?       (or read-only? (not (:can-edit permissions)))

        design-tokens?   (features/use-feature "design-tokens/v1")

        wasm-renderer-enabled? (features/use-feature "render-wasm/v1")

        first-frame-rendered?  (mf/use-state false)

        background-color (:background-color wglobal)]

    (mf/with-effect []
      (st/emit! (dps/initialize-persistence)
                (dpl/update-plugins-permissions-peek)))

    (mf/with-effect []
      (fonts/prefetch-preview-sprite!))

    ;; Setting the layout preset by its name
    (mf/with-effect [layout-name]
      (st/emit! (dw/initialize-workspace-layout layout-name)))

    (mf/with-effect [file-name]
      (when file-name
        (dom/set-html-title (tr "title.workspace" file-name))))

    (mf/with-effect [team-id file-id]
      (st/emit! (dw/initialize-workspace team-id file-id))
      (fn []
        (st/emit! ::dps/force-persist
                  (dw/finalize-workspace team-id file-id))))

    (mf/with-effect [file-id page-id file-loaded?]
      (when (and file-loaded? (not page-id))
        (st/emit! (dcm/go-to-workspace :file-id file-id ::rt/replace true))))

    (mf/with-effect [file-id page-id]
      (reset! first-frame-rendered? false))

    (mf/with-effect []
      (let [handle-wasm-render
            (fn [_]
              (reset! first-frame-rendered? true))
            listener-key (events/listen js/document "penpot:wasm:render" handle-wasm-render)]
        (fn []
          (events/unlistenByKey listener-key))))

    [:> (mf/provider ctx/current-project-id) {:value project-id}
     [:> (mf/provider ctx/current-file-id) {:value file-id}
      [:> (mf/provider ctx/current-page-id) {:value page-id}
       [:> (mf/provider ctx/design-tokens) {:value design-tokens?}
        [:> (mf/provider ctx/workspace-read-only?) {:value read-only?}
         [:> modal-container*]
         [:> components-debugger*]
         [:section {:class (stl/css-case :workspace true
                                         :with-bottom-dock timeline?
                                         :compact compact?)
                    :data-compact (when compact? "true")
                    ;; the panels of a tablet keep clear of the rulers
                    :data-rulers (when (and compact? (contains? layout :rulers)) "true")
                    :style {:background-color background-color
                            :touch-action "none"
                            :position "relative"}}
          [:> context-menu*]
          (when (and file-loaded? page-id)
            [:> workspace-inner*
             {:page-id page-id
              :file-id file-id
              :file file
              :wglobal wglobal
              :layout layout
              :compact compact?}])
          (when (or (not (and file-loaded? page-id))
                    ;; in wasm renderer, extend the pixel loader until the first frame is rendered
                    ;; but do not apply it when switching pages
                    (and wasm-renderer-enabled?
                         (not file-loaded?)
                         (not @first-frame-rendered?)))
            [:> workspace-loader*])]]]]]]))

(mf/defc workspace-page*
  {::mf/lazy-load true}
  [{:keys [file-id page-id] :as props}]
  (let [file-id (hooks/use-equal-memo file-id)
        page-id (hooks/use-equal-memo page-id)
        props   (mf/spread-props props {:file-id file-id
                                        :page-id page-id})]

    (when (uuid? file-id)
      [:> workspace* props])))
