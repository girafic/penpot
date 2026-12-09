;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.sidebar
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.tokens :as cfo]
   [app.common.types.tokens-lib :as ctob]
   [app.config :as cf]
   [app.main.constants :refer [left-sidebar-default-max-width
                               left-sidebar-default-width
                               right-sidebar-default-max-width
                               right-sidebar-default-width]]
   [app.main.data.common :as dcm]
   [app.main.data.event :as ev]
   [app.main.data.style-dictionary :as sd]
   [app.main.data.tokenscript :as ts]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.compact :as dwc]
   [app.main.features :as features]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.foundations.assets.icon :refer [icon*] :as i]
   [app.main.ui.ds.layout.tab-switcher :refer [tab-switcher*]]
   [app.main.ui.hooks :as hooks]
   [app.main.ui.hooks.resize :refer [use-resize-hook]]
   [app.main.ui.workspace.comments :refer [comments-sidebar*]]
   [app.main.ui.workspace.left-header :refer [left-header*]]
   [app.main.ui.workspace.right-header :refer [right-header*]]
   [app.main.ui.workspace.sidebar.assets :refer [assets-toolbox*]]
   [app.main.ui.workspace.sidebar.debug :refer [debug-panel*]]
   [app.main.ui.workspace.sidebar.history :refer [history-toolbox*]]
   [app.main.ui.workspace.sidebar.layers :refer [layers-toolbox*]]
   [app.main.ui.workspace.sidebar.options :refer [options-toolbox*]]
   [app.main.ui.workspace.sidebar.scale :refer [scale-sidebar*]]
   [app.main.ui.workspace.sidebar.shortcuts :refer [shortcuts-container*]]
   [app.main.ui.workspace.sidebar.sitemap :refer [sitemap*]]
   [app.main.ui.workspace.sidebar.versions :refer [menu-open-ref versions-toolbox*]]
   [app.main.ui.workspace.tokens.sidebar :refer [tokens-sidebar-tab*]]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [rumext.v2 :as mf]))

;; --- Left Sidebar (Component)

(def ^:private toggle-collapse-left-sidebar
  (partial st/emit! (dw/toggle-layout-flag :collapse-left-sidebar)))

(mf/defc collapse-button*
  {::mf/private true}
  []
  ;; NOTE: This custom button may be replace by an action button when this variant is designed
  [:button {:class (stl/css :collapse-button)
            :on-click toggle-collapse-left-sidebar}
   [:> icon* {:icon-id i/arrow
              :size "s"
              :aria-label (tr "workspace.sidebar.collapse")}]])

(mf/defc collapsed-button*
  {::mf/memo true
   ::mf/private true}
  []
  [:div {:id "left-sidebar-aside"
         :data-width "0"
         :class (stl/css :collapsed-sidebar)}
   [:div {:class (stl/css :collapsed-title)}
    [:button {:class (stl/css :collapsed-button)
              :title (tr "workspace.sidebar.expand")
              :on-click toggle-collapse-left-sidebar}
     [:> icon* {:icon-id i/arrow
                :class (stl/css :collapsed-button-icon)
                :size "s"
                :aria-label (tr "workspace.sidebar.expand")}]]]])

(mf/defc layers-content*
  {::mf/private true
   ::mf/memo true}
  [{:keys [width layout scroll-store]}]
  (let [{on-pointer-down :on-pointer-down
         on-lost-pointer-capture :on-lost-pointer-capture
         on-pointer-move :on-pointer-move
         height :size}
        (use-resize-hook :sitemap 200 38 "0.6" :y false nil)

        sitemap-collapsed*
        (hooks/use-persisted-state ::sitemap-collapsed false)

        sitemap-collapsed?
        (deref sitemap-collapsed*)

        on-toggle-sitemap-collapsed
        (mf/use-fn #(reset! sitemap-collapsed* not))

        sitemap-height
        (if sitemap-collapsed? 32 height)]

    ;; the keyboard of a tablet covers the bottom of the screen: the
    ;; pages and the layers scroll up together above it (see
    ;; `touch-bar/keep-edited-visible!`)
    [:article {:class (stl/css :layers-tab)
               :data-keyboard-scroll true}
     [:div {:class (stl/css :layers-tab-body)}
      [:> sitemap* {:layout layout
                    :height sitemap-height
                    :scroll-store scroll-store
                    :collapsed sitemap-collapsed?
                    :on-toggle-collapsed on-toggle-sitemap-collapsed}]

      (when-not ^boolean sitemap-collapsed?
        [:div {:class (stl/css :layers-tab-resize-area)
               :on-pointer-down on-pointer-down
               :on-lost-pointer-capture on-lost-pointer-capture
               :on-pointer-move on-pointer-move}

         [:div {:class (stl/css :layers-tab-resize-handle)}]])

      [:> layers-toolbox* {:size-parent width
                           :scroll-store scroll-store}]]]))


(defn- compact-style
  "The `style` of a sidebar (a JS object, built at run time), with the
  height of its panel floating over the canvas of a tablet (`compact`)
  that `panel-height` holds, if any."
  [style compact panel-height]
  (when (and compact (some? panel-height))
    (unchecked-set style "--compact-panel-height" (dm/str (:size panel-height) "px")))
  style)

(mf/defc panel-resizer*
  "The inner edge of a panel floating over the canvas of a tablet, which
  a finger drags to make the panel wider or narrower, or its bottom edge
  (`bottom`), to make it higher or lower: a grip along it, as a sheet
  has one. `resize` holds the handlers of its size (see
  `use-resize-hook`)."
  [{:keys [resize bottom]}]
  [:div {:class (stl/css-case :compact-resize (not bottom)
                              :compact-resize-bottom bottom)
         :role "separator"
         :aria-orientation (if bottom "horizontal" "vertical")
         :aria-label (tr "workspace.compact.resize-panel")
         :on-pointer-down (:on-pointer-down resize)
         :on-lost-pointer-capture (:on-lost-pointer-capture resize)
         :on-pointer-move (:on-pointer-move resize)}
   [:span {:class (stl/css :compact-resize-grip)}]])

(mf/defc left-sidebar*
  {::mf/memo true}
  [{:keys [layout file tokens-lib tokens-status active-tokens resolved-active-tokens compact shown panel panel-height
           scroll-store]}]
  (let [options-mode   (mf/deref refs/options-mode-global)
        project        (mf/deref refs/project)
        file-id        (get file :id)

        design-tokens? (features/use-feature "design-tokens/v1")
        mode-inspect?  (= options-mode :inspect)
        shortcuts?     (contains? layout :shortcuts)
        show-debug?    (contains? layout :debug-panel)

        section        (cond
                         (or mode-inspect? (contains? layout :layers)) :layers
                         (contains? layout :assets) :assets
                         (contains? layout :tokens) :tokens)

        {on-pointer-down :on-pointer-down
         on-lost-pointer-capture :on-lost-pointer-capture
         on-pointer-move :on-pointer-move
         parent-ref :parent-ref
         width :size}
        (use-resize-hook :left-sidebar left-sidebar-default-width left-sidebar-default-width left-sidebar-default-max-width :x false :left)

        ;; floating over the canvas, as wide as the panel is, less the
        ;; room of its grip (see `panel-resizer*`)
        width (if (and compact (some? panel)) (- (:size panel) dwc/grip-room) width)

        on-tab-change
        (mf/use-fn
         (fn [id]
           (st/emit! (dcm/go-to-workspace :layout (keyword id)))
           (when (= id "tokens")
             (st/emit! (ev/event {::ev/name "open-tokens-tab"})))))

        tabs
        (mf/with-memo [mode-inspect? design-tokens?]
          (if ^boolean mode-inspect?
            [{:label (tr "workspace.sidebar.layers")
              :id "layers"}]
            (if ^boolean design-tokens?
              [{:label (tr "workspace.sidebar.layers")
                :id "layers"}
               {:label (tr "workspace.toolbar.assets")
                :id "assets"}
               ;; This string is intentionally not translated.
               {:label "Tokens"
                :id "tokens"}]
              [{:label (tr "workspace.sidebar.layers")
                :id "layers"}
               {:label (tr "workspace.toolbar.assets")
                :id "assets"}])))

        aside-class
        (stl/css-case :left-sidebar      true
                      :compact           compact
                      :shown             shown
                      :global/two-row    (<= width 300)
                      :global/three-row  (and (> width 300) (<= width 400))
                      :global/four-row   (> width 400))

        tabs-action-button
        (mf/with-memo []
          (mf/html [:> collapse-button* {}]))]

    [:> (mf/provider ctx/sidebar) {:value :left}
     [:aside {:ref parent-ref
              :id "left-sidebar-aside"
              :data-testid "left-sidebar"
              :data-width (str width)
              :class aside-class
              ;; a closed panel stays (its layers need not be built
              ;; again), out of the way of the keys and the readers
              :inert (and compact (not shown))
              :on-context-menu dom/prevent-default-context-menu
              :style (compact-style #js {"--left-sidebar-width" (dm/str width "px")}
                                    compact panel-height)}

      ;; floating over the canvas, the panel leaves its header to the
      ;; bar over the canvas (see `compact-bar*`)
      (when-not compact
        [:> left-header* {:file file
                          :layout layout
                          :project project
                          :class (stl/css :left-sidebar-header)}])

      (when (and compact (some? panel-height))
        [:> panel-resizer* {:resize panel-height :bottom true}])

      (if (and compact (some? panel))
        [:> panel-resizer* {:resize panel}]
        (when-not compact
          [:div {:on-pointer-down on-pointer-down
                 :on-lost-pointer-capture on-lost-pointer-capture
                 :on-pointer-move on-pointer-move
                 :class (stl/css :left-sidebar-resize-area)}]))

      (cond
        (true? shortcuts?)
        [:> shortcuts-container* {:class (stl/css :left-sidebar-content)}]

        (true? show-debug?)
        [:> debug-panel* {:class (stl/css :left-sidebar-content)}]

        :else
        [:div {:class (stl/css  :left-sidebar-content)}
         [:> tab-switcher* {:tabs tabs
                            :default "layers"
                            :selected (name section)
                            :on-change on-tab-change
                            :class (stl/css :left-sidebar-tabs)
                            ;; a panel that floats over the canvas folds
                            ;; into none: no button to fold it
                            :action-button-position (when-not compact "start")
                            :action-button tabs-action-button}

          (case section
            :assets
            [:> assets-toolbox* {:size (- width  58)
                                 :file-id file-id
                                 :scroll-store scroll-store}]

            :tokens
            [:> tokens-sidebar-tab*
             {:tokens-lib tokens-lib
              :tokens-status tokens-status
              :active-tokens active-tokens
              :resolved-active-tokens resolved-active-tokens
              :scroll-store scroll-store}]

            :layers
            [:> layers-content* {:layout layout
                                 :width width
                                 :scroll-store scroll-store}])]])]]))

;; --- Right Sidebar (Component)

(defn- on-close-document-history
  []
  (st/emit! (dw/remove-layout-flag :document-history)))

(defn- on-history-panel-ref
  "Focus the panel when it opens, so Escape reaches it whether it was
  opened from the header, the shortcut or the main menu."
  [node]
  (when (some? node)
    (dom/focus! node)))

(mf/defc history-content*
  {::mf/private true
   ::mf/memo true}
  []
  (let [selected*
        (hooks/use-persisted-state ::history-sidebar "history")

        selected
        (deref selected*)

        menu-open
        (mf/deref menu-open-ref)

        ;; The open menu closes itself on the keyup of this same Escape,
        ;; so the panel only has to stay open. The rename box stops its
        ;; own Escape, so it never reaches the panel.
        dismiss-nested
        (mf/use-fn
         (mf/deps menu-open)
         (fn [] menu-open))

        on-key-down
        (hooks/use-escape-to-close on-close-document-history dismiss-nested)

        on-change-tab
        (mf/use-fn
         #(reset! selected* %))

        tabs
        (mf/with-memo []
          [{:label (tr "workspace.versions.tab.history")
            :id "history"}
           {:label (tr "workspace.versions.tab.actions")
            :id "actions"}])

        button
        (mf/with-memo []
          (mf/html
           [:> icon-button* {:variant "ghost"
                             :aria-label (tr "labels.close")
                             :on-click on-close-document-history
                             :icon i/close}]))]

    [:div {:class (stl/css :history-content)
           :ref on-history-panel-ref
           :tab-index -1
           :on-key-down on-key-down}
     [:> tab-switcher* {:tabs tabs
                        :selected selected
                        :on-change on-change-tab
                        :class (stl/css :left-sidebar-tabs)
                        :action-button-position "end"
                        :action-button button}

      (case selected
        "history"
        [:article {:class (stl/css :history-tab)}
         [:> versions-toolbox* {}]]

        "actions"
        [:article {:class (stl/css :versions-tab)}
         [:> history-toolbox*]])]]))

(mf/defc right-sidebar*
  [{:keys [layout section file-id page-id drawing-tool active-tokens compact shown panel panel-height] :as props}]
  (let [is-comments?     (= drawing-tool :comments)
        is-history?      (contains? layout :document-history)
        is-scale?        (contains? layout :scale-text)
        is-inspect?      (= section :inspect)
        is-debug?        (= section :debug)

        current-section* (mf/use-state :info)
        current-section  (deref current-section*)

        can-be-expanded?
        (and (not is-comments?)
             (not is-history?)
             (not is-scale?)
             is-inspect?
             (contains? #{:code :motion} current-section))

        {on-pointer-down :on-pointer-down
         on-lost-pointer-capture :on-lost-pointer-capture
         on-pointer-move :on-pointer-move
         set-width :set-size
         width :size}
        (use-resize-hook :code right-sidebar-default-width right-sidebar-default-width right-sidebar-default-max-width :x true :right)

        on-change-section
        (mf/use-fn
         #(reset! current-section* %))

        on-expand
        (mf/use-fn
         (mf/deps width set-width)
         (fn []
           (set-width (if (> width right-sidebar-default-width)
                        right-sidebar-default-width
                        right-sidebar-default-max-width))))

        active-tokens-by-type
        (mf/with-memo [active-tokens]
          (delay (ctob/group-by-type active-tokens)))]

    [:> (mf/provider ctx/sidebar) {:value :right}
     [:> (mf/provider ctx/active-tokens-by-type) {:value active-tokens-by-type}
      [:aside
       {:class (stl/css-case :right-sidebar true
                             :compact compact
                             :shown shown
                             :not-expand (not can-be-expanded?)
                             :expanded (or is-debug? (> width right-sidebar-default-width)))

        :id "right-sidebar-aside"
        :data-testid "right-sidebar"
        :data-size (str width)
        :inert (and compact (not shown))
        :on-context-menu dom/prevent-default-context-menu
        :style (compact-style
                #js {"--right-sidebar-width"
                     (cond
                       ;; floating over the canvas, as wide as the panel is,
                       ;; less the room of its grip (see `panel-resizer*`)
                       (and compact (some? panel)) (dm/str (- (:size panel) dwc/grip-room) "px")
                       is-debug? (dm/str right-sidebar-default-max-width "px")
                       can-be-expanded? (dm/str width "px")
                       :else (dm/str right-sidebar-default-width "px"))}
                compact panel-height)}

       (when (and compact (some? panel))
         [:> panel-resizer* {:resize panel}])

       (when (and compact (some? panel-height))
         [:> panel-resizer* {:resize panel-height :bottom true}])

       (when (and can-be-expanded? (not compact))
         [:div {:class (stl/css :resize-area)
                :on-pointer-down on-pointer-down
                :on-lost-pointer-capture on-lost-pointer-capture
                :on-pointer-move on-pointer-move}])

       (when-not compact
         [:> right-header* {:file-id file-id
                            :layout layout
                            :page-id page-id}])

       [:div {:class (stl/css :right-sidebar-content)}
        (cond
          is-comments?
          [:> comments-sidebar* {}]

          is-history?
          [:> history-content* {}]

          is-scale?
          [:> scale-sidebar* {}]

          :else
          (let [props (mf/spread-props props
                                       {:on-change-section on-change-section
                                        :on-expand on-expand})]
            [:> options-toolbox* props]))]]]]))

(mf/defc sidebar*
  [{:keys [layout file file-id page-id section drawing-tool selected compact panels
           left-panel right-panel left-height right-height scroll-store]}]
  (let [tokens-lib
        (mf/deref refs/tokens-lib)

        tokens-status
        (mf/deref refs/tokens-status)

        active-tokens
        (mf/with-memo [tokens-status tokens-lib]
          (if (and tokens-status tokens-lib)
            (cfo/get-tokens-in-active-sets tokens-status tokens-lib)
            {}))

        selected-token-set-id
        (mf/deref refs/selected-token-set-id)

        active-tokens-force-set
        (mf/with-memo [tokens-status tokens-lib selected-token-set-id]
          (if (and tokens-status tokens-lib selected-token-set-id)
            (cfo/get-tokens-in-active-sets-force tokens-status tokens-lib selected-token-set-id)
            {}))

        tokenscript? (contains? cf/flags :tokenscript)

        resolved-active-tokens
        (sd/use-resolved-tokens* (when-not tokenscript? active-tokens))

        ;; Tokenscript takes the sets unmerged and resolves what changed
        tokenscript-resolved-active-tokens
        (mf/with-memo [tokens-status tokens-lib tokenscript?]
          (when tokenscript?
            (if (and tokens-status tokens-lib)
              (ts/resolve-sets (cfo/get-active-token-sets tokens-status tokens-lib))
              {})))

        tokenscript-resolved-active-tokens-force-set
        (mf/with-memo [tokens-status tokens-lib selected-token-set-id tokenscript?]
          (when tokenscript?
            (if (and tokens-status tokens-lib selected-token-set-id)
              (ts/resolve-sets (cfo/get-active-token-sets-force tokens-status tokens-lib selected-token-set-id))
              {})))

        resolved-active-tokens-force-set
        (sd/use-resolved-tokens* (when-not tokenscript? active-tokens-force-set))]

    [:> (mf/provider ctx/tokens-lib) {:value tokens-lib}
     [:> (mf/provider ctx/tokens-status) {:value tokens-status}
      ;; floating over the canvas (`compact`), the left panel folds
      ;; into no button: the bar over the canvas opens it
      (if (and (:collapse-left-sidebar layout) (not compact))
        [:> collapsed-button*]
        [:> left-sidebar* {:layout layout
                           :file file
                           :page-id page-id
                           :compact compact
                           :shown (contains? panels :left)
                           :panel left-panel
                           :panel-height left-height
                           :scroll-store scroll-store
                           :tokens-lib tokens-lib
                           :tokens-status tokens-status
                           :active-tokens active-tokens-force-set
                           :resolved-active-tokens (if tokenscript?
                                                     tokenscript-resolved-active-tokens-force-set
                                                     resolved-active-tokens-force-set)}])
      [:> right-sidebar* {:section section
                          :selected selected
                          :drawing-tool drawing-tool
                          :layout layout
                          :file file
                          :file-id file-id
                          :page-id page-id
                          :tokens-lib tokens-lib
                          :compact compact
                          :shown (contains? panels :right)
                          :panel right-panel
                          :panel-height right-height
                          :active-tokens (if tokenscript?
                                           tokenscript-resolved-active-tokens
                                           resolved-active-tokens)}]]]))
