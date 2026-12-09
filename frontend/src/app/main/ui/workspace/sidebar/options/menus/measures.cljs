;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.sidebar.options.menus.measures
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.logic.shapes :as cls]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.common.types.shape.layout :as ctl]
   [app.main.constants :refer [size-presets]]
   [app.main.data.workspace :as udw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.interactions :as dwi]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.tokens.application :as dwta]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.data.workspace.undo :as dwu]
   [app.main.features :as features]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.components.dropdown :refer [dropdown]]
   [app.main.ui.components.numeric-input :as deprecated-input]
   [app.main.ui.components.radio-buttons :refer [radio-button radio-buttons]]
   [app.main.ui.components.search-bar :refer [search-bar*]]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.controls.checkbox :refer [checkbox*]]
   [app.main.ui.ds.controls.numeric-input :refer [numeric-input*]]
   [app.main.ui.ds.foundations.assets.icon :refer [icon*] :as i]
   [app.main.ui.icons :as deprecated-icon]
   [app.main.ui.workspace.sidebar.options.menus.audio :refer [audio-menu* audio-effects-menu*]]
   [app.main.ui.workspace.sidebar.options.menus.border-radius :refer  [border-radius-menu*]]
   [app.main.ui.workspace.sidebar.options.menus.camera :refer [camera-menu* perspective-slider*]]
   [app.main.ui.workspace.sidebar.options.menus.input-wrapper-tokens :refer [numeric-input-wrapper*]]
   [app.main.ui.workspace.sidebar.options.menus.motion :refer [animations-menu* follow-menu* keyframe-diamond* links-menu* outline-row* path-menu* reach-menu* use-section-open wiggle-menu*]]
   [app.main.ui.workspace.sidebar.options.menus.scene :refer [scene-menu*]]
   [app.main.ui.workspace.sidebar.options.menus.tilt-tool :refer [flat-space-note* tilt-tool*]]
   [app.util.dom :as dom]
   [app.util.i18n :as i18n :refer [tr]]
   [clojure.set :as set]
   [cuerdas.core :as str]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def measure-attrs
  [:proportion-lock
   :width :height
   :x :y
   :ox :oy
   :rotation
   :rotate-x :rotate-y :backface-hidden :tilt-origin :tilt-hidden :translate-z :preserve-depth
   :perspective :perspective-x :perspective-y :orthographic
   :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll
   :light :depth-fade :depth-blur :depth-focus
   :r1 :r2 :r3 :r4
   :selrect
   :points
   :show-content
   :hide-in-viewer

   ;; Needed to disable/enable width/height and x/y
   ;; otherwise the memo will not detect changes
   :layout-item-h-sizing
   :layout-item-v-sizing
   :layout-item-absolute])

(def ^:private generic-options
  #{:size :position :rotation :tilt})

(def ^:private rect-options
  #{:size :position :rotation :tilt :radius})

(def ^:private frame-options
  #{:presets :size :position :rotation :tilt :perspective :radius :clip-content :show-in-viewer})

(defn- type->options
  [type]
  (case type
    :bool    generic-options
    :circle  generic-options
    :frame   frame-options
    :group   generic-options
    :path    generic-options
    :rect    rect-options
    :svg-raw generic-options
    :text    generic-options))

(defn select-measure-keys
  "Consider some shapes can be drawn from bottom to top or from left to right"
  [shape]
  (let [flip-x (get shape :flip-x)
        flip-y (get shape :flip-y)

        shape  (cond
                 (and flip-x flip-y)
                 (set/rename-keys shape {:r1 :r3 :r2 :r4 :r3 :r1 :r4 :r2})

                 flip-x
                 (set/rename-keys shape {:r1 :r2 :r2 :r1 :r3 :r4 :r4 :r3})

                 flip-y
                 (set/rename-keys shape {:r1 :r4 :r2 :r3 :r3 :r2 :r4 :r1})

                 :else
                 shape)]
    (select-keys shape measure-attrs)))

(def ^:private xf:map-type (map :type))
(def ^:private xf:mapcat-type-to-options (mapcat type->options))

(defn fixed-decimal-value
  "Fixes the amount of decimals that are kept"
  ([value]
   (fixed-decimal-value value 2))

  ([value decimals]
   (cond
     (string? value)
     (fixed-decimal-value (parse-double value) decimals)

     (number? value)
     (parse-double (.toFixed value decimals)))))

(defn filter-size-presets
  "Filter the `size-presets` list by `term`, preserving category headers only
  when at least one of their following presets matches."
  [term presets]
  (if (str/blank? term)
    presets
    (let [lterm    (str/lower term)
          matches? (fn [p] (and (:width p)
                                (str/includes? (str/lower (:name p)) lterm)))]
      (loop [remaining presets
             acc       []]
        (if-let [head (first remaining)]
          (if (:width head)
            (recur (rest remaining)
                   (cond-> acc (matches? head) (conj head)))
            (let [[items tail]    (split-with :width (rest remaining))
                  matching-items  (filter matches? items)]
              (recur tail
                     (if (seq matching-items)
                       (into (conj acc head) matching-items)
                       acc))))
          acc)))))

(defn check-measures-menu-props
  [old-props new-props]
  (let [o-values (unchecked-get old-props "values")
        n-values (unchecked-get new-props "values")]
    (and (identical? (unchecked-get old-props "ids")
                     (unchecked-get new-props "ids"))
         (identical? (unchecked-get old-props "type")
                     (unchecked-get new-props "type"))
         (identical? (unchecked-get old-props "appliedTokens")
                     (unchecked-get new-props "appliedTokens"))
         (identical? (get o-values :x)
                     (get n-values :x))
         (identical? (get o-values :y)
                     (get n-values :y))
         (identical? (get o-values :rotation)
                     (get n-values :rotation))
         (identical? (get o-values :rotate-x)
                     (get n-values :rotate-x))
         (identical? (get o-values :rotate-y)
                     (get n-values :rotate-y))
         (identical? (get o-values :backface-hidden)
                     (get n-values :backface-hidden))
         (identical? (get o-values :tilt-origin)
                     (get n-values :tilt-origin))
         (identical? (get o-values :tilt-hidden)
                     (get n-values :tilt-hidden))
         (identical? (get o-values :translate-z)
                     (get n-values :translate-z))
         (identical? (get o-values :preserve-depth)
                     (get n-values :preserve-depth))
         (identical? (get o-values :perspective)
                     (get n-values :perspective))
         (identical? (get o-values :perspective-x)
                     (get n-values :perspective-x))
         (identical? (get o-values :perspective-y)
                     (get n-values :perspective-y))
         (identical? (get o-values :orthographic)
                     (get n-values :orthographic))
         (identical? (get o-values :light)
                     (get n-values :light))
         (identical? (get o-values :depth-fade)
                     (get n-values :depth-fade))
         (identical? (get o-values :depth-blur)
                     (get n-values :depth-blur))
         (identical? (get o-values :depth-focus)
                     (get n-values :depth-focus))
         (identical? (get o-values :hide-in-viewer)
                     (get n-values :hide-in-viewer))
         (identical? (get o-values :show-content)
                     (get n-values :show-content))
         (identical? (get o-values :width)
                     (get n-values :width))
         (identical? (get o-values :height)
                     (get n-values :height))
         (identical? (get o-values :layout-item-h-sizing)
                     (get n-values :layout-item-h-sizing))
         (identical? (get o-values :layout-item-v-sizing)
                     (get n-values :layout-item-v-sizing))
         (identical? (get o-values :layout-item-absolute)
                     (get n-values :layout-item-absolute))
         (identical? (get o-values :points)
                     (get n-values :points))
         (identical? (get o-values :selrect)
                     (get n-values :selrect))
         (identical? (get o-values :r1)
                     (get n-values :r1))
         (identical? (get o-values :r2)
                     (get n-values :r2))
         (identical? (get o-values :r3)
                     (get n-values :r3))
         (identical? (get o-values :r4)
                     (get n-values :r4))
         (identical? (get o-values :proportion-lock)
                     (get n-values :proportion-lock)))))

(mf/defc node-position-menu*
  "X and Y inputs for the current path selection."
  [{:keys [values on-x-change on-y-change]}]
  ;; Match the shape position input layout.
  [:section {:class (stl/css :element-set)}
   [:div {:class (stl/css :position)}
    [:div {:class (stl/css :x-position)
           :title (tr "workspace.options.x")}
     [:span {:class (stl/css :icon-text)} "X"]
     [:> deprecated-input/numeric-input* {:no-validate true
                                          :placeholder (if (= :multiple (:x values)) (tr "settings.multiple") "--")
                                          :on-change on-x-change
                                          :class (stl/css :numeric-input)
                                          :value (:x values)}]]
    [:div {:class (stl/css :y-position)
           :title (tr "workspace.options.y")}
     [:span {:class (stl/css :icon-text)} "Y"]
     [:> deprecated-input/numeric-input* {:no-validate true
                                          :placeholder (if (= :multiple (:y values)) (tr "settings.multiple") "--")
                                          :on-change on-y-change
                                          :class (stl/css :numeric-input)
                                          :value (:y values)}]]]])

(def ^:private ref:playhead
  (l/derived dwa/shown-playhead st/state))

(def ^:private ref:timeline
  (l/derived dwa/current-timeline st/state))

(def ^:private ref:posed-timeline
  ;; with the changes pending at the playhead (see `dwa/pending`)
  (l/derived dwa/posed-timeline st/state))

(def ^:private ref:objects
  (l/derived :objects refs/workspace-page))

(defn stored-3d
  "Whether some of the layers `ids` of `objects` (as stored, not as an
  animation poses them at the playhead) shows its 3D, `:shows?`, and
  whether some keeps it hidden (see `gtl/hide-tilt`), `:hidden?`: what
  the eye of the 3D toggles. In motion mode the design tab shows the
  values at the playhead, an animated tilt there whatever is hidden."
  [objects ids]
  (let [shapes (keep #(get objects %) ids)]
    {:shows?  (boolean (some (fn [shape]
                               (some #(let [v (get shape %)]
                                        (and (number? v) (not (mth/almost-zero? v))))
                                     gtl/hideable-attrs))
                             shapes))
     :hidden? (boolean (some gtl/tilt-hidden? shapes))}))

(defn- origin-selected?
  [origin x y]
  (and (mth/close? (:x origin) x) (mth/close? (:y origin) y)))

(mf/defc origin-fields*
  "Transform-origin picker: 3×3 snap grid plus X/Y percent. Without a
  pivot of its own the layer turns about its 3D pivot (see
  `cta/track-origin`)."
  {::mf/private true}
  [{:keys [shape-id]}]
  (let [timeline (mf/deref ref:timeline)
        tilt-ref (mf/with-memo [shape-id]
                   (l/derived #(dm/get-in % [shape-id :tilt-origin]) ref:objects))
        tilt     (mf/deref tilt-ref)
        origin   (cta/track-origin (cta/get-track timeline shape-id) {:tilt-origin tilt})
        open*    (mf/use-state false)
        open?    (deref open*)
        box-ref  (mf/use-ref nil)

        toggle
        (mf/use-fn
         (fn []
           (swap! open* not)))

        close
        (mf/use-fn
         (fn []
           (reset! open* false)))

        on-cell
        (mf/use-fn
         (mf/deps shape-id)
         (fn [event]
           (let [target (dom/get-current-target event)
                 ox     (d/parse-double (dom/get-data target "ox"))
                 oy     (d/parse-double (dom/get-data target "oy"))]
             (when (and ox oy)
               (st/emit! (dwa/set-track-origin shape-id ox oy))))))

        on-x
        (mf/use-fn
         (mf/deps shape-id origin)
         (fn [value]
           (when (number? value)
             (st/emit! (dwa/set-track-origin shape-id (/ value 100.0) (:y origin))))))

        on-y
        (mf/use-fn
         (mf/deps shape-id origin)
         (fn [value]
           (when (number? value)
             (st/emit! (dwa/set-track-origin shape-id (:x origin) (/ value 100.0))))))]
    [:div {:class (stl/css :transform-header)
           :ref box-ref}
     [:span {:class (stl/css :transform-title)}
      (tr "workspace.options.transform")]
     [:> icon-button*
      {:variant "ghost"
       :aria-label (tr "workspace.animation.origin")
       :aria-expanded open?
       :aria-haspopup "dialog"
       :on-click toggle
       :icon i/locate}]
     [:& dropdown {:show open?
                   :on-close close
                   :container box-ref}
      [:div {:class (stl/css :origin-popover)
             :role "dialog"
             :aria-label (tr "workspace.animation.origin")}
       [:div {:class (stl/css :origin-grid)}
        (for [[ox oy] cta/origin-cells]
          [:button {:key (str ox "-" oy)
                    :type "button"
                    :class (stl/css-case :origin-cell true
                                         :selected (origin-selected? origin ox oy))
                    :data-ox (str ox)
                    :data-oy (str oy)
                    :aria-label (tr "workspace.animation.origin")
                    :aria-pressed (origin-selected? origin ox oy)
                    :on-click on-cell}])]
       [:div {:class (stl/css :origin-pcts)}
        [:div {:class (stl/css :origin-pct)
               :title (tr "workspace.animation.origin-x")}
         [:> numeric-input* {:text-icon "X"
                             :min 0
                             :max 100
                             :on-change on-x
                             :value (* 100.0 (:x origin))}]
         [:span {:class (stl/css :origin-unit)} "%"]]
        [:div {:class (stl/css :origin-pct)
               :title (tr "workspace.animation.origin-y")}
         [:> numeric-input* {:text-icon "Y"
                             :min 0
                             :max 100
                             :on-change on-y
                             :value (* 100.0 (:y origin))}]
         [:span {:class (stl/css :origin-unit)} "%"]]]]]]))

(defn- shown-scale
  "The scale `property` of the layers `shape-ids` in `values` (see
  `cta/values-at`; 1 where not animated): `:multiple` where they differ."
  [values shape-ids property]
  (let [scales (into #{} (map #(get-in values [% property] 1)) shape-ids)]
    (if (> (count scales) 1) :multiple (first scales))))

(mf/defc scale-fields*
  "Scale is an animation value, drawn with the same inputs as position:
  that of the layers `shape-ids` at the playhead, Mixed where they
  differ. A value typed sets the keyframe of those with one there (see
  `dwa/set-values-at-playhead`); with none the field is off, and its
  diamond adds them."
  {::mf/private true}
  [{:keys [shape-ids]}]
  (let [playhead (mf/deref ref:playhead)
        timeline (mf/deref ref:timeline)
        posed    (mf/deref ref:posed-timeline)
        objects  (mf/deref ref:objects)
        values   (mf/with-memo [posed objects playhead]
                   (when (some? posed)
                     (-> (cta/resolve-animations posed objects)
                         (cta/values-at playhead))))
        keyed    (fn [property]
                   (when (some? timeline)
                     (filterv #(some? (dwa/keyframe-at timeline % property playhead)) shape-ids)))
        keyed-x  (keyed :scale-x)
        keyed-y  (keyed :scale-y)
        display  (fn [property]
                   (let [scale (shown-scale values shape-ids property)]
                     (if (= :multiple scale) scale (dwa/value->display property scale))))

        on-scale
        (mf/use-fn
         (fn [property ids display]
           (when (and (seq ids) (number? display))
             (st/emit! (dwa/set-values-at-playhead ids property (dwa/display->value property display))))))]
    [:div {:class (stl/css :position)}
     [:div {:class (stl/css-case :x-position true
                                 :scale-field true
                                 :with-keyframe true
                                 :disabled (empty? keyed-x))
            :title (tr "workspace.animation.scale")}
      [:> numeric-input* {:text-icon "↔"
                          :disabled (empty? keyed-x)
                          :on-change #(on-scale :scale-x keyed-x %)
                          :value (display :scale-x)}]
      [:> keyframe-diamond* {:properties [:scale-x]}]]
     [:div {:class (stl/css-case :y-position true
                                 :scale-field true
                                 :with-keyframe true
                                 :disabled (empty? keyed-y))
            :title (tr "workspace.animation.scale")}
      [:> numeric-input* {:text-icon "↕"
                          :disabled (empty? keyed-y)
                          :on-change #(on-scale :scale-y keyed-y %)
                          :value (display :scale-y)}]
      [:> keyframe-diamond* {:properties [:scale-y]}]]]))

(mf/defc measures-section*
  {::mf/private true
   ::mf/wrap [#(mf/memo' % check-measures-menu-props)]}
  [{:keys [ids values applied-tokens type shapes]}]
  (let [token-numeric-inputs
        (features/use-feature "tokens/numeric-input")

        motion-id
        (mf/use-ctx ctx/motion-shape-id)

        ;; the layers motion mode shows, nil outside it; with their
        ;; diamonds
        motion-ids
        (mf/use-ctx ctx/motion-shape-ids)

        keyed?
        (boolean (seq motion-ids))

        all-types
        (mf/with-memo [type shapes]
          ;; We only need this when multiple type is used
          (when (= type :multiple)
            (into #{} xf:map-type shapes)))

        options
        (mf/with-memo [type all-types]
          (if (= type :multiple)
            (into #{} xf:mapcat-type-to-options all-types)
            (type->options type)))

        frames
        (mf/with-memo [shapes]
          (let [objects (deref refs/workspace-page-objects)]
            (into [] (comp (keep :frame-id)
                           (map (d/getf objects)))
                  shapes)))

        selection-parents-ref
        (mf/with-memo [ids]
          (refs/parents-by-ids ids))

        selection-parents
        (mf/deref selection-parents-ref)

        shape
        (first shapes)

        flex-child?
        (some ctl/flex-layout? selection-parents)

        absolute?
        (ctl/item-absolute? shape)

        flex-container?
        (ctl/flex-layout? shape)

        flex-auto-width?
        (ctl/auto-width? shape)

        flex-fill-width?
        (ctl/fill-width? shape)

        flex-auto-height?
        (ctl/auto-height? shape)

        flex-fill-height?
        (ctl/fill-height? shape)

        disabled-position?
        (and flex-child? (not absolute?))

        disabled-width-sizing?
        (and (or flex-child? flex-container?)
             (or flex-auto-width? flex-fill-width?)
             (not absolute?))

        disabled-height-sizing?
        (and (or flex-child? flex-container?)
             (or flex-auto-height? flex-fill-height?)
             (not absolute?))

        ;; To show interactively the measures while the user is manipulating
        ;; the shape with the mouse, generate a copy of the shapes applying
        ;; the transient transformations.
        shapes
        (mf/with-memo [shapes frames]
          (map gsh/translate-to-frame shapes frames))

        ;; We repeatedly obtain the first shape after the
        ;; transformation.
        shape
        (first shapes)

        ;; the board all of them are in, nil when in several: the origin
        ;; of several (`:ox`, `:oy`, of the canvas) shows in it, as the
        ;; origin of one does
        one-frame
        (when (and (seq frames) (apply = (map :id frames)))
          (first frames))

        ;; For rotated or stretched shapes, the origin point we show in the menu
        ;; is not the (:x :y) shape attribute, but the top left coordinate of the
        ;; wrapping rectangle.
        values
        (let [rect  (-> (get shape :points)
                        (grc/points->rect))
              val-x (get values :x)
              val-y (get values :y)]
          (cond-> values
            (not= val-x :multiple) (assoc :x (dm/get-prop rect :x))
            (not= val-y :multiple) (assoc :y (dm/get-prop rect :y))
            ;; In case of multiple selection, the origin point has been already
            ;; calculated and given in the fake :ox and :oy attributes. See
            ;; common/src/app/common/attrs.cljc
            (and (= val-x :multiple)
                 (some? (:ox values)))
            (assoc :x (cond-> (:ox values)
                        (and (number? (:ox values)) (some? one-frame))
                        (- (dm/get-prop one-frame :x))))

            (and (= val-y :multiple)
                 (some? (:oy values)))
            (assoc :y (cond-> (:oy values)
                        (and (number? (:oy values)) (some? one-frame))
                        (- (dm/get-prop one-frame :y))))))

        ;; For :height and :width we take those in the :selrect attribute, because
        ;; not all shapes have an own :width and :height (e. g. paths). Here the
        ;; rotation is ignored (selrect always has the original size excluding
        ;; transforms).
        values
        (let [selrect  (get shape :selrect)
              rotation (get shape :rotation 0)]
          (cond-> values
            (not= (:width values) :multiple) (assoc :width (dm/get-prop selrect :width))
            (not= (:height values) :multiple) (assoc :height (dm/get-prop selrect :height))
            (not= (:rotation values) :multiple) (assoc :rotation rotation)))

        proportion-lock
        (get values :proportion-lock)

        clip-content-ref
        (mf/use-ref nil)

        show-in-viewer-ref
        (mf/use-ref nil)

        ;; PRESETS
        preset-state*
        (mf/use-state false)

        show-presets-dropdown?
        (deref preset-state*)

        preset-search-term*
        (mf/use-state "")

        preset-search-term
        (deref preset-search-term*)

        preset-container-ref
        (mf/use-ref nil)

        toggle-presets
        (mf/use-fn
         (fn []
           (swap! preset-state* not)
           (reset! preset-search-term* "")))

        close-presets
        (mf/use-fn
         (mf/deps show-presets-dropdown?)
         (fn []
           (reset! preset-state* false)
           (reset! preset-search-term* "")))

        on-preset-search-change
        (mf/use-fn
         (fn [value _event]
           (reset! preset-search-term* value)))

        filtered-size-presets
        (mf/with-memo [preset-search-term]
          (filter-size-presets preset-search-term size-presets))

        on-preset-selected
        (mf/use-fn
         (mf/deps ids)
         (fn [event]
           (let [width (-> (dom/get-current-target event)
                           (dom/get-data "width")
                           (d/read-string))
                 height (-> (dom/get-current-target event)
                            (dom/get-data "height")
                            (d/read-string))]
             (st/emit! (udw/update-dimensions ids :width width)
                       (udw/update-dimensions ids :height height))
             (reset! preset-state* false)
             (reset! preset-search-term* ""))))

        ;; ORIENTATION

        orientation
        (when (= type :frame)
          (if (> (:width values) (:height values))
            :horiz
            :vert))

        on-orientation-change
        (mf/use-fn
         (mf/deps ids)
         (fn [orientation]
           (st/emit! (udw/change-orientation ids (keyword orientation)))))

        ;; SIZE AND PROPORTION LOCK
        on-size-change
        (mf/use-fn
         (mf/deps ids shapes)
         (fn [value attr]
           (if (or (string? value) (number? value))
             (st/emit! (udw/update-dimensions-coalesced ids attr value))
             (st/emit! (dwta/apply-token-from-input {:token (first value)
                                                     :attrs #{attr}
                                                     :shape-ids ids})))))

        on-proportion-lock-change
        (mf/use-fn
         (mf/deps ids proportion-lock)
         (fn [_]
           (let [new-lock (if (= proportion-lock :multiple) true (not proportion-lock))]
             (run! #(st/emit! (udw/set-shape-proportion-lock % new-lock)) ids))))

        ;; In motion mode the fields show the layers at the playhead (see
        ;; `single-shape-options*` and `multiple/options*`), but an edit
        ;; changes the layers themselves, and that change is added to the
        ;; animation there as a keyframe (see `dwa/record-canvas-edit`).
        ;; So a position or rotation typed for the layers at the playhead
        ;; becomes for each the same change of the layer itself: `{id
        ;; value}`, `value` for all outside motion mode.
        motion-targets
        (mf/use-fn
         (mf/deps ids keyed? shapes)
         (fn [attr value]
           (let [objects (deref refs/workspace-page-objects)
                 number  (if (string? value) (d/parse-double value) value)
                 shown   (d/index-by :id shapes)
                 at      (fn [shape]
                           (if (= attr :rotation)
                             (get shape :rotation 0)
                             (-> shape (get :points) (grc/points->rect) (get attr))))]
             (into {}
                   (map (fn [id]
                          (let [base  (get objects id)
                                posed (get shown id)]
                            [id (if (and keyed? (some? base) (some? posed) (number? number))
                                  (+ (at (gsh/translate-to-frame base (get objects (:frame-id base))))
                                     (- number (at posed)))
                                  value)])))
                   ids))))

        ;; POSITION
        on-position-change
        (mf/use-fn
         (mf/deps ids motion-targets)
         (fn [value attr]
           (if (or (string? value) (number? value))
             (let [targets (motion-targets attr value)]
               (if (apply = (vals targets))
                 (st/emit! (udw/update-positions ids {attr (get targets (first ids))}))
                 ;; one each, which still commit together
                 (apply st/emit! (map (fn [[id target]] (udw/update-positions [id] {attr target})) targets))))
             (st/emit! (dwta/apply-token-from-input {:token (first value)
                                                     :attrs #{attr}
                                                     :shape-ids ids})))))

        ;; An animated rotation takes the value at the playhead as it is:
        ;; going through the rotation of the layer, kept within 0-360,
        ;; would wrap it. The others turn to theirs (see `motion-targets`),
        ;; together when it is the same.
        on-rotation-change
        (mf/use-fn
         (mf/deps ids motion-ids motion-targets)
         (fn [value]
           (if (or (string? value) (number? value))
             (let [value   (fixed-decimal-value value)
                   targets (motion-targets :rotation value)]
               (st/emit! (dwa/set-at-playhead
                          ids motion-ids :rotation value
                          (fn [still]
                            (let [angles (into #{} (map targets) still)]
                              (if (= 1 (count angles))
                                [(udw/increase-rotation-coalesced still (first angles))]
                                (map #(udw/increase-rotation [%] (get targets %)) still)))))))
             (st/emit! (dwta/apply-token-from-input {:token (first value)
                                                     :attrs #{:rotation}
                                                     :shape-ids ids})))))

        ;; 3D ROTATION (Penpot Motion, see `app.common.geom.tilt`): an
        ;; animated tilt takes the value at the playhead, as an animated
        ;; rotation does; flat is no tilt at all.
        on-tilt-change
        (mf/use-fn
         (mf/deps ids motion-ids)
         (fn [attr value]
           (if (or (string? value) (number? value))
             (let [value (fixed-decimal-value value)]
               (st/emit! (dwa/set-at-playhead ids motion-ids attr value
                                              #(vector (dwa/set-tilt-values % attr value)))))
             (st/emit! (dwta/apply-token-from-input {:token (first value)
                                                     :attrs #{attr}
                                                     :shape-ids ids})))))

        on-rotate-x-change
        (mf/use-fn (mf/deps on-tilt-change) #(on-tilt-change :rotate-x %))

        on-rotate-y-change
        (mf/use-fn (mf/deps on-tilt-change) #(on-tilt-change :rotate-y %))

        on-backface-change
        (mf/use-fn
         (mf/deps ids)
         (fn [hidden?]
           (st/emit! (dwsh/update-shapes ids #(if hidden?
                                                (assoc % :backface-hidden true)
                                                (dissoc % :backface-hidden))))))

        ;; the pivot the 3D rotation turns the layers about at rest
        on-origin-change
        (mf/use-fn
         (mf/deps ids)
         (fn [fx fy]
           (st/emit! (dwa/set-tilt-origin ids fx fy))))

        ;; DEPTH: how far a layer comes towards the viewer, and whether a
        ;; group or board is a 3D space (see `gtl/three-d-space?`)
        on-depth-change
        (mf/use-fn (mf/deps on-tilt-change) #(on-tilt-change :translate-z %))

        space-ids
        (mf/with-memo [shapes]
          (into [] (comp (filter #(contains? #{:group :frame} (:type %))) (map :id)) shapes))

        on-preserve-change
        (mf/use-fn
         (mf/deps space-ids)
         (fn [preserve?]
           (st/emit! (dwsh/update-shapes space-ids #(if preserve?
                                                      (assoc % :preserve-depth true)
                                                      (dissoc % :preserve-depth))))))

        on-preserve-check
        (mf/use-fn
         (mf/deps on-preserve-change)
         (fn [event]
           (on-preserve-change (-> event dom/get-target dom/checked?))))

        ;; what makes the 3D spaces show flat, taken away
        on-unflatten
        (mf/use-fn
         (mf/deps space-ids)
         #(st/emit! (dwa/unflatten-spaces space-ids)))

        ;; The 3D of the layers shown flat, their tilt and depth kept (see
        ;; `gtl/hide-tilt`): the eye hides it while some layer shows it,
        ;; else shows it again; the fields show the kept values dimmed.
        shows-3d?
        (some #(let [v (get values %)] (or (= :multiple v) (and (number? v) (not (mth/almost-zero? v)))))
              gtl/hideable-attrs)

        ;; the eye by the layers as stored: at the playhead an animated
        ;; tilt shows, hidden or not
        stored-3d-ref
        (mf/with-memo [ids]
          (l/derived #(stored-3d % ids) ref:objects))

        {stored-shows? :shows? stored-hidden? :hidden?}
        (mf/deref stored-3d-ref)

        kept-3d
        (get values :tilt-hidden)

        kept-3d?
        (and (some? kept-3d) (not shows-3d?))

        shown-3d
        (fn [attr]
          (let [value (get values attr)]
            (if (and (nil? value) (map? kept-3d)) (get kept-3d attr) value)))

        on-hide-3d
        (mf/use-fn
         (mf/deps ids stored-shows?)
         #(st/emit! (dwa/hide-tilt ids stored-shows?)))

        ;; The drag of the 3D tool: one undo step, both axes at once
        tilt-undo-ref
        (mf/use-ref nil)

        on-tilt-drag-start
        (mf/use-fn
         (fn []
           (let [undo-id (js/Symbol)]
             (mf/set-ref-val! tilt-undo-ref undo-id)
             (st/emit! (dwu/start-undo-transaction undo-id)))))

        on-tilt-drag-end
        (mf/use-fn
         (fn []
           (when-let [undo-id (mf/ref-val tilt-undo-ref)]
             (mf/set-ref-val! tilt-undo-ref nil)
             (st/emit! (dwu/commit-undo-transaction undo-id)))))

        on-tilt-drag
        (mf/use-fn
         (mf/deps ids motion-ids)
         (fn [tilt]
           (st/emit! (dwa/tilt-layers ids motion-ids tilt))))

        ;; The camera of the boards (see `cta/camera-properties`), shown
        ;; when one has tilted layers or a camera of its own; an animated
        ;; part of it takes the value at the playhead
        board-ids
        (mf/with-memo [shapes]
          (into [] (comp (filter cfh/frame-shape?) (map :id)) shapes))

        timeline
        (mf/deref ref:timeline)

        camera-animated?
        (boolean (some (fn [id] (some #(seq (cta/property-keyframes timeline id %)) cta/camera-properties))
                       motion-ids))

        ;; an orthographic board sees without perspective: its camera rests
        orthographic?
        (true? (:orthographic values))

        ;; the diamonds of the camera, but on an orthographic board
        camera-keys?
        (and keyed? (not orthographic?))


        holds-tilt?
        (mf/with-memo [board-ids]
          (let [objects (deref refs/workspace-page-objects)]
            (boolean
             (some (fn [id]
                     ;; the layers it sees, not those of the boards in it
                     (some #(let [shape (get objects %)]
                              (and (= id (:frame-id shape)) (gtl/three-d? shape)))
                           (cfh/get-children-ids objects id)))
                   board-ids))))

        ;; the 3D view of the boards, folded by the arrow of its heading:
        ;; closed, until opened, while they see nothing in 3D
        [scene-open? toggle-scene _]  (use-section-open :scene)
        [idle-open? toggle-idle-scene _] (use-section-open :scene-unused false)

        scene-used?
        (or holds-tilt?
            camera-animated?
            orthographic?
            (some #(number? (get values %)) cta/camera-properties)
            (some #(some? (get values %)) [:light :depth-fade :depth-blur]))

        scene-shown?
        (if scene-used? scene-open? idle-open?)

        on-camera-change
        (mf/use-fn
         (mf/deps board-ids motion-ids)
         (fn [attr value]
           (if (or (nil? value) (number? value) (string? value))
             (let [value (cond
                           (number? value) value
                           (string? value) (d/parse-double value))
                   value (when (number? value)
                           (if (= :perspective attr)
                             (mth/clamp value gtl/min-perspective gtl/max-perspective)
                             ;; the vanishing point, shown in percent
                             (mth/clamp (/ value 100) -10 10)))]
               (if (number? value)
                 (st/emit! (dwa/set-at-playhead board-ids motion-ids attr value
                                                #(vector (dwsh/update-shapes % (fn [board] (assoc board attr value))))))
                 (st/emit! (dwsh/update-shapes board-ids #(dissoc % attr)))))
             (st/emit! (dwta/apply-token-from-input {:token (first value)
                                                     :attrs #{attr}
                                                     :shape-ids board-ids})))))

        on-perspective-change
        (mf/use-fn (mf/deps on-camera-change) #(on-camera-change :perspective %))

        on-vanishing-x-change
        (mf/use-fn (mf/deps on-camera-change) #(on-camera-change :perspective-x %))

        on-vanishing-y-change
        (mf/use-fn (mf/deps on-camera-change) #(on-camera-change :perspective-y %))

        on-orthographic-change
        (mf/use-fn
         (mf/deps board-ids)
         (fn [event]
           (let [on? (-> event dom/get-target dom/checked?)]
             (st/emit! (dwsh/update-shapes board-ids #(if on?
                                                        (assoc % :orthographic true)
                                                        (dissoc % :orthographic)))))))

        on-width-change
        (mf/use-fn (mf/deps on-size-change) #(on-size-change % :width))

        on-height-change
        (mf/use-fn (mf/deps on-size-change) #(on-size-change % :height))

        on-pos-x-change
        (mf/use-fn (mf/deps on-position-change) #(on-position-change % :x))

        on-pos-y-change
        (mf/use-fn (mf/deps on-position-change) #(on-position-change % :y))


        ;; DETACH
        on-detach-token
        (mf/use-fn
         (mf/deps ids)
         (fn [token-name attr]
           (st/emit! (dwta/unapply-token {:token-name token-name
                                          :attributes #{attr}
                                          :shape-ids ids}))))

        ;; CLIP CONTENT AND SHOW IN VIEWER
        on-change-clip-content
        (mf/use-fn
         (mf/deps ids)
         (fn [event]
           (let [value (-> event dom/get-target dom/checked?)]
             (st/emit! (dwsh/update-shapes ids (fn [shape] (assoc shape :show-content (not value))))))))

        on-change-show-in-viewer
        (mf/use-fn
         (mf/deps ids)
         (fn [event]
           (let [value (-> event dom/get-target dom/checked?)
                 undo-id (js/Symbol)]
             (st/emit! (dwu/start-undo-transaction undo-id)
                       (dwsh/update-shapes ids (fn [shape] (cls/change-show-in-viewer shape (not value)))))

             (when-not value
               ;; when a frame is no longer shown in view mode, cannot
               ;; have interactions that navigate to it.
               (run! st/emit! (map #(dwi/remove-all-interactions-nav-to %) ids)))

             (st/emit! (dwu/commit-undo-transaction undo-id)))))

        handle-fit-content
        (mf/use-fn
         (fn []
           (st/emit! (dwt/selected-fit-content))))]

    [:section {:class (stl/css-case :element-set true
                                    :with-size-keyframe keyed?)
               :aria-label "shape-measures-section"}
     (when (and (options :presets)
                (or (nil? all-types) (= (count all-types) 1)))
       [:div {:class (stl/css :presets)}
        [:div {:class (stl/css-case  :presets-wrapper true
                                     :opened show-presets-dropdown?)
               :ref preset-container-ref
               :on-click toggle-presets}
         [:span {:class (stl/css :select-name)} (tr "workspace.options.size-presets")]
         [:span {:class (stl/css :collapsed-icon)} deprecated-icon/arrow]

         [:& dropdown {:show show-presets-dropdown?
                       :on-close close-presets
                       :container preset-container-ref}
          [:div {:class (stl/css :custom-select-dropdown)
                 :on-click dom/stop-propagation}
           [:div {:class (stl/css :preset-search)}
            [:> search-bar* {:on-change on-preset-search-change
                             :value preset-search-term
                             :auto-focus true
                             :placeholder (tr "workspace.options.search-size-preset")}]]
           [:ul {:class (stl/css :preset-list)}
            (if (empty? filtered-size-presets)
              [:li {:class (stl/css-case :dropdown-element true
                                         :disabled true)}
               [:span {:class (stl/css :preset-name)}
                (tr "workspace.options.no-size-preset-results")]]
              (for [size-preset filtered-size-presets]
                (if-not (:width size-preset)
                  [:li {:key (:name size-preset)
                        :class (stl/css-case :dropdown-element true
                                             :disabled true)}
                   [:span {:class (stl/css :preset-name)} (:name size-preset)]]

                  (let [preset-match (and (= (:width size-preset) (d/parse-integer (:width values) 0))
                                          (= (:height size-preset) (d/parse-integer (:height values) 0)))]
                    [:li {:key (:name size-preset)
                          :class (stl/css-case :dropdown-element true
                                               :match preset-match)
                          :data-width (str (:width size-preset))
                          :data-height (str (:height size-preset))
                          :on-click on-preset-selected}
                     [:div {:class (stl/css :name-wrapper)}
                      [:span {:class (stl/css :preset-name)} (:name size-preset)]
                      [:span {:class (stl/css :preset-size)} (:width size-preset) " x " (:height size-preset)]]
                     (when preset-match
                       [:span {:class (stl/css :check-icon)} deprecated-icon/tick])]))))]]]]

        [:& radio-buttons {:selected (or (d/name orientation) "")
                           :on-change on-orientation-change
                           :name "frame-orientation"
                           :wide true
                           :class (stl/css :radio-buttons)}
         [:& radio-button {:icon i/size-vertical
                           :value "vert"
                           :id "size-vertical"}]
         [:& radio-button {:icon i/size-horizontal
                           :value "horiz"
                           :id "size-horizontal"}]]
        [:> icon-button*
         {:variant "ghost"
          :aria-label (tr "workspace.options.fit-content")
          :on-pointer-down handle-fit-content
          :icon i/fit-content}]])

     (when (options :size)
       [:div {:class (stl/css :size)}
        (if token-numeric-inputs
          [:*
           [:div {:class (stl/css-case :width true
                                       :with-keyframe keyed?
                                       :disabled disabled-width-sizing?)}
            [:> numeric-input-wrapper*
             {:disabled disabled-width-sizing?
              :on-change on-width-change
              :on-detach on-detach-token
              :icon i/character-w
              :min 0.01
              :attr :width
              :property (tr "workspace.options.width")
              :applied-token (get applied-tokens :width)
              :placeholder (if (or (= :multiple (get applied-tokens :width))
                                   (= :multiple (get values :width)))
                             (tr "settings.multiple") "--")
              :value (get values :width)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:width]}])]

           [:div {:class (stl/css-case :height true
                                       :with-keyframe keyed?
                                       :disabled disabled-height-sizing?)}
            [:> numeric-input-wrapper*
             {:disabled disabled-height-sizing?
              :on-change on-height-change
              :on-detach on-detach-token
              :min 0.01
              :icon i/character-h
              :attr :height
              :align :right
              :property (tr "workspace.options.height")
              :applied-token (get applied-tokens :height)
              :value (get values :height)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:height]}])]]

          [:*
           [:div {:class (stl/css-case :width true
                                       :with-keyframe keyed?
                                       :disabled disabled-width-sizing?)
                  :title (tr "workspace.options.width")}
            [:span {:class (stl/css :icon-text)} "W"]
            [:> deprecated-input/numeric-input*
             {:min 0.01
              :no-validate true
              :placeholder (if (= :multiple (:width values)) (tr "settings.multiple") "--")
              :on-change on-width-change
              :is-disabled disabled-width-sizing?
              :class (stl/css :numeric-input)
              :value (:width values)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:width]}])]
           [:div {:class (stl/css-case :height true
                                       :with-keyframe keyed?
                                       :disabled disabled-height-sizing?)
                  :title (tr "workspace.options.height")}
            [:span {:class (stl/css :icon-text)} "H"]
            [:> deprecated-input/numeric-input* {:min 0.01
                                                 :no-validate true
                                                 :placeholder (if (= :multiple (:height values)) (tr "settings.multiple") "--")
                                                 :on-change on-height-change
                                                 :is-disabled disabled-height-sizing?
                                                 :class (stl/css :numeric-input)
                                                 :value (:height values)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:height]}])]])

        [:> icon-button* {:variant "ghost"
                          :tooltip-placement "top-left"
                          :icon (if proportion-lock "lock" "unlock")
                          :class (stl/css-case :selected (true? proportion-lock))
                          :disabled (= proportion-lock :multiple)
                          :aria-label (if proportion-lock (tr "workspace.options.size.unlock") (tr "workspace.options.size.lock"))
                          :on-click on-proportion-lock-change}]])

     (when motion-id
       [:> origin-fields* {:shape-id motion-id}])

     (when (options :position)
       [:div {:class (stl/css :position)}
        (if token-numeric-inputs
          [:*
           [:div {:class (stl/css-case :x-position true
                                       :with-keyframe keyed?
                                       :disabled disabled-position?)}
            [:> numeric-input-wrapper*
             {:disabled disabled-position?
              :on-change on-pos-x-change
              :on-detach on-detach-token
              :icon i/character-x
              :attr :x
              :property (tr "workspace.options.x")
              :applied-token (get applied-tokens :x)
              :placeholder (if (or (= :multiple (get applied-tokens :x))
                                   (= :multiple (get values :x)))
                             (tr "settings.multiple") "--")
              :value (get values :x)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:x]}])]
           [:div {:class (stl/css-case :y-position true
                                       :with-keyframe keyed?
                                       :disabled disabled-position?)}
            [:> numeric-input-wrapper*
             {:disabled disabled-position?
              :on-change on-pos-y-change
              :on-detach on-detach-token
              :icon i/character-y
              :attr :y
              :align :right
              :property (tr "workspace.options.y")
              :applied-token (get applied-tokens :y)
              :placeholder (if (or (= :multiple (get applied-tokens :y))
                                   (= :multiple (get values :y)))
                             (tr "settings.multiple") "--")
              :value (get values :y)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:y]}])]]

          [:*
           [:div {:class (stl/css-case :x-position true
                                       :with-keyframe keyed?
                                       :disabled disabled-position?)
                  :title (tr "workspace.options.x")}
            [:span {:class (stl/css :icon-text)} "X"]
            [:> deprecated-input/numeric-input* {:no-validate true
                                                 :placeholder (if (= :multiple (:x values)) (tr "settings.multiple") "--")
                                                 :on-change on-pos-x-change
                                                 :is-disabled disabled-position?
                                                 :class (stl/css :numeric-input)
                                                 :value (:x values)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:x]}])]

           [:div {:class (stl/css-case :y-position true
                                       :with-keyframe keyed?
                                       :disabled disabled-position?)
                  :title (tr "workspace.options.y")}
            [:span {:class (stl/css :icon-text)} "Y"]
            [:> deprecated-input/numeric-input* {:no-validate true
                                                 :placeholder (if (= :multiple (:y values)) (tr "settings.multiple") "--")
                                                 :disabled disabled-position?
                                                 :on-change on-pos-y-change
                                                 :class (stl/css :numeric-input)
                                                 :value (:y values)}]
            (when keyed?
              [:> keyframe-diamond* {:properties [:y]}])]])])

     (when keyed?
       [:> scale-fields* {:shape-ids motion-ids}])

     (when (or (options :rotation) (options :radius))
       [:div {:class (stl/css :rotation-radius)}
        (when (options :rotation)
          (if token-numeric-inputs
            [:div {:class (stl/css-case :rotation true
                                        :with-keyframe keyed?)}
             [:> numeric-input-wrapper*
              {:on-change on-rotation-change
               :on-detach on-detach-token
               :icon i/rotation
               :min -359
               :max 359
               :attr :rotation
               :property (tr "workspace.options.rotation")
               :applied-token (get applied-tokens :rotation)
               :placeholder (if (or (= :multiple (get applied-tokens :rotation))
                                    (= :multiple (get values :rotation)))
                              (tr "settings.multiple") "--")
               :value (get values :rotation)}]
             (when keyed?
               [:> keyframe-diamond* {:properties [:rotation]}])]
            [:div {:class (stl/css-case :rotation true
                                        :with-keyframe keyed?)
                   :title (tr "workspace.options.rotation")}
             [:span {:class (stl/css :icon)} deprecated-icon/rotation]
             [:> deprecated-input/numeric-input*
              {:no-validate true
               :min -359
               :max 359
               :data-wrap true
               :placeholder (if (= :multiple (:rotation values)) (tr "settings.multiple") "--")
               :on-change on-rotation-change
               :class (stl/css :numeric-input)
               :value (:rotation values)}]
             (when keyed?
               [:> keyframe-diamond* {:properties [:rotation]}])]))

        (when (options :radius)
          [:> border-radius-menu* {:class (stl/css :border-radius)
                                   :ids ids
                                   :values values
                                   :applied-tokens applied-tokens}])])

     (when (options :tilt)
       (let [rx (shown-3d :rotate-x)
             ry (shown-3d :rotate-y)]
         [:div {:class (stl/css :tilt)}
          (for [[attr value label icon on-change] [[:rotate-x rx (tr "workspace.options.rotate-x") "X°" on-rotate-x-change]
                                                   [:rotate-y ry (tr "workspace.options.rotate-y") "Y°" on-rotate-y-change]]]
            (if token-numeric-inputs
              ;; in motion mode a field with its diamond, as the rotation is
              [:div {:key (name attr)
                     :class (stl/css-case :rotate-axis-tokens (not keyed?)
                                          :rotate-axis keyed?
                                          :with-keyframe keyed?
                                          :kept-3d kept-3d?)}
               [:> numeric-input-wrapper*
                {:on-change on-change
                 :on-detach on-detach-token
                 :text-icon icon
                 :min -360
                 :max 360
                 :attr attr
                 :property label
                 :applied-token (get applied-tokens attr)
                 :placeholder (if (or (= :multiple (get applied-tokens attr)) (= :multiple value))
                                (tr "settings.multiple") "--")
                 :value (if (= :multiple value) value (or value 0))}]
               (when keyed?
                 [:> keyframe-diamond* {:properties [attr]}])]
              [:div {:key (name attr)
                     :class (stl/css-case :rotate-axis true
                                          :with-keyframe keyed?
                                          :kept-3d kept-3d?)
                     :title label}
               [:span {:class (stl/css :icon-text)} icon]
               [:> deprecated-input/numeric-input*
                {:no-validate true
                 :min -360
                 :max 360
                 :placeholder (if (= :multiple value) (tr "settings.multiple") "--")
                 :on-change on-change
                 :class (stl/css :numeric-input)
                 :value (if (= :multiple value) value (or value 0))}]
               (when keyed?
                 [:> keyframe-diamond* {:properties [attr]}])]))
          [:> tilt-tool* {:rotate-x rx
                          :rotate-y ry
                          :rotation (get values :rotation)
                          :translate-z (shown-3d :translate-z)
                          :backface-hidden (:backface-hidden values)
                          :tilt-origin (get values :tilt-origin)
                          :preserve-depth (when (seq space-ids) (get values :preserve-depth))
                          :space? (seq space-ids)
                          :on-tilt on-tilt-drag
                          :on-drag-start on-tilt-drag-start
                          :on-drag-end on-tilt-drag-end
                          :on-axis-change on-tilt-change
                          :on-rotation-change on-rotation-change
                          :on-backface-change on-backface-change
                          :on-preserve-change on-preserve-change
                          :on-origin-change on-origin-change
                          :space-ids space-ids
                          :on-unflatten on-unflatten}]]))

     (when (options :tilt)
       (let [z (shown-3d :translate-z)]
         [:div {:class (stl/css :depth)}
          (if token-numeric-inputs
            [:div {:class (stl/css-case :rotate-axis-tokens (not keyed?)
                                        :rotate-axis keyed?
                                        :with-keyframe keyed?
                                        :kept-3d kept-3d?)}
             [:> numeric-input-wrapper*
              {:on-change on-depth-change
               :on-detach on-detach-token
               :text-icon "Z"
               :attr :translate-z
               :property (tr "workspace.options.depth")
               :applied-token (get applied-tokens :translate-z)
               :placeholder (if (or (= :multiple (get applied-tokens :translate-z)) (= :multiple z))
                              (tr "settings.multiple") "--")
               :value (if (= :multiple z) z (or z 0))}]
             (when keyed?
               [:> keyframe-diamond* {:properties [:translate-z]}])]
            [:div {:class (stl/css-case :rotate-axis true
                                        :with-keyframe keyed?
                                        :kept-3d kept-3d?)
                   :title (tr "workspace.options.depth")}
             [:span {:class (stl/css :icon-text)} "Z"]
             [:> deprecated-input/numeric-input*
              {:no-validate true
               :placeholder (if (= :multiple z) (tr "settings.multiple") "--")
               :on-change on-depth-change
               :class (stl/css :numeric-input)
               :value (if (= :multiple z) z (or z 0))}]
             [:span {:class (stl/css :origin-unit)} "px"]
             (when keyed?
               [:> keyframe-diamond* {:properties [:translate-z]}])])
          (when (seq space-ids)
            [:div {:class (stl/css :preserve-depth)
                   :title (tr "workspace.options.preserve-3d.hint")}
             [:> checkbox* {:id "preserve-3d"
                            :label (tr "workspace.options.preserve-3d")
                            :checked (true? (get values :preserve-depth))
                            :on-change on-preserve-check}]])
          (when (or stored-shows? stored-hidden?)
            (let [label (if stored-shows?
                          (tr "workspace.options.tilt-hidden.hide")
                          (tr "workspace.options.tilt-hidden.show"))]
              ;; placed by a wrapper: the tooltip wraps the button itself
              [:div {:class (stl/css :hide-3d)}
               [:> icon-button* {:variant "ghost"
                                 :icon (if stored-shows? i/shown i/hide)
                                 :aria-label label
                                 :aria-pressed (not stored-shows?)
                                 :data-testid "hide-3d"
                                 :on-click on-hide-3d}]]))
          (when (seq space-ids)
            [:> flat-space-note* {:ids space-ids
                                  :class (stl/css :flat-note-row)
                                  :on-fix on-unflatten}])]))

     (when (or (options :clip-content) (options :show-in-viewer))
       [:div {:class (stl/css :clip-show)}
        (when (options :clip-content)
          [:div {:class (stl/css :clip-content)}
           [:input {:type "checkbox"
                    :id "clip-content"
                    :ref clip-content-ref
                    :class (stl/css :clip-content-input)
                    :checked (not (:show-content values))
                    :on-change on-change-clip-content}]

           [:label {:for "clip-content"
                    :title (tr "workspace.options.clip-content")
                    :class (stl/css-case  :clip-content-label true
                                          :selected (not (:show-content values)))}

            [:> icon* {:icon-id i/clip-content}]]])
        (when (options :show-in-viewer)
          [:div {:class (stl/css :show-in-viewer)}
           [:input {:type "checkbox"
                    :id "show-in-viewer"
                    :ref show-in-viewer-ref
                    :class (stl/css :clip-content-input)
                    :checked (not (:hide-in-viewer values))
                    :on-change on-change-show-in-viewer}]

           [:label {:for "show-in-viewer"
                    :title (tr "workspace.options.show-in-viewer")
                    :class (stl/css-case  :clip-content-label true
                                          :selected (not (:hide-in-viewer values)))}
            [:> icon* {:icon-id i/play}]]])])

     ;; every board, closed while it sees nothing in 3D
     (when (and (options :perspective) (seq board-ids))
       [:div {:class (stl/css :perspective)}
        [:div {:class (stl/css :scene-header)}
         [:button {:type "button"
                   :class (stl/css :scene-toggle)
                   :aria-expanded scene-shown?
                   :on-click (if scene-used? toggle-scene toggle-idle-scene)}
          [:> icon* {:icon-id (if scene-shown? i/arrow-down i/arrow-right)
                     :size "s"
                     :class (stl/css :scene-arrow)}]
          [:span {:class (stl/css :transform-title)} (tr "workspace.options.scene")]]]
        (when scene-shown?
          [:*
           ;; until a layer of it leaves the plane
           (when-not holds-tilt?
             [:p {:class (stl/css :scene-hint)} (tr "workspace.options.scene.hint")])
           (if token-numeric-inputs
             ;; one field: its name, as wide as it is (the text icon of the
             ;; input squeezes it), the input and, in motion mode, the
             ;; diamond
             [:div {:class (stl/css :perspective-tokens :perspective-field :with-keyframe)}
              [:span {:class (stl/css :icon-text)} (tr "workspace.options.perspective")]
              [:> numeric-input-wrapper*
               {:class (stl/css :perspective-number)
                :on-change on-perspective-change
                :on-detach on-detach-token
                :min gtl/min-perspective
                :max gtl/max-perspective
                :attr :perspective
                :disabled orthographic?
                :property (tr "workspace.options.perspective")
                :applied-token (get applied-tokens :perspective)
                :placeholder (if (= :multiple (:perspective values))
                               (tr "settings.multiple")
                               (str gtl/default-perspective))
                ;; the distance it sees from, the default without one of its own
                :value (let [v (:perspective values)] (cond (number? v) v (not= :multiple v) gtl/default-perspective))}]
              (when camera-keys?
                [:> keyframe-diamond* {:properties [:perspective]}])]
             [:div {:class (stl/css-case :perspective-input true
                                         :with-keyframe keyed?)
                    :title (tr "workspace.options.perspective")}
              [:span {:class (stl/css :icon-text)} (tr "workspace.options.perspective")]
              [:> deprecated-input/numeric-input*
               {:no-validate true
                :min gtl/min-perspective
                :max gtl/max-perspective
                :placeholder (if (= :multiple (:perspective values))
                               (tr "settings.multiple")
                               (str gtl/default-perspective))
                :on-change on-perspective-change
                :is-disabled orthographic?
                :class (stl/css :numeric-input)
                :value (when (number? (:perspective values)) (:perspective values))}]
              (when camera-keys?
                [:> keyframe-diamond* {:properties [:perspective]}])])

           ;; the same, near to far, on a slider whose ends follow the boards
           [:> perspective-slider* {:ids board-ids
                                    :value (:perspective values)
                                    :disabled orthographic?
                                    :token (get applied-tokens :perspective)
                                    :on-change on-perspective-change
                                    :on-detach on-detach-token}]

           ;; the vanishing point, in percent of the board
           (for [[attr label icon on-change] [[:perspective-x (tr "workspace.options.vanishing-point-x") "X" on-vanishing-x-change]
                                              [:perspective-y (tr "workspace.options.vanishing-point-y") "Y" on-vanishing-y-change]]]
             (let [value (get values attr)]
               [:div {:key (name attr)
                      :class (stl/css-case :vanishing-axis true
                                           :vanishing-y (= :perspective-y attr)
                                           :with-keyframe keyed?)
                      :title label}
                [:span {:class (stl/css :icon-text)} icon]
                [:> deprecated-input/numeric-input*
                 {:no-validate true
                  :is-nillable true
                  :min -1000
                  :max 1000
                  :aria-label label
                  :placeholder (if (= :multiple value) (tr "settings.multiple") "50")
                  :on-change on-change
                  :is-disabled orthographic?
                  :class (stl/css :numeric-input)
                  :value (when (number? value) (mth/precision (* 100 value) 2))}]
                [:span {:class (stl/css :origin-unit)} "%"]
                (when camera-keys?
                  [:> keyframe-diamond* {:properties [attr]}])]))

           ;; seen without perspective, as from afar: isometric drawings
           [:div {:class (stl/css :orthographic)
                  :title (tr "workspace.options.orthographic.hint")}
            [:> checkbox* {:id "orthographic"
                           :label (tr "workspace.options.orthographic")
                           :checked orthographic?
                           :on-change on-orthographic-change}]]

           ;; where its camera is and looks
           [:> camera-menu* {:ids board-ids :values values}]

           ;; the light of its layers in 3D and their depth cues
           [:> scene-menu* {:ids board-ids :values values}]])])]))

(mf/defc measures-menu*
  "The measures of the selected shapes and, in motion mode, their
  animations: after the measures, as the headed sections come, so the
  rows above keep reading as the shape's own."
  [{:keys [ids shapes] :as props}]
  (let [motion-mode? (mf/use-ctx ctx/motion-mode?)]
    [:*
     [:> measures-section* props]
     (when ^boolean motion-mode?
       [:> outline-row* {:shapes shapes}])
     (when ^boolean motion-mode?
       [:> animations-menu* {:ids ids :shapes shapes}])
     (when ^boolean motion-mode?
       [:> follow-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> path-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> reach-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> links-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> wiggle-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> audio-menu* {:ids ids}])
     (when ^boolean motion-mode?
       [:> audio-effects-menu*])]))
