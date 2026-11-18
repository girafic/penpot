; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.viewport.widgets
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.types.component :as ctk]
   [app.common.types.container :as ctn]
   [app.common.types.shape-tree :as ctt]
   [app.common.types.shape.layout :as ctl]
   [app.common.uuid :as uuid]
   [app.main.data.common :as dcm]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.features :as features]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.streams :as ms]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.main.ui.hooks :as hooks]
   [app.main.ui.workspace.timeline.keys :as tlk]
   [app.main.ui.workspace.viewport.rulers :as rulers]
   [app.main.ui.workspace.viewport.utils :as vwu]
   [app.util.audio :as audio]
   [app.util.debug :as dbg]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [app.util.timers :as ts]
   [cuerdas.core :as str]
   [goog.events :as events]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private ref:animated-boards
  "Ids of the boards of the page that play an animation, theirs or the
  one of component copies in them (see `dwa/animated-board-ids`), worked
  out again only when the page or the files change."
  (let [last (volatile! nil)]
    (l/derived (fn [state]
                 (let [page  (dsh/lookup-page state)
                       files (dsh/lookup-libraries state)
                       [page' files' ids] @last]
                   (if (and (identical? page page') (identical? files files'))
                     ids
                     (let [ids (dwa/animated-board-ids page files)]
                       (vreset! last [page files ids])
                       ids))))
               st/state =)))

(def ^:private ref:playing-board
  "The board whose animation plays on the canvas, if any."
  (l/derived (fn [anim]
               (when (:playing? anim)
                 (dm/get-in anim [:preview :board-id])))
             refs/workspace-animation =))

(mf/defc pixel-grid*
  [{:keys [vbox zoom clip-rulers] :or {clip-rulers false}}]
  (let [page         (mf/deref refs/workspace-page)
        custom-color (:pixel-grid-color page)
        custom-alpha (:pixel-grid-opacity page)
        debug?       (dbg/enabled? :pixel-grid)
        stroke       (cond
                       debug?         "red"
                       custom-color   custom-color
                       :else          "var(--status-color-info-500)")
        opacity      (cond
                       debug?              1
                       (some? custom-alpha) custom-alpha
                       :else               0.2)]
    [:g.pixel-grid
     [:defs
      [:pattern {:id "pixel-grid"
                 :viewBox "0 0 1 1"
                 :width 1
                 :height 1
                 :pattern-units "userSpaceOnUse"}
       [:path {:d "M 1 0 L 0 0 0 1"
               :style {:fill "none"
                       :stroke stroke
                       :stroke-opacity opacity
                       :stroke-width (str (/ 1 zoom))}}]]]
     (when clip-rulers
       [:> rulers/rulers-clip-path* {:id "clip-pixel-grid" :vbox vbox :zoom zoom}])
     [:rect {:x (:x vbox)
             :y (:y vbox)
             :width (:width vbox)
             :height (:height vbox)
             :fill (str "url(#pixel-grid)")
             :clip-path (when clip-rulers "url(#clip-pixel-grid)")
             :style {:pointer-events "none"}}]]))

(mf/defc cursor-tooltip*
  [{:keys [zoom tooltip]}]
  (let [coords (some-> (hooks/use-rxsub ms/mouse-position)
                       (gpt/divide (gpt/point zoom zoom)))
        pos-x (- (:x coords) 100)
        pos-y (+ (:y coords) 30)]
    [:g {:transform (str "translate(" pos-x "," pos-y ")")}
     [:foreignObject {:width 200 :height 100 :style {:text-align "center"}}
      [:span tooltip]]]))

(mf/defc selection-rect*
  {:wrap [mf/memo]}
  [{:keys [data zoom]}]
  (when data
    [:rect.selection-rect
     {:x (:x data)
      :y (:y data)
      :data-testid "workspace-selection-rect"
      :width (:width data)
      :height (:height data)
      :style {;; Primary with 0.1 opacity
              :fill "var(--color-accent-tertiary-muted)"
              :stroke "var(--color-accent-tertiary)"
              :stroke-width (/ 1 zoom)}}]))


(defn use-title-hover
  "The handlers of the pointer entering and leaving the title of the board
  `frame-id`, which tell `on-frame-enter` and `on-frame-leave` its id. A
  title that goes while the pointer is on it (zoomed out until it is too
  narrow to draw, a small board deselected) gets no pointer-leave from
  the browser: it tells `on-frame-leave` as it goes, else the board kept
  its hover outline."
  [frame-id on-frame-enter on-frame-leave]
  (let [hovered-ref (mf/use-ref false)

        on-enter
        (mf/use-fn
         (mf/deps frame-id on-frame-enter)
         (fn [_]
           (mf/set-ref-val! hovered-ref true)
           (on-frame-enter frame-id)))

        on-leave
        (mf/use-fn
         (mf/deps frame-id on-frame-leave)
         (fn [_]
           (mf/set-ref-val! hovered-ref false)
           (on-frame-leave frame-id)))]

    (mf/with-effect [frame-id on-frame-leave]
      (fn []
        (when (mf/ref-val hovered-ref)
          (mf/set-ref-val! hovered-ref false)
          (on-frame-leave frame-id))))

    [on-enter on-leave]))

(mf/defc frame-title*
  {::mf/wrap [mf/memo
              #(mf/deferred % ts/raf)]
   ::mf/forward-ref true}
  [{:keys [frame zoom is-selected is-show-artboard-names is-show-id is-grid-edition is-animated
           is-playing on-frame-enter on-frame-leave on-frame-select]} external-ref]
  (let [workspace-read-only? (mf/use-ctx ctx/workspace-read-only?)

        ;; Note that we don't use mf/deref to avoid a repaint dependency here
        objects (deref refs/workspace-page-objects)

        color (if is-selected
                (if (or (ctn/in-any-component? objects frame) (ctk/is-variant-container? frame))
                  "var(--assets-component-hightlight)"
                  "var(--color-accent-tertiary)")
                "#8f9da3") ;; TODO: Set this color on the DS

        blocked? (:blocked frame)

        on-pointer-down
        (mf/use-fn
         (mf/deps (:id frame) on-frame-select workspace-read-only? blocked?)
         (fn [event]
           (when (and (dom/left-mouse? event)
                      (or (not blocked?) workspace-read-only?))
             (dom/prevent-default event)
             (dom/stop-propagation event)
             (on-frame-select event (:id frame)))))

        on-context-menu
        (mf/use-fn
         (mf/deps frame workspace-read-only?)
         (fn [bevent]
           (let [event    (dom/event->native-event bevent)
                 position (dom/get-client-position event)]
             (dom/prevent-default event)
             (dom/stop-propagation event)
             (when-not workspace-read-only?
               (st/emit! (dw/show-shape-context-menu {:position position :shape frame}))))))

        [on-pointer-enter on-pointer-leave]
        (use-title-hover (:id frame) on-frame-enter on-frame-leave)

        main-instance?   (ctk/main-instance? frame)
        is-variant?      (:is-variant-container frame)

        use-width?        (vwu/title-transform-use-width? frame)

        text-width       (* (if use-width? (:width frame) (:height frame)) zoom)
        show-icon?       (and (or (:use-for-thumbnail frame) is-grid-edition main-instance? is-variant?)
                              (not (<= text-width 15)))
        text-pos-x       (if show-icon? 15 0)
        ;; An animated board shows so at the right end of its title,
        ;; where, while it is selected or plays, a button plays and stops
        ;; its animation (see `dwa/toggle-board-play`), at the right edge
        ;; of the board: the handle at its corner takes a finger only
        ;; outside the board (see `selection/resize-point-handler`)
        show-motion?     (and is-animated (> text-width 40))
        show-play?       (and show-motion? (or is-selected is-playing))
        text-end         (if show-motion? (- text-width 20) text-width)

        on-play-pointer-down
        (mf/use-fn
         (mf/deps (:id frame))
         (fn [event]
           (when (dom/left-mouse? event)
             (dom/prevent-default event)
             (dom/stop-propagation event)
             ;; a page may start sound only from a user gesture: this one
             (audio/unlock!)
             (st/emit! (dwa/toggle-board-play (:id frame))))))

        edition*         (mf/use-state false)
        edition?         (deref edition*)

        local-ref        (mf/use-ref)
        ref              (d/nilv external-ref local-ref)

        frame-id  (:id frame)

        start-edit
        (mf/use-fn
         (mf/deps frame-id edition? blocked? workspace-read-only?)
         (fn []
           (when (and (not blocked?)
                      (not workspace-read-only?))
             (if (not edition?)
               (reset! edition* true)
               (st/emit! (dw/start-rename-shape frame-id))))))

        ;; a rename that ends leaves the title as the pointer does
        accept-edit
        (mf/use-fn
         (mf/deps frame-id on-pointer-leave)
         (fn []
           (let [name-input     (mf/ref-val ref)
                 name           (str/trim (dom/get-value name-input))]
             (reset! edition* false)
             (st/emit! (dw/rename-shape-or-variant frame-id name))
             (on-pointer-leave nil))))

        cancel-edit
        (mf/use-fn
         (mf/deps frame-id on-pointer-leave)
         (fn []
           (reset! edition* false)
           (st/emit! (dw/end-rename-shape frame-id nil))
           (on-pointer-leave nil)))

        on-key-down
        (mf/use-fn
         (mf/deps accept-edit cancel-edit)
         (fn [event]
           (when (kbd/enter? event) (accept-edit))
           (when (kbd/esc? event) (cancel-edit))))]

    (when (not (:hidden frame))
      [:g.frame-title {:id (dm/str "frame-title-" (:id frame))
                       :data-edit-grid is-grid-edition
                       :transform (vwu/title-transform frame zoom is-grid-edition)
                       :pointer-events (when (and (:blocked frame) (not workspace-read-only?)) "none")}
       (when show-icon?
         [:svg {:x 0
                :y -9
                :width 12
                :height 12
                :class "workspace-frame-icon"
                :style {:stroke color
                        :fill "none"}
                :visibility (if is-show-artboard-names "visible" "hidden")}
          (cond
            (:use-for-thumbnail frame) [:use {:href "#icon-boards-thumbnail"}]
            is-grid-edition            [:use {:href "#icon-grid"}]
            main-instance?             [:use {:href "#icon-component"}]
            is-variant?                [:use {:href "#icon-component"}])])

       (when show-motion?
         [:svg {:x (- text-width 16)
                :y -12
                :width 16
                :height 16
                :viewBox "0 0 16 16"
                :class (stl/css-case :frame-title-motion true
                                     :frame-title-play show-play?)
                :style {:stroke color
                        :fill "none"}
                :visibility (if is-show-artboard-names "visible" "hidden")
                :on-pointer-down (if show-play? on-play-pointer-down on-pointer-down)
                ;; a finger's press reaches it late, as no gesture of the
                ;; user (see `vtouch/use-touch-handlers`): the click of the
                ;; tap is one, which a page needs to start sound
                :on-click (when show-play? (fn [_] (audio/unlock!)))}
          [:title (cond
                    is-playing (tr "workspace.animation.stop-animation")
                    show-play? (tr "workspace.animation.play-animation")
                    :else      (tr "workspace.animation.animated-board"))]
          ;; the whole square takes the pointer, not only the strokes
          [:rect {:width 16 :height 16 :fill "transparent" :stroke "none"}]
          (cond
            is-playing [:rect {:x 4 :y 4 :width 8 :height 8 :rx 1 :fill color}]
            show-play? [:use {:href "#icon-play"}]
            :else      [:use {:href "#icon-motion"}])])

       (if ^boolean edition?
         ;; Case when edition? is true
         [:foreignObject {:x text-pos-x
                          :y -15
                          :width (max 0 (- text-end text-pos-x))
                          :height 22
                          :class (stl/css :frame-title-wrapper)
                          :style {:fill color}
                          :visibility (if is-show-artboard-names "visible" "hidden")}
          [:input {:type "text"
                   :class (stl/css :frame-title-label
                                   :frame-title-input)
                   :style {:color color}
                   :auto-focus true
                   :on-key-down on-key-down
                   :ref ref
                   :default-value (:name frame)
                   :on-blur accept-edit}]]
         ;; Case when edition? is false
         [:foreignObject {:x text-pos-x
                          :y -11
                          :width (max 0 (- text-end text-pos-x))
                          :height 20
                          :class (stl/css :frame-title-wrapper)
                          :style {:fill color}
                          :visibility (if is-show-artboard-names "visible" "hidden")}
          [:div {:class (stl/css :frame-title-label)
                 :style {:color color}
                 :ref ref
                 :on-pointer-down on-pointer-down
                 :on-double-click start-edit
                 :on-context-menu on-context-menu
                 :on-pointer-enter on-pointer-enter
                 :on-pointer-leave on-pointer-leave}
           (if is-show-id
             (dm/str (:id frame) " - " (:name frame))
             (:name frame))]])])))

(def space-tap-ms
  "How long, at most, Space is held for a tap that plays an animated
  board (see `frame-titles*`); held longer, it only pans."
  300)

(defn space-tap-board
  "The board a tap on Space plays or stops out of the timeline: the one
  playing on the canvas, else the one animated board selected (its title
  shows the play button); nil when none."
  [selected animated playing]
  (or playing
      (when (= 1 (count selected))
        (let [id (first selected)]
          (when (contains? animated id)
            id)))))

(def ^:private min-title-px
  "A board narrower than this on the screen draws no title: it would show
  next to nothing of its name (its icon goes below 15 px too)."
  15)

(defn title-view
  "Where the boards draw their titles for the view `vbox`: the view and
  half of it round it, so that a pan brings titles in before they show;
  nil without a view (everywhere)."
  [vbox]
  (when-let [{:keys [x y width height]} vbox]
    (grc/make-rect (- x (/ width 2)) (- y (/ height 2)) (* 2 width) (* 2 height))))

(defn title-entry
  "What the title of the board `frame` needs to know whether it draws:
  where the board is, the box round its corners as they are drawn (the
  title hangs at one of them, which a turned board has out of its
  unturned `:selrect`), and how long the side its title runs along is.
  Worked out as the objects change, not at each frame of a pan."
  [frame]
  {:frame frame
   :rect  (or (grc/points->rect (:points frame)) (:selrect frame))
   :span  (if (vwu/title-transform-use-width? frame) (:width frame) (:height frame))})

(defn entry-shown?
  "Whether the board of `entry` (see `title-entry`) draws its title at
  `zoom` in the `view` of `title-view` (none: everywhere): not when out
  of it, nor when narrower on the screen than a title can show, so that
  a page of thousands of boards does not draw them all again at each
  step of a zoom. The board `selected` always shows it."
  [{:keys [rect span]} view zoom selected?]
  (boolean
   (or selected?
       (and (>= (* zoom span) min-title-px)
            (or (nil? view)
                (grc/overlaps-rects? view rect))))))

(defn title-shown?
  "Whether the title of the board `frame` draws at `zoom` in the `view`
  of `title-view` (see `entry-shown?`)."
  [frame view zoom selected?]
  (entry-shown? (title-entry frame) view zoom selected?))

(mf/defc frame-titles*
  "The titles of the boards on the page, in view; under the rulers
  (`clip-rulers`, those the render engine draws on the canvas), as the
  boards are: a title of a board that begins under a ruler showed over
  it."
  {::mf/wrap [mf/memo]}
  [{:keys [objects base-objects zoom vbox selected focus is-show-artboard-names
           on-frame-enter on-frame-leave on-frame-select clip-rulers]}]
  (let [selected       (or selected #{})
        ;; once a render, not once a board
        view           (mf/with-memo [vbox] (title-view vbox))
        show-ids?      (dbg/enabled? :shape-titles)
        frame-ids      (mf/with-memo [base-objects]
                         (vec (ctt/get-frames-ids base-objects {:skip-copies? true :ignore-index? true})))
        ;; the boards that may draw a title, as the objects change: each
        ;; frame of a pan only tells which of them are in view (a page of
        ;; thousands of boards went through all of them, nested ones too)
        entries        (mf/with-memo [objects frame-ids show-ids? (when show-ids? selected)]
                         (let [shapes (into [] (keep (d/getf objects)) frame-ids)
                               shapes (if show-ids?
                                        (into (set shapes) (keep (d/getf objects)) selected)
                                        shapes)]
                           (into []
                                 (comp (remove #(= (:id %) uuid/zero))
                                       (filter #(or show-ids? (= (:parent-id %) uuid/zero)))
                                       (map title-entry))
                                 shapes)))

        edition        (mf/deref refs/selected-edition)
        grid-edition?  (ctl/grid-layout? objects edition)

        motion?        (features/use-feature "animation/v1")
        animated       (mf/deref ref:animated-boards)
        playing        (mf/deref ref:playing-board)
        tap-board      (when motion? (space-tap-board selected animated playing))]

    ;; Out of the timeline, a tap on Space plays the board or stops it as
    ;; the button in its title does; held, or with the pointer pressed
    ;; meanwhile, Space still pans. In the timeline Space plays itself.
    (mf/with-effect [tap-board]
      (when (some? tap-board)
        (let [down-at (volatile! nil)
              keys
              [(events/listen js/window "keydown"
                              (fn [event]
                                (when (tlk/plain-space? event)
                                  (vreset! down-at (js/Date.now))))
                              true)
               (events/listen js/window "pointerdown"
                              (fn [_] (vreset! down-at nil))
                              true)
               (events/listen js/window "keyup"
                              (fn [event]
                                (when-let [at @down-at]
                                  (vreset! down-at nil)
                                  (when (and (tlk/space? event)
                                             (< (- (js/Date.now) at) space-tap-ms)
                                             (not (tlk/editing-text? event))
                                             (not (dwa/motion-mode? @st/state)))
                                    (audio/unlock!)
                                    (st/emit! (dwa/toggle-board-play tap-board)))))
                              true)]]
          #(run! events/unlistenByKey keys))))

    [:g.frame-titles.blurrable {:clip-path (when clip-rulers "url(#clip-frame-titles)")}
     (when clip-rulers
       [:> rulers/rulers-clip-path* {:id "clip-frame-titles" :vbox vbox :zoom zoom}])
     (for [{:keys [frame] :as entry} entries
           :let [id (:id frame)]
           :when (and (or (empty? focus) (contains? focus id))
                      (entry-shown? entry view zoom (contains? selected id)))]
       [:> frame-title* {:key (dm/str "frame-title-" id)
                         :frame frame
                         :zoom zoom
                         :is-selected (contains? selected id)
                         :is-show-artboard-names is-show-artboard-names
                         :is-show-id show-ids?
                         :is-grid-edition (and (= id edition) grid-edition?)
                         :is-animated (and motion? (contains? animated id))
                         :is-playing (= id playing)
                         :on-frame-enter on-frame-enter
                         :on-frame-leave on-frame-leave
                         :on-frame-select on-frame-select}])]))

(mf/defc frame-flow*
  [{:keys [flow frame is-selected zoom on-frame-enter on-frame-leave on-frame-select]}]
  (let [x         (dm/get-prop frame :x)
        y         (dm/get-prop frame :y)
        pos       (gpt/point x (- y (/ 35 zoom)))

        frame-id  (:id frame)
        flow-name (:name flow)

        on-pointer-down
        (mf/use-fn
         (mf/deps frame-id on-frame-select)
         (fn [event]
           (let [params {:section "interactions"
                         :frame-id frame-id}]
             (when (dom/left-mouse? event)
               (dom/prevent-default event)
               (dom/stop-propagation event)
               (st/emit! (dcm/go-to-viewer params))))))

        on-pointer-enter
        (mf/use-fn
         (mf/deps frame-id on-frame-enter)
         (fn [_]
           (when (fn? on-frame-enter)
             (on-frame-enter frame-id))))

        on-pointer-leave
        (mf/use-fn
         (mf/deps frame-id on-frame-leave)
         (fn [_]
           (when (fn? on-frame-leave)
             (on-frame-leave frame-id))))]

    [:foreignObject {:x 0
                     :y -15
                     :width 100000
                     :height 24
                     :transform (vwu/text-transform pos zoom)}
     [:div {:class (stl/css :frame-flow-badge-wrapper)}
      [:div {:class (stl/css-case :frame-flow-badge-content true
                                  :selected is-selected)
             :on-pointer-down on-pointer-down
             :on-pointer-enter on-pointer-enter
             :on-pointer-leave on-pointer-leave}
       [:> icon* {:icon-id i/play
                  :size "s"}]
       [:span flow-name]]]]))

(mf/defc frame-flows*
  [{:keys [flows objects zoom selected on-frame-enter on-frame-leave on-frame-select]}]
  [:g.frame-flows
   (for [[flow-id flow] flows]
     (let [frame    (get objects (:starting-frame flow))
           frame-id (dm/get-prop frame :id)]
       [:> frame-flow* {:key (dm/str frame-id "-" flow-id)
                        :flow flow
                        :frame frame
                        :is-selected (contains? selected frame-id)
                        :zoom zoom
                        :on-frame-enter on-frame-enter
                        :on-frame-leave on-frame-leave
                        :on-frame-select on-frame-select}]))])

(mf/defc button-add*
  [{:keys [shape zoom on-click]}]
  (let [{:keys [x2 y2 height]} (:selrect shape)

        center-x (+ x2 (/ 22 zoom))
        center-y (- y2 (/ height 2))

        rect-x   (- center-x (/ 16 zoom))
        rect-y   (- center-y (/ 16 zoom))
        rect-sz  (/ 32 zoom)
        rect-r   (/ 8 zoom)

        icon-x   (- center-x (/ 8 zoom))
        icon-y   (- center-y (/ 8 zoom))
        icon-sz  (/ 16 zoom)

        handle-click
        (mf/use-fn
         (mf/deps on-click)
         #(when (fn? on-click)
            (on-click)))]

    [:g {:class (stl/css :button-add-wrapper)
         :on-click handle-click}
     [:rect {:x rect-x
             :y rect-y
             :width rect-sz
             :height rect-sz
             :rx rect-r
             :ry rect-r}]
     [:use {:class (stl/css :button-add-icon)
            :x icon-x
            :y icon-y
            :width icon-sz
            :height icon-sz
            :href "#icon-add"}]]))
