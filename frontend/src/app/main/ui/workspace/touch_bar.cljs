;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.touch-bar
  "On a device used with a finger or a pen (see `touch/touch-ui?`), the
  keys it has no keyboard for, over the canvas: Shift, Alt and the
  command key held until let go (see `kbd/latch!`), undo and redo, delete
  while something is selected (shapes, the points of a path, a guide a
  finger tapped), on a tablet in a narrow window the
  buttons of the panels that float over the canvas (see
  `app.main.data.workspace.compact`), all of the UI shown or hidden, and,
  once a pen was used, whether a finger alone moves the canvas (see
  `touch/fingers-pan?`). A finger drags the bar anywhere on the screen,
  where it stays on this device, and a button of its own turns it
  upright or back (see `vertical-key`). And what is edited, the text on the
  canvas or a field of a panel, shown above the keyboard of the screen
  as it opens."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.common.math :as mth]
   [app.config :as cf]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.compact :as dwc]
   [app.main.data.workspace.path :as drp]
   [app.main.data.workspace.touch :as dwt]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.main.ui.hooks :as hooks]
   [app.util.globals :as g]
   [app.util.i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [app.util.touch :as touch]
   [rumext.v2 :as mf]))

(defn modifier-keys
  "The keys the bar holds, on a Mac (and an iPad) or not: what it
  latches, the `:key` of its events, its `:label` and its `:name`, and
  the `:icon` that draws its sign (a sign of a font looks different on
  each system), if any: the others show their label."
  [mac?]
  [{:latch :shift :key "Shift" :label "⇧" :icon i/shift :name "Shift"}
   (if mac?
     {:latch :alt :key "Alt" :label "⌥" :icon i/option :name "Option"}
     {:latch :alt :key "Alt" :label "Alt" :name "Alt"})
   (if mac?
     {:latch :meta :key "Meta" :label "⌘" :icon i/command :name "Command"}
     {:latch :ctrl :key "Control" :label "Ctrl" :name "Ctrl"})])

(defn- hold!
  "The modifier `latch` (its `key`) held, or let go: for what reads the
  events and for what follows the keys (`app.main.streams`). Alt shows
  the measures too, as its key does (the shortcut `:show-measure`,
  which hears the keys of a keyboard only)."
  [latch key on?]
  (kbd/latch! latch on?)
  (st/emit! (kbd/->KeyboardEvent (if on? :down :up) key
                                 (kbd/latched? :shift) (kbd/latched? :ctrl)
                                 (kbd/latched? :alt) (kbd/latched? :meta)
                                 (kbd/latched? (if (cf/check-platform? :macos) :meta :ctrl))
                                 false nil))
  (when (= latch :alt)
    (st/emit! (dw/toggle-distances-display on?))))

(defn- edited-bottom
  "Where what is edited ends on screen: the caret, else the editor."
  [^js active]
  (let [selection (.getSelection g/global)
        caret     (when (and (some? selection) (pos? (.-rangeCount selection)))
                    (.getBoundingClientRect (.getRangeAt selection 0)))]
    (if (and (some? caret) (pos? (.-height caret)))
      (.-bottom caret)
      (.-bottom (.getBoundingClientRect active)))))

(defn- scroller
  "The nearest element round `node` that scrolls what it holds up and
  down."
  [^js node]
  (loop [^js node (some-> node .-parentElement)]
    (when (some? node)
      (if (contains? #{"auto" "scroll"} (.-overflowY (.getComputedStyle g/window node)))
        node
        (recur (.-parentElement node))))))

(defn- scrollers
  "The elements round `field` that scroll it above the keyboard of the
  screen, the nearest first: the nearest that scrolls up and down, and
  round it those that move the whole of a panel (`data-keyboard-scroll`:
  the pages and the layers, which the keyboard covers below a short
  list of pages)."
  [^js field]
  (when-let [^js near (scroller field)]
    (loop [^js node (.-parentElement near)
           boxes    [near]]
      (if-let [^js outer (some-> node (.closest "[data-keyboard-scroll]"))]
        (recur (.-parentElement outer) (conj boxes outer))
        boxes))))

(defn- give-room!
  "Room below what `box` holds for it to scroll `room` px from its top,
  while the keyboard is up (see `drop-keyboard-room!`): by a padding at
  its end, or for what moves a whole panel (`data-keyboard-scroll`) by
  `--keyboard-room`, as high an empty space after what it holds (as high
  as it, that would shrink by a padding). Measured again once: what holds
  less than it shows gains only as much as the room passes that."
  [^js box room]
  (dotimes [_ 2]
    (let [short (- room (- (.-scrollHeight box) (.-clientHeight box)))]
      (when (pos? short)
        (let [extra (+ (or (some-> (.. box -dataset -keyboardRoom) js/parseFloat) 0) short)]
          (set! (.. box -dataset -keyboardRoom) (str extra))
          (if (.hasAttribute box "data-keyboard-scroll")
            (.setProperty (.-style box) "--keyboard-room" (dm/str extra "px"))
            (set! (.. box -style -paddingBlockEnd) (dm/str extra "px"))))))))

(defn- lift-field!
  "`field` up by `lift` px as what holds it scrolls: the whole of its
  panel first (see `scrollers`), then the list it is in, each with the
  room for that below what it holds, never further than where it shows
  the field (see `touch/keyboard-lift-steps`)."
  [^js field lift]
  (let [boxes (scrollers field)
        tops  (mapv #(.-top (.getBoundingClientRect ^js %)) boxes)
        steps (touch/keyboard-lift-steps (.-top (.getBoundingClientRect field)) tops lift 8)]
    (doseq [[^js box step] (map vector boxes steps)]
      (when (pos? step)
        (give-room! box (+ (.-scrollTop box) step))
        (.scrollBy box 0 step)))))

(defn- room-under-keyboard!
  "The keyboard covers the page below `visible` (px): what moves the
  whole of a panel (`data-keyboard-scroll`) gets the room to scroll up
  as far as it covers it, so a finger reaches its end above it."
  [visible]
  (doseq [^js box (array-seq (.querySelectorAll g/document "[data-keyboard-scroll]"))]
    (let [covered (- (.-bottom (.getBoundingClientRect box)) visible)]
      (when (pos? covered)
        (give-room! box covered)))))

(defn- drop-keyboard-room!
  "The keyboard gone: the room given below the fields goes too."
  []
  (doseq [^js box (array-seq (.querySelectorAll g/document "[data-keyboard-room]"))]
    (.removeAttribute box "data-keyboard-room")
    (.removeProperty (.-style box) "--keyboard-room")
    (set! (.. box -style -paddingBlockEnd) "")))

(defn- field?
  "Whether `node` is a field typed into: an input or a text area."
  [^js node]
  (contains? #{"INPUT" "TEXTAREA"} (some-> node .-tagName)))

(defn- keep-edited-visible!
  "The keyboard of the screen opened or closed (`viewport` is the part of
  the page it leaves visible): the page stays where it is, and what is
  edited moves above the keyboard: a field of a panel as what holds it
  scrolls, the text edited on the canvas as the canvas moves. The pages
  and the layers scroll up as far as it covers them meanwhile."
  [^js viewport]
  (when (pos? (.-scrollY g/global))
    (.scrollTo g/global 0 0))
  (let [active  (.-activeElement g/document)
        visible (+ (.-offsetTop viewport) (.-height viewport))
        inset   (max 0 (- (.-innerHeight g/global) visible))
        root    (.. ^js g/document -documentElement -style)]
    ;; how high the keyboard covers the page: the bar keeps above it
    (if (pos? inset)
      (.setProperty root "--keyboard-inset" (dm/str inset "px"))
      (.removeProperty root "--keyboard-inset"))
    (if (>= visible (dec (.-innerHeight g/global)))
      (drop-keyboard-room!)
      (room-under-keyboard! visible))
    (cond
      (field? active)
      (let [lift (touch/keyboard-lift (.-bottom (.getBoundingClientRect active)) visible 24)]
        (when (pos? lift)
          (lift-field! active lift)))

      (and (some? active) (true? (.-isContentEditable active)))
      (let [lift (touch/keyboard-lift (edited-bottom active) visible 24)]
        (when (pos? lift)
          (let [zoom (dm/get-in @st/state [:workspace-local :zoom] 1)]
            (st/emit! (dw/update-viewport-position {:y #(+ % (/ lift zoom))}))))))))

(def ^:private place-key
  "Where a device keeps where its touch bar was dragged to."
  ::place)

(def ^:private vertical-key
  "Where a device keeps whether its touch bar stands upright: by the edge
  of the screen a hand holds its keys as the other draws."
  ::vertical)

(defn- page-screen
  "The screen the bar is placed on, px: the window, which a fixed element
  takes its place from (on an iPad as high with its keyboard up)."
  []
  {:width  (.-innerWidth g/global)
   :height (.-innerHeight g/global)})

(defn keyboard-insets
  "What the keyboard of the screen covers of a window `inner-height` px
  high whose visual viewport (`viewport`, nil without) ends lower down
  at `offsetTop` + `height`: the room at the bottom the bar keeps clear
  of (see `touch/floating-place`)."
  [inner-height ^js viewport]
  {:bottom (if (some? viewport)
             (max 0 (- inner-height (+ (.-offsetTop viewport) (.-height viewport))))
             0)})

(defn- page-insets
  []
  (keyboard-insets (.-innerHeight g/global) (unchecked-get g/global "visualViewport")))

(defn- show-place!
  "The bar `node` at `to` (see `touch/floating-place`), by its style: React
  not at all."
  [^js node to]
  (.setProperty (.-style node) "--touch-bar-x" (:x to))
  (.setProperty (.-style node) "--touch-bar-y" (:y to)))

(defn- place-style
  [{:keys [x y]}]
  #js {"--touch-bar-x" x "--touch-bar-y" y})

(defn- use-drag-place
  "A finger on the bar `node-ref` that moves more than
  `touch/drag-slop-px` drags it (less, it taps the button under it); it
  stays where it is dropped, whole on the part of the screen the page
  shows, and is kept there as the screen turns or its keyboard opens.
  Its handlers and where it was dropped (nil: at the bottom of the
  canvas), `[place handlers]`."
  [node-ref]
  (let [place*   (hooks/use-persisted-state place-key nil)
        place    (deref place*)
        drag-ref (mf/use-ref nil)

        on-pointer-down
        (mf/use-fn
         (fn [^js event]
           (let [rect (.getBoundingClientRect ^js (mf/ref-val node-ref))]
             (mf/set-ref-val! drag-ref {:id (.-pointerId event)
                                        :x0 (.-clientX event)
                                        :y0 (.-clientY event)
                                        :rect {:left (.-left rect) :top (.-top rect)
                                               :width (.-width rect) :height (.-height rect)}}))))

        on-pointer-move
        (mf/use-fn
         (fn [^js event]
           (when-let [{:keys [id x0 y0 rect dragging]} (mf/ref-val drag-ref)]
             (when (= id (.-pointerId event))
               (let [dx (- (.-clientX event) x0)
                     dy (- (.-clientY event) y0)]
                 (when (or dragging (> (mth/hypot dx dy) touch/drag-slop-px))
                   (let [^js node (mf/ref-val node-ref)
                         to       (touch/floating-place rect dx dy (page-screen) (page-insets))]
                     (when-not dragging
                       (.setPointerCapture node id)
                       (mf/set-ref-val! drag-ref (assoc (mf/ref-val drag-ref) :dragging true)))
                     (.setAttribute node "data-placed" "true")
                     (show-place! node to)
                     (mf/set-ref-val! drag-ref (assoc (mf/ref-val drag-ref) :to to)))))))))

        on-pointer-up
        (mf/use-fn
         (fn [^js event]
           (when-let [{:keys [id dragging to]} (mf/ref-val drag-ref)]
             (when (= id (.-pointerId event))
               (mf/set-ref-val! drag-ref nil)
               (when (and dragging (some? to))
                 ;; the click it may end in taps nothing
                 (touch/swallow-next-click!)
                 (reset! place* to))))))]

    ;; whole on what the page shows as the bar grows (the delete button),
    ;; the screen turns or its keyboard opens: from where it was dropped,
    ;; which stays the choice. The keyboard of an iPad says where it ends
    ;; by a `scroll` of the visual viewport (see `touch-bar*`)
    (mf/with-layout-effect [place]
      (when-let [^js node (when (some? place) (mf/ref-val node-ref))]
        (let [^js viewport (unchecked-get g/global "visualViewport")
              keep!        (fn []
                             (when-not (:dragging (mf/ref-val drag-ref))
                               (let [rect (.getBoundingClientRect node)]
                                 (show-place! node (touch/kept-floating-place
                                                    place (.-width rect) (.-height rect)
                                                    (page-screen) (page-insets))))))
              observer     (when-let [observer-class (unchecked-get g/global "ResizeObserver")]
                             (new observer-class keep!))]
          (keep!)
          (some-> observer (.observe node))
          (.addEventListener g/global "resize" keep!)
          (some-> viewport (.addEventListener "resize" keep!))
          (some-> viewport (.addEventListener "scroll" keep!))
          (fn []
            (some-> observer (.disconnect))
            (.removeEventListener g/global "resize" keep!)
            (some-> viewport (.removeEventListener "resize" keep!))
            (some-> viewport (.removeEventListener "scroll" keep!))))))

    [place #js {:down on-pointer-down :move on-pointer-move :up on-pointer-up}]))

(mf/defc touch-bar*
  "The bar, above the palette of colors or texts when it shows,
  `palette-size` high, and above the keyboard of the screen; beside the
  `panels` that float over the canvas (`:left`, `:right`), not under
  it; where a finger dropped it otherwise. On a tablet in a narrow window
  (`compact`) it shows from the start, with the buttons of the panels.
  Over the maximized timeline (`over-all`) it floats over the whole
  window, in front of the timeline and of the window of the canvas.
  Upright, it stands at the middle of the start of the canvas until a
  finger drags it; dragged, it turns round its middle."
  [{:keys [palette-size panels compact over-all]}]
  (let [touch-ui?  (mf/deref touch/touch-ui)
        node-ref   (mf/use-ref nil)
        [place drag] (use-drag-place node-ref)
        vertical*  (hooks/use-persisted-state vertical-key false)
        vertical?  (true? (deref vertical*))
        ;; something selected, not a text in edition: it can go
        selected   (mf/deref refs/selected-shapes)
        edition    (mf/deref refs/selected-edition)
        read-only? (mf/use-ctx ctx/workspace-read-only?)
        deletable? (and (seq selected) (nil? edition) (not read-only?))
        ;; the points of a path in edition selected (its nodes, segments
        ;; or handlers): they go, as by the Delete key (see
        ;; `drp/delete-selected`), for none of the actions of the path
        ;; does it
        edit-path  (mf/deref refs/workspace-edit-path)
        points?    (and (some? edition) (not read-only?)
                        (boolean (some seq (-> (get-in edit-path [edition :selection])
                                               (select-keys [:nodes :segments :handlers])
                                               (vals)))))
        ;; a guide a finger tapped (see `viewport.guides`): it goes, as by
        ;; the Delete key while no shape is selected. Read whatever
        ;; `read-only?` says: a hook skipped as it turns (the renderer
        ;; reloading after the GPU lost its context) broke the workspace
        hovered    (mf/deref refs/workspace-guides-hover)
        guides?    (and (not read-only?) (boolean (seq hovered)))
        pen-seen?  (mf/deref touch/pen-seen)
        pan?       (mf/deref touch/fingers-pan)
        held*      (mf/use-state #{})
        held       (deref held*)
        mac?       (cf/check-platform? :macos)

        on-key
        (mf/use-fn
         (fn [event]
           (let [node  (.-currentTarget ^js event)
                 latch (keyword (.. node -dataset -latch))
                 key   (.. node -dataset -key)
                 on?   (not (kbd/latched? latch))]
             (hold! latch key on?)
             (swap! held* (if on? conj disj) latch))))]

    ;; the keyboard of the screen does not hide the text edited. iPadOS
    ;; scrolls the page up under it as it opens (its `resize`, the page
    ;; less high meanwhile), and back as the page asks: only `scroll`
    ;; comes then, with the part of the page the keyboard leaves
    (mf/with-effect []
      (when-let [viewport (unchecked-get g/global "visualViewport")]
        (let [on-change #(keep-edited-visible! viewport)]
          (.addEventListener viewport "resize" on-change)
          (.addEventListener viewport "scroll" on-change)
          (fn []
            (.removeEventListener viewport "resize" on-change)
            (.removeEventListener viewport "scroll" on-change)))))

    ;; nothing stays held once the bar goes
    (mf/with-effect []
      (fn []
        (doseq [{:keys [latch key]} (modifier-keys (cf/check-platform? :macos))]
          (when (kbd/latched? latch)
            (hold! latch key false)))))

    (when (or touch-ui? compact)
      (let [bar
            (mf/html
             [:div {:ref node-ref
                    :class (stl/css :touch-bar)
                    :role "toolbar"
                    :aria-label (tr "workspace.touch.bar")
                    :aria-orientation (if vertical? "vertical" "horizontal")
                    :data-vertical vertical?
                    :data-placed (some? place)
                    :style (when (some? place) (place-style place))
                    :on-pointer-down (unchecked-get drag "down")
                    :on-pointer-move (unchecked-get drag "move")
                    :on-pointer-up (unchecked-get drag "up")
                    :on-pointer-cancel (unchecked-get drag "up")}
              ;; the keys of a keyboard it has none of: as a button of the
              ;; toolbar, with its sign for an icon
              (for [{:keys [latch key label icon] :as modifier} (modifier-keys mac?)]
                [:button {:key (name latch)
                          :class (stl/css :touch-key)
                          :data-latch (name latch)
                          :data-key key
                          :aria-pressed (contains? held latch)
                          :aria-label (tr "workspace.touch.hold" (:name modifier))
                          :on-click on-key}
                 (if (some? icon)
                   [:> icon* {:icon-id icon :aria-hidden true}]
                   label)])
              [:span {:class (stl/css :touch-separator)}]
              [:> icon-button* {:variant "ghost"
                                :aria-label (tr "workspace.touch.undo")
                                :icon i/undo
                                :on-click #(st/emit! dwt/undo)}]
              [:> icon-button* {:variant "ghost"
                                :aria-label (tr "workspace.touch.redo")
                                :icon i/redo
                                :on-click #(st/emit! dwt/redo)}]
              (when (or deletable? points? guides?)
                [:> icon-button* {:variant "ghost"
                                  :data-testid "touch-delete"
                                  :aria-label (tr "workspace.shape.menu.delete")
                                  :icon i/delete
                                  :on-click #(st/emit! (if points?
                                                         (drp/delete-selected)
                                                         (dw/delete-selected)))}])
              [:span {:class (stl/css :touch-separator)}]
              ;; the panels that float over the canvas of a narrow window
              (when compact
                [:*
                 [:> icon-button* {:variant "ghost"
                                   :data-panel "left"
                                   :aria-pressed (contains? panels :left)
                                   :aria-label (tr "workspace.sidebar.layers")
                                   :icon i/layers
                                   :on-click #(st/emit! (dwc/toggle-panel :left))}]
                 [:> icon-button* {:variant "ghost"
                                   :data-panel "right"
                                   :aria-pressed (contains? panels :right)
                                   :aria-label (tr "workspace.options.design")
                                   :icon i/settings
                                   :on-click #(st/emit! (dwc/toggle-panel :right))}]])
              [:> icon-button* {:variant "ghost"
                                :aria-label (tr "workspace.touch.panels")
                                :icon i/eye-off
                                :on-click #(st/emit! (dw/toggle-layout-flag :hide-ui))}]
              (when pen-seen?
                [:> icon-button* {:variant "ghost"
                                  :aria-pressed pan?
                                  :aria-label (tr "workspace.touch.pen-only")
                                  :icon i/pentool
                                  :on-click #(touch/set-fingers-pan! (not pan?))}])
              [:> icon-button* {:variant "ghost"
                                :data-testid "touch-turn"
                                :aria-pressed vertical?
                                :aria-label (tr "workspace.touch.turn")
                                :icon i/turn-bar
                                :on-click #(swap! vertical* not)}]])]
        [:div {:class (stl/css-case :touch-anchor true :over-all over-all)
               :data-open-left (contains? panels :left)
               :data-open-right (contains? panels :right)
               :data-vertical vertical?
               :style {:--touch-palette-room (when (number? palette-size) (dm/str (+ palette-size 12) "px"))}}
         ;; dropped somewhere by a finger, over the page itself: in the
         ;; box of the canvas (its round corners clip what it holds)
         ;; Safari on an iPad cut it off at the edge of the box, under
         ;; the timeline, though a finger still reached it there
         (if (some? place)
           (mf/portal bar (.-body ^js g/document))
           bar)]))))
