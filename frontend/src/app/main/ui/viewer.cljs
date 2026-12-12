;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.viewer
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.exceptions :as ex]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes.bounds :as gsb]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.transit :as t]
   [app.common.types.animation :as cta]
   [app.common.types.shape.interactions :as ctsi]
   [app.common.types.text :as txt]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.main.data.comments :as dcm]
   [app.main.data.viewer :as dv]
   [app.main.data.viewer.canvas :as dvc]
   [app.main.data.viewer.devices :as dvd]
   [app.main.data.viewer.follow :as dvf]
   [app.main.data.viewer.preview :as dvp]
   [app.main.data.viewer.scroll :as dvs]
   [app.main.data.viewer.shortcuts :as sc]
   [app.main.data.viewer.turn :as dvt]
   [app.main.features :as features]
   [app.main.fonts :as fonts]
   [app.main.refs :as refs]
   [app.main.render-viewer-wasm :as rwv]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.foundations.assets.icon :refer [icon*] :as i]
   [app.main.ui.ds.product.loader :refer [loader*]]
   [app.main.ui.hooks :as hooks]
   [app.main.ui.modal :refer [modal-container*]]
   [app.main.ui.viewer.background :as vbg]
   [app.main.ui.viewer.canvas :refer [canvas-viewport*]]
   [app.main.ui.viewer.canvas-comments :refer [canvas-comments-list*]]
   [app.main.ui.viewer.comments :refer [comments-layer comments-sidebar*]]
   [app.main.ui.viewer.container-scroll :as cscroll]
   [app.main.ui.viewer.device-fold :as dfold :refer [device-fold*]]
   [app.main.ui.viewer.device-frame :as dfr :refer [device-drawing*]]
   [app.main.ui.viewer.drag-scroll :as dds]
   [app.main.ui.viewer.header :as header]
   [app.main.ui.viewer.inspect :as inspect]
   [app.main.ui.viewer.interactions :as interactions]
   [app.main.ui.viewer.login]
   [app.main.ui.viewer.phone-sheet :as phone-sheet]
   [app.main.ui.viewer.share-link]
   [app.main.ui.viewer.thumbnails :refer [thumbnails-panel*]]
   [app.util.audio :as audio]
   [app.util.dom :as dom]
   [app.util.dom.normalize-wheel :as nw]
   [app.util.globals :as globals]
   [app.util.i18n :as i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [app.util.object :as obj]
   [app.util.webapi :as wapi]
   [cuerdas.core :as str]
   [goog.events :as events]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private wasm-transition-wait-ms
  "How long, at most, the change of board waits for WASM to draw the
  board that comes in before it plays."
  600)

(def ^:private wasm-first-draw-wait-ms
  "How long, at most, a board that shows without a change of board (the
  first one, once WASM and the fonts and images of the page load) waits
  to be drawn before it plays."
  8000)

(def current-animations-ref
  (l/derived :viewer-animations st/state))

(def current-overlays-ref
  (l/derived :viewer-overlays st/state))

(def ^:private viewer-timeline-ref
  (l/derived #(dm/get-in % [:viewer-local :timeline]) st/state))

(def ^:private viewer-local-ref
  "The local state of the view mode but what changes at each frame (see
  `dv/steady-local`): the playback of the animation (see
  `viewer-timeline-ref`) and the scroll of the containers (see
  `use-scroll-ref`)."
  (l/derived dv/steady-local refs/viewer-local =))

(def ^:private viewer-scroll-ref
  (l/derived #(dm/get-in % [:viewer-local :scroll]) st/state))

(defn- use-scroll-ref
  "A ref of the scroll of the containers in the board `root-id` of
  `objects` (`{id {:offset :past}}`, see `dv/scroll-container`) while
  the board `screen-id` shows; nil without containers or `scroll?`
  (the Interactions section with WASM). Each viewport has its own: a
  scroll elsewhere renders it not again. With `overlay-root?` the root
  scrolls as one too (see `dvs/container-axes`)."
  [objects screen-id root-id scroll? overlay-root?]
  (let [ids (mf/with-memo [objects root-id overlay-root?]
              (dvs/container-ids objects root-id :overlay-root? overlay-root?))]
    (mf/with-memo [ids screen-id scroll?]
      (when (and scroll? (seq ids))
        (l/derived (fn [{:keys [board-id containers]}]
                     (when (= board-id screen-id)
                       (not-empty (select-keys containers ids))))
                   viewer-scroll-ref
                   =)))))

(defn- animation-modifiers
  "When a timeline is active, the modif-tree of the shapes of `page` at
  the current playback time: the timeline of the board at its time and
  the ones of the component copies in it, which play the animation of
  their mains, each on its own clock (see `cltl/view-animation-tree`;
  `files` holds the files of the components). It covers transforms and
  the other animated attributes (as change-property modifiers).
  Otherwise nil."
  [page files {:keys [timeline-id time elapsed] :as _viewer-timeline}]
  (when (some? timeline-id)
    (not-empty (cltl/view-animation-tree page files timeline-id (or time 0) (or elapsed time 0)))))

(defn- calculate-size
  "Calculate the total size we must reserve for the frame, including possible paddings
   added because shadows, blur, or strokes."
  [objects frame zoom]
  (let [{:keys [x y width height]} (gsb/get-object-bounds objects frame {:ignore-margin? false})]
    {:base-width  width
     :base-height height
     :x           x
     :y           y
     :width       (* width zoom)
     :height      (* height zoom)
     :vbox        (dm/fmt "% % % %" 0 0 width height)}))

(defn fixed-drop
  "Px of the first screen of the board `frame` below the screen of
  `device` it shows in (see `dvd/resolve-device`, or `phone-screen`):
  the screen of the device \"auto\" gives it, else all of it, or its box
  when it scrolls through its content (see `dvd/board-first-screen-h`).
  Its layers fixed when scrolling sit on its first screen; those at its
  bottom stay at the bottom of a lower one (see `vpc/fixed-pins`). Nil
  without a device or with nothing below."
  [frame device]
  (when (some? device)
    (let [drop (- (dvd/board-first-screen-h frame) (:screen-h device))]
      (when (pos? drop) drop))))

(defn phone-screen
  "The screen of a board in the view mode of a phone, as a device has
  one (see `dvd/resolve-device`): the part of the page the browser
  shows, `viewport-size` (CSS px) at `zoom`, in px of the board. Its
  layers fixed at the bottom go up to it (see `fixed-drop`), as do its
  overlays placed by the screen; nil before the page has a size."
  [viewport-size zoom]
  (let [height (:height viewport-size)]
    (when (and (number? height) (pos? height) (number? zoom) (pos? zoom))
      {:screen-h (/ height zoom)})))

(defn calculate-delta
  "Calculate the displacement we need to apply so that the original selrect appears in the
   same position as if it had no extra paddings, depending on the side the frame will
   be snapped to. In px of the board, as its view box takes it (see
   `vpc/prepare-objects`), at any `zoom` of `size`."
  [size selrect [snap-v snap-h] zoom]
  (let [delta-x (case snap-h
                  :left   (- (:x1 selrect) (:x size))
                  :right  (- (:x2 selrect) (+ (:x size) (/ (:width size) zoom)))
                  :center (- (/ (- (:width selrect) (/ (:width size) zoom)) 2)
                             (- (:x size) (:x1 selrect))))
        delta-y (case snap-v
                  :top    (- (:y1 selrect) (:y size))
                  :bottom (- (:y2 selrect) (+ (:y size) (/ (:height size) zoom)))
                  :center (- (/ (- (:height selrect) (/ (:height size) zoom)) 2)
                             (- (:y size) (:y1 selrect))))]
    (gpt/point delta-x delta-y)))

(defn alone-offset
  "Where a board `size` (px) sits in the wrapper of a change of boards,
  `wrapper` (see `calculate-wrapper`), from its top left corner: where
  it shows alone in the section of the view mode, `screen` px (its client
  size), the section placing it in the middle of what it fits in and at
  the start of what it is longer than; `shift` px higher, the board that
  leaves (see `nav-shift`). Centered in the wrapper both would jump: the
  shorter one by half the difference of their heights."
  [size wrapper screen shift]
  (let [axis (fn [k] (max 0 (/ (- (min (get wrapper k) (get screen k)) (get size k)) 2)))]
    (gpt/point (axis :width) (- (axis :height) (or shift 0)))))

(defn container-style
  "The style of the container of a board `size` in the wrapper of a
  change of boards (see `alone-offset`); in a device (no `screen`) at
  the top of its screen (see `.in-device`), `shift` px higher, its
  layers fixed when scrolling as far down (`--fixed-shift`): they stay
  where they showed on the screen."
  [size wrapper screen shift]
  (let [style #js {:width (:width size) :height (:height size) :position "relative"}]
    (when (and (number? shift) (not (zero? shift)))
      (unchecked-set style "--fixed-shift" (dm/str shift "px")))
    (cond
      (and (some? screen) (some? wrapper))
      (let [offset (alone-offset size wrapper screen shift)]
        (doto style
          (unchecked-set "alignSelf" "start")
          (unchecked-set "justifySelf" "start")
          (unchecked-set "left" (:x offset))
          (unchecked-set "top" (:y offset))))

      (and (number? shift) (not (zero? shift)))
      (doto style (unchecked-set "top" (- shift)))

      :else style)))

(defn- calculate-wrapper
  [size1 size2 zoom]
  (cond
    (nil? size1) size2
    (nil? size2) size1
    :else (let [width  (max (:base-width size1) (:base-width size2))
                height (max (:base-height size1) (:base-height size2))]
            {:width  (* width zoom)
             :height (* height zoom)
             :vbox   (str "0 0 " width " " height)})))

(def ^:private ref:timeline-playing?
  (l/derived #(boolean (dm/get-in % [:viewer-local :timeline :playing?])) st/state))

(def ^:private ref:audio-muted?
  (l/derived dv/audio-muted? st/state))

(mf/defc timeline-controls*
  "Play, pause and stop the animation of the board `board-id` (Penpot
  Motion): its timeline, or the animations of the component copies in
  it (see `dv/board-clock`)."
  {::mf/private true}
  [{:keys [board-id sound?]}]
  (let [playing? (mf/deref ref:timeline-playing?)
        muted?   (mf/deref ref:audio-muted?)

        ;; a page may start sound only from a user gesture: this one
        on-toggle
        (mf/use-fn
         (mf/deps board-id)
         #(do (audio/unlock!)
              (st/emit! (dv/toggle-play-timeline board-id))))

        on-toggle-sound
        (mf/use-fn #(do (audio/unlock!)
                        (st/emit! (dv/toggle-audio-muted))))

        on-stop
        (mf/use-fn #(st/emit! (dv/stop-timeline)))]

    ;; A click here is not one on the view (see `on-click` of the viewer).
    [:div {:class (stl/css :timeline-controls)
           :on-click dom/stop-propagation}
     [:button {:type "button"
               :class (stl/css :timeline-button)
               :title (tr "workspace.animation.play")
               :aria-pressed playing?
               :on-click on-toggle}
      (if playing?
        [:span {:class (stl/css :pause-icon)}]
        [:> icon* {:icon-id i/play}])]
     [:button {:type "button"
               :class (stl/css :timeline-button)
               :title (tr "workspace.animation.rewind")
               :on-click on-stop}
      [:span {:class (stl/css :stop-icon)}]]
     (when sound?
       [:button {:type "button"
                 :class (stl/css :timeline-button)
                 :title (if muted?
                          (tr "workspace.animation.unmute")
                          (tr "workspace.animation.mute"))
                 :aria-pressed (not muted?)
                 :on-click on-toggle-sound}
        [:> icon* {:icon-id (if muted? i/volume-off i/volume)}]])]))

(mf/defc viewer-pagination
  [{:keys [index num-frames left-bar right-bar comment-sidebar animated sound board-id] :as props}]
  (let [go-prev-frame  (mf/use-fn #(st/emit! dv/select-prev-frame))
        go-next-frame  (mf/use-fn #(st/emit! dv/select-next-frame))
        go-first-frame (mf/use-fn #(st/emit! dv/select-first-frame))]
    [:*
     (when (pos? index)
       [:> icon-button* {:variant "secondary"
                         :class (stl/css :viewer-go-button)
                         :tooltip-class (stl/css-case :viewer-go-prev true
                                                      :left-bar left-bar)
                         :tooltip-placement "right"
                         :aria-label (tr "labels.previous")
                         :icon i/arrow-left
                         :on-click go-prev-frame}])
     (when (< (+ index 1) num-frames)
       [:> icon-button* {:variant "secondary"
                         :class (stl/css :viewer-go-button)
                         :tooltip-class (stl/css-case :viewer-go-next true
                                                      :comment-sidebar comment-sidebar
                                                      :right-bar right-bar)
                         :tooltip-placement "left"
                         :aria-label (tr "labels.next")
                         :icon i/arrow-right
                         :on-click go-next-frame}])
     [:div {:class (stl/css-case :viewer-bottom true
                                 :left-bar left-bar)}
      [:> icon-button* {:variant "secondary"
                        :class (stl/css :reset-button)
                        :tooltip-class (stl/css :reset-button-wrapper)
                        :tooltip-placement "top-right"
                        :aria-label (tr "viewer.go-to-first-board")
                        :icon i/reload
                        :on-click go-first-frame}]
      [:div {:class (stl/css :bottom-center)}
       [:span {:class (stl/css :counter)}
        (str/join " / " [(+ index 1) num-frames])]
       (when animated
         [:> timeline-controls* {:board-id board-id :sound? sound}])]
      [:span]]]))

(mf/defc viewer-pagination-and-sidebar
  {::mf/wrap [mf/memo]}
  [{:keys [section index users frame page animated sound]}]
  (let [comments-local  (mf/deref refs/comments-local)
        show-sidebar?   (and (= section :comments) (:show-sidebar? comments-local))]
    [:*
     [:& viewer-pagination
      {:index index
       :num-frames (count (:frames page))
       :comment-sidebar show-sidebar?
       :animated animated
       :sound sound
       :board-id (:id frame)}]

     (when show-sidebar?
       [:> comments-sidebar*
        {:profiles users
         :frame frame
         :page page}])]))

(defn- snap-part
  "How much of a length an overlay snapped to `side` moves by: all of it
  at the bottom or the right, half of it in the middle, none at the top or
  the left."
  [side]
  (case side (:bottom :right) 1 :center 0.5 0))

(defn overlay-element-position
  "Where the element of `overlay` goes, in px of the board (`size` its
  bounds, see `calculate-size`): `:position` is where the box of its board
  goes, and the element, larger than it by the margin of shadows, blur
  and strokes, holds the box at its snap side (see `calculate-delta`), so
  it moves back by that margin at a bottom or right side, by half of it
  in the middle."
  [overlay size]
  (let [{:keys [width height]} (dm/get-in overlay [:frame :selrect])
        [snap-v snap-h] (:snap-to overlay)
        position (:position overlay)]
    (gpt/point (+ (:x position) (* (snap-part snap-h) (- width (:base-width size))))
               (+ (:y position) (* (snap-part snap-v) (- height (:base-height size)))))))

(defn overlay-on-screen
  "`overlay` on a screen `drop` px lower than the box of its board (see
  `overlay-drop`): placed by the screen (see `shapes/overlay-anchor`), it
  goes up as far at the bottom and half as far in the middle, as the
  layers fixed when scrolling do there (see `vpc/fixed-pins`); the
  others stay where they are."
  [overlay drop]
  (let [part (snap-part (first (:snap-to overlay)))]
    (if (and (= :screen (:anchor overlay)) (some? drop) (pos? part))
      (update overlay :position gpt/subtract (gpt/point 0 (* part drop)))
      overlay)))

(defn overlay-drop
  "Px the box of the board `frame` reaches below the screen of `device`
  (see `dvd/resolve-device`, or `phone-screen`), its first screen when
  it scrolls through its content (see `dvs/design-box`): an overlay
  placed by the screen goes up so far (see `overlay-on-screen`). Nil
  without a device or with nothing below."
  [frame device]
  (when (some? device)
    (let [drop (- (dm/get-in (dvs/design-box frame) [:selrect :height]) (:screen-h device))]
      (when (pos? drop) drop))))

(defn- stays-on-screen?
  "Whether `overlay` stays on the screen as the page scrolls (see
  `viewer-wrapper`): on a board that shows as a screen (`on-screen?`), in
  a device or scrolling through its content, one not placed by a layer
  that scrolls; one placed by a fixed layer holds its own place."
  [overlay on-screen?]
  (and (true? on-screen?)
       (not= :page (:anchor overlay))
       (not (:fixed-source? overlay))))

(mf/defc viewer-overlay
  "`drop`, how far an overlay placed by the screen goes up (see
  `overlay-on-screen`)."
  [{:keys [overlay page frame zoom wrapper-size interactions-mode scroll drop]}]
  (let [overlay              (mf/with-memo [overlay drop]
                               (overlay-on-screen overlay drop))
        close-click-outside? (:close-click-outside overlay)
        background-overlay?  (:background-overlay overlay)
        overlay-frame        (:frame overlay)
        overlay-position     (:position overlay)
        fixed-base?          (:fixed-source? overlay)

        size
        (mf/with-memo [page overlay zoom]
          (calculate-size (:objects page) (:frame overlay) zoom))

        ;; its containers scroll, it too as the root of one (see
        ;; `use-scroll-ref`); it plays not the animation of the board
        scroll-ref
        (use-scroll-ref (:objects page) (:id frame) (:id overlay-frame) (true? scroll) true)

        delta
        (mf/with-memo [size overlay-frame overlay zoom]
          (calculate-delta size (:selrect overlay-frame) (:snap-to overlay) zoom))

        element-position
        (mf/with-memo [overlay size]
          (overlay-element-position overlay size))

        on-click
        (mf/use-fn
         (mf/deps overlay close-click-outside?)
         (fn [_]
           (when close-click-outside?
             (if-let [animation (:animation overlay)]
               (st/emit! (dv/close-overlay (:id overlay) (ctsi/invert-direction animation)))
               (st/emit! (dv/close-overlay (:id overlay)))))))]

    [:*
     (when (or close-click-outside? background-overlay?)
       [:div {:class (stl/css-case  :viewer-overlay-background true
                                    :visible background-overlay?)
              :style {:width (:width wrapper-size)
                      :height (:height wrapper-size)
                      :position "absolute"
                      :left 0
                      :top 0}
              :on-click on-click}])

     (if fixed-base?
       [:div {:class (stl/css :viewport-container-wrapper)
              :style {:position "absolute"
                      :left (* (:x element-position) zoom)
                      :top (* (:y element-position) zoom)
                      :width (:width size)
                      :height (:height size)
                      :z-index 2}}
        [:div {:class (stl/css :viewer-overlay :viewport-container)
               :id (dm/str "overlay-" (:id overlay-frame))
               :style {:width (:width size)
                       :height (:height size)
                       :position "fixed"}}
         [:> interactions/viewport*
          {:frame overlay-frame
           :base-frame frame
           :frame-offset overlay-position
           :size size
           :delta delta
           :page page
           :scroll-ref scroll-ref
           :is-overlay true
           :interactions-mode interactions-mode}]]]

       [:div {:class (stl/css :viewer-overlay :viewport-container)
              :id (dm/str "overlay-" (:id overlay-frame))
              :style {:width (:width size)
                      :height (:height size)
                      :left (* (:x element-position) zoom)
                      :top (* (:y element-position) zoom)}}
        [:> interactions/viewport*
         {:frame overlay-frame
          :base-frame frame
          :frame-offset overlay-position
          :size size
          :delta delta
          :page page
          :scroll-ref scroll-ref
          :is-overlay true
          :interactions-mode interactions-mode}]])]))

(mf/defc animated-viewport*
  "The viewport of the board `frame` of `page`, which plays the animation
  of the view mode (see `animation-modifiers`) on its own: it takes the
  modif-tree at the playback time from a ref, so neither this nor the
  rest of the view mode renders again at each frame. `fixed-drop`, the
  px of its first screen below the screen of its device (see
  `fixed-drop`). Its containers scroll with `is-scrolling` (see
  `use-scroll-ref`)."
  {::mf/private true}
  [{:keys [page frame size interactions-mode fixed-drop is-scrolling]}]
  (let [files         (mf/deref refs/files)
        ;; A delay: a frame the viewport does not get to is not worked out.
        modifiers-ref (mf/with-memo [page files]
                        (l/derived #(delay (animation-modifiers page files %))
                                   viewer-timeline-ref))
        scroll-ref    (use-scroll-ref (:objects page) (:id frame) (:id frame) (true? is-scrolling) false)]
    [:> interactions/viewport*
     {:frame frame
      :base-frame frame
      :frame-offset (gpt/point 0 0)
      :size size
      :page page
      :modifiers-ref modifiers-ref
      :scroll-ref scroll-ref
      :interactions-mode interactions-mode
      :fixed-drop fixed-drop}]))

(mf/defc viewer-wrapper
  {::mf/wrap-props false}
  [{:keys [wrapper-size orig-frame orig-viewport-ref orig-size page file users current-viewport-ref
           size frame interactions-mode overlays zoom section index animated sound fixed-drop scroll
           on-screen overlay-drop screen orig-shift]}]

  [:*
   [:& viewer-pagination-and-sidebar
    {:section section
     :index index
     :page page
     :users users
     :frame frame
     :animated animated
     :sound sound
     :interactions-mode interactions-mode}]

   [:div {:class (stl/css :viewer-wrapper)
          :style {:width (:width wrapper-size)
                  :height (:height wrapper-size)}}
    [:div {:class (stl/css :viewer-clipper)}

     (when orig-frame
       ;; each where it shows alone, the one that leaves as far as it
       ;; was scrolled (see `alone-offset`)
       [:div {:class (stl/css :viewport-container)
              :ref orig-viewport-ref
              :style (container-style orig-size wrapper-size screen orig-shift)}

        [:> interactions/viewport*
         {:frame orig-frame
          :base-frame orig-frame
          :frame-offset (gpt/point 0 0)
          :size orig-size
          :page page
          :users users
          :interactions-mode interactions-mode
          ;; WASM keeps the picture of the board as it left
          :is-snapshot true}]])

     [:div {:class (stl/css :viewport-container)
            :ref current-viewport-ref
            :style (container-style size wrapper-size screen nil)}

      [:> animated-viewport*
       {:frame frame
        :size size
        :page page
        :interactions-mode interactions-mode
        :fixed-drop fixed-drop
        :is-scrolling scroll}]

      ;; On a board that shows as a screen an overlay stays on it as the
      ;; page scrolls, as the layers fixed when scrolling do (see
      ;; `viewport-wasm*`): its position is on the first screen, up from
      ;; it on a lower one (`overlay-drop`). One placed by a layer that
      ;; scrolls goes with it (see `stays-on-screen?`).
      (for [overlay overlays]
        [:div {:key (dm/str (:id overlay))
               :class (stl/css-case :screen-overlay (stays-on-screen? overlay on-screen))}
         [:& viewer-overlay
          {:overlay overlay
           :page page
           :frame frame
           :zoom zoom
           :wrapper-size wrapper-size
           :interactions-mode interactions-mode
           :scroll scroll
           :drop overlay-drop}]])]]


    (when (= section :comments)
      [:& comments-layer {:file file
                          :users users
                          :frame frame
                          :page page
                          :zoom zoom}])]])

(mf/defc viewer-content*
  [{:keys [data page-id share-id section index interactions-mode share preview canvas]}]
  (let [{:keys [file users project permissions]} data
        allowed (or
                 (= section :interactions)
                 (and (= section :comments)
                      (dv/can-comment? permissions))
                 (and (= section :inspect)
                      (or (:can-edit permissions)
                          (and (true? (:is-logged permissions))
                               (= (:who-inspect permissions) "all")))))

        local (mf/deref viewer-local-ref)

        nav-scroll (:nav-scroll local)
        orig-viewport-ref    (mf/use-ref nil)
        current-viewport-ref (mf/use-ref nil)
        wasm?                (and (features/use-feature "render-wasm/v1")
                                  (contains? cf/flags :available-viewer-wasm))
        ;; the change of board hidden and started last, and when the
        ;; board that comes in shows (see below)
        hidden-nav-ref       (mf/use-ref nil)
        started-nav-ref      (mf/use-ref nil)
        reveal-ref           (mf/use-ref nil)
        revealing            (fn [frame-id]
                               (let [{:keys [promise] :as reveal} (mf/ref-val reveal-ref)]
                                 (when (= frame-id (:frame-id reveal))
                                   promise)))
        viewer-section-ref   (mf/use-ref nil)

        current-animations (mf/deref current-animations-ref)

        page-id (or page-id (-> file :data :pages first))

        ;; its top boards that scroll through their content as high as it
        ;; goes (see `dvs/scroll-page`), but in the Inspect, which shows
        ;; them as they are
        base-page (mf/use-memo
                   (mf/deps data page-id section)
                   (fn []
                     (let [page (get-in data [:pages page-id])]
                       (cond-> page
                         (and (some? page) (not= section :inspect))
                         (dvs/scroll-page)))))

        ;; the device the boards show in, in the Interactions section
        ;; (see `dv/device-shown`): the screen is the section of the
        ;; board, the device drawn round it in a stage of its own; held
        ;; the other way than a board stands, a phone or a tablet shows
        ;; it turned, or its counterpart (see `dvt/shown`)
        {device-choice :choice device-finish :finish device-hold :hold device-fit :fit} (:device local)
        ;; on a phone the board fills its screen, no device round it, no
        ;; bars (see `phone-sheet/phone-sheet*`); held the other way than
        ;; a board stands, the phone shows it turned or its counterpart, as
        ;; a device does (see `dv/phone-hold`)
        phone?      (and (not preview) (true? (:phone? local)))
        ;; the board shown, as it is drawn, before it turns
        drawn       (get (:frames base-page) index)
        ;; a tablet shows the view mode as a desktop does (see
        ;; `dv/fills-screen?`)
        fills?      phone?
        ;; on a phone the page as a whole instead of a board (see
        ;; `app.main.data.viewer.canvas`): no board meanwhile
        canvas?     (dvc/canvas-shown? (and phone? wasm? (contains? cf/flags :phone-canvas))
                                       {:canvas canvas :index index :section section})
        turn-choice (if fills? "auto" device-choice)
        turn-hold   (if fills? (dv/phone-hold (:viewport-size local)) device-hold)
        held?     (and (= section :interactions) (some? turn-hold))

        ;; The page as it is, but for the boards that show turned: only
        ;; the viewport of the board plays its animation (see
        ;; `animated-viewport*`), so the header, the thumbnails and the
        ;; rest do not render again at each frame.
        files (mf/deref refs/files)
        page  (mf/with-memo [base-page held? turn-choice turn-hold]
                (if held?
                  (let [objects (dvt/turn-objects (:objects base-page) (:all-frames base-page)
                                                  turn-choice turn-hold)
                        lookup  #(get objects (:id %))]
                    (-> base-page
                        (assoc :objects objects)
                        (update :frames #(mapv lookup %))
                        (update :all-frames #(mapv lookup %))))
                  base-page))

        ;; the board shown in place of `drawn`, a board of the page as it
        ;; is drawn: it, turned, or its counterpart
        show-board (mf/use-fn
                    (mf/deps base-page page held? turn-choice turn-hold)
                    (fn [drawn]
                      (if (and held? (some? drawn))
                        (get (:objects page)
                             (:frame-id (dvt/shown (:all-frames base-page) drawn
                                                   turn-choice turn-hold)))
                        drawn)))

        text-shapes
        (hooks/use-equal-memo
         (->> (:objects page)
              (vals)
              (filter cfh/text-shape?)))

        zoom      (:zoom local)
        zoom-type (:zoom-type local)

        frames    (:frames page)
        frame     (show-board drawn)
        shown     (mf/with-memo [base-page drawn section turn-choice turn-hold device-fit fills?]
                    (when (and (= section :interactions) (some? drawn))
                      ;; fitted to its height or whole, in the device's
                      ;; own proportions (see `dvd/fit-screen`)
                      (cond-> (dvt/shown (:all-frames base-page) drawn turn-choice turn-hold)
                        (not fills?) (dvt/fitted (:all-frames base-page) device-fit))))
        device    (when-not fills? (:device shown))

        ;; What the board on screen plays on, its timeline or the
        ;; animations of the component copies in it (see `dv/board-clock`).
        clock     (mf/with-memo [base-page files (:id frame)]
                    (when (some? frame)
                      (dv/board-clock base-page files (:id frame))))
        ;; whether it plays from its start as it shows (see below)
        autoplay? (and (some? clock) (cta/autoplay? clock) (= section :interactions))

        ;; whether the board on screen, and a board of the page, plays
        ;; sound, its own or the one of the mains of its component copies
        board-sound? (mf/with-memo [base-page files (:id frame)]
                       (and (some? frame) (dv/board-sound? base-page files (:id frame))))
        sound?    (mf/with-memo [base-page files frames]
                    (or (some (comp seq :audio-clips) (vals (:timelines base-page)))
                        (some #(dv/board-sound? base-page files (:id %)) frames)))

        stage-ref   (mf/use-ref nil)
        cutouts-ref (mf/use-ref nil)
        stage-size (dfr/use-size stage-ref (= section :interactions))
        ;; what the background of the prototype covers (see `vbg/background`)
        content-ref (mf/use-ref nil)
        content-size (dfr/use-size content-ref true)
        ;; whether the first board is drawn: a device shows a loader on its
        ;; screen until then (see below)
        drawn*      (mf/use-state false)
        drawn?      (deref drawn*)
        ;; in the middle of its stage, turned as large as it stands: in the
        ;; preview of the workspace, its stage is a square about it, as
        ;; large as it takes to turn (see `frame-box` there)
        device-layout
        (mf/with-memo [device stage-size]
          (let [[sw sh] stage-size]
            (when (and (some? device) (pos? sw) (pos? sh))
              (dvd/layout device sw sh dvd/stage-padding nil true))))
        ;; the iPhone Duo unfolding as it goes from closed to open, or
        ;; folding back (see `dfold/use-fold`); in the preview of the
        ;; workspace, its window makes room for both meanwhile
        on-fold    (mf/use-fn
                    (mf/deps preview)
                    (fn [folding?]
                      (when (true? preview)
                        (.postMessage (.-parent js/window)
                                      #js {:type (if folding? "penpot:preview-folding" "penpot:preview-folded")}
                                      (.. js/window -location -origin)))))
        [fold end-fold] (dfold/use-fold viewer-section-ref device-layout (:kind device) on-fold)
        ;; the device alone in the preview of the workspace: the page,
        ;; the layout and the background show round it as one
        device-only? (and (true? preview) (some? device-layout))
        ;; whether a device showed the board last, to fit it again once
        ;; the device goes
        framed-ref (mf/use-ref false)

        fullscreen? (mf/deref header/fullscreen-ref)
        ;; the sheet of a phone, open (see `phone-sheet/phone-sheet*`)
        sheet*      (mf/use-state false)
        sheet?      (deref sheet*)
        ;; how the sheet opens, told each time the prototype shows, until
        ;; it goes or the sheet opens (see `phone-sheet/use-hold-hint`)
        [hint? hide-hint open-sheet! toggle-sheet!]
        (phone-sheet/use-hold-hint canvas? sheet*)
        ;; the controls of the prototype on the screen too, as chosen in
        ;; the sheet (see `phone-sheet/screen-controls*`)
        controls*   (hooks/use-persisted-state phone-sheet/controls-key false)
        controls?   (true? (deref controls*))
        ;; the controls of the animation of the board, on a phone in the
        ;; sheet and on the screen
        timeline    (when (some? clock)
                      (mf/html [:> timeline-controls* {:board-id (:id frame) :sound? board-sound?}]))
        ;; the switch of the sheet went to the other mode, which keeps it
        switched-ref (mf/use-ref false)
        overlays    (mf/deref current-overlays-ref)
        ;; where the view box of each overlay starts on the page (see
        ;; `vpc/prepare-objects`), for the wheel over its containers
        overlay-origins
        (mf/with-memo [overlays page zoom]
          (mapv (fn [overlay]
                  (let [size  (calculate-size (:objects page) (:frame overlay) zoom)
                        delta (calculate-delta size (:selrect (:frame overlay)) (:snap-to overlay) zoom)]
                    {:id (:id overlay) :origin (gpt/add (gpt/point (:x size) (:y size)) delta)}))
                overlays))
        ;; the preview shows in its bar whether it plays (see below)
        playing?    (mf/deref ref:timeline-playing?)
        muted?      (mf/deref ref:audio-muted?)

        orig-frame
        (mf/with-memo [current-animations show-board]
          ;; We assume there can only be one animation with origin (this is used only in
          ;; navigation animations, and we cannot navigate to two different destinations
          ;; at the same time).
          (let [animation-with-origin (d/seek :orig-frame-id (vals current-animations))]
            (when animation-with-origin
              (show-board (d/seek #(= (:id %) (:orig-frame-id animation-with-origin))
                                  (:frames base-page))))))

        size
        (mf/with-memo [frame zoom]
          (when frame
            (calculate-size (:objects page) frame zoom)))

        orig-size
        (mf/with-memo [orig-frame zoom]
          (when orig-frame
            (calculate-size (:objects page) orig-frame zoom)))

        wrapper-size
        (mf/with-memo [size orig-size zoom]
          (calculate-wrapper size orig-size zoom))

        ;; the screen it shows in: of its device, or on a phone the part
        ;; of the page the browser shows (see `phone-screen`)
        screen       (or device (when fills? (phone-screen (:viewport-size local) zoom)))

        ;; whether the board shows as a screen, its overlays on it as
        ;; its page scrolls (see `viewer-wrapper`), and how far those
        ;; placed by the screen go up on its screen; turned, its layers
        ;; are where the screen turned has them
        on-screen?   (or (some? screen) (some? (dvs/screen-h frame)))
        ;; turned in a device, its layers are where the screen turned has
        ;; them; a phone shows less of it (see `phone-screen`)
        drops?       (or fills? (not (:turned? shown)))
        overlay-drop (when drops? (overlay-drop frame screen))

        click-on-screen
        (mf/use-fn
         (fn [event]
           (let [origin (dom/get-target event)
                 over-section? (dom/get-data origin "viewer-section")
                 layout (dom/get-element "viewer-layout")
                 has-force? (dom/get-data layout "force-visible")]

             (when over-section?
               (if (= has-force? "true")
                 (dom/set-data! layout "force-visible" false)
                 (dom/set-data! layout "force-visible" true))))))

        on-click
        (mf/use-fn
         (mf/deps section)
         (fn [_]
           (when (= section :comments)
             (st/emit! (dcm/close-thread)))))

        set-up-new-size
        (mf/use-fn
         (fn [_]
           (let [viewer-section (dom/get-element "viewer-section")
                 size (dom/get-client-size viewer-section)]
             (st/emit! (dv/set-viewport-size {:size size})))))

        on-wheel
        (mf/use-fn
         (fn [event]
           (let [event  (.getBrowserEvent ^js event)
                 wrapper (dom/get-element "inspect-svg-wrapper")
                 section (dom/get-element "inspect-svg-container")
                 target (.-target event)]
             (when (or (dom/child? target wrapper) (dom/id? target "inspect-svg-container"))
               (let [norm-event ^js (nw/normalize-wheel event)
                     mod? (kbd/mod? event)
                     shift? (kbd/shift? event)
                     delta (.-pixelY norm-event)
                     scroll-pos (if shift?
                                  (dom/get-h-scroll-pos section)
                                  (dom/get-scroll-pos section))
                     new-scroll-pos (+ scroll-pos delta)]
                 (when-not mod?
                   (do
                     (dom/prevent-default event)
                     (dom/stop-propagation event)
                     (if shift?
                       (dom/set-h-scroll-pos! section new-scroll-pos)
                       (dom/set-scroll-pos! section new-scroll-pos)))))))))
        on-thumbnails-close
        (mf/use-fn
         #(st/emit! dv/close-thumbnails-panel))


        on-exit-fullscreen
        (mf/use-fn
         (fn []
           (when (not (dom/fullscreen?))
             (st/emit! (dv/exit-fullscreen)))))]

    (hooks/use-shortcuts ::viewer sc/shortcuts :viewer)
    (when (nil? page)
      (ex/raise :type :not-found))

    (mf/with-effect []
      (when (not allowed)
        (st/emit! (dv/go-to-section :interactions))))

    ;; Another board on screen shows its containers at rest, whichever
    ;; way it came (see `dv/scroll-container`).
    (mf/with-effect [(:id frame)]
      (st/emit! (dv/reset-container-scroll)))

    ;; The board on screen changing, or the view mode left, stops what
    ;; plays and its sound. Shown in the prototype, a board that animates
    ;; plays from its start, as a slide of a presentation does, unless its
    ;; timeline says not to (see `cta/autoplay?`).
    (mf/with-effect [(:id frame) (some? clock) section]
      (let [alive? (volatile! true)]
        (when (and (some? clock) (cta/autoplay? clock) (= section :interactions))
          (let [board-id (:id frame)
                ;; not while the preview is hidden: it plays as it shows
                play     #(when (and @alive? (not (dvp/preview-hidden? @st/state)))
                            (st/emit! (dv/seek-timeline 0) (dv/play-timeline board-id)))
                ;; with sound, once the sound can play (see below); the
                ;; board the view mode opens with comes without a
                ;; gesture, but the browser may let it sound (its
                ;; autoplay policy), else it sounds from the first one
                start    #(if board-sound?
                            (do (audio/unlock!)
                                (audio/when-running play 200))
                            (play))]
            ;; a board that comes in hidden, once it shows (see above):
            ;; its sound and animation come with it
            (if-let [reveal (revealing board-id)]
              (.then reveal start)
              (if wasm?
                ;; else once WASM draws it, as the first board, which
                ;; shows meanwhile at the start of its animation
                (do (st/emit! (dv/cue-timeline board-id))
                    (.then (rwv/when-frame-rendered (mf/ref-val current-viewport-ref) board-id
                                                    wasm-first-draw-wait-ms)
                           start))
                (start)))))
        #(do (vreset! alive? false)
             (st/emit! (dv/pause-timeline)))))

    ;; A page may start sound only from a user gesture: a click or a key
    ;; that shows a board (a prototype link, the arrows) lets its sound
    ;; play with it. Captured, before the link handles the gesture.
    (mf/with-effect [sound?]
      (when sound?
        (let [unlock (fn [_] (audio/unlock!))
              keys   [(events/listen globals/window "pointerdown" unlock true)
                      (events/listen globals/window "keydown" unlock true)]]
          #(doseq [key keys]
             (events/unlistenByKey key)))))

    ;; As the preview of the prototype in the workspace (see
    ;; `app.main.ui.workspace.prototype-preview`): the board fitted in its
    ;; window as it resizes, the screens in a history of their own, and
    ;; what the workspace asks of it (to show what is edited there as it
    ;; is made, or what it saved, to go to the board before or after, to
    ;; the board selected, a zoom, how the interactions show, a device,
    ;; to turn it); it tells the workspace once it listens, which board
    ;; it shows, and when it could not show what was edited. Shift +
    ;; Space in it closes it, as in the workspace.
    (mf/with-effect [preview index (:id frame) (count frames) (:landscape? device)]
      (when (and preview (some? index))
        (st/emit! (dvp/preview-screen index))
        (when (some? frame)
          ;; where it is among the boards, for the arrows of the bar,
          ;; and whether its device lies on its side, for the window
          ;; round it
          (.postMessage (.-parent js/window)
                        #js {:type "penpot:preview-shown"
                             :frameId (dm/str (:id frame))
                             :index index
                             :count (count frames)
                             :landscape (when (some? device) (boolean (:landscape? device)))}
                        (.. js/window -location -origin)))))

    ;; the preview shows a loader of its own until the first board is
    ;; drawn, a device here one on its screen: WASM draws it once it, the
    ;; fonts and the images of the page load. A page without boards shows
    ;; as it is.
    (mf/with-effect [preview (some? frame) (empty? frames)]
      (let [alive? (volatile! true)
            drawn  #(when @alive?
                      (reset! drawn* true)
                      (when preview
                        (.postMessage (.-parent js/window) #js {:type "penpot:preview-drawn"}
                                      (.. js/window -location -origin))))]
        (cond
          (and (some? frame) wasm?)
          (.then (rwv/when-frame-rendered (mf/ref-val current-viewport-ref) (:id frame)
                                          wasm-first-draw-wait-ms)
                 drawn)

          (or (some? frame) (empty? frames))
          (drawn))
        #(vreset! alive? false)))

    ;; the bar of the preview plays, pauses and stops the animation of the
    ;; board it shows, and turns its sound on and off: it is told whether
    ;; the board animates and sounds, and whether it plays, and asks for
    ;; it here. Closed, the preview stays loaded, hidden: it stops what
    ;; plays and its sound, and shown again, the board plays from its
    ;; start, as when it opened (see above)
    (mf/with-effect [preview (:id frame) (some? clock) playing? board-sound? muted?]
      (when (and preview (some? frame))
        (.postMessage (.-parent js/window)
                      #js {:type "penpot:preview-playback"
                           :animated (some? clock)
                           :playing (boolean playing?)
                           :sound (boolean board-sound?)
                           :muted (boolean muted?)}
                      (.. js/window -location -origin))))

    (mf/with-effect [preview (:id frame) autoplay? board-sound?]
      (when (and preview (some? frame))
        (let [board-id (:id frame)
              parent   (.-parent js/window)
              origin   (.. js/window -location -origin)

              ;; as it shows, unless it hid again meanwhile (the sound
              ;; may make it wait)
              replay
              (fn []
                (let [play #(when-not (dvp/preview-hidden? @st/state)
                              (st/emit! (dv/seek-timeline 0) (dv/play-timeline board-id)))]
                  (if board-sound?
                    (do (audio/unlock!)
                        (audio/when-running play 200))
                    (play))))

              on-message
              (fn [^js event]
                (when (and (identical? (.-source event) parent)
                           (= (.-origin event) origin))
                  (case (some-> (.-data event) (unchecked-get "type"))
                    "penpot:preview-play"  (do (audio/unlock!)
                                               (st/emit! (dv/toggle-play-timeline board-id)))
                    "penpot:preview-stop"  (st/emit! (dv/stop-timeline))
                    "penpot:preview-sound" (do (audio/unlock!)
                                               (st/emit! (dv/toggle-audio-muted)))
                    "penpot:preview-hide"  (st/emit! (dvp/preview-hidden true))
                    "penpot:preview-show"  (do (st/emit! (dvp/preview-hidden false))
                                               (when autoplay? (replay)))
                    nil)))]
          (.addEventListener js/window "message" on-message)
          #(.removeEventListener js/window "message" on-message))))

    ;; as wide as the screen of its device, or, in the preview and on a
    ;; phone, fitted, filled or as wide as it is as it resizes or turns;
    ;; at 100 % as it is
    (mf/with-effect [preview fills? (:viewport-size local) (:id frame) device]
      (let [framed? (mf/ref-val framed-ref)]
        (mf/set-ref-val! framed-ref (some? device))
        (when (and (some? frame) (or preview fills? (some? device) framed?))
          (st/emit! dv/refit-zoom))))

    (mf/with-effect [preview]
      (when preview
        (let [parent (.-parent js/window)
              origin (.. js/window -location -origin)

              on-message
              (fn [^js event]
                (when (and (identical? (.-source event) parent)
                           (= (.-origin event) origin))
                  (let [data (.-data event)]
                    (case (some-> data (unchecked-get "type"))
                      "penpot:preview-refresh"
                      (st/emit! (dvp/refresh-bundle
                                 #(.postMessage parent #js {:type "penpot:preview-refreshed"} origin)
                                 #(.postMessage parent #js {:type "penpot:preview-refreshed" :failed true} origin)))
                      ;; what is edited in the workspace, as it is made
                      "penpot:preview-changes"
                      (let [on-stale #(.postMessage parent #js {:type "penpot:preview-stale"} origin)
                            changes  (try
                                       (t/decode-str (unchecked-get data "changes"))
                                       (catch :default _ nil))]
                        (if (vector? changes)
                          (st/emit! (dvp/apply-preview-changes changes on-stale))
                          (on-stale)))
                      "penpot:preview-prev"    (st/emit! (dvp/preview-board :prev))
                      "penpot:preview-next"    (st/emit! (dvp/preview-board :next))
                      ;; the board selected in the workspace
                      "penpot:preview-go"      (some->> (unchecked-get data "frameId")
                                                        (uuid/parse*)
                                                        (dv/preview-go)
                                                        (st/emit!))
                      "penpot:preview-zoom"    (some-> (dvp/preview-zoom (unchecked-get data "mode"))
                                                       (st/emit!))
                      "penpot:preview-device"  (st/emit! (dv/set-device (unchecked-get data "device")
                                                                        (unchecked-get data "color")))
                      "penpot:preview-turn"    (st/emit! dv/turn-device)
                      "penpot:preview-interactions"
                      (let [mode (keyword (unchecked-get data "mode"))]
                        (when (contains? dv/valid-interaction-modes mode)
                          (st/emit! (dv/set-interactions-mode mode))))
                      nil))))

              on-key-down
              (fn [^js event]
                (when (and (kbd/space? event) (kbd/shift? event))
                  (dom/prevent-default event)
                  (.postMessage parent #js {:type "penpot:preview-close"} origin)))]
          (.addEventListener js/window "message" on-message)
          (.addEventListener js/window "keydown" on-key-down)
          ;; what the workspace asked before is sent again
          (.postMessage parent #js {:type "penpot:preview-ready"} origin)
          (fn []
            (.removeEventListener js/window "message" on-message)
            (.removeEventListener js/window "keydown" on-key-down)))))

    ;; Set the page title
    (mf/use-effect
     (mf/deps (:name file))
     (fn []
       (let [name (:name file)]
         (dom/set-html-title (str "\u25b6 " (tr "title.viewer" name))))))

    ;; a phone or a tablet turning on its side or standing up, once its
    ;; screen shows the board the new way; in the preview, its window
    ;; turns round it meanwhile, and is told once it turned
    (dfr/use-turn! stage-ref viewer-section-ref cutouts-ref device-layout (:kind device)
                   #(rwv/when-rendered (mf/ref-val current-viewport-ref) 400)
                   (when (true? preview)
                     #(.postMessage (.-parent js/window) #js {:type "penpot:preview-turned"}
                                    (.. js/window -location -origin))))

    ;; the screen of a phone or a tablet scrolls when dragged
    (dds/use-drag-scroll! viewer-section-ref
                          (and (some? device-layout) (dvd/touch? (:kind device)))
                          (some-> frame :fills first :fill-color))

    ;; two fingers held on a phone open its sheet, and on a desktop that
    ;; plays one Alt+O opens and closes it; what docks at its bottom, a
    ;; comment, stays above its keyboard
    (phone-sheet/use-two-finger-hold! (and fills? (not canvas?)) open-sheet!)
    (phone-sheet/use-sheet-key! (and fills? (not canvas?)) toggle-sheet!)
    (phone-sheet/use-keyboard-inset! fills?)

    ;; the canvas has its sheet docked: going to a board or back, none
    ;; opens by itself, but by the switch of the sheet, which keeps it
    (mf/with-effect [canvas?]
      (if (mf/ref-val switched-ref)
        (mf/set-ref-val! switched-ref false)
        (reset! sheet* false)))

    ;; a phone scrolls the board itself, and it gives past an end as that
    ;; screen does, its fixed layers staying
    ;; (the canvas of a phone moves by its own gestures)
    (dds/use-touch-rubber! viewer-section-ref
                           (and fills? (= section :interactions) (not canvas?))
                           (some-> frame :fills first :fill-color))

    ;; a finger that scrolled the screen taps nothing as it lifts
    (dds/use-touch-taps! viewer-section-ref (and (= section :interactions) (not canvas?)))

    ;; the wheel over a board that scrolls its content scrolls it
    (cscroll/use-container-scroll! viewer-section-ref current-viewport-ref page frame size
                                   (when drops? (fixed-drop frame screen))
                                   overlay-origins
                                   (and wasm? (= section :interactions) (not canvas?)))

    (mf/with-effect []
      (let [events
            [(events/listen globals/window "click" on-click)
             (events/listen (mf/ref-val viewer-section-ref) "wheel" on-wheel #js {"passive" false})]]

        (doseq [event dom/fullscreen-events]
          (.addEventListener globals/document event on-exit-fullscreen false))

        (fn []
          (doseq [key events]
            (events/unlistenByKey key))

          (doseq [event dom/fullscreen-events]
            (.removeEventListener globals/document event on-exit-fullscreen)))))

    (mf/use-effect
     (fn []
       (set-up-new-size)
       (.addEventListener js/window "resize" set-up-new-size)
       (fn []
         (.removeEventListener js/window "resize" set-up-new-size))))

    ;; the section resizes without the window too: as the screen of a
    ;; device (see `dfr/screen-style`)
    (mf/with-effect []
      (let [observer (js/ResizeObserver. set-up-new-size)]
        (.observe observer (mf/ref-val viewer-section-ref))
        #(.disconnect observer)))

    (mf/use-effect
     (mf/deps nav-scroll)
     (fn []
       ;; Set scroll position after navigate
       (when (number? nav-scroll)
         (let [viewer-section (dom/get-element "viewer-section")]
           (st/emit! (dv/reset-nav-scroll))
           (dom/set-scroll-pos! viewer-section nav-scroll)))))

    (mf/use-layout-effect
     (mf/deps fullscreen?)
     (fn []
       ;; Trigger dom fullscreen depending on our state
       (let [wrapper         (dom/get-element "viewer-layout")
             fullscreen-dom? (dom/fullscreen?)]
         (when (not= fullscreen? fullscreen-dom?)
           (if fullscreen?
             (let [layout (dom/get-element "viewer-layout")]
               (dom/set-data! layout "force-visible" false)
               (wapi/request-fullscreen wrapper))
             (wapi/exit-fullscreen))))))

    (mf/use-effect
     (mf/deps zoom-type)
     (fn []
       (case zoom-type
         :fit   (st/emit! dv/zoom-to-fit)
         :fill  (st/emit! dv/zoom-to-fill)
         :width (st/emit! dv/zoom-to-width)
         nil)))

    ;; WASM draws a board after it shows (see
    ;; `rwv/use-viewer-wasm-viewport!`): when the board changes with an
    ;; animation, the one that leaves keeps the picture it had, taken
    ;; before any drawing ends, and the one that comes in waits hidden.
    (mf/with-layout-effect [index current-animations]
      (let [nav (d/seek #(= (:kind %) :go-to-frame) (vals current-animations))]
        ;; once for each change: the overlays that close meanwhile change
        ;; the animations again
        (when (and wasm? nav (not (identical? nav (mf/ref-val hidden-nav-ref))))
          (mf/set-ref-val! hidden-nav-ref nav)
          (when-let [current-viewport (mf/ref-val current-viewport-ref)]
            (rwv/copy-canvases! current-viewport (mf/ref-val orig-viewport-ref))
            (dom/set-style! current-viewport "visibility" "hidden")
            ;; A board that plays as it shows starts once it comes in (see
            ;; below), drawn meanwhile at the start of its animation.
            (when (and (some? clock) (cta/autoplay? clock) (= section :interactions))
              ;; the board that leaves stops now: a frame of it would set
              ;; its time on this one
              (st/emit! (dv/pause-timeline) (dv/cue-timeline (:id frame))))
            (mf/set-ref-val! reveal-ref
                             {:frame-id (:id frame)
                              :promise (rwv/when-frame-rendered current-viewport (:id frame)
                                                                wasm-transition-wait-ms)})))))

    (mf/use-effect
     (mf/deps index current-animations zoom-type)
     (fn []
       (case zoom-type
         :fit   (st/emit! dv/zoom-to-fit)
         :fill  (st/emit! dv/zoom-to-fill)
         :width (st/emit! dv/zoom-to-width)
         nil)
       ;; Navigate animation needs to be started after navigation
       ;; is complete, and we have the next page index.
       (let [nav-animation (d/seek #(= (:kind %) :go-to-frame) (vals current-animations))]
         (when (and nav-animation
                    (not (identical? nav-animation (mf/ref-val started-nav-ref))))
           (mf/set-ref-val! started-nav-ref nav-animation)
           (let [orig-viewport    (mf/ref-val orig-viewport-ref)
                 current-viewport (mf/ref-val current-viewport-ref)
                 start!           #(interactions/animate-go-to-frame
                                    (:animation nav-animation)
                                    current-viewport
                                    orig-viewport
                                    size
                                    orig-size
                                    wrapper-size)]
             (if-let [reveal (revealing (:id frame))]
               ;; once the board that comes in is drawn
               (.then reveal
                      (fn [_]
                        (dom/set-style! current-viewport "visibility" "")
                        (start!)))
               (start!)))))))

    ;; With WASM an overlay that comes in with an animation waits hidden
    ;; until it is drawn, its layers fixed when scrolling too, as a board
    ;; that comes in does (see below).
    (mf/with-layout-effect [current-animations]
      (when wasm?
        (doseq [{:keys [kind overlay-id]} (vals current-animations)]
          (when (= kind :open-overlay)
            (some-> (dom/get-element (str "overlay-" overlay-id))
                    (dom/set-style! "visibility" "hidden"))))))

    (mf/use-effect
     (mf/deps current-animations)
     (fn []
       ;; Overlay animations may be started when needed.
       (when current-animations
         (doseq [[overlay-frame-id animation-vals] current-animations]
           (let [overlay-viewport (dom/get-element (str "overlay-" (str (:overlay-id animation-vals))))
                 overlay          (-> (d/seek #(= (:id (:frame %)) overlay-frame-id)
                                              overlays)
                                      (overlay-on-screen overlay-drop))
                 overlay-size     (calculate-size (:objects page) (:frame overlay) zoom)
                 ;; from and to where its element is (see `viewer-overlay`)
                 overlay-position (gpt/scale (overlay-element-position overlay overlay-size) zoom)
                 orig-frame       (when (:orig-frame-id animation-vals)
                                    (d/seek #(= (:id %) (:orig-frame-id animation-vals)) frames))
                 size             (calculate-size (:objects page) frame zoom)
                 orig-size        (when orig-frame
                                    (calculate-size (:objects page) orig-frame zoom))
                 wrapper-size     (cond-> (calculate-wrapper size orig-size zoom)
                                    ;; it slides in and out at the edge of the screen
                                    (stays-on-screen? overlay on-screen?)
                                    (assoc :height (* zoom (- (dm/get-in (dvs/design-box frame) [:selrect :height])
                                                              (or overlay-drop 0)))))]
             (case (:kind animation-vals)
               :open-overlay
               (let [start! #(interactions/animate-open-overlay
                              (:animation animation-vals)
                              overlay-viewport
                              wrapper-size
                              overlay-size
                              overlay-position)]
                 (if (and wasm? (some? overlay-viewport))
                   (.then (rwv/when-frame-rendered overlay-viewport overlay-frame-id wasm-transition-wait-ms)
                          (fn [_]
                            (dom/set-style! overlay-viewport "visibility" "")
                            (start!)))
                   (start!)))

               :close-overlay
               (interactions/animate-close-overlay
                (:animation animation-vals)
                overlay-viewport
                wrapper-size
                overlay-size
                overlay-position
                (:id (:frame overlay)))

               nil))))))

    (mf/use-effect
     (mf/deps text-shapes)
     (fn []
       (let [text-nodes (->> text-shapes (mapcat #(txt/node-seq txt/is-text-node? (:content %))))
             fonts (into #{} (keep :font-id) text-nodes)]
         (run! fonts/ensure-loaded! fonts))))

    ;; what the page as a whole shows by (see `viewer.scss`): laid out as
    ;; on a phone while its board fills the screen (on a phone only)
    (hooks/use-root-attribute "data-page-phone" (when fills? "true"))
    (hooks/use-root-attribute "data-page-device-only" (when device-only? "true"))

    [:div#viewer-layout
     {:class (stl/css-case
              :force-visible (:show-thumbnails local)
              :viewer-layout (not= section :inspect)
              :inspect-layout (= section :inspect))
      :data-fullscreen fullscreen?
      :data-force-visible (:show-thumbnails local)
      :data-preview (true? preview)
      :data-phone fills?
      ;; the device alone, on the workspace (see `.window.framed` of
      ;; the preview)
      :data-device-only device-only?}


     [:div {:ref content-ref
            :class (stl/css :viewer-content)
            :style (vbg/background-style (vbg/background base-page device-only?)
                                         (first content-size)
                                         (second content-size))}


      [:button {:on-click on-thumbnails-close
                :class (stl/css-case :thumbnails-close true
                                     :invisible (not (:show-thumbnails local false)))}]

      [:> thumbnails-panel* {:frames (:frames base-page)
                             :show (:show-thumbnails local false)
                             :page base-page
                             :index index
                             :thumbnail-data (:thumbnails file)}]

      (when (= section :interactions)
        [:div {:ref stage-ref
               :class (stl/css :device-stage)}
         (when (some? device-layout)
           [:> device-drawing* {:layout device-layout
                                :kind (:kind device)
                                :finish device-finish
                                :label (:name frame)}])])

      [:section#viewer-section {:ref viewer-section-ref
                                :data-viewer-section true
                                :class (stl/css-case :viewer-section true
                                                     :fullscreen fullscreen?
                                                     :in-device (some? device-layout)
                                                     :device-fit (and (some? device-layout) (= "whole" (:fit device)))
                                                     :device-fit-height (and (some? device-layout) (= "height" (:fit device))))
                                ;; fitted, round the board its background
                                :style (when (some? device-layout)
                                         (cond-> (dfr/screen-style device-layout)
                                           (some? (:fit device))
                                           (doto (unchecked-set "--fit-color"
                                                                (or (some-> frame :fills first :fill-color) "#000")))))
                                :on-click click-on-screen}

       (cond
         (empty? frames)
         [:section {:class (stl/css :empty-state)}
          [:span (tr "viewer.empty-state")]]

         ;; the page as designed, its boards that scroll at their size
         canvas?
         [:*
          [:> canvas-viewport* {:page (get-in data [:pages page-id])
                                :file-id (:id file)
                                :files files
                                :size (:viewport-size local)
                                :comment (dv/can-comment? permissions)
                                :on-drawn #(reset! drawn* true)}]
          [:> canvas-comments-list* {:users users
                                     :page (get-in data [:pages page-id])}]]

         (nil? frame)
         [:section {:class (stl/css :empty-state)}
          (when (some? index)
            [:span (tr "viewer.frame-not-found")])]

         (some? frame)
         (if (= :inspect section)
           [:& inspect/viewport
            {:frame frame
             :page page
             :file file
             :section section
             :local local
             :size size
             :index index
             :viewer-pagination viewer-pagination
             :interactions-mode interactions-mode
             :share-id share-id
             :phone fills?
             ;; back on a phone to the interactions, its options open
             :on-back #(reset! sheet* true)}]

           [:& (mf/provider ctx/current-zoom) {:value zoom}
            [:& viewer-wrapper
             {:wrapper-size wrapper-size
              :orig-frame orig-frame
              :orig-viewport-ref orig-viewport-ref
              :orig-size orig-size
              :page page
              :file file
              :users users
              :current-viewport-ref current-viewport-ref
              :size size
              :frame frame
              :interactions-mode interactions-mode
              :overlays overlays
              :zoom zoom
              :section section
              :index index
              :animated (some? clock)
              :sound board-sound?
              ;; turned in a device, its fixed layers are where the
              ;; screen turned has them (see `dvt/turn-objects`)
              :fixed-drop (when drops? (fixed-drop frame screen))
              :on-screen on-screen?
              :overlay-drop overlay-drop
              ;; the boards of a change where each shows alone (see
              ;; `alone-offset`); in a device at the top of its screen
              :screen (when (nil? device-layout) (:viewport-size local))
              :orig-shift (:nav-shift (d/seek :orig-frame-id (vals current-animations)))
              ;; containers scroll in the prototype, with WASM (see
              ;; `use-scroll-ref`)
              :scroll (and wasm? (= section :interactions))}]]))]

      ;; the island, notch or camera of the device, over its screen, and
      ;; a loader on it until the first board is drawn (the preview has
      ;; its own)
      (when (some? device-layout)
        [:div {:ref cutouts-ref
               :class (stl/css :device-stage :device-cutouts)}
         (when-not (or (true? preview) drawn?)
           [:div {:class (stl/css :device-loading)
                  :style (dfr/screen-style device-layout)}
            [:> loader* {:class (stl/css :device-loader)
                         :title (tr "labels.loading")
                         :overlay true
                         :width (mth/clamp (mth/round (* 0.4 (dm/get-in device-layout [:screen :w]))) 32 100)}]])
         [:> device-drawing* {:layout device-layout
                              :kind (:kind device)
                              :finish device-finish
                              :cutouts true}]])

      (when (and (some? fold) (some? device-layout))
        [:div {:class (stl/css :device-stage :device-fold)}
         [:> device-fold* {:key (:key fold)
                           :fold fold
                           :finish device-finish
                           :screen-ref viewer-section-ref
                           :live [stage-ref viewer-section-ref cutouts-ref]
                           :ready #(rwv/when-rendered (mf/ref-val current-viewport-ref) 400)
                           :on-done end-fold}]])]

     ;; on a phone the board alone: two fingers held open what the
     ;; bars hold elsewhere, which a note tells each time the prototype
     ;; shows, once its board does, above its controls when they show
     (when (and fills? drawn? hint? (not sheet?) (not canvas?))
       [:> phone-sheet/hold-hint* {:on-hide hide-hint :raised controls?}])

     ;; the controls of its boards and its animation at hand, as chosen
     ;; in the sheet
     (when (and fills? drawn? controls? (not sheet?) (not canvas?))
       [:> phone-sheet/screen-controls* {:index index
                                         :total (count (:frames page))
                                         :timeline timeline}])

     ;; on the canvas it stays, docked at the bottom
     (when (and fills? (or sheet? canvas?))
       [:> phone-sheet/phone-sheet*
        {:page page
         :file file
         :project project
         :on-switch #(do (mf/set-ref-val! switched-ref true)
                         (reset! sheet* true))
         :frame frame
         :index index
         :is-canvas canvas?
         :is-docked canvas?
         :show-controls controls?
         :on-show-controls #(reset! controls* %)
         ;; the canvas of the page as a whole is a phone's (see
         ;; `canvas?`): a tablet shows the page in the editor
         :has-canvas (and phone? wasm? (contains? cf/flags :phone-canvas))
         :permissions permissions
         :section section
         :interactions-mode interactions-mode
         :timeline timeline
         :on-close #(reset! sheet* false)}])

     (when-not preview
       [:& header/header {:project project
                          :index index
                          :file file
                          :page page
                          :frame frame
                          :permissions permissions
                          :zoom zoom
                          :section section
                          :shown-thumbnails (:show-thumbnails local)
                          :interactions-mode interactions-mode
                          :share share
                          :device (:device local)
                          :framed (some? device)
                          :turns (and (some? device) (dvd/turns? (:kind device)))}])]))

;; --- Component: Viewer

(mf/defc viewer*
  [{:keys [file-id share-id page-id preview follow] :as props}]
  (let [page-ref (mf/use-ref page-id)]
    (mf/with-effect [file-id share-id]
      ;; a link without a page, as a tap on a file in the dashboard of a
      ;; phone opens, gets the first one (see `dv/bundle-fetched`)
      (let [params (d/without-nils {:file-id file-id
                                    :page-id (mf/ref-val page-ref)
                                    :share-id share-id})]
        ;; before it shows a screen, which it then shows in its own history
        (when preview
          (st/emit! (dvp/start-preview)))
        (st/emit! (dv/initialize params))
        (fn []
          (st/emit! (dv/finalize params)))))

    ;; another page of the file it shows, or the first one of a link
    ;; without a page: the file holds them all, nothing fetched again
    (mf/with-effect [page-id]
      (when (not= page-id (mf/ref-val page-ref))
        (mf/set-ref-val! page-ref page-id)
        (st/emit! (dv/show-page)))))

  ;; live, on a phone: what is saved and the board selected in the
  ;; workspace (see `dvf/start`)
  (mf/with-effect [file-id follow]
    (when (and follow (not preview))
      (st/emit! (dvf/start file-id))
      #(st/emit! dvf/stop)))

  (if-let [data (mf/deref refs/viewer-data)]
    (let [props (obj/merge props #js {:data data :key (dm/str file-id)})]
      [:*
       [:> modal-container*]
       [:> viewer-content* props]])

    [:> loader*  {:title (tr "labels.loading")
                  :overlay true}]))


(mf/defc viewer-page*
  {::mf/lazy-load true}
  [{:keys [file-id] :as props}]

  (mf/with-effect [file-id]
    (when-not (uuid? file-id)
      (ex/raise :type :not-found
                :code :missing-file-id
                :hint "provided file-id is invalid uuid or nil")))

  (when (uuid? file-id)
    [:> viewer* props]))
