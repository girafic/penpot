;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.viewer.interactions
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.modifiers :as gm]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.page :as ctp]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.main.data.comments :as dcm]
   [app.main.data.viewer :as dv]
   [app.main.features :as features]
   [app.main.store :as st]
   [app.main.ui.components.dropdown :refer [dropdown]]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.main.ui.hooks :as h]
   [app.main.ui.viewer.shapes :as shapes]
   [app.main.ui.viewer.viewport-common :as vpc]
   [app.main.ui.viewer.viewport-wasm :as viewport.wasm]
   [app.util.dom :as dom]
   [app.util.i18n :as i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [goog.events :as events]
   [rumext.v2 :as mf]))

(mf/defc viewport-svg*
  {::mf/wrap [mf/memo]}
  [{:keys [page frame base offset size is-fixed delta]}]
  (let [delta     (or delta (gpt/point 0 0))
        vbox      (:vbox size)
        is-fixed  (true? is-fixed)

        frame     (cond-> frame is-fixed (assoc :fixed-scroll true))

        objects   (:objects page)
        objects   (cond-> objects is-fixed (assoc-in [(:id frame) :fixed-scroll] true))

        fixed-ids (vpc/get-fixed-ids objects)

        not-fixed-ids
        (->> (remove (set fixed-ids) (keys objects))
             (remove #(= % uuid/zero)))

        calculate-objects
        (fn [ids]
          (->> ids
               (map (d/getf objects))
               (concat [frame])
               (d/index-by :id)
               (vpc/prepare-objects frame size delta)))

        objects-fixed
        (mf/with-memo [fixed-ids page frame size delta]
          (calculate-objects fixed-ids))

        objects-not-fixed
        (mf/with-memo [not-fixed-ids page frame size delta]
          (calculate-objects not-fixed-ids))

        all-objects
        (mf/with-memo [objects-fixed objects-not-fixed]
          (merge objects-fixed objects-not-fixed))

        wrapper-fixed
        (mf/with-memo [page frame size]
          (shapes/frame-container-factory (assoc objects-fixed ::fixed true) all-objects))

        wrapper-not-fixed
        (mf/with-memo [objects-not-fixed]
          (shapes/frame-container-factory objects-not-fixed all-objects))

        ;; Retrieve frames again with correct modifier
        frame   (get all-objects (:id frame))
        base    (get all-objects (:id base))

        non-delay-interactions
        (->> (:interactions frame)
             (filterv #(not= (:event-type %) :after-delay)))

        fixed-frame
        (-> frame
            (dissoc :fills)
            (assoc :interactions non-delay-interactions))]

    [:& (mf/provider shapes/base-frame-ctx) {:value base}
     [:& (mf/provider shapes/frame-offset-ctx) {:value offset}
      (if is-fixed
        [:svg {:class (stl/css :fixed)
               :view-box vbox
               :width (:width size)
               :height (:height size)
               :version "1.1"
               :xmlnsXlink "http://www.w3.org/1999/xlink"
               :xmlns "http://www.w3.org/2000/svg"
               :fill "none"}
         [:& wrapper-not-fixed {:shape frame :view-box vbox}]]

        [:*
         ;; We have two different svgs for fixed and not fixed elements so we can emulate the sticky css attribute in svg
         [:svg {:class (stl/css :fixed)
                :view-box vbox
                :width (:width size)
                :height (:height size)
                :version "1.1"
                :xmlnsXlink "http://www.w3.org/1999/xlink"
                :xmlns "http://www.w3.org/2000/svg"
                :fill "none"
                :style {:width (:width size)
                        :height (:height size)
                        :z-index 1}}
          [:& wrapper-fixed {:shape fixed-frame :view-box vbox}]]

         [:svg {:class (stl/css :not-fixed)
                :view-box vbox
                :width (:width size)
                :height (:height size)
                :version "1.1"
                :xmlnsXlink "http://www.w3.org/1999/xlink"
                :xmlns "http://www.w3.org/2000/svg"
                :fill "none"}
          [:& wrapper-not-fixed {:shape frame :view-box vbox}]]])]]))

(defn animated-objects
  "`objects` where the animation `modifiers` (a modif-tree, see
  `cltl/animation-tree`) has them: the layers of a board it moves, turns
  or scales follow the board, as on the canvas (see `dwm/set-modifiers`)."
  [objects modifiers]
  (gsh/apply-objects-modifiers objects (gm/set-objects-modifiers modifiers objects)))

(mf/defc animated-viewport-svg*
  "`viewport-svg*` with the shapes of `page` where the animation in
  `modifiers-ref` has them at the playback time (see `viewport*`): it
  renders again at each of its frames."
  {::mf/private true}
  [{:keys [page frame base offset size is-fixed delta modifiers-ref]}]
  (let [modifiers (force (mf/deref modifiers-ref))
        page      (mf/with-memo [page modifiers]
                    (cond-> page
                      (seq modifiers)
                      (update :objects animated-objects modifiers)))]
    [:> viewport-svg* {:page page
                       :frame frame
                       :base base
                       :offset offset
                       :size size
                       :delta delta
                       :is-fixed is-fixed}]))

(mf/defc viewport*
  "The board `frame` of `page`. `modifiers-ref`, when given, holds the
  animation it plays: a ref of the modif-tree at the playback time (a
  delay). The WASM renderer takes each of its frames on its own, the SVG
  one renders again with the shapes where it has them. `is-snapshot`
  keeps WASM from drawing on it: it shows the picture the viewer drew on
  it (the board that leaves when the board changes). `fixed-drop`, the
  px of its first screen below the screen of its device (see
  `viewport.wasm/viewport-wasm*`). `scroll-ref`, the scroll of its
  containers, scrolls them with WASM only."
  {::mf/wrap [mf/memo]}
  [{:keys [interactions-mode frame-offset size delta page frame base-frame is-fixed modifiers-ref scroll-ref
           is-snapshot fixed-drop is-overlay]}]
  (let [;; NOTE: with `use-equal-memo` hook we ensure that all values
        ;; conserves the reference identity for avoid unnecessary
        ;; dummy rerenders.

        mode   (h/use-equal-memo interactions-mode)
        offset (h/use-equal-memo frame-offset)
        size   (h/use-equal-memo size)
        base   base-frame

        render-wasm? (and (features/use-feature "render-wasm/v1")
                          (contains? cf/flags :available-viewer-wasm))]

    (mf/with-effect [mode]
      (let [on-click
            (fn [_]
              (when (= mode :show-on-click)
                (st/emit! (dv/flash-interactions))))

            on-mouse-wheel
            (fn [event]
              (when (kbd/mod? event)
                (dom/prevent-default event)
                (let [event (dom/event->browser-event event)
                      delta (+ (.-deltaY ^js event)
                               (.-deltaX ^js event))]
                  (if (pos? delta)
                    (st/emit! dv/decrease-zoom)
                    (st/emit! dv/increase-zoom)))))

            on-key-down
            (fn [event]
              (when (kbd/esc? event)
                (st/emit! (dcm/close-thread))))


            ;; bind with passive=false to allow the event to be cancelled
            ;; https://stackoverflow.com/a/57582286/3219895
            key1 (events/listen goog/global "wheel" on-mouse-wheel #js {"passive" false})
            key2 (events/listen goog/global "keydown" on-key-down)
            key3 (events/listen goog/global "click" on-click)]
        (fn []
          (events/unlistenByKey key1)
          (events/unlistenByKey key2)
          (events/unlistenByKey key3))))

    (cond
      ^boolean render-wasm?
      [:> viewport.wasm/viewport-wasm* {:page page
                                        :frame frame
                                        :base base
                                        :offset offset
                                        :size size
                                        :delta delta
                                        :is-fixed is-fixed
                                        :is-snapshot is-snapshot
                                        :modifiers-ref modifiers-ref
                                        :scroll-ref scroll-ref
                                        :is-overlay is-overlay
                                        :fixed-drop fixed-drop}]

      (some? modifiers-ref)
      [:> animated-viewport-svg* {:page page
                                  :frame frame
                                  :base base
                                  :offset offset
                                  :size size
                                  :delta delta
                                  :is-fixed is-fixed
                                  :modifiers-ref modifiers-ref}]

      :else
      [:> viewport-svg* {:page page
                         :frame frame
                         :base base
                         :offset offset
                         :size size
                         :delta delta
                         :is-fixed is-fixed}])))

(mf/defc flows-menu*
  {::mf/wrap [mf/memo]}
  [{:keys [page index]}]
  (let [flows            (not-empty (:flows page))
        frames           (:frames page)

        frame            (get frames index)
        frame-id         (dm/get-prop frame :id)

        current-flow*    (mf/use-state #(ctp/get-frame-flow flows frame-id))
        current-flow     (deref current-flow*)

        show-dropdown?*  (mf/use-state false)
        show-dropdown?   (deref show-dropdown?*)

        toggle-dropdown  (mf/use-fn #(swap! show-dropdown?* not))
        hide-dropdown    (mf/use-fn #(reset! show-dropdown?* false))

        select-flow
        (mf/use-fn
         (fn [event]
           (let [flow (-> (dom/get-current-target event)
                          (dom/get-data "value")
                          (d/read-string))]
             (reset! current-flow* flow)
             (st/emit! (dv/go-to-frame (:starting-frame flow))))))]

    (when flows
      [:div {:class (stl/css :view-options-wrapper)}
       [:button {:type "button"
                 :class (stl/css :view-options)
                 :aria-expanded show-dropdown?
                 :aria-haspopup "menu"
                 :on-click toggle-dropdown}
        [:> icon* {:icon-id i/play :size "s" :class (stl/css :icon)}]
        [:span {:class (stl/css :dropdown-title)} (:name current-flow)]
        [:> icon* {:icon-id i/arrow-down
                   :size "s"
                   :class (stl/css :icon-dropdown)}]]
       [:& dropdown {:show show-dropdown?
                     :on-close hide-dropdown}
        [:ul {:class (stl/css :dropdown)}
         (for [[flow-id flow] flows]
           [:li {:key (dm/str "flow-" flow-id)
                 :class (stl/css-case :dropdown-element true
                                      :selected (= flow-id (:id current-flow)))
                 ;; WARN: This is not a best practise, is not very
                 ;; performant DO NOT COPY
                 :data-value (pr-str flow)
                 :on-click select-flow}
            [:span {:class (stl/css :label)} (:name flow)]
            (when (= flow-id (:id current-flow))
              [:> icon* {:icon-id i/tick :size "s" :class (stl/css :icon)}])])]]])))

(mf/defc interactions-menu*
  [{:keys [interactions-mode]}]
  (let [show-dropdown?  (mf/use-state false)
        toggle-dropdown (mf/use-fn #(swap! show-dropdown? not))
        hide-dropdown   (mf/use-fn #(reset! show-dropdown? false))

        select-mode
        (mf/use-fn
         (fn [event]
           (let [mode (some-> (dom/get-current-target event)
                              (dom/get-data "mode")
                              (keyword))]
             (dom/stop-propagation event)
             (st/emit! (dv/set-interactions-mode mode)))))]

    [:div {:class (stl/css :view-options-wrapper)}
     [:button {:type "button"
               :class (stl/css :view-options)
               :aria-expanded (deref show-dropdown?)
               :aria-haspopup "menu"
               ;; its name when only its icon shows (a narrow window)
               :aria-label (tr "viewer.header.interactions")
               :title (tr "viewer.header.interactions")
               :on-click toggle-dropdown}
      [:> icon* {:icon-id i/interaction
                 :size "s"
                 :class (stl/css :narrow-icon)}]
      [:span {:class (stl/css :dropdown-title)} (tr "viewer.header.interactions")]
      [:> icon* {:icon-id i/arrow-down
                 :size "s"
                 :class (stl/css :icon-dropdown)}]]
     [:& dropdown {:show @show-dropdown?
                   :on-close hide-dropdown}
      [:ul {:class (stl/css :dropdown)}
       [:li {:class (stl/css-case :dropdown-element true
                                  :selected (= interactions-mode :hide))
             :on-click select-mode
             :data-mode "hide"}

        [:span {:class (stl/css :label)} (tr "viewer.header.dont-show-interactions")]
        (when (= interactions-mode :hide)
          [:> icon* {:icon-id i/tick :size "s" :class (stl/css :icon)}])]

       [:li {:class (stl/css-case :dropdown-element true
                                  :selected (= interactions-mode :show))
             :on-click select-mode
             :data-mode "show"}
        [:span {:class (stl/css :label)} (tr "viewer.header.show-interactions")]
        (when (= interactions-mode :show)
          [:> icon* {:icon-id i/tick :size "s" :class (stl/css :icon)}])]



       [:li {:class (stl/css-case :dropdown-element true
                                  :selected (= interactions-mode :show-on-click))
             :on-click select-mode
             :data-mode "show-on-click"}

        [:span {:class (stl/css :label)} (tr "viewer.header.show-interactions-on-click")]
        (when (= interactions-mode :show-on-click)
          [:> icon* {:icon-id i/tick :size "s" :class (stl/css :icon)}])]]]]))

(defn- moved-keyframes
  "`keyframes` that move a viewport by `left` `right` `top` or `bottom`
  (px) as `transform`s, which the compositor plays on its own: the main
  thread is busy while the board changes (WASM draws the board that comes
  in), and the moves would jump."
  [keyframes]
  (into-array
   (map (fn [^js keyframe]
          (let [px  #(some-> (unchecked-get keyframe %) str js/parseFloat)
                x   (or (px "left") (some-> (px "right") -))
                y   (or (px "top") (some-> (px "bottom") -))
                out (js/Object.assign #js {} keyframe)]
            (doseq [side ["left" "right" "top" "bottom"]]
              (js-delete out side))
            (when (or (some? x) (some? y))
              (unchecked-set out "transform" (str "translate(" (or x 0) "px, " (or y 0) "px)")))
            out))
        keyframes)))

(defn- animate-pos!
  "`dom/animate!` with `keyframes` as transforms (see `moved-keyframes`)."
  ([item keyframes options]
   (animate-pos! item keyframes options nil))
  ([item keyframes options onfinish]
   (dom/animate! item (moved-keyframes keyframes) options onfinish)))

(def ^:private turn-steps
  "Keyframes of a flip or a cube turn: between two the size changes
  linearly, a little off the one that keeps it in its box."
  12)

(defn- turn-fit
  "How much smaller a board `along` px across the turn, turned `deg`
  about an axis `depth` px behind it and seen from `persp` px, has to be
  to stay in its box: its near side grows, a side of a cube swings out."
  [deg depth along persp]
  (let [rad (mth/radians deg)
        c   (mth/cos rad)
        s   (mth/sin rad)
        a   (/ along 2)]
    (reduce min 1
            (for [x [(- a) a]]
              (let [z     (+ (* (- x) s) (* depth (- c 1)))
                    grow  (/ persp (- persp z))
                    shift (mth/abs (* grow (+ (* x c) (* depth s))))]
                (min (if (pos? shift) (/ a shift) 1) (/ 1 grow)))))))

(defn turn-keyframes
  "The keyframes of the board that leaves and of the one that comes in
  for a `:flip` or `:cube` `animation` (Penpot Motion): a flip turns both
  over about their middle, the next on the back of the one that leaves;
  a cube turns them as two sides about an axis half a board behind. The
  direction is the way the near side goes, as a push moves. Both are
  seen from twice their size away and made smaller together as much as
  they need to stay in their boxes. Returns `[leaves comes-in]`."
  [animation orig-size current-size]
  (let [cube?          (= :cube (:animation-type animation))
        [axis sign]    (case (:direction animation)
                         :left  ["Y" -1]
                         :up    ["X" 1]
                         :down  ["X" -1]
                         ["Y" 1])
        turn           (* sign (if cube? 90 180))
        along          (fn [size] (if (= axis "Y") (:width size) (:height size)))
        persp          (* 2 (max (along orig-size) (along current-size)))
        depth          (fn [size] (if cube? (/ (along size) 2) 0))
        faces          [[orig-size 0 turn] [current-size (- turn) 0]]
        deg-at         (fn [from to t] (+ from (* t (- to from))))
        frames         (for [i (range (inc turn-steps))]
                         (let [t   (/ i turn-steps)
                               fit (reduce min (for [[size from to] faces]
                                                 (turn-fit (deg-at from to t) (depth size)
                                                           (along size) persp)))]
                           [t fit]))
        keyframes      (fn [[size from to]]
                         (let [d (depth size)]
                           (into-array
                            (for [[t fit] frames]
                              #js {:offset t
                                   :transform (dm/str "scale(" fit ") perspective(" persp "px) "
                                                      "translateZ(" (- d) "px) "
                                                      "rotate" axis "(" (deg-at from to t) "deg) "
                                                      "translateZ(" d "px)")}))))]
    (mapv keyframes faces)))

(defn- animate-turn!
  "Plays a `:flip` or `:cube` `animation` on the two viewports (see
  `turn-keyframes`), their backs hidden."
  [animation current-viewport orig-viewport current-size orig-size]
  (let [[leaves comes-in] (turn-keyframes animation orig-size current-size)
        timing            #js {:duration (:duration animation)
                               :easing (name (:easing animation))}]
    (doseq [viewport [orig-viewport current-viewport]]
      (dom/set-css-property! viewport "backface-visibility" "hidden"))
    (dom/animate! orig-viewport leaves timing)
    (dom/animate! current-viewport comes-in timing
                  (fn []
                    (dom/set-css-property! current-viewport "backface-visibility" "")
                    (st/emit! (dv/complete-animation :go-to-frame))))))

(defn animate-go-to-frame
  [animation current-viewport orig-viewport current-size orig-size wrapper-size]
  (case (:animation-type animation)

    ;; Why use three keyframes instead of two?
    ;; If we use two keyframes, the first frame
    ;; will disappear while the second frame
    ;; is still appearing.
    ;; ___  ___
    ;;    \/
    ;; ___/\___
    ;;     ^ in here we have 50% opacity of both frames so the background
    ;;       is visible.
    ;;
    ;; This solution waits until the second frame
    ;; has appeared to disappear the first one.
    ;; ________
    ;;   /\
    ;; _/  \___
    ;;    ^ in here we have 100% opacity of the first frame and 0% opacity.
    :dissolve
    (do (animate-pos! orig-viewport
                      [#js {:opacity "100%"}
                       #js {:opacity "0%"}
                       #js {:opacity "0%"}]
                      #js {:delay (/ (:duration animation) 3)
                           :duration (/ (* 2 (:duration animation)) 3)
                           :easing (name (:easing animation))})
        (animate-pos! current-viewport
                      [#js {:opacity "0%"}
                       #js {:opacity "100%"}
                       #js {:opacity "100%"}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :go-to-frame))))

    :slide
    (case (:way animation)

      :in
      (case (:direction animation)

        :right
        (let [offset (+ (:width current-size)
                        (/ (- (:width wrapper-size) (:width current-size)) 2))]
          (animate-pos! current-viewport
                        [#js {:left (str "-" offset "px")}
                         #js {:left "0"}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! orig-viewport
                          [#js {:left "0"
                                :opacity "100%"}
                           #js {:left (str (* offset 0.2) "px")
                                :opacity "0"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :left
        (let [offset (+ (:width current-size)
                        (/ (- (:width wrapper-size) (:width current-size)) 2))]
          (animate-pos! current-viewport
                        [#js {:right (str "-" offset "px")}
                         #js {:right "0"}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! orig-viewport
                          [#js {:right "0"
                                :opacity "100%"}
                           #js {:right (str (* offset 0.2) "px")
                                :opacity "0"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :up
        (let [offset (+ (:height current-size)
                        (/ (- (:height wrapper-size) (:height current-size)) 2))]
          (animate-pos! current-viewport
                        [#js {:bottom (str "-" offset "px")}
                         #js {:bottom "0"}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! orig-viewport
                          [#js {:bottom "0"
                                :opacity "100%"}
                           #js {:bottom (str (* offset 0.2) "px")
                                :opacity "0"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :down
        (let [offset (+ (:height current-size)
                        (/ (- (:height wrapper-size) (:height current-size)) 2))]
          (animate-pos! current-viewport
                        [#js {:top (str "-" offset "px")}
                         #js {:top "0"}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! orig-viewport
                          [#js {:top "0"
                                :opacity "100%"}
                           #js {:top (str (* offset 0.2) "px")
                                :opacity "0"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))}))))

      :out
      (case (:direction animation)

        :right
        (let [offset (+ (:width orig-size)
                        (/ (- (:width wrapper-size) (:width orig-size)) 2))]
          (dom/set-css-property! orig-viewport "z-index" 10000)
          (animate-pos! orig-viewport
                        [#js {:right "0"}
                         #js {:right (str "-" offset "px")}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! current-viewport
                          [#js {:right (str (* offset 0.2) "px")
                                :opacity "0"}
                           #js {:right "0"
                                :opacity "100%"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :left
        (let [offset (+ (:width orig-size)
                        (/ (- (:width wrapper-size) (:width orig-size)) 2))]
          (dom/set-css-property! orig-viewport "z-index" 10000)
          (animate-pos! orig-viewport
                        [#js {:left "0"}
                         #js {:left (str "-" offset "px")}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! current-viewport
                          [#js {:left (str (* offset 0.2) "px")
                                :opacity "0"}
                           #js {:left "0"
                                :opacity "100%"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :up
        (let [offset (+ (:height orig-size)
                        (/ (- (:height wrapper-size) (:height orig-size)) 2))]
          (dom/set-css-property! orig-viewport "z-index" 10000)
          (animate-pos! orig-viewport
                        [#js {:top "0"}
                         #js {:top (str "-" offset "px")}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! current-viewport
                          [#js {:top (str (* offset 0.2) "px")
                                :opacity "0"}
                           #js {:top "0"
                                :opacity "100%"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))

        :down
        (let [offset (+ (:height orig-size)
                        (/ (- (:height wrapper-size) (:height orig-size)) 2))]
          (dom/set-css-property! orig-viewport "z-index" 10000)
          (animate-pos! orig-viewport
                        [#js {:bottom "0"}
                         #js {:bottom (str "-" offset "px")}]
                        #js {:duration (:duration animation)
                             :easing (name (:easing animation))}
                        #(st/emit! (dv/complete-animation :go-to-frame)))
          (when (:offset-effect animation)
            (animate-pos! current-viewport
                          [#js {:bottom (str (* offset 0.2) "px")
                                :opacity "0"}
                           #js {:bottom "0"
                                :opacity "100%"}]
                          #js {:duration (:duration animation)
                               :easing (name (:easing animation))})))))

    :push
    (case (:direction animation)

      :right
      (let [offset (:width wrapper-size)]
        (animate-pos! current-viewport
                      [#js {:left (str "-" offset "px")}
                       #js {:left "0"}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :go-to-frame)))
        (animate-pos! orig-viewport
                      [#js {:left "0"}
                       #js {:left (str offset "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}))

      :left
      (let [offset (:width wrapper-size)]
        (animate-pos! current-viewport
                      [#js {:right (str "-" offset "px")}
                       #js {:right "0"}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :go-to-frame)))
        (animate-pos! orig-viewport
                      [#js {:right "0"}
                       #js {:right (str offset "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}))

      :up
      (let [offset (:height wrapper-size)]
        (animate-pos! current-viewport
                      [#js {:bottom (str "-" offset "px")}
                       #js {:bottom "0"}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :go-to-frame)))
        (animate-pos! orig-viewport
                      [#js {:bottom "0"}
                       #js {:bottom (str offset "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}))

      :down
      (let [offset (:height wrapper-size)]
        (animate-pos! current-viewport
                      [#js {:top (str "-" offset "px")}
                       #js {:top "0"}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :go-to-frame)))
        (animate-pos! orig-viewport
                      [#js {:top "0"}
                       #js {:top (str offset "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))})))

    (:flip :cube)
    (animate-turn! animation current-viewport orig-viewport current-size orig-size)))

(defn animate-open-overlay
  [animation overlay-viewport
   wrapper-size overlay-size overlay-position]
  (when (some? overlay-viewport)
    (case (:animation-type animation)

      :dissolve
      (dom/animate! overlay-viewport
                    [#js {:opacity "0"}
                     #js {:opacity "100"}]
                    #js {:duration (:duration animation)
                         :easing (name (:easing animation))}
                    #(st/emit! (dv/complete-animation :open-overlay)))

      :slide
      (case (:direction animation) ;; way and offset-effect are ignored

        :right
        (dom/animate! overlay-viewport
                      [#js {:left (str "-" (:width overlay-size) "px")}
                       #js {:left (str (:x overlay-position) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :open-overlay)))

        :left
        (dom/animate! overlay-viewport
                      [#js {:left (str (:width wrapper-size) "px")}
                       #js {:left (str (:x overlay-position) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :open-overlay)))

        :up
        (dom/animate! overlay-viewport
                      [#js {:top (str (:height wrapper-size) "px")}
                       #js {:top (str (:y overlay-position) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :open-overlay)))

        :down
        (dom/animate! overlay-viewport
                      [#js {:top (str "-" (:height overlay-size) "px")}
                       #js {:top (str (:y overlay-position) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation :open-overlay)))))))

(defn animate-close-overlay
  [animation overlay-viewport
   wrapper-size overlay-size overlay-position overlay-id]
  (when (some? overlay-viewport)
    (case (:animation-type animation)

      :dissolve
      (dom/animate! overlay-viewport
                    [#js {:opacity "100"}
                     #js {:opacity "0"}]
                    #js {:duration (:duration animation)
                         :easing (name (:easing animation))}
                    #(st/emit! (dv/complete-animation overlay-id)
                               (dv/close-overlay overlay-id)))

      :slide
      (case (:direction animation) ;; way and offset-effect are ignored

        :right
        (dom/animate! overlay-viewport
                      [#js {:left (str (:x overlay-position) "px")}
                       #js {:left (str (:width wrapper-size) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation overlay-id)
                                 (dv/close-overlay overlay-id)))

        :left
        (dom/animate! overlay-viewport
                      [#js {:left (str (:x overlay-position) "px")}
                       #js {:left (str "-" (:width overlay-size) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation overlay-id)
                                 (dv/close-overlay overlay-id)))

        :up
        (dom/animate! overlay-viewport
                      [#js {:top (str (:y overlay-position) "px")}
                       #js {:top (str "-" (:height overlay-size) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation overlay-id)
                                 (dv/close-overlay overlay-id)))

        :down
        (dom/animate! overlay-viewport
                      [#js {:top (str (:y overlay-position) "px")}
                       #js {:top (str (:height wrapper-size) "px")}]
                      #js {:duration (:duration animation)
                           :easing (name (:easing animation))}
                      #(st/emit! (dv/complete-animation overlay-id)
                                 (dv/close-overlay overlay-id)))))))

