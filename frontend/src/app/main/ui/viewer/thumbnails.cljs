;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.viewer.thumbnails
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.shapes :as gsh]
   [app.main.data.viewer :as dv]
   [app.main.render :as render]
   [app.main.store :as st]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.foundations.assets.icon :as i]
   [app.util.dom :as dom]
   [app.util.i18n :as i18n :refer [tr]]
   [app.util.timers :as ts]
   [rumext.v2 :as mf]))

(def ^:private thumbnail-width
  "How wide a thumbnail of the list is, px: an arrow scrolls it by one."
  152)

(defn wheel-scroll
  "How far (px, across) a wheel turned by `dx` `dy` (its deltas) scrolls the
  list of the thumbnails: the turn of a wheel up and down scrolls it across;
  a trackpad that scrolls across scrolls it itself."
  [dx dy]
  (when (and (zero? dx) (not (zero? dy)))
    dy))

(mf/defc thumbnails-content*
  "The thumbnails of the boards, as a grid (`is-expanded`), or in one row
  that scrolls across: by a finger, a trackpad, a wheel and the arrows at
  its ends (it moved by the wheel and the arrows only before, a finger
  could not move it)."
  [{:keys [children is-expanded]}]
  (let [container (mf/use-ref)

        scroll-by!
        (mf/use-fn
         (fn [dx]
           (when-let [^js node (mf/ref-val container)]
             (.scrollBy node #js {:left dx :behavior "smooth"}))))

        on-left-arrow-click
        (mf/use-fn (mf/deps scroll-by!) #(scroll-by! (- thumbnail-width)))

        on-right-arrow-click
        (mf/use-fn (mf/deps scroll-by!) #(scroll-by! thumbnail-width))

        on-wheel
        (mf/use-fn
         (fn [event]
           (let [^js event (dom/event->native-event event)]
             (when-let [dx (wheel-scroll (.-deltaX event) (.-deltaY event))]
               (when-let [^js node (mf/ref-val container)]
                 (set! (.-scrollLeft node) (+ (.-scrollLeft node) ^number dx)))))))]

    (if is-expanded
      [:div {:class (stl/css :thumbnails-content)}
       [:div {:class (stl/css :thumbnails-list-expanded)} children]]

      [:div {:class (stl/css :thumbnails-content)}
       [:> icon-button* {:variant "ghost"
                         :class (stl/css :scroll-handler)
                         :tooltip-class (stl/css :left-scroll-handler)
                         :aria-label (tr "viewer.thumbnails.scroll-left")
                         :icon i/arrow-left
                         :on-click on-left-arrow-click}]
       [:> icon-button* {:variant "ghost"
                         :class (stl/css :scroll-handler)
                         :tooltip-class (stl/css :right-scroll-handler)
                         :aria-label (tr "viewer.thumbnails.scroll-right")
                         :icon i/arrow-right
                         :on-click on-right-arrow-click}]

       [:div {:class (stl/css :thumbnails-list)
              :ref container
              :on-wheel on-wheel}
        [:div {:class (stl/css :thumbnails-list-inside)}
         children]]])))

(mf/defc thumbnails-summary*
  [{:keys [on-toggle-expand on-close total is-expanded]}]
  [:div {:class (stl/css :thumbnails-summary)}
   [:span {:class (stl/css :counter)}
    (tr "labels.num-of-frames" (i18n/c total))]
   [:span {:class (stl/css :actions)}
    [:> icon-button* {:variant "ghost"
                      :aria-label (if is-expanded
                                    (tr "labels.collapse")
                                    (tr "labels.expand"))
                      :aria-expanded (boolean is-expanded)
                      :icon (if is-expanded i/arrow-up i/arrow-down)
                      :on-click on-toggle-expand}]
    [:> icon-button* {:variant "ghost"
                      :aria-label (tr "labels.close")
                      :icon i/close
                      :on-click on-close}]]])

(mf/defc thumbnail-item*
  {::mf/wrap [mf/memo
              #(mf/deferred % ts/idle-then-raf)]}
  [{:keys [is-selected frame on-click index objects page-id thumbnail-data]}]

  (let [;; the same each render: selecting a board does not draw its
        ;; picture again
        preview (mf/with-memo [frame objects page-id thumbnail-data]
                  (let [children-ids    (cfh/get-children-ids objects (:id frame))
                        children-bounds (gsh/shapes->rect (concat [frame] (->> children-ids (keep (d/getf objects)))))]
                    (-> frame
                        (assoc :thumbnail (get thumbnail-data (dm/str page-id (:id frame))))
                        (assoc :children-bounds children-bounds))))]

    [:button {:class (stl/css :thumbnail-item)
              :on-click #(on-click % index)}
     [:div {:class (stl/css-case :thumbnail-preview true
                                 :selected is-selected)}
      [:& render/frame-svg {:frame preview
                            :objects objects
                            :use-thumbnails true}]]
     [:div {:class (stl/css :thumbnail-info)
            :title (:name frame)}
      (:name frame)]]))

(mf/defc thumbnails-panel*
  [{:keys [frames page index show thumbnail-data]}]
  (let [expanded-state (mf/use-state false)
        expanded?      (deref expanded-state)
        container      (mf/use-ref)

        objects   (:objects page)
        on-close  #(st/emit! dv/toggle-thumbnails-panel)
        selected  (mf/use-var false)

        ;; the boards draw once the panel first shows: hidden, the
        ;; pictures of all the boards took the view mode of a phone
        ;; more than a second as the board changed
        shown-ref (mf/use-ref false)
        _         (when (true? show) (mf/set-ref-val! shown-ref true))

        on-item-click
        (mf/use-fn
         (mf/deps expanded?)
         (fn [_ index]
           (compare-and-set! selected false true)
           (st/emit! (dv/go-to-frame-by-index index))
           (when expanded?
             (on-close))))

        toggle-expand
        (mf/use-fn
         #(swap! expanded-state not))]
    [:section {:class (stl/css-case :viewer-thumbnails true
                                    :expanded expanded?)
               ;; This is better as an inline-style so it won't make a reflow of every frame inside
               :style {:display (when (not show) "none")}
               :ref container}

     [:> thumbnails-summary* {:on-toggle-expand toggle-expand
                              :on-close on-close
                              :is-expanded expanded?
                              :total (count frames)}]
     [:> thumbnails-content* {:is-expanded expanded?}
      (for [[i frame] (when (mf/ref-val shown-ref) (d/enumerate frames))]
        [:> thumbnail-item* {:index i
                             :key (dm/str (:id frame) "-" i)
                             :frame frame
                             :page-id (:id page)
                             :objects objects
                             :on-click on-item-click
                             :is-selected (= i index)
                             :thumbnail-data thumbnail-data}])]]))
