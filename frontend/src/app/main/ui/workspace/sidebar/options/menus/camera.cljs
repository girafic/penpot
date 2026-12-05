;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.sidebar.options.menus.camera
  "Where the camera of a board is and looks (Penpot Motion, see
  `app.common.geom.tilt/camera-view`): rows of the 3D view of a board in
  the Design tab."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.common.geom.tilt :as gtl]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.undo :as dwu]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.workspace.sidebar.options.menus.motion-field :refer [labelled-number*]]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [goog.events :as events]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private ref:timeline
  (l/derived dwa/current-timeline st/state))

(defn- fields
  "The fields, two by two: the attr, its label, its hint, its unit and
  how far it goes."
  []
  [[:camera-x "X" (tr "workspace.options.camera.x.hint") "px" 100000]
   [:camera-y "Y" (tr "workspace.options.camera.y.hint") "px" 100000]
   [:camera-z "Z" (tr "workspace.options.camera.z.hint") "px" 100000]
   [:camera-pan (tr "workspace.options.camera.pan") (tr "workspace.options.camera.pan.hint") "°" 3600]
   [:camera-tilt (tr "workspace.options.camera.tilt") (tr "workspace.options.camera.tilt.hint") "°" 3600]
   [:camera-roll (tr "workspace.options.camera.roll") (tr "workspace.options.camera.roll.hint") "°" 3600]])

(mf/defc camera-field*
  {::mf/private true}
  [{:keys [attr label hint unit limit value on-change keyframes?]}]
  (let [on-change (mf/use-fn (mf/deps attr on-change) #(on-change attr %))]
    [:div {:class (stl/css-case :camera-row true
                                :camera-x (= :camera-x attr)
                                :camera-y (= :camera-y attr)
                                :camera-z (= :camera-z attr)
                                :camera-pan (= :camera-pan attr)
                                :camera-tilt (= :camera-tilt attr)
                                :camera-roll (= :camera-roll attr))}
     [:> labelled-number* {:label label
                           :hint hint
                           :unit unit :min (- limit) :max limit
                           :keyframes (when keyframes? attr)
                           :value (or value 0)
                           :on-change on-change}]]))

(mf/defc camera-menu*
  "Where the camera of the boards `ids` is and looks, as `values` (their
  values, `:multiple` where they differ) has it: its move from where it
  rests and its turn, two by two. An animated part of it takes the value
  at the playhead, as the rest of the camera does."
  [{:keys [ids values]}]
  (let [motion-id (mf/use-ctx ctx/motion-shape-id)
        ;; in motion mode, with the diamonds of the selected layers
        keyed?    (boolean (seq (mf/use-ctx ctx/motion-shape-ids)))
        on-change
        (mf/use-fn
         (mf/deps ids motion-id)
         (fn [attr value]
           (when (number? value)
             (if (and (some? motion-id)
                      (seq (cta/property-keyframes (deref ref:timeline) motion-id attr)))
               (st/emit! (dwa/set-value-at-playhead motion-id attr value))
               ;; at rest a part of it keeps no value
               (st/emit! (dwsh/update-shapes ids #(if (zero? value) (dissoc % attr) (assoc % attr value))))))))]
    [:*
     [:div {:class (stl/css :camera-title)
            :title (tr "workspace.options.camera.hint")}
      (tr "workspace.options.camera")]
     (for [[attr label hint unit limit] (fields)]
       [:> camera-field* {:key (name attr)
                          :attr attr
                          :label label
                          :hint hint
                          :unit unit
                          :limit limit
                          :value (get values attr)
                          :keyframes? keyed?
                          :on-change on-change}])]))

(def ^:private slider-steps
  "How many steps the perspective slider has from its near end to its far
  one."
  1000)

(defn boards-range
  "How near and how far the viewer of the boards `ids` of `objects` makes
  sense (see `gtl/perspective-range`): the nearest of their near ends that
  keeps every one clear of its layers, the farthest far end."
  [objects ids]
  (let [ranges (keep #(some->> (get objects %) (gtl/perspective-range objects)) ids)]
    (when (seq ranges)
      (let [near (reduce max (map :min ranges))]
        {:min near
         :max (max (reduce max (map :max ranges)) (* 2 near))}))))

(mf/defc perspective-slider*
  "The perspective of the boards `ids` (`value`, their `:perspective`, a
  number or `:multiple`) on a slider whose ends follow them (see
  `gtl/perspective-range`): near, its viewer just clear of their layers,
  on the left; far, where they barely show perspective, on the right. It
  moves by ratio, as the eye sees the change. A drag is one undo step;
  the value goes through `on-change` as the field's does, and a `token`
  on the perspective is detached first (`on-detach`)."
  [{:keys [ids value disabled token on-change on-detach]}]
  (let [range-ref (mf/with-memo [ids]
                    (l/derived #(boards-range % ids) refs/workspace-page-objects =))
        range     (mf/deref range-ref)
        distance  (if (number? value) value gtl/default-perspective)
        position  (if (some? range)
                    (dm/str (* slider-steps (gtl/perspective->share range distance)))
                    "0")

        on-pointer-down
        (mf/use-fn
         (fn [_]
           (let [undo-id (js/Symbol)]
             (st/emit! (dwu/start-undo-transaction undo-id))
             (events/listenOnce js/window "pointerup"
                                #(st/emit! (dwu/commit-undo-transaction undo-id))))))

        on-input
        (mf/use-fn
         (mf/deps range token on-change on-detach)
         (fn [event]
           (when (some? range)
             (let [share (/ (js/parseFloat (dom/get-target-val event)) slider-steps)]
               ;; one token on all of them (`:multiple` where they differ)
               (when (string? token)
                 (on-detach token :perspective))
               (on-change (gtl/share->perspective range share))))))]
    (when (some? range)
      [:div {:class (stl/css :perspective-slider-row)}
       [:input {:type "range"
                :class (stl/css :perspective-slider)
                :min 0
                :max slider-steps
                :step 1
                :value position
                :disabled disabled
                :style #js {"--range-fill" (dm/str (/ (js/parseFloat position) (/ slider-steps 100)) "%")}
                :title (tr "workspace.options.perspective.slider" (:min range) (:max range))
                :aria-label (tr "workspace.options.perspective.slider" (:min range) (:max range))
                :aria-valuetext (dm/str (mth/round distance) " px")
                :on-pointer-down on-pointer-down
                :on-change on-input}]])))
