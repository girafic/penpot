;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.motion-numeric-fields-test
  "The number fields of Penpot Motion are the number field of the design
  system, which shows with its cursor that a drag changes the value: the
  value of a property in the timeline and the labelled numbers of the
  Motion menus, scrubbable while they can be changed."
  (:require
   [app.common.uuid :as uuid]
   [app.main.store :as st]
   [app.main.ui.workspace.sidebar.options.menus.motion-field :refer [labelled-number*]]
   [app.main.ui.workspace.timeline]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [rumext.v2 :as mf]))

(def ^:private property-value*
  @#'app.main.ui.workspace.timeline/property-value*)

(defn- field
  "The number field of the design system in `document`."
  [document]
  (.querySelector document "[data-testid=numeric-input-wrapper]"))

(defn- scrubbable?
  [node]
  (boolean (re-find #"scrubbable" (.-className node))))

(defn- ^:async render-with
  "Render `element` and call `f` with the DOM."
  [element f]
  (await
   (mock/with-mocks*
     {st/emit! (mock/emit-into (atom []))}
     (await
      (thd/with-dom
        (fn [{:keys [root document]}]
          (thd/render! root element)
          (f document)
          (thd/settle)))))))

(t/deftest ^:async the-value-of-a-keyframe-at-the-playhead-scrubs
  (let [shape-id (uuid/next)]
    (await
     (render-with
      (mf/html [:> property-value* {:shape-id shape-id
                                    :property :opacity
                                    :value 0.5
                                    :keyframe {:id (uuid/next) :time 0 :value 0.5}}])
      (fn [document]
        (let [node (field document)]
          (t/is (some? node) "the number field of the design system")
          (t/is (scrubbable? node) "a drag changes the keyframe")
          (t/is (not (.-disabled (.querySelector node "input"))))))))
    (await
     (render-with
      (mf/html [:> property-value* {:shape-id shape-id
                                    :property :opacity
                                    :value 0.5}])
      (fn [document]
        (let [node (field document)]
          (t/is (not (scrubbable? node)) "without a keyframe at the playhead nothing to drag")
          (t/is (.-disabled (.querySelector node "input")))))))))

(t/deftest ^:async a-labelled-number-scrubs-unless-disabled
  (await
   (render-with
    (mf/html [:> labelled-number* {:label "Angle" :hint "The angle" :unit "°" :value 45
                                   :on-change (fn [_])}])
    (fn [document]
      (let [node (field document)]
        (t/is (scrubbable? node))
        (t/is (= "°" (.-textContent (.querySelector document "[class*=unit]"))) "the unit after the value")))))
  (await
   (render-with
    (mf/html [:> labelled-number* {:label "Angle" :hint "The angle" :unit "°" :value 45 :disabled true
                                   :on-change (fn [_])}])
    (fn [document]
      (t/is (not (scrubbable? (field document)))))))
  (await
   (render-with
    (mf/html [:> labelled-number* {:label "Angle" :hint "The angle" :unit "°" :value :multiple
                                   :on-change (fn [_])}])
    (fn [document]
      (t/is (= "" (.-value (.querySelector document "input"))) "mixed values show no number")))))
