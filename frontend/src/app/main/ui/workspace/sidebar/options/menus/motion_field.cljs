;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.sidebar.options.menus.motion-field
  "A number of the Penpot Motion menus (the light and the depth cues of a
  board, offset lines), a word before it and its unit after it."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.math :as mth]
   [app.main.ui.ds.controls.numeric-input :refer [numeric-input*]]
   [app.main.ui.workspace.sidebar.options.menus.motion :refer [keyframe-diamond*]]
   [rumext.v2 :as mf]))

(mf/defc labelled-number*
  "A number shown with its `label` and `unit`: `value` (`:multiple`
  mixed), `scale` times what it keeps (percent of a share); `on-change`
  gets what it keeps, a number. With `keyframes`, the diamond of that
  property, in motion mode. The number field of the design system, which
  shows that a drag changes it, sits in the box of the field between the
  word and the unit."
  [{:keys [label hint unit value scale min max disabled on-change keyframes]}]
  (let [scale     (or scale 1)
        on-change (mf/use-fn
                   (mf/deps on-change scale)
                   (fn [value]
                     (when (number? value)
                       (on-change (/ value scale)))))]
    [:div {:class (stl/css :field)}
     [:span {:class (stl/css :label)} label]
     [:> numeric-input* {:disabled (boolean disabled)
                         :min min
                         :max max
                         :property hint
                         :placeholder "0"
                         :on-change on-change
                         :value (cond
                                  (= :multiple value) :multiple
                                  (number? value)     (mth/precision (* scale value) 2))}]
     [:span {:class (stl/css :unit)} unit]
     (when (some? keyframes)
       [:> keyframe-diamond* {:properties [keyframes]}])]))
