;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.phone-canvas-test
  "The canvas of the view mode of a phone (see `viewer.canvas`)."
  (:require
   [app.common.uuid :as uuid]
   [app.main.ui.viewer.canvas :as canvas]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(t/deftest the-canvas-renders-as-the-viewer-may-comment-or-not
  ;; whether it may comment was read through a hook skipped when it may
  ;; not: a change of it as the canvas shows (a new role in the team)
  ;; broke the view mode
  (let [page {:id (uuid/custom 6 1) :objects {uuid/zero {:id uuid/zero :type :frame :shapes []}}}
        view (fn [comment]
               (mf/element canvas/canvas-viewport* #js {:page page
                                                        :fileId (uuid/custom 6 2)
                                                        :files {}
                                                        :size {:width 0 :height 0}
                                                        :comment comment}))
        errors (atom [])]
    (thd/with-dom
      (fn [{:keys [root document window]}]
        (.addEventListener window "error" #(swap! errors conj (.-message %)))
        (thd/render! root (view true))
        (t/is (some? (.querySelector document "canvas")))
        (thd/render! root (view false))
        (thd/render! root (view true))
        (t/is (some? (.querySelector document "canvas")) "still there as it may comment again")
        (t/is (empty? @errors))))))
