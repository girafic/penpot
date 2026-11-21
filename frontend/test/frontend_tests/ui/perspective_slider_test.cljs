;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.perspective-slider-test
  "The ends of the slider of the perspective of several boards (see
  `camera/boards-range`)."
  (:require
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.sidebar.options.menus.camera :as camera]
   [cljs.test :as t :include-macros true]))

(defn- board
  [id x w h & {:as attrs}]
  (-> (cts/setup-shape {:type :frame :x x :y 0 :width w :height h})
      (merge {:id id :parent-id uuid/zero :frame-id uuid/zero :shapes []} attrs)))

(t/deftest the-slider-of-several-boards-keeps-each-clear-and-reaches-the-farthest
  (let [big     (uuid/custom 4 1)
        small   (uuid/custom 4 2)
        objects {big   (board big 0 1080 720)
                 small (board small 2000 20 20)}]
    ;; one alone: a tenth of the board near, ten boards far; the small one
    ;; within the limits, 100 to 400
    (t/is (= {:min 108 :max 10800} (camera/boards-range objects [big])))
    (t/is (= {:min 100 :max 400} (camera/boards-range objects [small])))
    (t/is (= {:min 108 :max 10800} (camera/boards-range objects [big small]))
          "the near end that keeps both clear, the far end of the farthest")
    (t/is (nil? (camera/boards-range objects [(uuid/custom 4 3)])) "none for a layer that is gone")))
