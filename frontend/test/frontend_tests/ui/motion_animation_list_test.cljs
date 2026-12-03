;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.motion-animation-list-test
  "An item of the Animations list of the Design tab (`sortable-animation*`)
  stays the same element when its lock is toggled, so an open item stays
  open; locked, its grip takes no drag. That the list renders every item
  through it, locked or not, the probe `menus.mjs` checks in the
  workspace (unlocking an open item keeps it open)."
  (:require
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.sidebar.options.menus.motion]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(def ^:private sortable-animation*
  @#'app.main.ui.workspace.sidebar.options.menus.motion/sortable-animation*)

(mf/defc counter*
  "A child with a state of its own: what an open item keeps."
  []
  (let [n* (mf/use-state 0)]
    [:button {:data-counter true :on-click #(swap! n* inc)} (str (deref n*))]))

(t/deftest a-lock-toggled-keeps-the-item-as-it-is
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (let [shape-id (uuid/next)
            el       #(mf/element sortable-animation* #js {:shapeId shape-id :index 0 :locked %
                                                           :children (mf/element counter*)})
            item     #(.querySelector document "[class*=sortable-animation]")
            counter  #(.querySelector document "[data-counter]")
            ;; what `use-sortable` marks, whatever the markup of the grip
            grip     #(.querySelector (item) "[draggable]")]
        (thd/render! root (el false))
        (thd/click! window (counter))
        (let [before (item)]
          (t/is (= "1" (.-textContent (counter))))
          (t/is (= "true" (.getAttribute (grip) "draggable")))
          (thd/render! root (el true))
          (t/is (identical? before (item)) "the same element")
          (t/is (= "1" (.-textContent (counter))) "its content keeps its state")
          (t/is (re-find #"locked" (.-className (item))))
          (t/is (= "false" (.getAttribute (grip) "draggable")) "its grip takes no drag")
          (thd/render! root (el false))
          (t/is (identical? before (item)) "unlocked again, still the same")
          (t/is (= "1" (.-textContent (counter))))
          (t/is (not (re-find #"locked" (.-className (item)))))
          (t/is (= "true" (.getAttribute (grip) "draggable")) "its grip drags again"))))))
