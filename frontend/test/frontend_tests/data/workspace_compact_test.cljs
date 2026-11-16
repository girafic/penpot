;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.workspace-compact-test
  "The panels of the workspace on a tablet in a narrow window: one at a
  time, opened and closed as the user asks, and the tap that closes
  them."
  (:require
   [app.common.geom.point :as gpt]
   [app.main.data.workspace.compact :as dwc]
   [cljs.test :as t :include-macros true]
   [potok.v2.core :as ptk]))

(defn- run
  "`state` after the update of each of `events`."
  [state & events]
  (reduce (fn [state event] (ptk/update event state)) state events))

(t/deftest one-panel-at-a-time
  (let [state {:workspace-local {:zoom 1}}]
    (t/is (nil? (dwc/get-panel state)) "none open at first")
    (t/is (= :left (dwc/get-panel (run state (dwc/open-panel :left)))))
    (t/is (= :right (dwc/get-panel (run state (dwc/open-panel :left) (dwc/open-panel :right))))
          "opening the other one closes the first")
    (t/is (= 1 (get-in (run state (dwc/open-panel :left)) [:workspace-local :zoom]))
          "the rest of the page's local state stays")))

(t/deftest toggling-a-panel
  (let [state {:workspace-local {}}]
    (t/is (= :left (dwc/get-panel (run state (dwc/toggle-panel :left)))))
    (t/is (nil? (dwc/get-panel (run state (dwc/toggle-panel :left) (dwc/toggle-panel :left))))
          "its button again closes it")
    (t/is (= :right (dwc/get-panel (run state (dwc/toggle-panel :left) (dwc/toggle-panel :right))))
          "the other button switches")))

(t/deftest closing-a-panel
  (let [state {:workspace-local {:compact-panel :right}}]
    (t/is (nil? (dwc/get-panel (run state dwc/close-panel))))
    (let [none {:workspace-local {}}]
      (t/is (identical? none (run none dwc/close-panel)) "none open: the state stays as it is"))))

(t/deftest the-tap-that-closes
  (let [start (gpt/point 100 100)]
    (t/is (true? (dwc/closing-tap? start (gpt/point 104 103) false 8)) "a tap")
    (t/is (false? (dwc/closing-tap? start (gpt/point 130 100) false 8)) "a drag")
    (t/is (false? (dwc/closing-tap? start (gpt/point 100 100) true 8))
          "two fingers move or zoom the canvas")
    (t/is (false? (dwc/closing-tap? nil (gpt/point 100 100) false 8)) "no press")))
