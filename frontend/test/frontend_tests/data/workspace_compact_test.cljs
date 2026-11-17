;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.workspace-compact-test
  "The panels of the workspace on a tablet in a narrow window: one or
  both, opened and closed as the user asks, and the tap that closes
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

(t/deftest one-panel-or-both
  (let [state {:workspace-local {:zoom 1}}]
    (t/is (= #{} (dwc/get-panels state)) "none open at first")
    (t/is (= #{:left} (dwc/get-panels (run state (dwc/open-panel :left)))))
    (t/is (= #{:left :right} (dwc/get-panels (run state (dwc/open-panel :left) (dwc/open-panel :right))))
          "opening the other one keeps the first open")
    (t/is (= 1 (get-in (run state (dwc/open-panel :left)) [:workspace-local :zoom]))
          "the rest of the page's local state stays")))

(t/deftest toggling-a-panel
  (let [state {:workspace-local {}}]
    (t/is (= #{:left} (dwc/get-panels (run state (dwc/toggle-panel :left)))))
    (t/is (= #{} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :left))))
          "its button again closes it")
    (t/is (= #{:left :right} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :right))))
          "the other button opens the other one too")
    (t/is (= #{:right} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :right)
                                            (dwc/toggle-panel :left))))
          "and closes its own alone")))

(t/deftest closing-the-panels
  (let [state {:workspace-local {:compact-panels #{:left :right}}}]
    (t/is (= #{} (dwc/get-panels (run state dwc/close-panels))) "both")
    (let [none {:workspace-local {}}]
      (t/is (identical? none (run none dwc/close-panels)) "none open: the state stays as it is"))))

(t/deftest the-tap-that-closes
  (let [start (gpt/point 100 100)]
    (t/is (true? (dwc/closing-tap? start (gpt/point 104 103) false 8)) "a tap")
    (t/is (false? (dwc/closing-tap? start (gpt/point 130 100) false 8)) "a drag")
    (t/is (false? (dwc/closing-tap? start (gpt/point 100 100) true 8))
          "two fingers move or zoom the canvas")
    (t/is (false? (dwc/closing-tap? nil (gpt/point 100 100) false 8)) "no press")))
