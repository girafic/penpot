;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.workspace-compact-test
  "The panels of the workspace on a tablet in a narrow window: one or
  both, opened and closed as the user asks, also from page to page."
  (:require
   [app.main.data.workspace.compact :as dwc]
   [cljs.test :as t :include-macros true]
   [potok.v2.core :as ptk]))

(defn- run
  "`state` after the update of each of `events`."
  [state & events]
  (reduce (fn [state event] (ptk/update event state)) state events))

(t/deftest one-panel-or-both
  (let [state {:workspace-global {:zoom 1}}]
    (t/is (= #{} (dwc/get-panels state)) "none open at first")
    (t/is (= #{:left} (dwc/get-panels (run state (dwc/open-panel :left)))))
    (t/is (= #{:left :right} (dwc/get-panels (run state (dwc/open-panel :left) (dwc/open-panel :right))))
          "opening the other one keeps the first open")
    (t/is (= 1 (get-in (run state (dwc/open-panel :left)) [:workspace-global :zoom]))
          "the rest of the state of the workspace stays")
    (t/is (= #{:left} (dwc/get-panels (-> (run state (dwc/open-panel :left))
                                          (assoc :workspace-local {:selected #{}}))))
          "another page, its local state anew: the panel stays open")))

(t/deftest toggling-a-panel
  (let [state {:workspace-global {}}]
    (t/is (= #{:left} (dwc/get-panels (run state (dwc/toggle-panel :left)))))
    (t/is (= #{} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :left))))
          "its button again closes it")
    (t/is (= #{:left :right} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :right))))
          "the other button opens the other one too")
    (t/is (= #{:right} (dwc/get-panels (run state (dwc/toggle-panel :left) (dwc/toggle-panel :right)
                                            (dwc/toggle-panel :left))))
          "and closes its own alone")))

(t/deftest closing-the-panels
  (let [state {:workspace-global {:compact-panels #{:left :right}}}]
    (t/is (= #{} (dwc/get-panels (run state dwc/close-panels))) "both")
    (let [none {:workspace-global {}}]
      (t/is (identical? none (run none dwc/close-panels)) "none open: the state stays as it is"))))

(t/deftest the-widths-of-the-panels-as-styles
  (let [style (dwc/panel-style 300 420 #{:right})]
    (t/is (= "300px" (unchecked-get style "--compact-left-width")))
    (t/is (= "420px" (unchecked-get style "--compact-right-width")))
    (t/is (= "0px" (unchecked-get style "--compact-left-open")) "closed: nothing to keep clear of")
    (t/is (= "calc(420px + var(--compact-right-start))" (unchecked-get style "--compact-right-open"))
          "open: its width and its distance from the edge"))
  (t/is (= [240 330] [(get-in dwc/panel-widths [:left :min]) (get-in dwc/panel-widths [:right :min])])
        "the layers read narrower than the design options, which keep a sidebar's width besides the grip")
  (t/is (= 500 dwc/panel-max-width)))

(t/deftest a-width-stored-out-of-the-limits
  (t/is (= 330 (dwc/panel-size :right 318)) "stored before the room of the grip: as wide as the design options need")
  (t/is (= 500 (dwc/panel-size :left 900)))
  (t/is (= 300 (dwc/panel-size :left 300)))
  (t/is (= 318 (dwc/panel-size :left nil)) "none stored: the first width"))

(t/deftest the-room-of-a-panel-in-height
  (t/is (= 766 (dwc/panel-room 834 false))
        "under the bar of 44 px, 8 px from it and from the bottom of the box of the canvas, 8 px from the window's")
  (t/is (= 744 (dwc/panel-room 834 true)) "and under the ruler")
  (t/is (= 200 dwc/panel-min-height)))
