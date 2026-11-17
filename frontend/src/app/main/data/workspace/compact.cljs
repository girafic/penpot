;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.workspace.compact
  "The panels of the workspace on a tablet in a narrow window (see
  `touch/compact-workspace?`): the sidebars float over the canvas, the
  left one (layers, assets, tokens) and the right one (design,
  prototype, inspect, comments, history), each shown as the user asks,
  one or both. Which ones are open is of the page shown
  (`:workspace-local`), never a flag of the layout: the layout of a
  desktop stays as it is."
  (:require
   [app.common.data.macros :as dm]
   [potok.v2.core :as ptk]))

(def sides
  #{:left :right})

(defn get-panels
  "The panels open in `state`: a set of `:left` and `:right`."
  [state]
  (or (dm/get-in state [:workspace-local :compact-panels]) #{}))

(defn open-panel
  "The panel of `side` opens; the other one stays as it is."
  [side]
  (assert (contains? sides side) "expected :left or :right")
  (ptk/reify ::open-panel
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:workspace-local :compact-panels] (fnil conj #{}) side))))

(defn toggle-panel
  "The panel of `side` opens, or closes when it is open; the other one
  stays as it is."
  [side]
  (assert (contains? sides side) "expected :left or :right")
  (ptk/reify ::toggle-panel
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:workspace-local :compact-panels]
                 (fn [panels]
                   (let [panels (or panels #{})]
                     (if (contains? panels side)
                       (disj panels side)
                       (conj panels side))))))))

(def close-panels
  "The panels open close."
  (ptk/reify ::close-panels
    ptk/UpdateEvent
    (update [_ state]
      (if (seq (get-panels state))
        (update state :workspace-local dissoc :compact-panels)
        state))))

(defn closing-tap?
  "Whether a press that went down at `start` and lifted at `end` (client
  points), with no other finger down meanwhile (`others?`), is a tap that
  closes the panels open: it stayed within `slop` px. A press that moved
  further drags, and two fingers move or zoom the canvas: neither closes
  it."
  [start end others? slop]
  (and (not others?)
       (some? start)
       (some? end)
       (<= (js/Math.hypot (- (:x end) (:x start)) (- (:y end) (:y start))) slop)))
