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
  one or both, and open until the user closes it: also from page to page
  (`:workspace-global`). Never a flag of the layout: the layout of a
  desktop stays as it is."
  (:require
   [app.common.data.macros :as dm]
   [potok.v2.core :as ptk]))

(def sides
  #{:left :right})

(def grip-room
  "The room (px) a panel keeps along its inner edge for the grip that
  resizes it (see `panel-resizer*`), apart from what it holds."
  12)

(def panel-widths
  "The width (px) each panel has at first and the narrowest it gets,
  with the room of its grip: the layers still read at 240, the design
  options need the width of a sidebar (318) besides it."
  {:left  {:default 318 :min 240}
   :right {:default (+ 318 grip-room) :min (+ 318 grip-room)}})

(def panel-max-width
  "The widest a panel gets (px): a sidebar's widest."
  500)

(def panel-min-height
  "The lowest a panel gets (px)."
  200)

(def ruler-size
  "How wide the rulers of the canvas are (px), which the panels keep
  clear of (see `rulers/ruler-area-size`)."
  22)

(defn panel-room
  "The height (px) a panel gets at most in a window `height` px high:
  under the bar (44 px) and the ruler, if shown (`rulers?`), apart from
  them and from the bottom of the box of the canvas (8 px each), which
  keeps 8 px from the bottom of the window; see `sidebar.scss`, which
  keeps it within the room left by a timeline too."
  [height rulers?]
  (- height 44 (if rulers? ruler-size 0) (* 3 8)))

(defn panel-size
  "The width of the panel of `side` the resize hook holds, `size`, kept
  within its limits (one stored before a limit changed may be out)."
  [side size]
  (-> (or size (get-in panel-widths [side :default]))
      (max (get-in panel-widths [side :min]))
      (min panel-max-width)))

(defn panel-style
  "The widths of the panels, `left` and `right` (px), as the variables
  of the styles that place them and what keeps clear of them: the touch
  bar beside the one open, the toolbar of the tools in the middle of
  the canvas they leave (`--compact-*-open`: the room an open one takes,
  with its distance from its edge of the window, 0 for a closed one).
  `panels` are the ones open (see `get-panels`)."
  [left right panels]
  (let [room (fn [side width]
               (if (contains? panels side)
                 (str "calc(" width "px + var(--compact-" (name side) "-start))")
                 "0px"))]
    #js {"--compact-left-width" (str left "px")
         "--compact-right-width" (str right "px")
         "--compact-left-open" (room :left left)
         "--compact-right-open" (room :right right)}))

(defn get-panels
  "The panels open in `state`: a set of `:left` and `:right`."
  [state]
  (or (dm/get-in state [:workspace-global :compact-panels]) #{}))

(defn open-panel
  "The panel of `side` opens; the other one stays as it is."
  [side]
  (assert (contains? sides side) "expected :left or :right")
  (ptk/reify ::open-panel
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:workspace-global :compact-panels] (fnil conj #{}) side))))

(defn toggle-panel
  "The panel of `side` opens, or closes when it is open; the other one
  stays as it is."
  [side]
  (assert (contains? sides side) "expected :left or :right")
  (ptk/reify ::toggle-panel
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:workspace-global :compact-panels]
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
        (update state :workspace-global dissoc :compact-panels)
        state))))
