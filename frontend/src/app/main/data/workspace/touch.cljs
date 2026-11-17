;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.workspace.touch
  "What a finger asks of the workspace that a keyboard asks by its keys
  (the keys of the touch bar, fingers tapped together): the undo and the
  redo of what is edited."
  (:require
   [app.common.data.macros :as dm]
   [app.main.data.workspace.path :as drp]
   [app.main.data.workspace.path.state :as drp.state]
   [app.main.data.workspace.undo :as dwu]
   [beicon.v2.core :as rx]
   [potok.v2.core :as ptk]))

(defn- path-in-edition?
  "Whether a path is edited or drawn: it has an undo of its own (see
  `drp/undo-path`), as its keys do; the undo of the workspace does
  nothing meanwhile."
  [state]
  (some? (dm/get-in state [:workspace-local :edit-path (drp.state/get-path-id state)])))

(def undo
  "Undoes the last change of what is edited: of a path in edition, of
  the workspace else."
  (ptk/reify ::undo
    ptk/WatchEvent
    (watch [_ state _]
      (rx/of (if (path-in-edition? state) (drp/undo-path) dwu/undo)))))

(def redo
  "Redoes the last change undone of what is edited: of a path in
  edition, of the workspace else."
  (ptk/reify ::redo
    ptk/WatchEvent
    (watch [_ state _]
      (rx/of (if (path-in-edition? state) (drp/redo-path) dwu/redo)))))
