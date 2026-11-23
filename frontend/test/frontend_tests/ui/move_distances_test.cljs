;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.move-distances-test
  "The distances of a selection that moves with Alt held, in the WebGL
  viewport (see `app.main.ui.workspace.viewport-wasm/move-distances?`)."
  (:require
   [app.main.ui.workspace.viewport-wasm :as vw]
   [cljs.test :as t :include-macros true]))

(def ^:private moving
  [{:id :a}])

(t/deftest a-move-with-alt-held-shows-the-distances
  (t/is (true? (vw/move-distances? :move true moving false false)))
  (t/testing "not without"
    (t/is (false? (vw/move-distances? :move false moving false false)) "Alt")
    (t/is (false? (vw/move-distances? nil true moving false false)) "a move: at rest the measures show them")
    (t/is (false? (vw/move-distances? :resize true moving false false)) "a move, not a resize")
    (t/is (false? (vw/move-distances? :move true nil false false)) "a selection"))
  (t/testing "nor"
    (t/is (false? (vw/move-distances? :move true moving true false)) "while a page shows its first frames")
    (t/is (false? (vw/move-distances? :move true moving false true)) "over the canvas in its small window")))
