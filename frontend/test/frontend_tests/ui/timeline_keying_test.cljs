;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.timeline-keying-test
  "The keying options beside REC say what each mode does. Switching them,
  the diamond of a change pending and keying it are checked in Chrome
  (`checks/forum-wishes-2/keying.mjs`)."
  (:require
   [app.main.ui.workspace.timeline.keying-options :as tko]
   [app.util.i18n :refer [tr]]
   [cljs.test :as t :include-macros true]))

(t/deftest each-mode-says-what-it-does
  (t/is (= (tr "workspace.animation.keying-always-hint") (tko/keying-hint :always)))
  (t/is (= (tr "workspace.animation.keying-rec-only-hint") (tko/keying-hint :rec-only)))
  (t/is (not= (tko/keying-hint :always) (tko/keying-hint :rec-only))))
