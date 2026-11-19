;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.changes-wasm-gesture-test
  "Commits that add or move shapes while the WASM renderer is in an
  interactive transform: motion mode keeps one open over the animation
  preview until the playhead rests, and the renderer drops reparenting in
  one (a drag shows it through structure modifiers), so a group made then
  held no layers in WASM and a 3D scene drew flat until a reload."
  (:require
   [app.common.data :as d]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.shapes :as cths]
   [app.main.data.workspace.groups :as dwgr]
   [app.main.data.workspace.selection :as dws]
   [app.main.data.workspace.shapes :as dwsh]
   [app.render-wasm.gesture :as wasm-gesture]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.pages :as thp]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]))

(t/use-fixtures :each
  {:before (fn []
             (thp/reset-idmap!)
             (thw/setup-wasm-mocks!)
             (wasm-gesture/reset-after-wasm-reload!))
   :after  (fn []
             (wasm-gesture/reset-after-wasm-reload!)
             (thw/teardown-wasm-mocks!))})

(t/deftest a-commit-that-moves-shapes-leaves-the-interactive-transform
  (t/async
    done
    (let [file  (cthf/sample-file :file1)
          file  (cths/add-sample-shape file :shape1)
          store (ths/setup-store file)
          shape (cths/get-shape file :shape1)]
      ;; as the animation preview leaves it while the playhead rests
      (wasm-gesture/try-begin-interactive-transform!)
      (ths/run-store
       store done
       [(dws/select-shapes (d/ordered-set (:id shape)))
        (dwgr/group-selected)]
       (fn [_]
         (t/is (not (wasm-gesture/active?)) "the parents of the group land in WASM")
         (t/is (pos? (thw/call-count :set-modifiers-end))))))))

(t/deftest a-commit-of-attributes-keeps-the-interactive-transform
  (t/async
    done
    (let [file  (cthf/sample-file :file1)
          file  (cths/add-sample-shape file :shape1)
          store (ths/setup-store file)
          shape (cths/get-shape file :shape1)]
      (wasm-gesture/try-begin-interactive-transform!)
      (ths/run-store
       store done
       [(dwsh/update-shapes [(:id shape)] #(assoc % :name "Renamed"))]
       (fn [_]
         ;; playback and drags go on fast: only adding or moving shapes leaves it
         (t/is (wasm-gesture/active?))
         (t/is (zero? (thw/call-count :set-modifiers-end))))))))
