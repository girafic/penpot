;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.transform-start-test
  "The start of an interactive transform (see
  `app.render-wasm.api/set-modifiers-start`): a render still on its way
  stops, so that the transform renders from its own first frame."
  (:require
   [app.common.render-wasm.wasm :as wasm]
   [app.render-wasm.api :as api]
   [cljs.test :as t :include-macros true]))

(t/deftest a-transform-stops-the-render-still-on-its-way
  (let [calls    (atom [])
        module   wasm/internal-module
        frame    wasm/internal-frame-type
        frame-id wasm/internal-frame-id]
    ;; the frames of a full-quality render after a paused preview
    (set! wasm/internal-module #js {:_set_modifiers_start #(swap! calls conj :start)})
    (set! wasm/internal-frame-type wasm/FRAME_TYPE_PARTIAL)
    (set! wasm/internal-frame-id nil)
    (reset! api/pending-render true)
    (try
      (with-redefs [api/initialized? (constantly true)]
        (api/set-modifiers-start))
      (t/is (= [:start] @calls))
      (t/is (false? @api/pending-render) "its next frame is dropped")
      (t/is (= wasm/FRAME_TYPE_NONE wasm/internal-frame-type)
            "the next render starts afresh, not where it was")
      (finally
        (set! wasm/internal-module module)
        (set! wasm/internal-frame-type frame)
        (set! wasm/internal-frame-id frame-id)
        (reset! api/pending-render false)))))
