;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.readback-test
  "The pixels read off a framebuffer (see `readback/upright-pixels`)."
  (:require
   [app.render-wasm.api.readback :as readback]
   [cljs.test :as t :include-macros true]))

(t/deftest a-framebuffer-gives-its-rows-top-first-not-premultiplied
  ;; two rows of one pixel, bottom first as GL reads them
  (let [raw (js/Uint8Array. #js [10 20 30 255
                                 64 32 0 128])
        out (readback/upright-pixels raw 1 2)]
    (t/is (instance? js/Uint8ClampedArray out) "as an ImageData holds them")
    (t/is (= [128 64 0 128 10 20 30 255] (vec (js/Array.from out)))
          "the top row first; a half transparent pixel not premultiplied")
    (t/testing "a clear pixel stays as it is"
      (t/is (= [0 0 0 0] (vec (js/Array.from (readback/upright-pixels (js/Uint8Array. 4) 1 1))))))))
