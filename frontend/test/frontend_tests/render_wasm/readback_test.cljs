;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.readback-test
  "The pixels read off a framebuffer (see `readback/upright-pixels`) and
  the raster results read out of the heap of WASM (see
  `wasm.api/raster-call`)."
  (:require
   [app.render-wasm.api :as wasm.api]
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

(defn- raster-heap
  "A heap of WASM holding a raster result at byte 8, as `_render_shape_*`
  writes it: `[len][width][height]` and then `bytes`."
  [width height bytes]
  (let [heap (js/Uint8Array. (+ 8 12 (count bytes)))
        u32  (js/Uint32Array. (.-buffer heap))]
    (aset u32 2 (count bytes))
    (aset u32 3 width)
    (aset u32 4 height)
    (.set heap (clj->js bytes) 20)
    [heap u32]))

(t/deftest a-raster-result-is-read-out-of-the-heap
  (let [[heap u32] (raster-heap 1 2 [1 2 3 255 4 5 6 128])
        pixels     (wasm.api/read-raster-pixels heap u32 8 2)
        bytes      (wasm.api/read-raster-bytes heap u32 8 2)]
    (t/is (= [1 2] [(:width pixels) (:height pixels)]))
    (t/is (instance? js/Uint8ClampedArray (:data pixels)))
    (t/is (= [1 2 3 255 4 5 6 128] (vec (js/Array.from (:data pixels)))))
    (t/is (= 8 (.-length bytes)) "as long as it says")
    (.fill heap 0)
    (t/is (= 255 (aget (:data pixels) 3)) "a copy: the heap may move on"))
  (let [[heap u32] (raster-heap 640 480 [7 0 0 0])]
    (t/is (= {:fbo 7 :width 640 :height 480}
             (wasm.api/read-raster-framebuffer heap u32 8 2))
          "a framebuffer: its GL name in place of the bytes")))
