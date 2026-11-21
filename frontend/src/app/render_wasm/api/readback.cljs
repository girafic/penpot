;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.render-wasm.api.readback
  "Pixels read off a framebuffer of WASM without waiting for the GPU to
  draw them (see `wasm.api/render-shape-framebuffer`): copied into a
  pixel buffer behind what draws them, with a fence, and taken once the
  fence passes. A frame of an export draws on the GPU this way while the
  one before is encoded; a plain `readPixels` waits for the GPU (85 ms a
  frame of a big 3D scene, the copy itself 2 ms)."
  (:require
   [app.common.render-wasm.wasm :as wasm]
   [app.render-wasm.api.webgl :as webgl]))

(defn- with-pack-state
  "Call `f` with the read framebuffer `framebuffer` and the pixel pack
  buffer `buffer` bound, rows packed tight, and leave the bindings and
  the packing as they were: Skia keeps track of them."
  [^js gl framebuffer buffer f]
  (let [read-binding (.getParameter gl (.-READ_FRAMEBUFFER_BINDING gl))
        pack-binding (.getParameter gl (.-PIXEL_PACK_BUFFER_BINDING gl))
        alignment    (.getParameter gl (.-PACK_ALIGNMENT gl))
        row-length   (.getParameter gl (.-PACK_ROW_LENGTH gl))
        skip-pixels  (.getParameter gl (.-PACK_SKIP_PIXELS gl))
        skip-rows    (.getParameter gl (.-PACK_SKIP_ROWS gl))]
    (when (some? framebuffer)
      (.bindFramebuffer gl (.-READ_FRAMEBUFFER gl) framebuffer))
    (.bindBuffer gl (.-PIXEL_PACK_BUFFER gl) buffer)
    (.pixelStorei gl (.-PACK_ALIGNMENT gl) 4)
    (.pixelStorei gl (.-PACK_ROW_LENGTH gl) 0)
    (.pixelStorei gl (.-PACK_SKIP_PIXELS gl) 0)
    (.pixelStorei gl (.-PACK_SKIP_ROWS gl) 0)
    (try
      (f)
      (finally
        (.pixelStorei gl (.-PACK_ALIGNMENT gl) alignment)
        (.pixelStorei gl (.-PACK_ROW_LENGTH gl) row-length)
        (.pixelStorei gl (.-PACK_SKIP_PIXELS gl) skip-pixels)
        (.pixelStorei gl (.-PACK_SKIP_ROWS gl) skip-rows)
        (.bindBuffer gl (.-PIXEL_PACK_BUFFER gl) pack-binding)
        (when (some? framebuffer)
          (.bindFramebuffer gl (.-READ_FRAMEBUFFER gl) read-binding))))))

(defn start-read
  "Start reading the picture `wasm.api/render-shape-framebuffer` gave
  (`{:fbo :width :height}`): a read for `ready?` and `finish-read`, nil
  without a WebGL 2 context or a framebuffer (the caller reads the pixels
  as they are then)."
  [{:keys [fbo width height]}]
  (let [^js gl (webgl/get-webgl-context)
        ^js gl-obj (when (wasm/live?) (unchecked-get wasm/internal-module "GL"))
        framebuffer (when (and gl-obj (pos? fbo)) (aget (.-framebuffers gl-obj) fbo))]
    (when (and (some? gl) (some? framebuffer) (some? (.-fenceSync gl)))
      (let [buffer (.createBuffer gl)]
        (with-pack-state gl framebuffer buffer
          (fn []
            (.bufferData gl (.-PIXEL_PACK_BUFFER gl) (* 4 width height) (.-STREAM_READ gl))
            (.readPixels gl 0 0 width height (.-RGBA gl) (.-UNSIGNED_BYTE gl) 0)))
        (let [fence (.fenceSync gl (.-SYNC_GPU_COMMANDS_COMPLETE gl) 0)]
          (.flush gl)
          {:gl gl :buffer buffer :fence fence :width width :height height})))))

(defn ready?
  "Whether the GPU drew and copied the pixels of `read` (see
  `start-read`). A browser tells it between its tasks only."
  [{:keys [^js gl fence]}]
  (let [status (.clientWaitSync gl fence 0 0)]
    (not= status (.-TIMEOUT_EXPIRED gl))))

(defn cancel-read
  "Let `read` go unread."
  [{:keys [^js gl buffer fence]}]
  (.deleteSync gl fence)
  (.deleteBuffer gl buffer))

(defn upright-pixels
  "The pixels of a framebuffer, `raw` (rows bottom first, premultiplied,
  as GL reads them), as an `ImageData` holds them: rows top first, not
  premultiplied, a `Uint8ClampedArray`."
  [raw width height]
  (let [row (* 4 width)
        out (js/Uint8ClampedArray. (* row height))]
    (dotimes [y height]
      (.set out (.subarray raw (* row (- height 1 y)) (* row (- height y))) (* row y)))
    (let [len (alength out)]
      (loop [i 3]
        (when (< i len)
          (let [a (aget out i)]
            (when (and (< a 255) (pos? a))
              (let [k (/ 255 a)]
                (aset out (- i 3) (js/Math.round (* k (aget out (- i 3)))))
                (aset out (- i 2) (js/Math.round (* k (aget out (- i 2)))))
                (aset out (- i 1) (js/Math.round (* k (aget out (- i 1))))))))
          (recur (+ i 4)))))
    out))

(defn finish-read
  "The pixels of `read` (see `start-read`) as `wasm.api/render-shape-rgba`
  gives them: `{:data :width :height}`. Waits for the GPU when it did
  not draw them yet (see `ready?`)."
  [{:keys [^js gl buffer width height] :as read}]
  (let [raw (js/Uint8Array. (* 4 width height))]
    (with-pack-state gl nil buffer
      (fn []
        (.getBufferSubData gl (.-PIXEL_PACK_BUFFER gl) 0 raw)))
    (cancel-read read)
    {:data (upright-pixels raw width height) :width width :height height}))
