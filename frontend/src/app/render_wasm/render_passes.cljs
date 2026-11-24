;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.render-wasm.render-passes
  "Whether the WASM renderer draws a frame in fewer passes of the GPU
  (Skia's `reduce_ops_task_splitting`, see render-wasm
  `GpuState::try_new`): Skia sorts the draws so that it switches the
  surfaces it draws on less often. Each switch is a pass of the GPU,
  dear on a phone or a tablet, whose GPU stores and loads the whole
  surface each time: on an iPhone the coffee prototype went from
  ~13,500 switches to ~5,700, on an iPad its board changed in 185 ms
  instead of 250. A computer does not gain as much, and with a slow CPU
  the sorting costs it more than it saves.

  The device chooses (`:auto`: fewer passes on a phone or a tablet), or
  the user does, for this device only: the setting lives in its storage,
  not in the profile (see the options of the settings). The renderer
  takes it when it starts, the next time a file opens.

  And whether the renderer renders a view it renews in bands, and how
  long it renders a frame, the device's own choices (see
  `settle-bands?` and `frame-budget-ms`)."
  (:require
   [app.util.storage :as storage]
   [app.util.touch :as touch]))

(def modes
  "How a device chooses: by itself, fewer passes, the usual ones."
  [:auto :on :off])

(defn mode
  "The mode this device keeps (see `set-mode!`), `:auto` if none."
  []
  (let [mode (get storage/global ::mode)]
    (if (some #{mode} modes) mode :auto)))

(defn set-mode!
  [mode]
  (swap! storage/global assoc ::mode mode))

(defn handheld?
  "Whether this device is a phone or a tablet."
  []
  (boolean (or (touch/phone?) (touch/tablet?))))

(defn reduce?
  "Whether a device draws in fewer passes in `mode`, a phone or a tablet
  (`handheld`, see `handheld?`) or not."
  [mode handheld]
  (case mode
    :on  true
    :off false
    (boolean handheld)))

(defn- param-mode
  "The mode of the `passes` query param of a measure: 1 fewer passes, 2
  the usual ones (an A/B on one device without its setting)."
  [param]
  (case param
    1 :on
    2 :off
    nil))

(defn reduce-render-passes?
  "Whether this device draws in fewer passes, the `passes` query param
  `param` first (see `param-mode`)."
  [param]
  (reduce? (or (param-mode param) (mode)) (handheld?)))

(defn settle-bands?
  "Whether the renderer renders a view it renews (after a zoom or a
  drag, when a page opens) in bands of tiles, not tile by tile (see
  render-wasm `RenderOptions::settle_bands`): not on a phone or a
  tablet. Bands stop in the budget of a frame as tiles do, yet on an
  iPad the longest frames of a zoom of the coffee aisle to 100 % took
  85 to 278 ms with them, 53 to 110 ms tile by tile (those right after
  the file opened were shorter with them, a zoom to fit took as long).
  The `bands` query param of a measure `param` first: 1 bands, 2 none."
  [param]
  (case param
    1 true
    2 false
    (not (handheld?))))

(def ^:private handheld-frame-budget-ms
  "How long the renderer renders a frame on a phone or a tablet, ms (32
  elsewhere, see render-wasm `RenderOptions::set_max_blocking_time_ms`).
  The budget counts the time of the CPU only, and on an iPad a frame of
  32 ms of it took up to 320 ms. With 12 the longest frame of a zoom to
  fit of the coffee aisle took 120 to 210 ms (250 to 320 with 32); it
  opened as soon, and a zoom to 100 % took as long."
  12)

(defn frame-budget-ms
  "How long the renderer renders a frame on this device, ms, nil for its
  own budget (a computer): shorter on a phone or a tablet (see
  `handheld-frame-budget-ms`)."
  []
  (when (handheld?)
    handheld-frame-budget-ms))
