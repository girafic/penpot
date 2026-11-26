;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.animated-export-formats-test
  "The Animated export panel for an image sequence, a sprite sheet and
  the sound alone: the rows each shows, the size of a sprite sheet, and
  what it exports."
  (:require
   [app.common.geom.rect :as grc]
   [app.common.types.animation :as cta]
   [app.common.uuid :as uuid]
   [app.main.ui.exports.animated :as uea]
   [app.util.i18n :refer [tr]]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(def ^:private board-id (uuid/custom 32 1))

(def ^:private board
  {:id board-id :type :frame :name "Board" :selrect (grc/make-rect 0 0 400 300)})

(def ^:private timelines
  {board-id (cta/make-timeline {:board-id board-id :duration 1000})})

(defn- panel-props
  [export & {:keys [on-export timelines formats] :or {timelines timelines}}]
  (js-obj "boards" [board]
          "timelines" timelines
          "export" export
          "formats" (or formats [:mp4 :gif :sequence :sprite :lottie :audio])
          "renderWasm?" true
          "onChange" identity
          "onExport" (or on-export identity)
          "onCancel" identity
          "codecSupported?" (fn [& _] (js/Promise.resolve true))))

(defn- row
  "The label of a row of the panel, by a short name of its text."
  [key]
  (case key
    "format"        (tr "workspace.options.export.format")
    "file-type"     (tr "workspace.options.export.file-type")
    "sprite-layout" (tr "workspace.options.export.sprite-layout")
    "size"          (tr "workspace.options.export.size")
    "quality"       (tr "workspace.options.export.quality")
    "framerate"     (tr "workspace.options.export.framerate")
    "loop"          (tr "workspace.animation.loop")
    "dimensions"    (tr "workspace.options.export.dimensions")
    "frames"        (tr "workspace.options.export.frames")
    "file-size"     (tr "workspace.options.export.file-size")))

(defn- labels
  "The labels of the rows of the panel."
  [document]
  (mapv #(.-textContent %) (array-seq (.querySelectorAll document "[class*=row-label]"))))

(defn- export-button
  [document]
  (.querySelector document "[class*=animated-export-btn]"))

(t/deftest the-frames-of-a-sprite-sheet-and-their-sheet
  (let [tl (cta/make-timeline {:board-id board-id :duration 1000})]
    (t/is (= 31 (uea/frame-count tl 30 true)))
    (t/is (= 61 (uea/frame-count (assoc tl :playback :ping-pong) 30 false)) "and back to the start")
    (t/is (= 60 (uea/frame-count (assoc tl :playback :ping-pong) 30 true)) "but the start, when it loops")
    (t/is (= {:columns 5 :rows 7 :width 2000 :height 2100}
             (uea/sprite-sheet board tl 30 1 :grid true)))
    (t/is (= {:columns 31 :rows 1 :width 6200 :height 150}
             (uea/sprite-sheet board tl 30 0.5 :row true))
          "at its size")))

(t/deftest the-panel-tells-jpg-transparency-only-of-jpg
  (t/is (= [:no-audio] (uea/issues-shown [:no-audio :jpg/alpha] :sequence {:image-format :png})))
  (t/is (= [:no-audio :jpg/alpha] (uea/issues-shown [:no-audio :jpg/alpha] :sequence {:image-format :jpg}))))

(t/deftest ^:async each-format-shows-its-rows
  (await
   (thd/with-dom
     (fn [{:keys [root document]}]
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :sequence})))
       (t/is (= (map row ["format" "file-type" "size" "framerate" "dimensions" "frames" "file-size"])
                (labels document))
             "the pictures of a PNG sequence: no quality")
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :sequence :image-format :jpg})))
       (t/is (some #{(row "quality")} (labels document)) "a JPG has a quality")
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :sprite})))
       (t/is (= (map row ["format" "sprite-layout" "size" "framerate" "loop" "dimensions" "frames" "file-size"])
                (labels document)))
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :audio})))
       (t/is (= (map row ["format" "file-type" "file-size"]) (labels document))
             "a WAV: no size, no frames, no quality")
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :audio :audio-format :m4a})))
       (t/is (= (map row ["format" "file-type" "quality" "file-size"]) (labels document)))
       (thd/settle)))))

(t/deftest ^:async a-sprite-sheet-too-large-does-not-export
  (await
   (thd/with-dom
     (fn [{:keys [document root]}]
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :sprite :sprite-layout :row})))
       (t/is (true? (.-disabled (export-button document))) "31 frames of 400 px in a row")
       (t/is (some? (.querySelector document "[class*=hint]")))
       (thd/render! root (mf/element uea/animated-export* (panel-props {:format :sprite :sprite-layout :grid})))
       (t/is (false? (.-disabled (export-button document))) "as a grid it fits")
       (thd/settle)))))

(t/deftest ^:async the-panel-names-the-board-it-exports
  ;; one board too: the workspace would export its active board, the root
  ;; of the first shape selected, which may be another
  (await
   (thd/with-dom
     (fn [{:keys [document root]}]
       (let [exported (atom [])]
         (thd/render! root (mf/element uea/animated-export*
                                       (panel-props {:format :sequence :image-format :png :size "w800"}
                                                    :on-export #(swap! exported conj %))))
         (.click (export-button document))
         (t/is (= [[board-id]] (mapv #(mapv :board-id (:boards %)) @exported)))
         (t/is (= 2 (get-in (first @exported) [:boards 0 :scale])) "at the scale of its size: 800 of its 400 px")
         (thd/settle))))))

(t/deftest ^:async the-panel-exports-the-kind-of-a-format
  (await
   (thd/with-dom
     (fn [{:keys [document root]}]
       (let [exported (atom [])
             export!  #(swap! exported conj %)]
         (doseq [export [{:format :sequence :image-format :webp}
                         {:format :sprite :sprite-layout :column}
                         {:format :audio :audio-format :m4a}]]
           ;; 16 frames: a column of them fits
           (thd/render! root (mf/element uea/animated-export*
                                         (panel-props export
                                                      :on-export export!
                                                      :timelines {board-id (cta/make-timeline {:board-id board-id
                                                                                               :duration 500})})))
           (.click (export-button document)))
         (t/is (= [[:sequence :webp] [:sprite :column] [:audio :m4a]]
                  (mapv (juxt :format #(some % [:image-format :sprite-layout :audio-format])) @exported)))
         (t/is (not-any? #(contains? (first @exported) %) [:sprite-layout :audio-format])
               "only the kind of its format")
         (thd/settle))))))
