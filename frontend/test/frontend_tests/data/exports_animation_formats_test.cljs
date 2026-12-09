;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.exports-animation-formats-test
  "Whether the browser can encode a format of an animation export, asked
  of WebCodecs alone, as the view mode asks it."
  (:require
   [app.main.data.exports.animation-formats :as daf]
   [cljs.test :as t :include-macros true]))

(defn- encoder
  "A `VideoEncoder` that encodes the `codecs` only."
  [codecs]
  #js {:isConfigSupported
       (fn [^js config]
         (js/Promise.resolve #js {:supported (contains? codecs (.-codec config))}))})

(t/deftest the-browser-encodes-a-format
  (t/async
    done
    (-> (js/Promise.all
         #js [(daf/codec-supported? :gif nil)
              (daf/codec-supported? :lottie nil)
              (daf/codec-supported? :mp4 nil)
              (daf/codec-supported? :mp4 (encoder #{"avc1.64000a"}))
              (daf/codec-supported? :mp4 (encoder #{"avc1.42001f"}))
              (daf/codec-supported? :mp4 (encoder #{"vp8"}))
              (daf/codec-supported? :webm (encoder #{"vp8"}))
              (daf/codec-supported? :avif (encoder #{(daf/av1-codec 64 64)}))
              (daf/codec-supported? :avif (encoder #{"vp8"}))])
        (.then (fn [[gif lottie no-encoder mp4 mp4-baseline mp4-vp8 webm avif avif-not]]
                 (t/is (true? gif) "a GIF, always")
                 (t/is (true? lottie) "and markup")
                 (t/is (false? no-encoder) "no video without WebCodecs")
                 (t/is (true? mp4) "MP4 with H.264 High, as the encoder asks for it")
                 (t/is (false? mp4-baseline) "not with a profile it does not ask for")
                 (t/is (true? mp4-vp8) "or with VP8, which it writes in MP4 too")
                 (t/is (true? webm) "WebM with VP8")
                 (t/is (true? avif) "AVIF with AV1")
                 (t/is (false? avif-not) "and only with it")))
        (.catch (fn [cause] (t/is false (ex-message cause))))
        ;; `done` runs the next tests and gives their promise: not
        ;; `.finally` adopting it
        (.finally (fn [] (done) nil)))))

(t/deftest the-size-a-format-comes-out
  (t/is (pos? (daf/estimated-size :mp4 100 80 :high 1000 30)))
  (t/is (< (daf/estimated-size :avif 1920 1080 :high 2000 30)
           (daf/estimated-size :mp4 1920 1080 :high 2000 30))
        "AVIF smaller than MP4")
  (t/is (zero? (daf/estimated-size :svg 100 80 :high 1000 30)))
  (t/is (= "~2 KB" (daf/approx-size-label 2048))))

(defn- canvas-writing
  "A function making a canvas that writes pictures as `prefix` says."
  [prefix]
  (fn [] #js {:toDataURL (fn [_] (str prefix ",AAAA"))}))

(defn- audio-encoder
  "An `AudioEncoder` that encodes AAC or not."
  [aac?]
  #js {:isConfigSupported
       (fn [^js config]
         (js/Promise.resolve #js {:supported (and aac? (= "mp4a.40.2" (.-codec config)))}))})

(t/deftest the-browser-encodes-the-options-of-a-format
  (t/async
    done
    (-> (js/Promise.all
         #js [(daf/codec-supported? :webp (canvas-writing "data:image/webp;base64"))
              (daf/codec-supported? :webp (canvas-writing "data:image/png;base64"))
              (daf/codec-supported? :m4a (audio-encoder true))
              (daf/codec-supported? :m4a (audio-encoder false))
              (daf/codec-supported? :m4a nil)
              (daf/codec-supported? :png nil)
              (daf/codec-supported? :wav nil)
              (daf/codec-supported? :sequence nil)
              (daf/codec-supported? :audio nil)])
        (.then (fn [[webp webp-not m4a m4a-not no-encoder png wav sequence audio]]
                 (t/is (true? webp) "WebP where a canvas writes it")
                 (t/is (false? webp-not) "not where it writes a PNG instead (Safari)")
                 (t/is (true? m4a) "M4A with AAC")
                 (t/is (false? m4a-not))
                 (t/is (false? no-encoder) "no M4A without WebCodecs")
                 (t/is (every? true? [png wav sequence audio]) "the others, always")))
        (.catch (fn [cause] (t/is false (ex-message cause))))
        (.finally (fn [] (done) nil)))))

(t/deftest the-size-the-new-formats-come-out
  (t/is (= 192044 (daf/estimated-size :audio 100 80 :high 1000 30 {:audio-format :wav}))
        "a WAV: 16-bit stereo at 48 kHz after its header")
  (t/is (= 24000 (daf/estimated-size :audio 100 80 :high 1000 30 {:audio-format :m4a})))
  (t/is (= 12000 (daf/estimated-size :audio 100 80 :low 1000 30 {:audio-format :m4a})))
  (t/is (< (daf/estimated-size :sequence 100 80 :high 1000 30 {:image-format :jpg})
           (daf/estimated-size :sequence 100 80 :high 1000 30 {:image-format :png}))
        "JPG smaller than PNG")
  (t/is (= (daf/estimated-size :sprite 100 80 :high 1000 30 {:image-format :jpg})
           (daf/estimated-size :sequence 100 80 :high 1000 30 {:image-format :png}))
        "a sprite sheet is a PNG"))

(t/deftest the-options-of-a-format-have-defaults
  (t/is (= [:png :grid :wav] ((juxt daf/image-format daf/sprite-layout daf/audio-format) {})))
  (t/is (= [:webp :column :m4a]
           ((juxt daf/image-format daf/sprite-layout daf/audio-format)
            {:image-format :webp :sprite-layout :column :audio-format :m4a})))
  (t/is (= :png (daf/image-format {:image-format :tiff})) "one it does not know")
  (t/is (= ["MP4" "M4A" "WAV"]
           [(daf/format-label :mp4) (daf/format-label :audio {:audio-format :m4a}) (daf/format-label :audio {})])))

(t/deftest the-view-mode-offers-the-sound-alone-of-clips
  (t/is (= [:lottie :dotlottie :audio] (daf/offered-formats false true))
        "without WASM: what draws vectors, and the sound, which draws nothing")
  (t/is (= [:lottie :dotlottie] (daf/offered-formats false false)))
  (t/is (= daf/formats (daf/offered-formats true true)))
  (t/is (not-any? #{:audio} (daf/offered-formats true false)) "no clips, no sound"))

;; THE PARAMS OF AN EXPORT, AS THE PANEL AND THE PLUGIN API MAKE THEM

(def ^:private board
  {:id (random-uuid) :selrect {:width 400 :height 300}})

(t/deftest the-params-follow-the-export-settings
  (let [params (daf/export-params {:format :gif :fps 15 :size "2" :loop false :quality :low}
                                  [board] daf/formats)]
    (t/is (= :gif (:format params)))
    (t/is (= 15 (:fps params)))
    (t/is (= :low (:quality params)))
    (t/is (false? (:loop? params)))
    (t/is (= 2 (:scale params)) "the size as a scale")
    (t/is (= [{:board-id (:id board) :scale 2}] (:boards params)))
    (t/is (= {:ids? false :bbox? false :outline? false} (select-keys params [:ids? :bbox? :outline?]))
          "the options of an SVG, off")))

(t/deftest the-params-take-the-defaults-of-the-panel
  (let [params (daf/export-params {} [board] daf/formats)]
    (t/is (= {:format :mp4 :quality :high :fps 30 :scale 1 :loop? true :audio? true}
             (select-keys params [:format :quality :fps :scale :loop? :audio?])))))

(t/deftest a-format-not-offered-falls-back-to-the-first
  (t/is (= :lottie (:format (daf/export-params {:format :mp4} [board] [:lottie :dotlottie])))))

(t/deftest the-params-name-the-kinds-of-their-format
  (t/is (= :webp (:image-format (daf/export-params {:format :sequence :image-format :webp} [board] daf/formats))))
  (t/is (= :row (:sprite-layout (daf/export-params {:format :sprite :sprite-layout :row} [board] daf/formats))))
  (t/is (= :m4a (:audio-format (daf/export-params {:format :audio :audio-format :m4a} [board] daf/formats))))
  (t/is (not (contains? (daf/export-params {:format :mp4 :image-format :webp} [board] daf/formats) :image-format))
        "only the kind of the format"))

(t/deftest an-export-refuses-too-many-frames-or-a-sheet-too-large
  (let [short-tl {:duration 1000}
        long-tl  {:duration 120000}
        timeline #(hash-map (:id board) %)]
    (t/is (nil? (daf/export-refusal (daf/export-params {:format :mp4} [board] daf/formats) [board] (timeline short-tl))))
    (t/is (= :too-many-frames
             (daf/export-refusal (daf/export-params {:format :mp4 :fps 30} [board] daf/formats) [board] (timeline long-tl))))
    (t/is (nil? (daf/export-refusal (daf/export-params {:format :lottie} [board] daf/formats) [board] (timeline long-tl)))
          "markup has no frames to count")
    (t/is (= :sprite-too-large
             (daf/export-refusal (daf/export-params {:format :sprite :fps 60 :size "4"} [board] daf/formats)
                                 [board] (timeline {:duration 10000}))))))
