;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.exports.animation-formats
  "The formats of an animation export as its settings show them: their
  names, which carry sound, how large a file comes out, and whether the
  browser can encode them. Light: none of the encoders (see
  `app.main.data.exports.animation`), so that the view mode can offer an
  export without loading them."
  (:require
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.util.audio :as audio]
   [app.util.i18n :refer [tr]]
   [cuerdas.core :as str]))

(def formats
  "The formats of an animation export, in menu order (see
  `dea/export-formats`)."
  [:mp4 :webm :gif :avif :sequence :sprite :svg :lottie :dotlottie :audio])

(def vector-formats
  "The formats that draw vector layers as they are, without the WASM
  renderer (see `job/needs-wasm?`)."
  [:lottie :dotlottie])

(def frame-formats
  "The formats that are the pictures of the frames as they are: an image
  sequence, a sprite sheet."
  #{:sequence :sprite})

(def raster-formats
  "The formats made of the pictures of the frames, which WASM takes."
  #{:mp4 :webm :gif :avif :sequence :sprite})

(def format-labels
  "How the formats of an animation export are written, those named by
  what they are aside (see `format-label`)."
  {:mp4 "MP4"
   :webm "WebM"
   :gif "GIF"
   :avif "AVIF"
   :svg "SVG"
   :lottie "Lottie"
   :dotlottie "dotLottie"})

(def image-format-labels
  "How the pictures of an image sequence are written."
  {:png "PNG" :jpg "JPG" :webp "WebP"})

(def audio-format-labels
  "How the files of an audio-only export are written."
  {:wav "WAV" :m4a "M4A"})

(defn image-format
  "The kind of the pictures of an image sequence of the export settings
  `export` (see `cta/schema:export`): PNG unless another is set."
  [export]
  (let [image (:image-format export)]
    (if (some #{image} cta/export-image-formats) image :png)))

(defn sprite-layout
  "How a sprite sheet of the export settings `export` lays out its
  frames: a grid unless another way is set."
  [export]
  (let [layout (:sprite-layout export)]
    (if (some #{layout} cta/export-sprite-layouts) layout :grid)))

(defn audio-format
  "The file of an audio-only export of the export settings `export`: WAV
  unless another is set."
  [export]
  (let [file (:audio-format export)]
    (if (some #{file} cta/export-audio-formats) file :wav)))

(def svg-options
  "The options of an SVG export, by their key in the params of an export
  (see `dea/run-export`) and the key of each in the export settings of a
  board (see `cta/schema:export`): the names of its layers as ids, a
  bounding box, its texts as outlines."
  {:ids? :ids :bbox? :bbox :outline? :outline})

(defn board-size
  "The size of `board` in whole pixels, `[width height]`."
  [board]
  (let [{:keys [width height]} (:selrect board)]
    [(mth/round (or width 0)) (mth/round (or height 0))]))

(defn frame-count
  "How many frames an export of `timeline` at `fps` has: its frames (see
  `cta/frame-times`), and in ping-pong those back to the start, but the
  first when it loops (`loop?`, see `cta/ping-pong-frames`)."
  [timeline fps loop?]
  (let [n (count (cta/frame-times (or (:duration timeline) 0) fps))]
    (if (= :ping-pong (cta/playback-mode timeline))
      (+ n (max 0 (- n (if loop? 2 1))))
      n)))

(defn sprite-sheet
  "The grid of the sprite sheet of `board` (see `cta/sprite-grid`), its
  `timeline` at `fps` and `scale`, laid out as `layout`, looping or not."
  [board timeline fps scale layout loop?]
  (let [[w h] (board-size board)]
    (cta/sprite-grid (frame-count timeline fps loop?)
                     (mth/round (* w scale)) (mth/round (* h scale))
                     layout)))

(defn export-params
  "The params of an export (see `dea/export-animation`) of `boards` with
  their `timelines` (by board id) as the export settings `export` say
  (see `cta/schema:export`), as the export panel makes them: the format
  set, or the first of `formats` (those offered) when it is not one of
  them; its quality, frame rate, looping and sound; the options of an
  SVG; the kind of the pictures of a sequence, the layout of a sprite
  sheet or the file of the sound alone; each board at the scale its size
  gives it (`:boards`), and the `:scale` of the first."
  [export boards formats]
  (let [format (let [format (:format export)]
                 (if (some #{format} formats) format (first formats)))
        size   (get export :size "1")
        scaled (mapv (fn [board]
                       (let [[w h] (board-size board)]
                         {:board-id (:id board) :scale (cta/export-size-scale size w h)}))
                     boards)]
    (cond-> (merge {:format  format
                    :quality (get export :quality :high)
                    :fps     (get export :fps 30)
                    :scale   (:scale (first scaled))
                    :loop?   (get export :loop true)
                    ;; MP4 and WebM carry the sound of the audio clips, unless left out
                    :audio?  (get export :audio true)
                    :boards  scaled}
                   (into {} (map (fn [[option key]] [option (get export key false)])) svg-options))
      (= format :sequence) (assoc :image-format (image-format export))
      (= format :sprite)   (assoc :sprite-layout (sprite-layout export))
      (= format :audio)    (assoc :audio-format (audio-format export)))))

(defn export-refusal
  "Why an export of `boards` with their `timelines` (by board id) as
  `params` (see `export-params`) cannot start, nil when it can:
  `:too-many-frames`, more frames than `cta/max-export-frames` in a format
  made of them, or `:sprite-too-large` (see `cta/sprite-too-large?`)."
  [params boards timelines]
  (let [{:keys [format fps loop? sprite-layout]} params
        by-id (into {} (map (juxt :id identity)) boards)]
    (cond
      (and (contains? raster-formats format)
           (some #(> (count (cta/frame-times (or (:duration (get timelines (:id %))) 0) fps))
                     cta/max-export-frames)
                 boards))
      :too-many-frames

      (and (= format :sprite)
           (some (fn [{:keys [board-id scale]}]
                   (cta/sprite-too-large?
                    (sprite-sheet (get by-id board-id) (get timelines board-id) fps scale sprite-layout loop?)))
                 (:boards params)))
      :sprite-too-large)))

(defn format-label
  "How the format `format` is named in the menu of the export panel; with
  the export settings `export` (see `cta/schema:export`), how the file it
  makes is named, as the button and the export tab say it: `PNG
  sequence`, `WAV`."
  ([format]
   (case format
     :sequence (tr "workspace.options.export.format-sequence")
     :sprite   (tr "workspace.options.export.format-sprite")
     :audio    (tr "workspace.options.export.format-audio")
     (get format-labels format (some-> format name str/upper))))
  ([format export]
   (case format
     :sequence (tr "workspace.options.export.sequence-of" (get image-format-labels (image-format export)))
     :audio    (get audio-format-labels (audio-format export))
     (format-label format))))

(def audio-formats
  "The formats that carry the sound of the audio clips with the picture."
  #{:mp4 :webm})

(defn offered-formats
  "The formats the view mode offers for boards whose timelines have audio
  clips or not (`clips?`), with the WASM renderer or not (see
  `dea/export-formats`, which the workspace asks, knowing which layers
  draw as vectors): the sound alone only of clips, and without WASM it
  and the formats that draw vectors as they are."
  [render-wasm? clips?]
  (filterv (fn [format]
             (and (or clips? (not= format :audio))
                  (or render-wasm? (= format :audio) (some #{format} vector-formats))))
           formats))

(def avif-bitrate-factor
  "AV1 needs about half the bitrate of H.264 for the same quality."
  0.5)

(defn av1-codec
  "AV1 codec string (main profile, 8 bit) with a level that allows a
  `width`×`height` frame: 5.1 up to 8192×4352, 6.0 above."
  [width height]
  (if (and (<= width 8192) (<= height 4352) (<= (* width height) 8912896))
    "av01.0.13M.08"
    "av01.0.16M.08"))

(defn approx-size-label
  [bytes]
  (cond
    (< bytes 1024)
    (str "~" bytes " B")

    (< bytes (* 1024 1024))
    (str "~" (mth/round (/ bytes 1024.0)) " KB")

    :else
    (str "~" (mth/precision (/ bytes (* 1024.0 1024.0)) 1) " MB")))

(def ^:private image-bytes-per-pixel
  "About how many bytes a pixel of a frame takes in a picture of an image
  sequence or a sprite sheet, by its kind and the quality: rough, as the
  pictures of a board compress as they are."
  {:png  {:low 0.5 :medium 0.5 :high 0.5}
   :jpg  {:low 0.08 :medium 0.12 :high 0.2}
   :webp {:low 0.05 :medium 0.08 :high 0.12}})

(def audio-bitrates
  "Bits per second of an M4A, stereo, by quality."
  {:low 96000 :medium 128000 :high 192000})

(defn wav-bytes
  "The size of a WAV of `duration` ms: 16-bit stereo at the rate of the
  mix, after its header of 44 bytes."
  [duration]
  (+ 44 (* 4 (mth/round (* (/ (max 0 duration) 1000) audio/sample-rate)))))

(defn estimated-size
  "About how large the file of `format` comes out for a board exported at
  `width` × `height` px, `quality`, over `duration` ms at `fps`, with the
  export settings `export` (the kind of the pictures of an image
  sequence, the file of the sound): 0 when there is no telling (markup)."
  ([format width height quality duration fps]
   (estimated-size format width height quality duration fps nil))
  ([format width height quality duration fps export]
   (let [times (cta/frame-times duration fps)]
     (case format
       (:mp4 :webm) (cta/estimated-video-bytes width height quality duration)
       :avif (mth/round (* avif-bitrate-factor
                           (cta/estimated-video-bytes width height quality duration)))
       :gif (cta/estimated-gif-bytes width height (count times))
       (:sequence :sprite)
       (let [image (if (= format :sprite) :png (image-format export))]
         (mth/round (* (max 1 width) (max 1 height) (count times)
                       (get-in image-bytes-per-pixel [image (or quality :high)] 0.5))))
       :audio (if (= :m4a (audio-format export))
                (mth/round (* (get audio-bitrates quality (:high audio-bitrates)) (/ (max 0 duration) 8000)))
                (wav-bytes duration))
       0))))

(def ^:private video-codecs
  "The video codecs the encoder may write in a container, as WebCodecs
  names them for a small frame, in the order it tries them: as
  Mediabunny asks for them (AVC High, HEVC Main, VP9, AV1, VP8; see its
  `buildVideoCodecString` at 64×64, medium quality)."
  {:mp4  ["avc1.64000a" "hev1.1.6.L30.B0" "vp09.00.10.08" "av01.0.00M.08" "vp8"]
   :webm ["vp09.00.10.08" "av01.0.00M.08" "vp8"]})

(defn- config-supported?
  "A promise of whether `encoder` (`VideoEncoder`) encodes a small frame
  as `codec`."
  [^js encoder codec]
  (-> (.isConfigSupported encoder #js {:codec codec :width 64 :height 64})
      (.then #(boolean (.-supported ^js %)))
      (.catch (fn [_] false))))

(def ^:private aac-config
  "An AAC stereo encoder config, as an M4A asks for it (see
  `Mediabunny`'s `buildAudioCodecString`)."
  #js {:codec "mp4a.40.2" :numberOfChannels 2 :sampleRate audio/sample-rate :bitrate 128000})

(defn- default-encoder
  "What encodes `format` in this browser, which `codec-supported?` asks:
  `VideoEncoder` for the videos and AVIF, `AudioEncoder` for an M4A, a
  canvas for the pictures of a WebP sequence; nil without it."
  [format]
  (case format
    :m4a  (when (exists? js/AudioEncoder) js/AudioEncoder)
    :webp (when (exists? js/document) #(js/document.createElement "canvas"))
    (when (exists? js/VideoEncoder) js/VideoEncoder)))

(defn webp-supported?
  "Whether a canvas of `make-canvas` writes WebP pictures: Safari writes
  a PNG where it is asked for one."
  [make-canvas]
  (boolean
   (when-let [^js canvas (and (fn? make-canvas) (make-canvas))]
     (set! (.-width canvas) 1)
     (set! (.-height canvas) 1)
     (str/starts-with? (str (.toDataURL canvas "image/webp")) "data:image/webp"))))

(defn codec-supported?
  "A promise of whether the browser can encode `format`, asked of
  WebCodecs only, which the encoders write through: MP4 and WebM with one
  of the codecs their container takes, AVIF with AV1; the others always.
  Also of the options of a format: the pictures of an image sequence
  (`:png` `:jpg` `:webp`, WebP if a canvas writes it) and the file of an
  audio-only export (`:wav` `:m4a`, M4A with AAC). The workspace asks the
  encoders themselves (see
  `app.main.data.exports.animation/codec-supported?`), which on Firefox
  trust `isConfigSupported` less: there this may say yes where the export
  then finds the codec unavailable. `encoder` replaces what encodes it
  (`VideoEncoder`, `AudioEncoder`, a function making a canvas; in
  tests)."
  ([format]
   (codec-supported? format (default-encoder format)))
  ([format encoder]
   (case format
     (:gif :svg :lottie :dotlottie :sequence :sprite :audio :png :jpg :wav)
     (js/Promise.resolve true)

     :webp
     (js/Promise.resolve (webp-supported? encoder))

     :m4a
     (if (nil? encoder)
       (js/Promise.resolve false)
       (-> (.isConfigSupported ^js encoder aac-config)
           (.then #(boolean (.-supported ^js %)))
           (.catch (fn [_] false))))

     (:mp4 :webm :avif)
     (if (nil? encoder)
       (js/Promise.resolve false)
       (let [codecs (if (= format :avif) [(av1-codec 64 64)] (get video-codecs format))]
         (-> (js/Promise.all (into-array (map #(config-supported? encoder %) codecs)))
             (.then #(boolean (some true? %))))))

     (js/Promise.resolve false))))
