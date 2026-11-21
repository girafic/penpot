;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.exports.animation-sound
  "The sound of an animation export (see `app.main.data.exports.animation`):
  the clips of a timeline mixed (`sound-mix`), as the track of a video
  (its codec, `audio-codec`, and where AAC starts, `audio-start` and
  `add-aac-roll-group`) or alone, a WAV or an M4A; and the pieces of
  Mediabunny the exports encode with (`default-media`)."
  (:require
   ["mediabunny" :as mb]
   [app.common.data :as d]
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.main.data.exports.animation-formats :as daf]
   [app.util.audio :as audio]))

(defn default-media
  "The pieces of Mediabunny an export encodes with, which tests replace."
  []
  {:output        mb/Output
   :mp4-format    mb/Mp4OutputFormat
   :webm-format   mb/WebMOutputFormat
   :target        mb/BufferTarget
   :sample-source mb/VideoSampleSource
   :video-sample  mb/VideoSample
   :quality       mb/Quality
   :first-codec   mb/getFirstEncodableVideoCodec
   :can-encode    mb/canEncodeVideo
   :audio-source  mb/AudioBufferSource
   :first-audio-codec mb/getFirstEncodableAudioCodec
   :can-encode-audio mb/canEncodeAudio})

(def audio-bitrate
  "Bits per second of the sound of a video, stereo."
  128000)

(def ^:private aac-priming
  "The samples of silence an AAC encoder puts before the sound: 2112 for
  the one of macOS, which Chrome and Safari use there (see
  `audio-start`)."
  2112)

(defn audio-start
  "Where, in seconds, the encoded sound of `codec` starts, so that it
  plays in time with the picture: the priming of AAC earlier than 0, which
  the edit list Mediabunny writes for a negative start cuts off. Opus
  carries its own (its pre-skip)."
  [codec]
  (if (= codec "aac")
    (- (/ aac-priming audio/sample-rate))
    0))

(defn- box-type
  [^js view offset]
  (apply str (map #(char (.getUint8 view (+ offset %))) (range 4))))

(defn- mp4-boxes
  "The boxes of the MP4 `view` (a DataView) between `start` and `end`, as
  `[type offset size]`. It stops at a box with a 64-bit size, which the
  boxes of a movie never have."
  [^js view start end]
  (loop [offset start
         boxes  []]
    (let [size (when (<= (+ offset 8) end) (.getUint32 view offset))]
      (if (or (nil? size) (< size 8))
        boxes
        (recur (+ offset size) (conj boxes [(box-type view (+ offset 4)) offset size]))))))

(defn- child-box
  [view [_ offset size] type]
  (when (some? offset)
    (d/seek #(= type (first %)) (mp4-boxes view (+ offset 8) (+ offset size)))))

(defn- sample-table
  "The path `[trak mdia minf stbl]` of the boxes of the track of `trak`
  that hold its sample table."
  [view trak]
  (let [mdia (child-box view trak "mdia")
        minf (child-box view mdia "minf")]
    [trak mdia minf (child-box view minf "stbl")]))

(defn- sound-track?
  [^js view trak]
  (let [hdlr (child-box view (child-box view trak "mdia") "hdlr")]
    (and (some? hdlr) (= "soun" (box-type view (+ (second hdlr) 16))))))

(defn- roll-group
  "The boxes of a 'roll' sample group of `n` samples, each needing the
  one before it to decode, as ffmpeg writes them for AAC."
  [n]
  (let [bytes (js/Uint8Array. 54)
        view  (js/DataView. (.-buffer bytes))
        type! (fn [offset type] (dotimes [i 4] (.setUint8 view (+ offset i) (.charCodeAt type i))))]
    ;; sgpd, version 1: one entry of 2 bytes, a roll distance of -1
    (.setUint32 view 0 26)
    (type! 4 "sgpd")
    (.setUint32 view 8 0x01000000)
    (type! 12 "roll")
    (.setUint32 view 16 2)
    (.setUint32 view 20 1)
    (.setInt16 view 24 -1)
    ;; sbgp: all the samples in that group
    (.setUint32 view 26 28)
    (type! 30 "sbgp")
    (.setUint32 view 34 0)
    (type! 38 "roll")
    (.setUint32 view 42 1)
    (.setUint32 view 46 n)
    (.setUint32 view 50 1)
    bytes))

(defn add-aac-roll-group
  "The MP4 `buffer` (an ArrayBuffer, its movie box before its media data)
  with a 'roll' sample group in its sound track: each AAC frame needs the
  one before it to decode. Without one, macOS players take the priming
  off a second time after the edit list (see `audio-start`) and the sound
  plays 44 ms early. The same `buffer` when it is no such MP4."
  [buffer]
  (let [view     (js/DataView. buffer)
        top      (mp4-boxes view 0 (.-byteLength buffer))
        moov     (d/seek #(= "moov" (first %)) top)
        mdat     (d/seek #(= "mdat" (first %)) top)
        traks    (when moov (filter #(= "trak" (first %)) (mp4-boxes view (+ (second moov) 8) (+ (second moov) (nth moov 2)))))
        path     (some->> (d/seek (partial sound-track? view) traks) (sample-table view))
        stbl     (last path)
        stsz     (child-box view stbl "stsz")]
    (if (or (nil? mdat) (< (second mdat) (second moov)) (nil? stsz)
            (some? (child-box view stbl "sgpd"))
            (some #(some? (child-box view (last (sample-table view %)) "co64")) traks))
      buffer
      (let [group  (roll-group (.getUint32 view (+ (second stsz) 16)))
            n      (.-length group)
            at     (+ (second stbl) (nth stbl 2))
            out    (js/Uint8Array. (+ (.-byteLength buffer) n))
            out-v  (js/DataView. (.-buffer out))
            src    (js/Uint8Array. buffer)]
        (.set out (.subarray src 0 at) 0)
        (.set out group at)
        (.set out (.subarray src at) (+ at n))
        ;; the boxes around the group grow, and the media data moves
        (doseq [[_ offset size] (cons moov path)]
          (.setUint32 out-v offset (+ size n)))
        (doseq [trak (filter #(= "trak" (first %)) (mp4-boxes out-v (+ (second moov) 8) (+ (second moov) (nth moov 2) n)))
                :let [[_ offset] (child-box out-v (last (sample-table out-v trak)) "stco")]
                :when (some? offset)
                i (range (.getUint32 out-v (+ offset 12)))
                :let [entry (+ offset 16 (* 4 i))]]
          (.setUint32 out-v entry (+ n (.getUint32 out-v entry))))
        (.-buffer out)))))

(defn- audio-codecs
  "The audio codecs a video `format` carries, in order of preference: AAC
  plays wherever MP4 does, Opus wherever WebM does."
  [format]
  (case format
    :mp4  #js ["aac" "opus"]
    :webm #js ["opus" "vorbis"]
    #js []))

(defn audio-codec
  "A promise of the audio codec a video `format` (`:mp4` or `:webm`) gets
  in this browser, or of nil when it encodes none of them: the video then
  goes without sound."
  ([format]
   (audio-codec format nil))
  ([format media]
   (let [media   (merge (default-media) media)
         first*  (:first-audio-codec media)
         quality (:quality media)
         codecs  (audio-codecs format)]
     (if (or (nil? first*) (zero? (alength codecs)))
       (js/Promise.resolve nil)
       (-> (first* codecs #js {:numberOfChannels 2
                               :sampleRate audio/sample-rate
                               :quality (new quality #js {:bitrate audio-bitrate})})
           (.catch (fn [_] nil)))))))

(defn sound-mix
  "A promise of the sound of `timeline` over `length` ms, an `AudioBuffer`
  exactly that long, or of nil when no clip sounds in it: the clips as
  they play once from the start of the timeline (see `cta/audio-plan`),
  so silent on the way back of ping-pong. `:load` and `:mix` replace
  `audio/load!` and `audio/mix!` in tests."
  [timeline length & {:keys [load mix]}]
  (let [plan (cta/audio-plan timeline 0 (min length (cta/cycle-duration timeline)))
        load (or load #(audio/load! (ctau/get-audio-clip timeline (:clip-id %))))]
    (if (empty? plan)
      (js/Promise.resolve nil)
      ;; a native promise, as the others
      (js/Promise.resolve ((or mix audio/mix!) plan length {:load load})))))

(defn export-audio
  "A promise of the sound of a video of `timeline` `n` frames long at
  `fps`, an `AudioBuffer` exactly as long as the frames, or of nil when
  no clip sounds in it: the clips as they play once from the start of
  the timeline (see `cta/audio-plan`), so silent on the way back of
  ping-pong. `:load` and `:mix` replace `audio/load!` and `audio/mix!` in
  tests."
  [timeline n fps & {:as opts}]
  (sound-mix timeline (/ (* 1000 n) fps) opts))

(defn audio-buffer->wav
  "The WAV of the `AudioBuffer` `buffer`, an ArrayBuffer: 16-bit PCM, its
  channels interleaved, as every player reads it."
  [^js buffer]
  (let [channels  (.-numberOfChannels buffer)
        frames    (.-length buffer)
        rate      (.-sampleRate buffer)
        block     (* 2 channels)
        data-size (* frames block)
        out       (js/ArrayBuffer. (+ 44 data-size))
        view      (js/DataView. out)
        text!     (fn [offset text]
                    (dotimes [i 4] (.setUint8 view (+ offset i) (.charCodeAt text i))))
        samples   (js/Int16Array. out 44 (* frames channels))
        data      (mapv #(.getChannelData buffer %) (range channels))]
    (text! 0 "RIFF")
    (.setUint32 view 4 (+ 36 data-size) true)
    (text! 8 "WAVE")
    (text! 12 "fmt ")
    (.setUint32 view 16 16 true)
    ;; PCM
    (.setUint16 view 20 1 true)
    (.setUint16 view 22 channels true)
    (.setUint32 view 24 rate true)
    (.setUint32 view 28 (* rate block) true)
    (.setUint16 view 32 block true)
    (.setUint16 view 34 16 true)
    (text! 36 "data")
    (.setUint32 view 40 data-size true)
    (dotimes [c channels]
      (let [^js channel (nth data c)]
        (dotimes [i frames]
          (let [v (max -1 (min 1 (aget channel i)))]
            (aset samples (+ c (* i channels))
                  (js/Math.round (if (neg? v) (* v 0x8000) (* v 0x7fff))))))))
    out))

(defn encode-m4a
  "A promise of the M4A (AAC in MP4) of the `AudioBuffer` `buffer` at
  `bitrate` (see `daf/audio-bitrates`), with Mediabunny, as the sound of
  an MP4 video (see `encode-video`): `{:status :ok :blob ...}`, or
  `{:status :unavailable}` where the browser encodes no AAC. The keys of
  `default-media` replace Mediabunny (in tests): `:quality` is its
  `Quality`, not the quality of the export."
  [{:keys [buffer bitrate] :as params}]
  (let [media   (merge (default-media)
                       (select-keys params [:output :mp4-format :target :quality
                                            :audio-source :first-audio-codec]))
        bitrate (or bitrate (:high daf/audio-bitrates))
        quality-ctor (:quality media)]
    (-> ((:first-audio-codec media) #js ["aac"]
                                    #js {:numberOfChannels 2
                                         :sampleRate audio/sample-rate
                                         :quality (new quality-ctor #js {:bitrate bitrate})})
        (.catch (fn [_] nil))
        (.then
         (fn [codec]
           (if (nil? codec)
             {:status :unavailable}
             (let [format-ctor (:mp4-format media)
                   target-ctor (:target media)
                   output-ctor (:output media)
                   audio-ctor  (:audio-source media)
                   ^js target  (new target-ctor)
                   ^js output  (new output-ctor #js {:format (new format-ctor #js {:fastStart "in-memory"})
                                                     :target target})
                   ^js source  (new audio-ctor
                                    #js {:codec codec
                                         :quality (new quality-ctor #js {:bitrate bitrate})}
                                    #js {:startTimestamp (audio-start codec)})]
               (.addAudioTrack output source)
               (-> (.start output)
                   (.then (fn [_] (.add source buffer)))
                   (.then (fn [_] (.close source)))
                   (.then (fn [_] (.finalize output)))
                   (.then (fn [_]
                            (let [buf (some-> (.-buffer target) (add-aac-roll-group))]
                              (if (or (nil? buf) (zero? (.-byteLength buf)))
                                {:status :unavailable}
                                {:status :ok
                                 :blob (js/Blob. #js [buf] #js {:type "audio/mp4"})
                                 :mtype "audio/mp4"
                                 :ext ".m4a"}))))))))))))
