;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.util.audio
  "Sound in the browser for Penpot Motion: the files of the audio clips,
  decoded once and kept by `:audio-id`, and the offline mix of an audio
  plan (see `app.common.types.animation/audio-plan`), which the video
  exports carry."
  (:require
   [app.common.data :as d]
   [app.common.logging :as log]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.config :as cf]
   [promesa.core :as p]))

(log/set-level! :warn)

(def sample-rate
  "The rate, in Hz, the files of the clips are decoded and mixed at: the
  one of video."
  48000)

(def ^:private channels
  "Mixes are stereo; a mono file plays on both sides."
  2)

(defn- offline-context-class
  []
  (or (unchecked-get js/globalThis "OfflineAudioContext")
      (unchecked-get js/globalThis "webkitOfflineAudioContext")))

(defn- no-web-audio
  []
  (p/rejected (ex-info "no web audio in this browser" {:type :audio-unavailable})))

(defn decode
  "A promise of the `AudioBuffer` of the encoded audio `bytes`, an
  `ArrayBuffer` it takes over, at `sample-rate`. It rejects what the
  browser cannot play. Decoding needs no `AudioContext`, so no user
  gesture."
  ([bytes]
   (decode bytes nil))
  ([bytes {:keys [offline-context]}]
   (if-let [ctor (or offline-context (offline-context-class))]
     (.decodeAudioData ^js (new ctor channels 1 sample-rate) bytes)
     (no-web-audio))))

(defonce ^:private loaded
  ;; `:audio-id` -> the promise of its `AudioBuffer`
  (atom {}))

(defonce ^:private buffers
  ;; `:audio-id` -> its `AudioBuffer`, once decoded
  (atom {}))

(defonce ^:private waveforms
  ;; `:audio-id` -> its `peaks`
  (atom {}))

(defonce ^:private last-used
  ;; `:audio-id` -> when its `AudioBuffer` was last kept or asked for, a
  ;; count of all those uses
  (atom {}))

(defonce ^:private uses
  (atom 0))

(defonce ^:private failures
  ;; `:audio-id` -> `{:reason :at}`, why its file did not load and when
  ;; (see `failure`)
  (atom {}))

(defonce ^:private generation
  ;; Bumped by `forget-all!`: a file it forgets while it loads is not
  ;; kept once decoded.
  (atom 0))

(defonce version
  ;; Bumped each time a file is decoded or fails to, so the clips drawn
  ;; of it draw again.
  (atom 0))

(def max-cache-bytes
  "The most memory, in bytes, the decoded files kept may take: 512 MiB,
  about four files of 5 minutes (see `ctau/max-audio-duration`) in
  stereo. Past it the files not playing go, the one used longest ago
  first, and a file that still does not fit is not kept: its clips stay
  silent (see `failure`)."
  (* 512 1024 1024))

(def ^:private retry-ms
  "How long, in ms, playback leaves a file that failed to load before it
  tries again (see `load-clips!`)."
  10000)

(def peak-ms
  "The span, in ms, of each min and max of a waveform (see `peaks`)."
  5)

(defn peaks
  "The waveform of `buffer` (an `AudioBuffer`, or what has its
  `numberOfChannels`, `sampleRate`, `length` and `getChannelData`): for
  each channel, the min and the max of each `bucket-ms` of it, one after
  the other in a `Float32Array`, and the `:peak`, the loudest of them."
  [^js buffer bucket-ms]
  (let [rate     (.-sampleRate buffer)
        length   (.-length buffer)
        size     (max 1 (js/Math.round (* rate (/ bucket-ms 1000))))
        buckets  (js/Math.ceil (/ length size))
        channel  (fn [i]
                   (let [^js data (.getChannelData buffer i)
                         out      (js/Float32Array. (* 2 buckets))]
                     (dotimes [b buckets]
                       (let [from (* b size)
                             to   (min length (+ from size))]
                         (loop [j from lo 1.0 hi -1.0]
                           (if (< j to)
                             (let [v (aget data j)]
                               (recur (inc j) (min lo v) (max hi v)))
                             (do (aset out (* 2 b) lo)
                                 (aset out (inc (* 2 b)) hi))))))
                     out))
        channels (mapv channel (range (.-numberOfChannels buffer)))]
    {:bucket-ms bucket-ms
     :channels channels
     :peak (reduce (fn [peak ^js data]
                     (.reduce data (fn [peak v] (max peak (js/Math.abs v))) peak))
                   0
                   channels)}))

(defn peak-in
  "The loudest sample of `buffer` (an `AudioBuffer`), 0 to 1, in any of
  its channels, over the `length-ms` ms of it from `offset-ms` (ms of
  the file)."
  [^js buffer offset-ms length-ms]
  (let [rate (.-sampleRate buffer)
        from (max 0 (js/Math.floor (* rate (/ offset-ms 1000))))
        to   (min (.-length buffer) (js/Math.ceil (* rate (/ (+ offset-ms length-ms) 1000))))]
    (reduce (fn [peak channel]
              (let [^js data (.getChannelData buffer channel)]
                (loop [i from peak peak]
                  (if (< i to)
                    (recur (inc i) (max peak (js/Math.abs (aget data i))))
                    peak))))
            0
            (range (.-numberOfChannels buffer)))))

(defn waveform
  "The `peaks` of the file `audio-id`, once it is decoded, else nil."
  [audio-id]
  (get @waveforms audio-id))

(defn buffer-bytes
  "The memory, in bytes, the decoded `buffer` takes: a 32-bit float for
  each sample of each channel."
  [^js buffer]
  (* 4 (or (.-length buffer) 0) (or (.-numberOfChannels buffer) 1)))

(defn cached-bytes
  "The memory, in bytes, the decoded files kept take."
  []
  (reduce + 0 (map buffer-bytes (vals @buffers))))

(defn decoded?
  "Whether the decoded file `audio-id` is kept, ready to play."
  [audio-id]
  (contains? @buffers audio-id))

(defn failure
  "Why the file `audio-id` does not play, when its last load failed:
  `:not-loaded` (it could not be fetched), `:undecodable` (this browser
  cannot decode it), `:unavailable` (no Web Audio here) or `:too-much`
  (no room for it, see `max-cache-bytes`); else nil."
  [audio-id]
  (:reason (get @failures audio-id)))

(defn- touch!
  [audio-id]
  (swap! last-used assoc audio-id (swap! uses inc)))

(defn- failed!
  [audio-id reason]
  (swap! failures assoc audio-id {:reason reason :at (js/Date.now)})
  (swap! version inc))

(declare playing-ids)

(defn- make-room!
  "Let go of decoded files, the one used longest ago first, but those of
  `keep-ids`, until `size` more bytes fit in `max-cache-bytes`. Their
  waveforms stay: they load again when they play."
  [size keep-ids]
  (loop []
    (when (> (+ (cached-bytes) size) max-cache-bytes)
      (when-let [audio-id (->> @last-used
                               (filter (fn [[id _]] (and (decoded? id) (not (contains? keep-ids id)))))
                               (sort-by val)
                               (ffirst))]
        (swap! buffers dissoc audio-id)
        (swap! loaded dissoc audio-id)
        (swap! last-used dissoc audio-id)
        (recur)))))

(defn- decoded!
  "Keep `buffer`, the decoded file `audio-id`, and its waveform, making
  room for it (see `make-room!`) but among the files playing. When it
  does not fit even so, it is not kept, nothing goes for it, and it
  fails as `:too-much`. `buffer` either way."
  [audio-id ^js buffer]
  (swap! buffers dissoc audio-id)
  (let [size     (buffer-bytes buffer)
        keep-ids (playing-ids)
        playing  (reduce + 0 (keep (fn [[id kept]]
                                     (when (contains? keep-ids id) (buffer-bytes kept)))
                                   @buffers))]
    (if (> (+ playing size) max-cache-bytes)
      (do (swap! loaded dissoc audio-id)
          (failed! audio-id :too-much))
      (do (make-room! size keep-ids)
          (swap! buffers assoc audio-id buffer)
          (swap! waveforms assoc audio-id (peaks buffer peak-ms))
          (swap! failures dissoc audio-id)
          (touch! audio-id)
          (swap! version inc)))
    buffer))

(defn remember!
  "Keep `buffer`, the decoded file `audio-id`, as `load!` keeps it: what
  adding a file just decoded and uploaded does, so it is not fetched
  again."
  [audio-id ^js buffer]
  (swap! loaded assoc audio-id (p/resolved buffer))
  (decoded! audio-id buffer))

(defn- fetch-bytes
  [audio-id]
  (-> (js/fetch (cf/resolve-file-media {:id audio-id}))
      (p/then (fn [^js response]
                (if (.-ok response)
                  (.arrayBuffer response)
                  (p/rejected (ex-info "audio file not found"
                                       {:type :audio-not-found
                                        :audio-id audio-id
                                        :status (.-status response)})))))))

(defn too-long?
  "Whether the file of `clip` is longer than any clip may play (see
  `ctau/max-audio-duration`): it is not decoded, and stays silent."
  [clip]
  (> (:source-duration clip) ctau/max-audio-duration))

(defn load!
  "A promise of the decoded file of `clip`, its `AudioBuffer`, fetched
  and decoded once for all the clips of the same `:audio-id`, and kept
  while there is room (see `decoded!`); a failed load is noted (see
  `failure`) and tried again by the next call. The file of a clip that
  is `too-long?` is refused before it is fetched. `:fetch` (a promise of
  the bytes of an `:audio-id`) and `:decode` replace the network and the
  decoder in tests."
  ([clip]
   (load! clip nil))
  ([{:keys [audio-id] :as clip} {fetch :fetch decode* :decode}]
   (cond
     (too-long? clip)
     (p/rejected (ex-info "audio file too long" {:type :audio-too-long :audio-id audio-id}))

     (contains? @loaded audio-id)
     (do (touch! audio-id)
         (get @loaded audio-id))

     :else
     (let [gen     @generation
           ;; what failed, when it does: the fetch, else the decoding
           stage   (volatile! :not-loaded)
           loading (-> ((or fetch fetch-bytes) audio-id)
                       (p/then (fn [bytes]
                                 (vreset! stage :undecodable)
                                 ((or decode* decode) bytes)))
                       (p/then (fn [buffer]
                                 (if (= gen @generation)
                                   (decoded! audio-id buffer)
                                   buffer))))]
       (swap! loaded assoc audio-id loading)
       (p/catch loading
                (fn [cause]
                  (swap! loaded #(cond-> % (identical? loading (get % audio-id)) (dissoc audio-id)))
                  (when (= gen @generation)
                    (failed! audio-id (if (= :audio-unavailable (:type (ex-data cause)))
                                        :unavailable
                                        @stage)))))
       loading))))

(defn clip-peak
  "A promise of the loudest sample (0 to 1) of the part of its file `clip`
  plays (see `peak-in`), once decoded (see `load!`); of nil when its file
  does not load."
  [clip]
  (-> (load! clip)
      (p/then #(peak-in % (:offset clip) (* (:duration clip) (ctau/clip-speed clip))))
      (p/catch (constantly nil))))

;; EFFECTS
;;
;; The effects of a clip (see `ctau/effect-keys`) are a chain of nodes
;; of its own in each mix and each voice of live playback: all its parts
;; go into it, on every cycle of a loop, so its echo and its reverb ring
;; on past the end of a part, and its compressor evens out the clip as a
;; whole, not each part of it.

(defn compressor-settings
  "The compressor of a clip that evens its loudness out by `amount`, 0 to
  1: from no change at 0 (a ratio of 1) to a ratio of 12 above -36 dB at
  1. Threshold and knee in dB, attack and release in s. The compressor of
  Web Audio brings the sound back up itself (its make-up gain, from what
  it takes off a full-scale sound), so nothing else does."
  [amount]
  {:threshold (- -6 (* 30 amount))
   :ratio (+ 1 (* 11 amount))
   :knee 6
   :attack 0.005
   :release 0.2})

(def ^:private max-impulses
  "How many reverb impulses are kept (see `reverb-impulse`): one of 10 s
  in stereo at 48 kHz takes about 3.8 MB."
  4)

(defonce ^:private impulses
  ;; `[[decay rate] AudioBuffer] ...`, the one made last first
  (atom []))

(defn- noise
  "A function of the next sample of white noise, in [-1, 1), from `seed`:
  a xorshift, the same each time for the same seed."
  [seed]
  (let [state (volatile! (bit-or seed 0))]
    (fn []
      (let [s (bit-xor @state (bit-shift-left @state 13))
            s (bit-xor s (unsigned-bit-shift-right s 17))
            s (bit-xor s (bit-shift-left s 5))]
        (vreset! state s)
        (/ s 2147483648)))))

(def ^:private minus-60-db
  "The natural log of 1/1000, how far a reverb falls in its decay."
  (js/Math.log 0.001))

(defn reverb-impulse
  "The impulse response of a reverb of `decay` s at the rate of `ctx`: in
  each channel its own white noise falling to -60 dB over the decay, the
  same each time (a convolver scales it to the loudness of the sound).
  Kept by decay and rate, the last `max-impulses` made."
  [^js ctx decay]
  (let [rate (.-sampleRate ctx)
        key  [decay rate]]
    (or (some (fn [[k buffer]] (when (= key k) buffer)) @impulses)
        (let [frames     (max 1 (js/Math.round (* rate decay)))
              ^js buffer (.createBuffer ctx 2 frames rate)
              ;; the fall from one sample to the next
              step       (js/Math.exp (/ minus-60-db frames))]
          (dotimes [channel 2]
            (let [^js data (.getChannelData buffer channel)
                  next     (noise (+ 0x9e3779b9 channel))]
              (loop [i 0 gain 1]
                (when (< i frames)
                  (aset data i (* (next) gain))
                  (recur (inc i) (* gain step))))))
          (swap! impulses #(into [[key buffer]] (take (dec max-impulses)) %))
          buffer))))

(defn- biquad
  [^js ctx type hz]
  (let [^js node (.createBiquadFilter ctx)]
    (set! (.-type node) type)
    (set! (.. node -frequency -value) hz)
    ;; no peak at the cut
    (set! (.. node -Q -value) js/Math.SQRT1_2)
    node))

(defn- compressor-node
  "A compressor of `amount` (see `compressor-settings`)."
  [^js ctx amount]
  (let [{:keys [threshold ratio knee attack release]} (compressor-settings amount)
        ^js node (.createDynamicsCompressor ctx)]
    (set! (.. node -threshold -value) threshold)
    (set! (.. node -ratio -value) ratio)
    (set! (.. node -knee -value) knee)
    (set! (.. node -attack -value) attack)
    (set! (.. node -release -value) release)
    node))

(defn- balance-stage
  "The nodes of the pan of a chain in `ctx` (see `ctau/balance-gains`),
  `{:balance-split :balance-left :balance-right :balance}`: the two
  channels of the sound apart, each through its own gain, and together
  again."
  [^js ctx pan]
  (let [[left right] (ctau/balance-gains (or pan 0))
        ^js split    (.createChannelSplitter ctx 2)
        ^js l        (.createGain ctx)
        ^js r        (.createGain ctx)
        ^js merge    (.createChannelMerger ctx 2)]
    (set! (.. l -gain -value) left)
    (set! (.. r -gain -value) right)
    (.connect split l 0)
    (.connect split r 1)
    (.connect l merge 0 0)
    (.connect r merge 0 1)
    {:balance-split split :balance-left l :balance-right r :balance merge}))

(defn make-effect-chain
  "The chain of nodes in `ctx` the parts of a clip with `effects` (see
  `ctau/clip-effects`) go through into `out`: in stereo (a mono file in
  both channels, as the speakers play it), the low cut, the high cut,
  the compressor and the pan (see `balance-stage`, there at any pan, so
  turning it changes no node), one after the other, and from there the
  echo (a delay that feeds itself back) and the reverb, each added as
  loud as its `:mix`. `{:input :nodes :tail-ms}`: the node the parts
  connect to, the nodes by name (`:low-cut`, `:high-cut`, `:compressor`,
  those of the balance, `:echo-delay`, `:echo-feedback`, `:echo-mix`,
  `:reverb`, `:reverb-mix`, those it has) and how long it sounds on
  after the clip (see `ctau/effect-tail-ms`)."
  [^js ctx {:keys [low-cut high-cut compressor pan echo reverb] :as effects} ^js out]
  (let [^js input (.createGain ctx)
        balance   (balance-stage ctx pan)
        named     (cond-> (assoc balance :input input)
                    (some? low-cut)    (assoc :low-cut (biquad ctx "highpass" low-cut))
                    (some? high-cut)   (assoc :high-cut (biquad ctx "lowpass" high-cut))
                    (some? compressor) (assoc :compressor (compressor-node ctx compressor))

                    (some? echo)
                    (assoc :echo-delay (.createDelay ctx (/ ctau/max-echo-time 1000))
                           :echo-feedback (.createGain ctx)
                           :echo-mix (.createGain ctx))

                    (some? reverb)
                    (assoc :reverb (.createConvolver ctx)
                           :reverb-mix (.createGain ctx)))
        line      (into [] (keep named) [:input :low-cut :high-cut :compressor :balance-split])
        ^js dry   (:balance balance)]
    ;; two channels from the start: the balance turns each one
    (set! (.-channelCount input) 2)
    (set! (.-channelCountMode input) "explicit")
    (set! (.-channelInterpretation input) "speakers")
    (doseq [[^js from to] (partition 2 1 line)]
      (.connect from to))
    (.connect dry out)
    (when (some? echo)
      (let [{:keys [time feedback mix]} echo
            ^js delay (:echo-delay named)
            ^js back  (:echo-feedback named)
            ^js wet   (:echo-mix named)]
        (set! (.. delay -delayTime -value) (/ time 1000))
        (set! (.. back -gain -value) feedback)
        (set! (.. wet -gain -value) mix)
        (.connect dry delay)
        (.connect delay back)
        (.connect back delay)
        (.connect delay wet)
        (.connect wet out)))
    (when (some? reverb)
      (let [{:keys [decay mix]} reverb
            ^js conv (:reverb named)
            ^js wet  (:reverb-mix named)]
        (set! (.-buffer conv) (reverb-impulse ctx decay))
        (set! (.. wet -gain -value) mix)
        (.connect dry conv)
        (.connect conv wet)
        (.connect wet out)))
    {:input input
     :nodes (dissoc named :input)
     :tail-ms (ctau/effect-tail-ms effects)}))

(defn disconnect-chain
  "Take the nodes of `chain` (see `make-effect-chain`) out of their
  context: what is still ringing in it stops."
  [{:keys [^js input nodes]}]
  (.disconnect input)
  (doseq [^js node (vals nodes)]
    (.disconnect node)))

(defn- start-gains!
  "Set the gain `param` to `points` (`[[s gain] ...]`, s of the context):
  the first one from there on, a line to each next one, and the first
  one before it too. A source the gain is the way out of may play a
  frame before the first point takes effect (the two round its time
  apart), which at the gain a node starts with (1) is a click."
  [^js param points]
  (doseq [[i [at value]] (map-indexed vector points)]
    (if (zero? i)
      (do (set! (.-value param) value)
          (.setValueAtTime param value at))
      (.linearRampToValueAtTime param value at))))

(defn- schedule-part!
  "Plays `buffer` in the offline context `ctx` as `part` of a plan says
  (see `mix!`), into `out`: from `:offset` ms of it, at its `:speed` (so
  its `:length` ms take `:length` times `:speed` ms of the file)."
  [^js ctx ^js buffer {:keys [at offset length speed points]} ^js out]
  (let [^js source (.createBufferSource ctx)
        ^js gain   (.createGain ctx)
        ^js param  (.-gain gain)
        speed      (or speed 1)
        ;; in seconds from the start of the mix
        time       #(/ (+ at %) 1000)]
    (set! (.-buffer source) buffer)
    (set! (.. source -playbackRate -value) speed)
    (start-gains! param (map (fn [[ms value]] [(time ms) value]) points))
    (.connect source gain)
    (.connect gain out)
    ;; the offset and the length of `start` are in seconds of the file
    (.start source (time 0) (/ offset 1000) (* speed (/ length 1000)))))

(defn mix!
  "A promise of the mix of the parts of `plan` (see `cta/audio-plan`), an
  `AudioBuffer` of `length` ms in stereo at `sample-rate`: each part the
  decoded file `load` gives for it (a promise of an `AudioBuffer`), from
  `:offset` ms into the file for `:length` ms, `:at` ms into the mix,
  through its gain `:points` and the chain of the `:effects` of its clip
  (one for all the parts of a clip, see `make-effect-chain`), whose echo
  and reverb ring on to the end of the mix. A part whose file does not
  load is left out."
  [plan length {:keys [load offline-context]}]
  (if-let [ctor (or offline-context (offline-context-class))]
    (let [frames  (max 1 (js/Math.round (* length (/ sample-rate 1000))))
          ^js ctx (new ctor channels frames sample-rate)
          loads   (map (fn [part]
                         (p/catch (load part)
                                  (fn [cause]
                                    (log/warn :hint "audio clip left out of the mix"
                                              :clip-id (:clip-id part)
                                              :cause cause)
                                    nil)))
                       plan)]
      (p/then (p/all loads)
              (fn [buffers]
                (let [chains (volatile! {})
                      ;; where a part goes: the chain of its clip, made
                      ;; with the first part of it, else the speakers
                      out    (fn [{:keys [clip-id effects]}]
                               (if (nil? effects)
                                 (.-destination ctx)
                                 (:input (or (get @chains clip-id)
                                             (get (vswap! chains assoc clip-id
                                                          (make-effect-chain ctx effects (.-destination ctx)))
                                                  clip-id)))))]
                  (doseq [[part buffer] (map vector plan buffers)
                          :when (some? buffer)]
                    (schedule-part! ctx buffer part (out part))))
                (.startRendering ctx))))
    (no-web-audio)))

;; LIVE PLAYBACK
;;
;; The sound of the timeline playing in the workspace or the viewer. It
;; does not keep time itself: it follows the picture (see `follow!`),
;; which keeps time with the audible clock of the context while sound
;; plays (see `now-ms`). Each voice follows a timeline of its own: the
;; view mode plays the sound of the mains of the component copies in a
;; board on their clock, which goes on past the end of the board.

(defonce ^:private context
  ;; the `AudioContext` of live playback, made by `unlock!`
  (atom nil))

(defonce ^:private playing
  ;; what each voice plays: voice -> `{:sources :chains :retired :effects
  ;; :waiting :origin :elapsed :until :key :bus}`, the parts of the clips
  ;; (see `schedule!`) heard from the audible time `:origin` (ms) on, when
  ;; playback was `:elapsed` ms from its start, scheduled until `:until`
  ;; ms of it, the effect chains of their clips by clip id, the chains
  ;; replaced that ring out (see `follow-effects`), the effects the
  ;; chains were brought to and the clips whose chains wait for values
  ;; to stay put (see `follow-effects`), what the sound depends on (see
  ;; `sound-key`) and the gain all of it goes through to the speakers
  (atom {}))

(def ^:private tolerance
  "How far, in ms, the sound may be off the picture before it starts again
  where the picture is."
  40)

(def ^:private fade-s
  "How long, in s, the sound of a clip played again from where it is (its
  chain made again, a jump, an edit of the clips) fades out while the
  new sound fades in, and the sound fades out when it stops: too short
  to hear as a fade, long enough not to click."
  0.015)

(def ^:private lead-s
  "How far, in s, after the current time of the context such a crossfade
  starts: the old and the new sound meet there sample by sample, before
  the context has played that far."
  0.03)

(def ^:private window
  "How much playback, in ms, is scheduled at a time."
  4000)

(def ^:private lookahead
  "How long before what is scheduled runs out, in ms, the next window is
  scheduled."
  1500)

(defn- audio-context-class
  []
  (or (unchecked-get js/globalThis "AudioContext")
      (unchecked-get js/globalThis "webkitAudioContext")))

(declare let-go!)

(defonce ^:private stopping
  ;; the voices stopped that still fade out (see `stop-voice!`), as they
  ;; were in `playing`, with the time (s of the context) `:faded-at` they
  ;; are silent from: let go of once it has passed (see `sweep!`)
  (atom []))

(defn use-context!
  "Play through `ctx`, an `AudioContext` (or a fake one, in tests); nil
  forgets it. What played through the one before is let go of."
  [ctx]
  (run! let-go! (into @stopping (vals @playing)))
  (reset! stopping [])
  (reset! playing {})
  (reset! context ctx))

(defn unlock!
  "Make live playback able to sound: a page may only start sound from a
  user gesture, so the play buttons and Space call this before they
  play. Without one it sounds where the browser lets it (its autoplay
  policy), else the context waits for the next call. Makes the context
  the first time and resumes it when suspended."
  []
  (let [^js ctx (or @context
                    (when-let [ctor (audio-context-class)]
                      (reset! context (new ctor #js {:latencyHint "interactive"}))))]
    (when (and (some? ctx) (= "suspended" (.-state ctx)))
      (-> (.resume ctx)
          (.catch (fn [_] nil))))
    ctx))

(defn when-running
  "Call `f` once live playback can sound (see `unlock!`): at once when its
  context runs or there is none yet, else when it resumes, or after
  `timeout` ms when it does not (the playback is then silent)."
  [f timeout]
  (let [^js ctx @context]
    (if (or (nil? ctx) (= "running" (.-state ctx)))
      (f)
      (let [done (volatile! false)
            once (fn [_]
                   (when-not @done
                     (vreset! done true)
                     (f)))]
        (-> (.resume ctx)
            (.then once)
            (.catch once))
        (js/setTimeout once timeout)))))

(defn- running
  []
  (let [^js ctx @context]
    (when (and (some? ctx) (= "running" (.-state ctx)))
      ctx)))

(def ^:private stale-after-s
  "How long (s of the context) the time of its output timestamp may stand
  still while the context runs on before it counts as stale (see
  `stale-stamp?`): a few frames."
  0.05)

(def ^:private stamp-lag-max-s
  "How far (s) behind the current time of the context the time of its
  output timestamp may be (see `stale-stamp?`): its output latency, even
  through Bluetooth, is well under it."
  1)

(defonce ^:private stamp-seen
  ;; the output timestamp of live playback last read (see `now-ms`):
  ;; `{:ctx :stamp :current :stale?}`
  (volatile! nil))

(defn stale-stamp?
  "Whether the output timestamp of the context `ctx` is stale: its time
  `stamp` (s) is further behind the current time `current` (s) of the
  context than an output latency, or stood still while that ran on since
  it was `seen` last (see `stamp-seen`). Safari on an iPad keeps it at
  its first value (9 ms) as the context runs on: the picture that keeps
  time with it stood still, and the sound that follows the picture
  started again at each frame. Once stale, stale for that context."
  [seen ctx stamp current]
  (or (< stamp (- current stamp-lag-max-s))
      (and (identical? ctx (:ctx seen))
           (or (true? (:stale? seen))
               (and (= stamp (:stamp seen))
                    (> (- current (:current seen)) stale-after-s))))))

(defn now-ms
  "The audible time of the context of live playback, in ms: the time of
  the sound the speakers play now (its output timestamp, while it moves
  on, see `stale-stamp?`; else its current time less its output and base
  latencies). Nil when no context runs."
  []
  (when-let [^js ctx (running)]
    (let [current   (.-currentTime ctx)
          ^js stamp (when (fn? (.-getOutputTimestamp ctx)) (.getOutputTimestamp ctx))
          ;; 0 until the first samples reach the speakers (a while
          ;; through Bluetooth): no stamp yet, which cannot stand still
          stamped   (some-> stamp .-contextTime (as-> t (when (pos? t) t)))
          stale?    (and (some? stamped) (stale-stamp? @stamp-seen ctx stamped current))
          time      (if (and (some? stamped) (not stale?))
                      stamped
                      (- current
                         (or (.-outputLatency ctx) 0)
                         (or (.-baseLatency ctx) 0)))]
      (when (some? stamped)
        (let [seen @stamp-seen]
          ;; where it was first seen standing, kept: it stands still there
          (vreset! stamp-seen
                   (if (and (identical? ctx (:ctx seen)) (= stamped (:stamp seen)))
                     (assoc seen :stale? stale?)
                     {:ctx ctx :stamp stamped :current current :stale? stale?}))))
      (* 1000 time))))

(defn- release!
  [{:keys [^js source ^js gain ^js fader]}]
  (.disconnect source)
  (.disconnect gain)
  (.disconnect fader))

(defn- stop-source!
  "Stop `source` at `at` s of the context, at once without: one not
  started by then does not play. A source stopped already may throw."
  ([^js source]
   (try (.stop source) (catch :default _ nil)))
  ([^js source at]
   (try (.stop source at) (catch :default _ nil))))

(defn- stop!
  [{:keys [source] :as part}]
  (stop-source! source)
  (release! part))

(defn- fader-at
  "The gain of the fader of `part` (see `schedule!`) at `t` s of the
  context: 0 before its fade in, rising through it, 1 after it or
  without one."
  [{[from to] :fade-in} t]
  (cond
    (nil? from) 1
    (<= t from) 0
    (>= t to)   1
    :else       (/ (- t from) (- to from))))

(defn- fade-out!
  "Fade `part` (see `schedule!`) out over `fade-s` from `at` s of the
  context, from the gain its fader has there (see `fader-at`), and stop
  it where it is silent: a part still fading in fades out from where it
  is, one that starts later does not play. The part, `:fading?`, ending
  there; one fading out already as it is."
  [{:keys [source ^js fader fade-in fading?] :as part} at]
  (if fading?
    part
    (let [^js param (.-gain fader)
          [from to] fade-in
          until     (+ at fade-s)]
      (.cancelScheduledValues param at)
      (if (and (some? from) (< from at to))
        ;; the fade in up to there, as it was
        (.linearRampToValueAtTime param (fader-at part at) at)
        (.setValueAtTime param (fader-at part at) at))
      (.linearRampToValueAtTime param 0 until)
      (stop-source! source until)
      (assoc part :fading? true :end (min (:end part) until)))))

(defn- let-go!
  "Take what a voice played (see `playing`) out of the context as it is:
  its parts, stopped unless they were (faded out, see `fade-out!`, or
  the whole voice, which has its `:faded-at`, see `fade-voice-out!`),
  its chains, those replaced ringing out and its gain."
  [{:keys [sources chains retired ^js bus faded-at]}]
  (doseq [part sources]
    (if (or (some? faded-at) (:fading? part))
      (release! part)
      (stop! part)))
  (run! disconnect-chain (vals chains))
  (run! disconnect-chain retired)
  (some-> bus .disconnect))

(defn- sweep!
  "Let go of the voices stopped that have faded out by `current` s of the
  context (see `stop-voice!`)."
  [current]
  (when (seq @stopping)
    (let [[gone kept] ((juxt filter remove) #(< (:faded-at %) current) @stopping)]
      (run! let-go! gone)
      (reset! stopping (vec kept)))))

(def ^:private sweep-after-ms
  "How long, in ms, after a stop its voices are let go of (see
  `sweep-once-faded!`): past their fade, with room for the clock of the
  context to lag behind."
  (+ (* 1000 (+ lead-s fade-s)) 100))

(defn- sweep-once-faded!
  "Let go of the voices stopped once they have faded out (see `sweep!`),
  `sweep-after-ms` from now, as no other call may come to do it: leaving
  the workspace or the viewer stops the sound and makes none. One not
  faded out by then (the clock of the context lags far behind) waits for
  the next call; without a running context, all go."
  []
  (js/setTimeout (fn []
                   (if-let [^js ctx (running)]
                     (sweep! (.-currentTime ctx))
                     (do (run! let-go! @stopping)
                         (reset! stopping []))))
                 sweep-after-ms))

(defn- fade-voice-out!
  "Fade `state`, what a voice plays (see `playing`), out over `fade-s`
  from `lead-s` ahead in `ctx`, its parts stopped there, the effects
  ringing on silenced with them: let go of once faded (see `stopping`)."
  [^js ctx {:keys [^js bus sources] :as state}]
  (let [at        (+ (.-currentTime ctx) lead-s)
        until     (+ at fade-s)
        ^js param (.-gain bus)]
    (.setValueAtTime param 1 at)
    (.linearRampToValueAtTime param 0 until)
    (doseq [{:keys [source fading?]} sources
            :when (not fading?)]
      (stop-source! source until))
    (swap! stopping conj (assoc state :faded-at until))))

(defn- stop-voice!
  "Stop what `voice` plays: faded out in `ctx` when it runs, and let go
  of once faded (see `sweep-once-faded!`), else at once."
  [^js ctx voice]
  (when-let [state (get @playing voice)]
    (if (some? ctx)
      (do (fade-voice-out! ctx state)
          (sweep-once-faded!))
      (let-go! state))
    (swap! playing dissoc voice)))

(defn stop-all!
  "Stop all the sound of live playback, of every voice, and what rings on
  of their effects: faded out at once (see `fade-s`) while the context
  runs, and let go of once faded (see `sweep-once-faded!`), else cut."
  []
  (if-let [^js ctx (running)]
    (do (sweep! (.-currentTime ctx))
        (run! #(fade-voice-out! ctx %) (vals @playing))
        (when (seq @stopping)
          (sweep-once-faded!)))
    (do (run! let-go! @stopping)
        (reset! stopping [])
        (run! let-go! (vals @playing))))
  (reset! playing {}))

(defn- playing-ids
  "The files of the clips live playback plays."
  []
  (into #{} (comp (mapcat (comp vals first :key)) (map :audio-id)) (vals @playing)))

(defn forget-all!
  "Stop the sound and let go of every file decoded, and of what failed,
  as leaving a page, the workspace or the viewer does: the files of the
  clips shown next load again. Those the sound played go once it has
  faded out, a moment later (see `stop-all!`)."
  []
  (stop-all!)
  (swap! generation inc)
  (reset! loaded {})
  (reset! buffers {})
  (reset! waveforms {})
  (reset! last-used {})
  (reset! failures {})
  (swap! version inc))

(defn- shown-at
  "`[time direction]` of `timeline` playback shows `elapsed` ms after its
  start (see `cta/playback-time`)."
  [timeline elapsed]
  (let [duration (max 1 (:duration timeline))
        back?    (and (= :ping-pong (cta/playback-mode timeline))
                      (> (mod elapsed (* 2 duration)) duration))]
    [(cta/playback-time timeline elapsed) (if back? -1 1)]))

(defn- elapsed-at
  "The ms after its start, on its first cycle, at which playback of
  `timeline` shows `time` going in `direction`."
  [timeline time direction]
  (if (and (= :ping-pong (cta/playback-mode timeline)) (neg? direction))
    (- (* 2 (:duration timeline)) time)
    time))

(defn- of-the-last
  "`f` of the clips of a timeline, kept for the last clips it was given:
  the same clips again (as each frame of playback gives them) give the
  same value, so comparing it takes no time."
  [f]
  (let [last (volatile! nil)]
    (fn [clips]
      (let [[seen value] @last]
        (if (and (some? seen) (identical? seen clips))
          value
          (let [value (f clips)]
            (vreset! last [clips value])
            value))))))

(def ^:private clips-without-effects
  (of-the-last (fn [clips] (d/update-vals clips #(apply dissoc % ctau/effect-keys)))))

(defn- sound-key
  "What of `timeline` the scheduled sound depends on: a change of it
  schedules it again. The effects of its clips are not in it: a change
  of them changes their chains (see `follow!`)."
  [timeline]
  (let [clips (:audio-clips timeline)]
    [(clips-without-effects clips)
     (:duration timeline)
     (cta/playback-mode timeline)
     (into #{} (comp (map :audio-id) (filter #(contains? @buffers %))) (vals clips))]))

(def ^:private clip-effects-by-id
  (of-the-last
   (fn [clips]
     (into {}
           (keep (fn [[id clip]]
                   (when-let [effects (ctau/clip-effects clip)]
                     [id effects])))
           clips))))

(defn- effects-by-clip
  "The effects of the clips of `timeline` that have some, by clip id."
  [timeline]
  (clip-effects-by-id (:audio-clips timeline)))

(def ^:private held
  "Where in the effects of a clip the values are that its chain holds:
  another one makes the chain again (see `follow-effects`) once it has
  stayed put for `held-wait-s`. The decay of a reverb is in its impulse,
  and the time of an echo, turned while it plays, would bend it and
  crackle (the delay steps along): the old chain rings out with the old
  time as the new one takes over."
  [[:reverb :decay] [:echo :time]])

(defn- held-values
  [effects]
  (mapv #(get-in effects %) held))

(defn- chain-shape
  "What the chain of `effects` is made of (see `make-effect-chain`): the
  effects it has but the pan, whose balance every chain has, and the
  values it holds (see `held`). Their other values change in place (see
  `tune-chain`)."
  [effects]
  [(disj (set (keys effects)) :pan) (held-values effects)])

(defn- without-held
  "`effects` but the values a chain holds (see `held`)."
  [effects]
  (reduce (fn [effects [effect value]]
            (cond-> effects
              (contains? effects effect) (update effect dissoc value)))
          effects
          held))

(defn- holding
  "`effects` with the values `chain-effects` hold (see `held`): what a
  chain that waits for new ones to stay put is brought to."
  [effects chain-effects]
  (reduce (fn [effects [effect :as path]]
            (cond-> effects
              (contains? effects effect) (assoc-in path (get-in chain-effects path))))
          effects
          held))

(def ^:private held-wait-s
  "How long, in s, another value a chain holds (see `held`) stays put
  while it plays before its chain is made again with it: a drag through
  its values makes one chain, at its end."
  0.15)

(def ^:private glide-s
  "How fast, in s (the time constant), an effect glides to a new value
  while it plays: soon enough to follow a slider, without a click."
  0.02)

(defn- tune-chain
  "Glide the nodes of `chain` to the values of `effects`, effects of the
  same shape it was made of (see `chain-shape`)."
  [^js ctx {:keys [nodes]} {:keys [low-cut high-cut compressor pan echo reverb]}]
  (let [now   (.-currentTime ctx)
        glide (fn [^js param value]
                (.setTargetAtTime param value now glide-s))]
    (when (some? low-cut)
      (glide (.-frequency ^js (:low-cut nodes)) low-cut))
    (when (some? high-cut)
      (glide (.-frequency ^js (:high-cut nodes)) high-cut))
    (when (some? compressor)
      (let [{:keys [threshold ratio]} (compressor-settings compressor)
            ^js node (:compressor nodes)]
        (glide (.-threshold node) threshold)
        (glide (.-ratio node) ratio)))
    (let [[left right] (ctau/balance-gains (or pan 0))]
      (glide (.-gain ^js (:balance-left nodes)) left)
      (glide (.-gain ^js (:balance-right nodes)) right))
    (when (some? echo)
      (glide (.-gain ^js (:echo-feedback nodes)) (:feedback echo))
      (glide (.-gain ^js (:echo-mix nodes)) (:mix echo)))
    (when (some? reverb)
      (glide (.-gain ^js (:reverb-mix nodes)) (:mix reverb)))))

(defn- points-from
  "The gain `points` of a part (`[[ms gain] ...]`, see `cta/audio-plan`)
  from `t` ms into it on: the gain there, between the points around it,
  then the later points."
  [points t]
  (let [[before after] (split-with #(<= (first %) t) points)]
    (if-let [[t0 g0] (last before)]
      (let [[t1 g1] (first after)]
        (into [[t (if (some? t1) (+ g0 (* (- g1 g0) (/ (- t t0) (- t1 t0)))) g0)]] after))
      points)))

(defn- schedule!
  "Play in `ctx` the parts of `timeline` from `from` to `to` ms after the
  start of its playback, which is heard `elapsed` ms from its start at
  the audible time `origin` (ms), into `bus`: what can still be heard of
  each from `lead` s (none without) after the current time of the
  context, read once the chains are made (the audible time is behind
  it, before 0 as the context starts). A part of a clip with effects
  goes into the chain of its clip among `chains` (clip id -> chain, see
  `make-effect-chain`), made before the first part of it starts, which
  holds the `:end` of the last one (s of the context) and is kept until
  that has rung out (see `rung-out?`). Each part goes through a gain of
  its own, its fader, which fades it in over `fade-s` where it does not
  start as its clip does: when it starts late, when playback starts
  (`start?`) part way into its clip, and as the sound it replaces fades
  out (`crossfade?`, see `fade-out!`) when it starts before that ends.
  `{:sources :chains :at}`: each part `{:source :gain :fader :end
  :clip-id :fade-in}`, its end and its fade in (from and to) in s of the
  context, a part that fails left out, `chains` with those of these
  parts, and the time (s) these start from at the earliest."
  [^js ctx timeline origin elapsed from to chains {:keys [^js bus lead start? crossfade?]}]
  (let [clips   (:audio-clips timeline)
        plan    (cta/audio-plan timeline from (- to from))
        ;; the chains first, as making one (an impulse) takes a while:
        ;; the time the parts start from is read after
        chains  (reduce (fn [chains {:keys [clip-id effects]}]
                          (if (or (nil? effects)
                                  (contains? chains clip-id)
                                  (not (contains? @buffers (:audio-id (get clips clip-id)))))
                            chains
                            (assoc chains clip-id (make-effect-chain ctx effects bus))))
                        chains
                        plan)
        t0      (+ (.-currentTime ctx) (or lead 0))
        chains  (volatile! chains)
        sources
        (into []
              (keep (fn [{:keys [clip-id at offset length speed points]}]
                      (let [clip (get clips clip-id)]
                        (when-let [^js buffer (get @buffers (:audio-id clip))]
                          (let [start  (/ (+ origin (- (+ from at) elapsed)) 1000)
                                late   (max 0 (- t0 start))
                                length (/ length 1000)
                                speed  (or speed 1)
                                begin  (+ start late)
                                end    (+ start length)
                                ;; when its fade in starts, for one that has
                                fade   (cond
                                         crossfade? (when (< start (+ t0 fade-s)) t0)
                                         (pos? late) begin
                                         (and start? (zero? at) (> offset (or (:offset clip) 0))) begin)]
                            (when (< late length)
                              (try
                                (let [^js source (.createBufferSource ctx)
                                      ^js gain   (.createGain ctx)
                                      ^js fader  (.createGain ctx)
                                      ^js param  (.-gain gain)
                                      chain      (get @chains clip-id)]
                                  (set! (.-buffer source) buffer)
                                  (set! (.. source -playbackRate -value) speed)
                                  ;; the gain from where the part is heard, at its
                                  ;; first value until then too (see `start-gains!`)
                                  (start-gains! param (map (fn [[ms value]] [(max begin (+ start (/ ms 1000))) value])
                                                           (points-from points (* late 1000))))
                                  (when (some? fade)
                                    (start-gains! (.-gain fader) [[fade 0] [(+ fade fade-s) 1]]))
                                  (.connect source gain)
                                  (.connect gain fader)
                                  (if (some? chain)
                                    (do (vswap! chains update-in [clip-id :end] #(max (or % 0) end))
                                        (.connect fader (:input chain)))
                                    (.connect fader bus))
                                  ;; from where the part is heard, in seconds of the file
                                  (.start source begin (+ (/ offset 1000) (* late speed)) (* (- length late) speed))
                                  (cond-> {:source source :gain gain :fader fader :end end :clip-id clip-id}
                                    (some? fade) (assoc :fade-in [fade (+ fade fade-s)])))
                                (catch :default cause
                                  (log/warn :hint "audio clip not played" :clip-id clip-id :cause cause)
                                  nil))))))))
              plan)]
    {:sources sources :chains @chains :at t0}))

(defn- rung-out?
  "Whether `chain` (see `schedule!`) has nothing more to sound at `current`
  s of the context: its last part has ended and its effects have rung
  out, for as long as they ring now (see `follow-effects`)."
  [{:keys [end tail-ms]} current]
  (< (+ (or end 0) (/ tail-ms 1000)) current))

(defn- retire
  "`chain` replaced by another one from `at` s of the context on, as its
  parts fade out there (see `fade-out!`): it rings out from there."
  [chain at]
  (update chain :end #(min (or % 0) (+ at fade-s))))

(defn- let-go-heard
  "`state`, what a voice plays (see `playing`), without its parts heard
  to their end by `current` s of the context and the chains it replaced
  that have rung out by then (see `rung-out?`), which are let go of."
  [{:keys [sources retired] :as state} current]
  (let [[done going]   ((juxt filter remove) #(< (:end %) current) sources)
        [gone ringing] ((juxt filter remove) #(rung-out? % current) retired)]
    (run! release! done)
    (run! disconnect-chain gone)
    (assoc state :sources (vec going) :retired (vec ringing))))

(defn- start!
  "Play with `voice`, silent until now, the sound of `timeline` from the
  audible time `now`, at which the picture shows `time` going in
  `direction`: through a gain of its own to the speakers, which fades it
  out when it stops (see `stop-voice!`)."
  [^js ctx voice timeline time direction now]
  (let [^js bus (.createGain ctx)
        elapsed (elapsed-at timeline time direction)
        until   (+ elapsed window)]
    (.connect bus (.-destination ctx))
    (let [{:keys [sources chains]} (schedule! ctx timeline now elapsed elapsed until {} {:bus bus :start? true})]
      (swap! playing assoc voice
             {:sources sources
              :chains chains
              :retired []
              :effects (effects-by-clip timeline)
              :waiting {}
              :origin now
              :elapsed elapsed
              :until until
              :key (sound-key timeline)
              :bus bus}))))

(defn- restart!
  "Play with `voice`, which plays, the sound of `timeline` again from the
  audible time `now`, at which the picture shows `time` going in
  `direction`: what it played fades out as the new sound fades in (see
  `schedule!`), through the chains of the clips whose effects keep their
  shape (see `chain-shape`), tuned to them; the other chains ring out
  (see `retire`). What it has played to the end goes (see
  `let-go-heard`): a scrub plays again at each move."
  [^js ctx voice timeline time direction now]
  (let [{:keys [sources chains retired effects bus]}
        (let-go-heard (get @playing voice) (.-currentTime ctx))
        now-effects (effects-by-clip timeline)
        clips       (:audio-clips timeline)
        keep?       (fn [[id _]]
                      (and (contains? clips id)
                           (= (chain-shape (get effects id)) (chain-shape (get now-effects id)))))
        [kept gone] ((juxt filter remove) keep? chains)
        kept        (into {}
                          (map (fn [[id chain]]
                                 (let [tuned-to (get now-effects id)]
                                   (when (not= (without-held (get effects id)) (without-held tuned-to))
                                     (tune-chain ctx chain tuned-to))
                                   [id (assoc chain :tail-ms (ctau/effect-tail-ms tuned-to))])))
                          kept)
        elapsed     (elapsed-at timeline time direction)
        until       (+ elapsed window)
        {more :sources chains :chains at :at}
        (schedule! ctx timeline now elapsed elapsed until kept {:bus bus :lead lead-s :crossfade? true})]
    (swap! playing assoc voice
           {:sources (into (mapv #(fade-out! % at) sources) more)
            :chains chains
            :retired (into retired (map #(retire (val %) at)) gone)
            :effects now-effects
            :waiting {}
            :origin now
            :elapsed elapsed
            :until until
            :key (sound-key timeline)
            :bus bus})))

(defn load-clips!
  "Start loading the files of the clips of `timeline` not loaded yet, but
  one that failed less than `retry-ms` ago: a finished one plays from
  the next frame on (see `sound-key`). `opts` go to `load!`."
  ([timeline]
   (load-clips! timeline nil))
  ([timeline opts]
   (let [since (- (js/Date.now) retry-ms)]
     (doseq [clip (vals (:audio-clips timeline))
             :let [audio-id (:audio-id clip)]
             :when (and (not (decoded? audio-id))
                        (not (contains? @loaded audio-id))
                        (not (too-long? clip))
                        (not (some-> (get @failures audio-id) :at (> since))))]
       (p/catch (load! clip opts) (constantly nil))))))

(defn- follow-effects
  "Bring the chains of `voice` to the effects of the clips of `timeline`,
  `expected` ms after the start of its playback: a clip whose effects
  only change their values glides its chain to them (see `tune-chain`),
  so a slider can be turned while it plays, the pan through the middle
  too (its last effect gone, the chain plays on with none); one whose
  chain takes other nodes (an effect on or off) or holds other values
  (see `held`, once they have stayed put for `held-wait-s`), or that
  gets effects without a chain, plays on from there through a new one,
  crossfaded (see `schedule!`), as its old chain rings out (see
  `retire`); the other clips as they were."
  [^js ctx voice timeline expected]
  (let [{:keys [effects chains sources retired origin elapsed until waiting bus]} (get @playing voice)
        now-effects (effects-by-clip timeline)]
    (if (= effects now-effects)
      ;; values moved back to those of their chain wait no more
      (when (seq waiting)
        (swap! playing assoc-in [voice :waiting] {}))
      (let [current  (.-currentTime ctx)
            ids      (into (set (keys effects)) (keys now-effects))
            changed  (filterv (fn [id]
                                (if (contains? chains id)
                                  (not= (chain-shape (get effects id)) (chain-shape (get now-effects id)))
                                  (some? (get now-effects id))))
                              ids)
            ;; the clips whose chains differ only by the values they
            ;; hold: since when (s of the context) each has had its own
            waiting  (into {}
                           (keep (fn [id]
                                   (when (and (contains? chains id)
                                              (= (first (chain-shape (get effects id)))
                                                 (first (chain-shape (get now-effects id)))))
                                     (let [values       (held-values (get now-effects id))
                                           [seen since] (get waiting id)]
                                       [id [values (if (= seen values) since current)]]))))
                           changed)
            again    (into #{}
                           (remove (fn [id]
                                     (when-let [[_ since] (get waiting id)]
                                       (< (- current since) held-wait-s))))
                           changed)
            waiting  (apply dissoc waiting again)
            ;; what the chains are brought to: a waiting one still holds
            ;; its values, so the next frame looks at it again
            brought  (reduce (fn [brought id]
                               (update brought id holding (get effects id)))
                             now-effects
                             (keys waiting))
            tuned    (filterv (fn [id]
                                (and (contains? chains id)
                                     (not (contains? again id))
                                     (not= (without-held (get effects id)) (without-held (get brought id)))))
                              ids)
            ;; a tuned echo rings on as long as it does now
            chains   (reduce (fn [chains id]
                               (let [tuned-to (get brought id)]
                                 (tune-chain ctx (get chains id) tuned-to)
                                 (assoc-in chains [id :tail-ms] (ctau/effect-tail-ms tuned-to))))
                             chains
                             tuned)]
        (if (empty? again)
          (swap! playing update voice assoc :effects brought :chains chains :waiting waiting)
          (let [only (update timeline :audio-clips select-keys again)
                {more :sources new-chains :chains at :at}
                (schedule! ctx only origin elapsed expected until (apply dissoc chains again)
                           {:bus bus :lead lead-s :crossfade? true})
                sources (mapv #(cond-> % (contains? again (:clip-id %)) (fade-out! at)) sources)]
            (swap! playing update voice assoc
                   :sources (into sources more)
                   :chains new-chains
                   :retired (into retired (keep #(some-> (get chains %) (retire at))) again)
                   :effects brought
                   :waiting waiting)))))))

(defn- off-by
  "How far apart, in ms of playback, the picture, which shows `time`
  going in `direction`, and the sound, `expected` ms after the start of
  playback, are: around the cycle of a loop or of ping-pong, so the two
  sides of its end or of a turn are close, and a playhead moved past the
  end of a loop counts from the start of its cycle."
  [timeline expected time direction]
  (let [mode        (cta/playback-mode timeline)
        [shown dir] (shown-at timeline expected)
        apart       (mth/abs (- (elapsed-at timeline shown dir) (elapsed-at timeline time direction)))]
    (if (= :once mode)
      apart
      (let [period (cond-> (max 1 (:duration timeline)) (= :ping-pong mode) (* 2))
            apart  (mod apart period)]
        (min apart (- period apart))))))

(defn follow!
  "Keep the sound of `timeline` with its picture, which shows `time` going
  in `direction` (1, or -1 on the way back of ping-pong), playing or not
  (`playing?`): call it at each frame shown and at each move of the
  playhead. Sound plays again where the picture is, crossfaded (see
  `restart!`), when it is off it by more than `tolerance` (see
  `off-by`) or when the clips (but their effects, see `follow-effects`)
  or the files loaded of them change; steady playback, loops and the
  turns of ping-pong included, only schedule more of it (see
  `lookahead`). Silent without a running context (see `unlock!`); it
  fades out when it stops. Each `voice` follows its own timeline;
  without one, the main voice."
  ([timeline time direction playing?]
   (follow! ::main timeline time direction playing?))
  ([voice timeline time direction playing?]
   (let [^js ctx (running)
         now     (now-ms)]
     (some-> ctx .-currentTime sweep!)
     (if (or (not playing?) (nil? ctx) (nil? timeline) (empty? (:audio-clips timeline)))
       (when (contains? @playing voice)
         (stop-voice! ctx voice))
       (let [{:keys [origin elapsed until key] :as current} (get @playing voice)
             expected (when current (+ elapsed (- now origin)))]
         (load-clips! timeline)
         (cond
           (nil? current)
           (start! ctx voice timeline time direction now)

           (or (not= key (sound-key timeline))
               (> (off-by timeline expected time direction) tolerance))
           (restart! ctx voice timeline time direction now)

           :else
           (do
             (follow-effects ctx voice timeline expected)
             (when (< (- until expected) lookahead)
               (let [current     (.-currentTime ctx)
                     {:keys [sources chains retired bus]}
                     (let-go-heard (get @playing voice) current)
                     {more :sources chains :chains}
                     (schedule! ctx timeline origin elapsed until (+ until window) chains {:bus bus})
                     ;; the chains rung out with no part to come, once the
                     ;; next parts are in theirs
                     [rung kept] ((juxt filter remove) #(rung-out? (val %) current) chains)]
                 (run! (comp disconnect-chain val) rung)
                 (swap! playing update voice assoc
                        :sources (into sources more)
                        :chains (into {} kept)
                        :retired retired
                        :until (+ until window)))))))))))
