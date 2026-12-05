;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.util.audio-test
  (:require
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.common.uuid :as uuid]
   [app.util.audio :as audio]
   [cljs.test :as t :include-macros true]
   [promesa.core :as p]))

(defn- fake-offline-context
  "A class like `OfflineAudioContext` that writes down in `calls` how it
  is made and what plays in it (the rate of a source when it is not 1),
  and renders `rendered`; the gains it makes go to `gains` (an atom),
  when given."
  [calls rendered & {:keys [gains]}]
  (fn [channels frames rate]
    (swap! calls conj [:context channels frames rate])
    (let [destination #js {:name "destination"}]
      #js {:destination destination
           :createBufferSource
           (fn []
             (let [source #js {:playbackRate #js {:value 1}}]
               (set! (.-connect source) (fn [_] (swap! calls conj [:connect (.-buffer source)])))
               (set! (.-start source) (fn [at offset length]
                                        (let [rate (.. source -playbackRate -value)]
                                          (when (not= 1 rate)
                                            (swap! calls conj [:rate (.-buffer source) rate])))
                                        (swap! calls conj [:start (.-buffer source) at offset length])))
               source))
           :createGain
           (fn []
             ;; at 1 until set, as a node starts
             (let [param #js {:value 1
                              :setValueAtTime
                              (fn [value time] (swap! calls conj [:set value time]))
                              :linearRampToValueAtTime
                              (fn [value time] (swap! calls conj [:ramp value time]))}]
               (some-> gains (swap! conj param))
               #js {:gain param
                    :connect (fn [node]
                               (swap! calls conj [:to (if (= node destination) :destination node)]))}))
           :decodeAudioData
           (fn [bytes]
             (swap! calls conj [:decode bytes])
             (js/Promise.resolve rendered))
           :startRendering
           (fn []
             (swap! calls conj [:render])
             (js/Promise.resolve rendered))})))

(defn- fail
  [done]
  (fn [cause]
    (t/is (nil? cause) (str cause))
    (done)))

(t/deftest the-mix-plays-each-part-where-the-plan-puts-it
  (t/async
    done
    (let [calls    (atom [])
          gains    (atom [])
          rendered #js {:name "mix"}
          plan     [{:clip-id :a :at 200 :offset 0 :length 300 :points [[0 0.0] [100 0.5] [300 0.5]]}
                    {:clip-id :b :at 0 :offset 1500 :length 1000 :points [[0 1.0] [1000 1.0]]}]]
      (-> (audio/mix! plan 2033.3333333333333
                      {:load #(p/resolved (name (:clip-id %)))
                       :offline-context (fake-offline-context calls rendered :gains gains)})
          (p/then
           (fn [result]
             (t/is (identical? rendered result))
             (t/is (= [:context 2 97600 48000] (first @calls))
                   "stereo at 48 kHz, as long as the frames: 61 at 30 fps")
             (t/is (= [[:set 0.0 0.2] [:ramp 0.5 0.3] [:ramp 0.5 0.5]
                       [:connect "a"] [:to :destination] [:start "a" 0.2 0 0.3]
                       [:set 1.0 0] [:ramp 1.0 1]
                       [:connect "b"] [:to :destination] [:start "b" 0 1.5 1]
                       [:render]]
                      (rest @calls)))
             (t/is (= [0 1] (mapv #(.-value ^js %) @gains))
                   "each gain at its first point before it too: a part fading in silent")
             (done)))
          (p/catch (fail done))))))

(t/deftest a-fast-part-reads-its-file-faster
  (t/async
    done
    (let [calls (atom [])
          plan  [{:clip-id :a :at 0 :offset 500 :length 1000 :speed 2 :points [[0 1.0] [1000 1.0]]}]]
      (-> (audio/mix! plan 1000 {:load #(p/resolved (name (:clip-id %)))
                                 :offline-context (fake-offline-context calls #js {})})
          (p/then
           (fn [_]
             (t/is (= [[:rate "a" 2] [:start "a" 0 0.5 2]]
                      (filterv #(contains? #{:rate :start} (first %)) @calls))
                   "a second of the mix plays two of the file, from 0.5 s")
             (done)))
          (p/catch (fail done))))))

(t/deftest a-part-whose-file-does-not-load-is-left-out
  (t/async
    done
    (let [calls (atom [])
          plan  [{:clip-id :a :at 0 :offset 0 :length 100 :points [[0 1.0] [100 1.0]]}
                 {:clip-id :b :at 50 :offset 0 :length 100 :points [[0 1.0] [100 1.0]]}]]
      (-> (audio/mix! plan 1000
                      {:load #(if (= :a (:clip-id %))
                                (p/rejected (ex-info "gone" {}))
                                (p/resolved "b"))
                       :offline-context (fake-offline-context calls #js {})})
          (p/then
           (fn [_]
             (t/is (= [[:start "b" 0.05 0 0.1]] (filterv #(= :start (first %)) @calls)))
             (t/is (= [:render] (last @calls)))
             (done)))
          (p/catch (fail done))))))

;; EFFECTS

(defn- fake-buffer
  [channels frames rate]
  (let [data (mapv (fn [_] (js/Float32Array. frames)) (range channels))]
    #js {:numberOfChannels channels :length frames :sampleRate rate
         :getChannelData (fn [i] (nth data i))}))

(defn- fx-context
  "A fake offline context at `rate` whose nodes are named by their kind
  and a count, and write down in `wires` each connection, as `[from
  to]` names (`\"out\"` the speakers), and each disconnection, as `[:off
  name]`; their params keep the value set."
  [wires rate]
  (let [counter (atom 0)
        param (fn [] #js {:value 0
                          :setValueAtTime (fn [_ _] nil)
                          :linearRampToValueAtTime (fn [_ _] nil)})
        node  (fn [kind & params]
                (let [n   (str kind "-" (swap! counter inc))
                      obj #js {:name n}]
                  (doseq [[k v] (partition 2 params)]
                    (unchecked-set obj k v))
                  (set! (.-connect obj) (fn [^js to] (swap! wires conj [n (.-name to)])))
                  (set! (.-disconnect obj) (fn [] (swap! wires conj [:off n])))
                  obj))]
    (fn [_channels _frames _rate]
      #js {:sampleRate rate
           :destination #js {:name "out"}
           :createBufferSource (fn [] (node "source" "playbackRate" (param) "start" (fn [& _] nil)))
           :createGain (fn [] (node "gain" "gain" (param)))
           :createBiquadFilter (fn [] (node "filter" "frequency" (param) "Q" (param)))
           :createDynamicsCompressor (fn [] (node "compressor" "threshold" (param) "ratio" (param)
                                                  "knee" (param) "attack" (param) "release" (param)))
           :createChannelSplitter (fn [n] (node "splitter" "outputs" n))
           :createChannelMerger (fn [n] (node "merger" "inputs" n))
           :createDelay (fn [max] (node "delay" "delayTime" (param) "max" max))
           :createConvolver (fn [] (node "convolver"))
           :createBuffer fake-buffer
           :startRendering (fn [] (js/Promise.resolve #js {}))})))

(def ^:private all-effects
  {:low-cut 120 :high-cut 6000 :compressor 0.5 :pan -0.5
   :echo {:time 300 :feedback 0.4 :mix 0.35}
   :reverb {:decay 0.5 :mix 0.3}})

(defn- balance-wires
  "The wires of the balance of a chain whose `nodes` it gets from `from`."
  [nodes from]
  (let [n #(.-name ^js (get nodes %))]
    #{[from (n :balance-split)]
      [(n :balance-split) (n :balance-left)]
      [(n :balance-split) (n :balance-right)]
      [(n :balance-left) (n :balance)]
      [(n :balance-right) (n :balance)]
      [(n :balance) "out"]}))

(defn- balance
  "`[left right]`, the gains of the balance of a chain with `nodes`."
  [nodes]
  [(.. ^js (:balance-left nodes) -gain -value) (.. ^js (:balance-right nodes) -gain -value)])

(t/deftest a-chain-runs-through-the-effects-in-order
  (let [wires (atom [])
        ^js ctx ((fx-context wires 48000) 2 1 48000)
        {:keys [^js input nodes tail-ms]} (audio/make-effect-chain ctx all-effects (.-destination ctx))
        n     #(.-name ^js (get nodes %))]
    (t/is (= (into #{[(.-name input) (n :low-cut)]
                     [(n :low-cut) (n :high-cut)]
                     [(n :high-cut) (n :compressor)]
                     [(n :balance) (n :echo-delay)]
                     [(n :echo-delay) (n :echo-feedback)]
                     [(n :echo-feedback) (n :echo-delay)]
                     [(n :echo-delay) (n :echo-mix)]
                     [(n :echo-mix) "out"]
                     [(n :balance) (n :reverb)]
                     [(n :reverb) (n :reverb-mix)]
                     [(n :reverb-mix) "out"]}
                   (balance-wires nodes (n :compressor)))
             (set @wires)))
    (t/is (= [2 "explicit" "speakers"]
             [(.-channelCount input) (.-channelCountMode input) (.-channelInterpretation input)])
          "in stereo from the start: a mono file in both channels")
    (t/is (= ["highpass" 120 "lowpass" 6000]
             [(.-type (:low-cut nodes)) (.. (:low-cut nodes) -frequency -value)
              (.-type (:high-cut nodes)) (.. (:high-cut nodes) -frequency -value)]))
    (t/is (= [2 2] [(.-outputs (:balance-split nodes)) (.-inputs (:balance nodes))]))
    (t/is (= [1 0.5] (balance nodes)) "a pan of -0.5 turns the right side down")
    (t/is (= [0.3 0.4 0.35] [(.. (:echo-delay nodes) -delayTime -value)
                             (.. (:echo-feedback nodes) -gain -value)
                             (.. (:echo-mix nodes) -gain -value)]))
    (t/is (= 2 (.. (:echo-delay nodes) -max)) "room for the longest echo")
    (t/is (= [2 24000] [(.. (:reverb nodes) -buffer -numberOfChannels) (.. (:reverb nodes) -buffer -length)])
          "a stereo impulse as long as the decay")
    (t/is (= 0.3 (.. (:reverb-mix nodes) -gain -value)))
    (t/is (= (ctau/effect-tail-ms all-effects) tail-ms))
    (t/testing "a chain of a single effect"
      (reset! wires [])
      (let [{:keys [^js input nodes]} (audio/make-effect-chain ctx {:pan 1} (.-destination ctx))]
        (t/is (= #{:balance-split :balance-left :balance-right :balance} (set (keys nodes))))
        (t/is (= (balance-wires nodes (.-name input)) (set @wires)))
        (t/is (= [0 1] (balance nodes)) "all right")))
    (t/testing "a chain without a pan has its balance in the middle"
      (let [{:keys [nodes]} (audio/make-effect-chain ctx {:low-cut 120} (.-destination ctx))]
        (t/is (= [1 1] (balance nodes)))))
    (t/testing "disconnected, nothing of it sounds on"
      (reset! wires [])
      (let [chain (audio/make-effect-chain ctx {:pan 1 :reverb {:decay 0.5 :mix 0.3}} (.-destination ctx))]
        (reset! wires [])
        (audio/disconnect-chain chain)
        (t/is (= 7 (count (filter #(= :off (first %)) @wires))) "its input, the 4 of its balance, reverb and its mix")))))

(t/deftest the-compressor-evens-out-by-its-amount
  (t/is (= {:threshold -6 :ratio 1 :knee 6 :attack 0.005 :release 0.2}
           (audio/compressor-settings 0))
        "no change at 0")
  (t/is (= [-36 12] ((juxt :threshold :ratio) (audio/compressor-settings 1))))
  (t/is (= [-21 6.5] ((juxt :threshold :ratio) (audio/compressor-settings 0.5)))))

(defn- rms
  [^js data from to]
  (js/Math.sqrt (/ (loop [i from sum 0] (if (< i to) (recur (inc i) (+ sum (* (aget data i) (aget data i)))) sum))
                   (- to from))))

(t/deftest a-reverb-impulse-falls-60-db-over-its-decay
  (let [^js ctx      ((fx-context (atom []) 8000) 2 1 8000)
        ^js impulse  (audio/reverb-impulse ctx 1)
        ^js left     (.getChannelData impulse 0)
        ^js right    (.getChannelData impulse 1)
        frames       (.-length impulse)
        window       (/ frames 20)
        fall         (/ (rms left (- frames window) frames) (rms left 0 window))]
    (t/is (= [2 8000 8000] [(.-numberOfChannels impulse) frames (.-sampleRate impulse)]))
    (t/is (< 0.0005 fall 0.003) (str "about -60 dB from its first to its last twentieth: " fall))
    (t/is (not= (aget left 10) (aget right 10)) "each channel its own noise")
    (t/is (identical? impulse (audio/reverb-impulse ctx 1)) "the same one for the same decay and rate")
    (let [^js other (audio/reverb-impulse ((fx-context (atom []) 8001) 2 1 8001) 1)]
      (t/is (not (identical? impulse other)) "another one at another rate")
      (t/is (= [(aget left 0) (aget right 0)]
               [(aget (.getChannelData other 0) 0) (aget (.getChannelData other 1) 0)])
            "from the same noise each time it is made"))))

(t/deftest a-reverb-impulse-falls-by-a-step-each-sample
  (let [^js ctx     ((fx-context (atom []) 44100) 2 1 44100)
        ^js impulse (audio/reverb-impulse ctx 2.5)
        noise       @#'audio/noise
        frames      (.-length impulse)
        fall        (/ (js/Math.log 0.001) frames)]
    (doseq [channel [0 1]]
      (let [^js data (.getChannelData impulse channel)
            next     (noise (+ 0x9e3779b9 channel))
            ;; as it was made before, an exponential of each sample
            worst    (loop [i 0 worst 0]
                       (if (< i frames)
                         (recur (inc i) (max worst (js/Math.abs (- (aget data i)
                                                                   (js/Math.fround (* (next) (js/Math.exp (* fall i))))))))
                         worst))]
        (t/is (< worst 1e-6) (str "channel " channel ": " worst))))))

(t/deftest the-parts-of-a-clip-share-its-chain-in-the-mix
  (t/async
    done
    (let [wires (atom [])
          plan  [{:clip-id :a :at 0 :offset 0 :length 100 :points [[0 1.0] [100 1.0]] :effects {:reverb {:decay 0.5 :mix 0.3}}}
                 {:clip-id :b :at 50 :offset 0 :length 100 :points [[0 1.0] [100 1.0]]}
                 {:clip-id :a :at 1000 :offset 0 :length 100 :points [[0 1.0] [100 1.0]] :effects {:reverb {:decay 0.5 :mix 0.3}}}]]
      (-> (audio/mix! plan 2000 {:load #(p/resolved #js {:name (name (:clip-id %))})
                                 :offline-context (fx-context wires 48000)})
          (p/then
           (fn [_]
             (let [sources (into #{} (comp (map first) (filter #(re-find #"^source" (str %)))) @wires)
                   ;; the gain each source plays into, and where that goes
                   gains   (into {} (keep (fn [[from to]] (when (contains? sources from) [to from]))) @wires)
                   outs    (keep (fn [[from to]] (when (contains? gains from) to)) @wires)]
               (t/is (= 3 (count outs)))
               (t/is (= 1 (count (filter #(re-find #"^convolver" (str (first %))) @wires)))
                     "one reverb for the clip")
               (t/is (= 1 (count (filter #{"out"} outs))) "the part without effects to the speakers")
               (t/is (= 1 (count (set (remove #{"out"} outs)))) "both parts of the clip into one chain"))
             (done)))
          (p/catch (fail done))))))

(t/deftest the-peak-of-a-part-of-a-file
  (let [^js buffer (fake-buffer 2 48000 48000)]
    (aset (.getChannelData buffer 0) 100 0.5)
    (aset (.getChannelData buffer 1) 24000 -0.75)
    (aset (.getChannelData buffer 0) 47999 1)
    (t/is (= 1 (audio/peak-in buffer 0 1000)) "the whole of it")
    (t/is (= 0.75 (audio/peak-in buffer 400 200)) "in any channel, a minimum too")
    (t/is (= 0.5 (audio/peak-in buffer 0 100)) "only the part")
    (t/is (= 0 (audio/peak-in buffer 600 300)) "a silent part")))

(t/deftest ^:async the-peak-of-a-clip
  (let [audio-id (uuid/next)
        ^js file (fake-buffer 1 96000 48000)]
    (aset (.getChannelData file 0) 100 0.9)
    (aset (.getChannelData file 0) 60000 -0.5)
    (audio/remember! audio-id file)
    (t/is (= 0.5 (await (audio/clip-peak {:audio-id audio-id :offset 1000 :duration 500 :speed 2})))
          "of the part it plays, at its speed: 1 s of the file from 1 s")
    (t/is (nil? (await (audio/clip-peak {:audio-id (uuid/next) :offset 0 :duration 1000
                                         :source-duration (inc ctau/max-audio-duration)})))
          "none when its file does not load")
    (audio/forget-all!)))

(t/deftest decoding-takes-no-audio-context
  (t/async
    done
    (let [calls (atom [])
          bytes (js/ArrayBuffer. 4)]
      (-> (audio/decode bytes {:offline-context (fake-offline-context calls #js {:name "decoded"})})
          (p/then
           (fn [buffer]
             (t/is (= "decoded" (.-name buffer)))
             (t/is (= [[:context 2 1 48000] [:decode bytes]] @calls))
             (done)))
          (p/catch (fail done))))))

(defn- clip
  [& {:as params}]
  (ctau/make-audio-clip (merge {:audio-id (uuid/next) :source-duration 4000 :duration 1000} params)))

(t/deftest a-file-too-long-is-not-fetched
  (t/async
    done
    (let [fetched (atom 0)
          long    (assoc (clip) :source-duration (inc ctau/max-audio-duration))]
      (t/is (audio/too-long? long))
      (t/is (not (audio/too-long? (clip))))
      (-> (audio/load! long {:fetch (fn [_] (swap! fetched inc) (p/resolved (js/ArrayBuffer. 4)))
                             :decode p/resolved})
          (p/then (fn [_]
                    (t/is false "it should not load")
                    (done)))
          (p/catch
           (fn [cause]
             (t/is (= :audio-too-long (:type (ex-data cause))))
             (t/is (= 0 @fetched))
             (done)))))))

(t/deftest a-file-loads-once-for-all-its-clips
  (t/async
    done
    (let [fetched (atom 0)
          a       (clip)
          b       (clip :audio-id (:audio-id a) :start 2000)
          opts    {:fetch (fn [_] (swap! fetched inc) (p/resolved (js/ArrayBuffer. 4)))
                   :decode (fn [_] (p/resolved #js {:name "decoded"}))}]
      (-> (p/all [(audio/load! a opts) (audio/load! b opts)])
          (p/then
           (fn [[x y]]
             (t/is (identical? x y))
             (t/is (= 1 @fetched))
             (done)))
          (p/catch (fail done))))))

(t/deftest a-failed-load-is-tried-again
  (t/async
    done
    (let [fetched (atom 0)
          a       (clip)
          opts    {:fetch (fn [_]
                            (if (= 1 (swap! fetched inc))
                              (p/rejected (ex-info "offline" {}))
                              (p/resolved (js/ArrayBuffer. 4))))
                   :decode (fn [_] (p/resolved #js {:name "decoded"}))}]
      (-> (audio/load! a opts)
          (p/catch (fn [_] :failed))
          (p/then (fn [first-try]
                    (t/is (= :failed first-try))
                    (audio/load! a opts)))
          (p/then
           (fn [buffer]
             (t/is (= "decoded" (.-name buffer)))
             (t/is (= 2 @fetched))
             (done)))
          (p/catch (fail done))))))

(defn- channel-buffer
  "What has the channels of an `AudioBuffer` of `samples` at `rate`."
  [rate samples]
  (let [data (js/Float32Array.from (clj->js samples))]
    #js {:sampleRate rate
         :length (.-length data)
         :numberOfChannels 1
         :getChannelData (fn [_] data)}))

(t/deftest peaks-hold-the-min-and-max-of-each-bucket
  (let [;; at 1 kHz, 20 ms of a sine of 100 Hz: 5 ms is half a period
        sine   (map #(js/Math.sin (* 2 js/Math.PI (/ % 10))) (range 20))
        result (audio/peaks (channel-buffer 1000 sine) 5)
        round  #(/ (js/Math.round (* 1000 %)) 1000)]
    (t/is (= 5 (:bucket-ms result)))
    (t/is (= [[0 0.951 -0.951 0 0 0.951 -0.951 0]]
             (mapv #(mapv round (array-seq %)) (:channels result))))
    (t/is (= 0.951 (round (:peak result))) "the loudest"))
  (t/testing "nothing of an empty buffer"
    (t/is (= [[]] (mapv #(vec (array-seq %)) (:channels (audio/peaks (channel-buffer 48000 []) 5))))))
  (t/testing "a bucket at the end shorter than the others"
    (t/is (= [[0.5 1]] (mapv #(vec (array-seq %)) (:channels (audio/peaks (channel-buffer 1000 [0.5 1]) 5)))))))

;; LIVE PLAYBACK

(defn- effect-node
  "A node of an effect of `kind` with the AudioParams `params`: made and
  disconnected, it says so in `log` (`[:make kind]`, `[:off kind]`)."
  [log kind & params]
  (swap! log conj [:make kind])
  (let [node #js {:connect (fn [_]) :disconnect (fn [] (swap! log conj [:off kind]))}]
    (doseq [param params]
      (let [obj #js {:value 0}]
        (set! (.-setTargetAtTime obj) (fn [value _ _]
                                        (set! (.-value obj) value)
                                        (swap! log conj [:glide kind param value])))
        (unchecked-set node param obj)))
    node))

(defn- live-context
  "A fake running `AudioContext` whose current time (s) is `clock`, an
  atom: the sources started and stopped in it go to `log` (the time each
  stops at in its `stopped`), and the gains set (`:set`, `:ramp`), which
  take no time before 0 (as browsers), also in the `events` of each gain
  (with `:cancel`), and the nodes of effects made and disconnected (see
  `effect-node`)."
  [clock log & {:keys [output-latency] :or {output-latency 0}}]
  (let [ctx #js {:state "running"
                 :outputLatency output-latency
                 :baseLatency 0
                 :destination #js {}
                 :createBufferSource
                 (fn []
                   (let [source #js {:connect (fn [_]) :disconnect (fn []) :playbackRate #js {:value 1}}]
                     (set! (.-start source) (fn [at offset length]
                                              (let [rate (.. source -playbackRate -value)]
                                                (when (not= 1 rate)
                                                  (swap! log conj [:rate (.-name (.-buffer source)) rate])))
                                              (swap! log conj [:start (.-name (.-buffer source)) at offset length])))
                     (set! (.-stop source) (fn [at]
                                             (set! (.-stopped source) at)
                                             (swap! log conj [:stop (.-name (.-buffer source))])))
                     source))
                 :createGain
                 (fn []
                   (let [events #js []
                         call   (fn [kind]
                                  (fn [value time]
                                    (when (neg? time)
                                      (throw (js/RangeError. "The time must be non-negative")))
                                    (.push events [kind value time])
                                    (swap! log conj [kind value time])))
                         gain   #js {:value 1 :events events
                                     :setValueAtTime (call :set) :linearRampToValueAtTime (call :ramp)
                                     :cancelScheduledValues (fn [time] (.push events [:cancel time]))}]
                     (set! (.-setTargetAtTime gain) (fn [value _ _]
                                                      (set! (.-value gain) value)
                                                      (swap! log conj [:glide "gain" "gain" value])))
                     #js {:gain gain
                          :connect (fn [& _])
                          :disconnect (fn [])}))
                 :sampleRate 48000
                 :createBuffer fake-buffer
                 :createBiquadFilter (fn [] (effect-node log "filter" "frequency" "Q"))
                 :createDynamicsCompressor (fn [] (effect-node log "compressor" "threshold" "ratio" "knee" "attack" "release"))
                 :createChannelSplitter (fn [_] (effect-node log "splitter"))
                 :createChannelMerger (fn [_] (effect-node log "merger"))
                 :createDelay (fn [_] (effect-node log "delay" "delayTime"))
                 :createConvolver (fn [] (effect-node log "convolver"))}]
    (js/Object.defineProperty ctx "currentTime" #js {:get (fn [] @clock)})
    ctx))

(defn- decoded
  "A decoded file `name` of `ms`, kept as `audio/load!` keeps it."
  [name ms]
  (let [audio-id (uuid/next)
        n        (js/Math.round (* 48 ms))
        data     (js/Float32Array. n)]
    (audio/remember! audio-id #js {:name name :duration (/ ms 1000) :length n :sampleRate 48000
                                   :numberOfChannels 1 :getChannelData (fn [_] data)})
    audio-id))

(defn- with-clip
  [timeline audio-id & {:as params}]
  (ctau/add-audio-clip timeline (merge {:audio-id audio-id :name "x" :source-duration 4000
                                        :start 0 :offset 0 :duration 2000}
                                       params)))

(defn- starts [log] (filterv #(= :start (first %)) @log))
(defn- gains [log] (filterv #(contains? #{:set :ramp} (first %)) @log))
(defn- stops [log] (filterv #(= :stop (first %)) @log))

(defn- ms
  "`s` seconds in whole ms."
  [s]
  (js/Math.round (* 1000 s)))

(defn- starts-ms
  "The starts in `log`, their times (when, offset, length) in whole ms."
  [log]
  (mapv (fn [[k n at offset length]] [k n (ms at) (ms offset) (ms length)]) (starts log)))

(defn- parts
  "The parts the main voice plays (see `audio/schedule!`)."
  []
  (get-in @@#'audio/playing [::audio/main :sources]))

(defn- gain-events
  "What was set on the gain `node`, values and times in whole ms."
  [node]
  (mapv (fn [[k v t]] (if (= :cancel k) [k (ms v)] [k (ms v) (ms t)]))
        (.-events (.-gain node))))

(defn- fader-events
  [part]
  (gain-events (:fader part)))

(t/deftest playback-from-within-a-clip-starts-it-part-way
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song)]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 500 1 true)
    (t/is (= [[:start "song" 10 0.5 1.5]] (starts log)) "one source, 500 ms into the file")
    (t/is (= [[:set 0 10000] [:ramp 1000 10015]] (fader-events (first (parts))))
          "fading in, as it starts part way into its clip")
    (audio/follow! tl 500 1 false)
    (t/is (= [[:stop "song"]] (stops log)) "paused, silent")
    (audio/use-context! nil)))

(t/deftest playback-as-the-context-starts-is-on-its-clock
  (let [clock (atom 0.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :fade-in 1000)
        ms    #(js/Math.round (* 1000 %))]
    ;; heard 5 ms after the context plays it: at -5 ms of its time
    (audio/use-context! (live-context clock log :output-latency 0.005))
    (audio/follow! tl 0 1 true)
    (t/is (= [[:start "song" 0 5 1995]]
             (mapv (fn [[k n at offset length]] [k n (ms at) (ms offset) (ms length)]) (starts log)))
          "from now, 5 ms into it")
    (t/is (= [[:set 5 0] [:ramp 1000 995] [:ramp 1000 1995] [:set 0 0] [:ramp 1000 15]]
             (mapv (fn [[k value at]] [k (ms value) (ms at)]) (gains log)))
          "its fade from there, and in over 15 ms as it starts late")
    (t/is (= [5 0] (let [{:keys [gain fader]} (first (parts))]
                     [(ms (.-value (.-gain gain))) (.-value (.-gain fader))]))
          "each gain at its first value before it")
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-fast-clip-plays-from-twice-as-far-in
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :duration 1000 :speed 2)]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 500 1 true)
    (t/is (= [[:rate "song" 2] [:start "song" 10 1 1]]
             (filterv #(contains? #{:rate :start} (first %)) @log))
          "half a second into it: a second into the file, the second left of it")
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest steady-playback-only-schedules-more
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})
                  (with-clip beat :duration 500))
        play  (fn [s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play 10.0 0)
    (t/is (= 4 (count (starts log))) "four loops ahead")
    (play 10.5 500)
    (play 11.2 200)
    (t/is (= [4 0] [(count (starts log)) (count (stops log))]) "the loop wraps as scheduled")
    (play 12.6 600)
    (t/is (= [8 0] [(count (starts log)) (count (stops log))]) "the next ones, once these run low")
    (t/testing "a seek plays it again from there"
      (reset! log [])
      (play 12.7 100)
      (t/is (= 5 (count (stops log))) "the ones not heard to their end yet")
      (t/is (= [:start "beat" 12730 130 370] (first (starts-ms log))) "where these fade out"))
    (t/testing "an edit of the clips plays it again"
      (reset! log [])
      (audio/follow! (with-clip tl beat :start 300) 100 1 true)
      (t/is (seq (stops log)))
      (t/is (seq (starts log))))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest each-voice-follows-its-own-timeline
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        beat  (decoded "beat" 4000)
        board (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song)
        copy  (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) beat :duration 500)]
    (audio/use-context! (live-context clock log))
    (audio/follow! board 500 1 true)
    (audio/follow! :copy copy 100 1 true)
    (t/is (= [[:start "song" 10 0.5 1.5] [:start "beat" 10 0.1 0.4]] (starts log)) "both, each where it is")
    (reset! clock 10.1)
    (audio/follow! board 600 1 true)
    (t/is (empty? (stops log)) "the main voice goes on")
    (audio/follow! :copy copy 100 1 false)
    (t/is (= [[:stop "beat"]] (stops log)) "one voice stops, the other plays")
    (audio/stop-all!)
    (t/is (= [[:stop "beat"] [:stop "song"]] (stops log)) "all of them")
    (audio/use-context! nil)))

(defn- made [log kind] (count (filter #(= [:make kind] %) @log)))
(defn- off [log kind] (count (filter #(= [:off kind] %) @log)))

(t/deftest a-clip-keeps-one-chain-of-effects-while-it-plays
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})
                  (with-clip beat :duration 500 :pan 0.5))
        play  (fn [s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play 10.0 0)
    (t/is (= [4 1] [(count (starts log)) (made log "splitter")]) "four loops ahead through one chain")
    (play 12.6 600)
    (t/is (= [8 1 0] [(count (starts log)) (made log "splitter") (off log "splitter")])
          "the next loops go into the same chain")
    (audio/follow! tl 600 1 false)
    (t/is (= 0 (off log "splitter")) "a stop fades it out")
    (reset! clock 12.7)
    (audio/stop-all!)
    (t/is (= 1 (off log "splitter")) "and then takes it out")
    (t/testing "an edit of the clips keeps it"
      (reset! log [])
      (play 13.0 0)
      (audio/follow! (with-clip tl beat :start 300) 0 1 true)
      (t/is (= [1 0] [(made log "splitter") (off log "splitter")])))
    (audio/stop-all!)
    (reset! clock 13.1)
    (audio/stop-all!)
    (t/is (= 1 (off log "splitter")) "all of them")
    (audio/use-context! nil)))

(t/deftest a-chain-goes-once-its-clip-has-rung-out
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                  (with-clip song :duration 500 :echo {:time 300 :feedback 0 :mix 0.5}))
        play  (fn [s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play 10.0 0)
    (t/is (= 1 (made log "delay")))
    (play 10.6 600)
    (t/is (= 0 (off log "delay")) "it rings on after its clip")
    (play 12.6 2600)
    (t/is (= 1 (off log "delay")) "let go once the echo has died away")
    (audio/stop-all!)
    (t/is (= 1 (off log "delay")) "and not again")
    (audio/use-context! nil)))

(t/deftest a-tuned-echo-rings-out-for-its-new-tail
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        ;; a long loop: the sound goes on being scheduled, the clip plays once
        tl    (fn [feedback]
                (-> (cta/make-timeline {:board-id (uuid/next) :duration 30000 :playback :loop})
                    (with-clip song :duration 500 :echo {:time 300 :feedback feedback :mix 0.5})))
        tune  (fn [tl feedback]
                (ctau/set-audio-clip-effects tl (-> tl :audio-clips keys first) {:echo {:feedback feedback}}))
        play  (fn [tl s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (t/testing "a longer tail"
      ;; 1.8 s at a feedback of 0.2, 9.6 s at 0.8, after the end at 10.5 s
      (let [tl    (tl 0.2)
            tuned (tune tl 0.8)]
        (play tl 10.0 0)
        (play tuned 10.6 600)
        (play tuned 12.6 2600)
        (t/is (= 0 (off log "delay")) "it rings on past its old tail")
        (play tuned 16.6 6600)
        (t/is (= 0 (off log "delay")))
        (play tuned 20.6 10600)
        (t/is (= 1 (off log "delay")) "let go once its new tail has died away")))
    (t/testing "a shorter tail"
      (audio/stop-all!)
      (reset! log [])
      (let [tl    (tl 0.8)
            tuned (tune tl 0)]
        (play tl 10.0 0)
        (play tuned 10.6 600)
        (play tuned 12.6 2600)
        (t/is (= 1 (off log "delay")) "let go once its single echo has died away")))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest the-same-clips-give-the-same-keys
  (let [song   (decoded "song" 4000)
        tl     (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                   (with-clip song :duration 2000 :reverb {:decay 1 :mix 0.3}))
        by     @#'audio/effects-by-clip
        key    @#'audio/sound-key
        longer (assoc tl :duration 4000)]
    (t/is (identical? (by tl) (by longer)) "the effects, for the same clips")
    (t/is (identical? (first (key tl)) (first (key longer))) "the clips the sound depends on")
    (t/is (= [(:duration longer)] [(second (key longer))]))
    (let [other (ctau/set-audio-clip-effects tl (-> tl :audio-clips keys first) {:reverb {:mix 0.5}})]
      (t/is (not (identical? (by tl) (by other))))
      (t/is (= {:decay 1 :mix 0.5} (:reverb (first (vals (by other)))))))))

(defn- glides [log] (filterv #(= :glide (first %)) @log))

(defn- chain-nodes
  "The nodes of the chain the main voice plays the clip `id` through."
  [id]
  (get-in @@#'audio/playing [::audio/main :chains id :nodes]))

(defn- value
  [nodes node param]
  (.-value (unchecked-get (get nodes node) param)))

(t/deftest an-effect-turned-while-it-plays-glides-in-place
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})
                  (with-clip beat
                    :duration 500 :pan 0.5 :echo {:time 300 :feedback 0.4 :mix 0.35}
                    :low-cut 120 :high-cut 6000 :compressor 0))
        id    (-> tl :audio-clips keys first)
        play  (fn [tl s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play tl 10.0 0)
    (reset! log [])
    (let [tuned (ctau/set-audio-clip-effects tl id {:pan -0.5 :echo {:mix 0.6}
                                                    :low-cut 200 :high-cut 4000 :compressor 1})
          nodes (chain-nodes id)]
      (play tuned 10.1 100)
      (t/is (= [[] [] []] [(starts log) (stops log) (filterv #(= :make (first %)) @log)])
            "nothing starts again, no chain is made")
      (t/is (= [[1 0.5] 0.3 0.6 0.4]
               [(balance nodes)
                (value nodes :echo-delay "delayTime")
                (value nodes :echo-mix "gain")
                (value nodes :echo-feedback "gain")]))
      (t/is (= [200 4000] [(value nodes :low-cut "frequency") (value nodes :high-cut "frequency")]))
      (t/is (= [-36 12] [(value nodes :compressor "threshold") (value nodes :compressor "ratio")])
            "the compressor at its most")
      (reset! log [])
      (play tuned 10.2 200)
      (t/is (empty? (glides log)) "once"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-pan-turned-through-the-middle-keeps-its-chain
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        made? #(seq (filterv (fn [[k]] (= :make k)) @log))
        play  (fn [tl s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (doseq [[what effects] [["with an echo" {:echo {:time 300 :feedback 0.4 :mix 0.35}}]
                            ["the pan alone" {}]]]
      (t/testing what
        (let [tl (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})
                     (with-clip beat (merge {:duration 500 :pan 0.5} effects)))
              id (-> tl :audio-clips keys first)]
          (audio/stop-all!)
          (play tl 10.0 0)
          (let [nodes (chain-nodes id)]
            (t/is (= [0.5 1] (balance nodes)))
            (reset! log [])
            (let [middle (ctau/set-audio-clip-effects tl id {:pan 0})
                  left   (ctau/set-audio-clip-effects tl id {:pan -0.5})]
              (t/is (nil? (:pan (get-in middle [:audio-clips id]))) "a pan of 0 is no pan")
              (play middle 10.1 100)
              (t/is (= [1 1] (balance nodes)) "in the middle")
              (play left 10.2 200)
              (t/is (= [1 0.5] (balance nodes)) "to the left")
              (t/is (= [[] [] nil] [(starts log) (stops log) (made?)]) "the same chain all the way")
              (t/testing "the next loops go into it"
                (reset! clock 12.6)
                (audio/follow! middle 600 1 true)
                (t/is (seq (starts log)))
                (t/is (nil? (made?)))
                (t/is (identical? nodes (chain-nodes id)))))))))
    (t/testing "a clip that gets a pan without a chain plays again through one"
      (let [tl (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                   (with-clip beat :duration 2000))
            id (-> tl :audio-clips keys first)]
        (audio/stop-all!)
        (play tl 11.0 0)
        (reset! log [])
        (play (ctau/set-audio-clip-effects tl id {:pan 0.3}) 11.1 100)
        (t/is (= [1 1 1] [(count (stops log)) (count (starts log)) (made log "splitter")]))
        (t/is (= [0.7 1] (balance (chain-nodes id))))))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest an-effect-turned-on-plays-its-clip-again-through-a-new-chain
  (let [clock (atom 10.0)
        log   (atom [])
        a     (decoded "a" 4000)
        b     (decoded "b" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                  (with-clip a :duration 2000 :pan 0.5)
                  (with-clip b :duration 2000))
        id    (some (fn [[id clip]] (when (= a (:audio-id clip)) id)) (:audio-clips tl))
        play  (fn [tl s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play tl 10.0 0)
    (reset! log [])
    (let [echoed (ctau/set-audio-clip-effects tl id {:echo {:mix 0.5}})]
      (play echoed 10.5 500)
      (t/is (= [[:stop "a"]] (stops log)) "only the clip whose chain changes")
      (t/is (= [[:start "a" 10530 530 1470]] (starts-ms log)) "from where it is, a little ahead")
      (t/is (= [0 1 1] [(off log "splitter") (made log "splitter") (made log "delay")])
            "through a new chain, the old one ringing out")
      (reset! log [])
      (let [plain (ctau/set-audio-clip-effects echoed id {:pan nil :echo nil})]
        (play plain 10.6 600)
        (t/is (= [[[:stop "a"]] [[:start "a" 10630 630 1370]]] [(stops log) (starts-ms log)]))
        (t/is (= [0 0 0] [(off log "splitter") (off log "delay") (made log "splitter")])
              "without effects, straight to the speakers again, the echo ringing out")))
    (t/testing "another reverb decay is another chain"
      (let [tl  (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                    (with-clip a :duration 2000 :reverb {:decay 1 :mix 0.3}))
            id  (-> tl :audio-clips keys first)]
        (audio/stop-all!)
        (play tl 11.0 0)
        (reset! log [])
        (play (ctau/set-audio-clip-effects tl id {:reverb {:mix 0.5}}) 11.1 100)
        (t/is (= [0 0.5] [(count (starts log)) (value (chain-nodes id) :reverb-mix "gain")]) "its mix glides")
        (reset! log [])
        (play (ctau/set-audio-clip-effects tl id {:reverb {:decay 2 :mix 0.5}}) 11.2 200)
        (t/is (= 0 (made log "convolver")) "once it has stayed put")
        (play (ctau/set-audio-clip-effects tl id {:reverb {:decay 2 :mix 0.5}}) 11.4 400)
        (t/is (= [1 0 1] [(count (starts log)) (off log "convolver") (made log "convolver")]))))
    (t/testing "other edits of a clip play the sound again"
      (audio/stop-all!)
      (play tl 12.0 0)
      (reset! log [])
      (play (ctau/set-audio-clip-volume tl id 0.5) 12.1 100)
      (t/is (= [2 2] [(count (stops log)) (count (starts log))]) "both clips"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-decay-dragged-while-it-plays-makes-one-chain-at-its-end
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                  (with-clip song :duration 2000 :reverb {:decay 1 :mix 0.3}))
        id    (-> tl :audio-clips keys first)
        at    (fn [s decay mix]
                (reset! clock s)
                (audio/follow! (ctau/set-audio-clip-effects tl id {:reverb {:decay decay :mix mix}})
                               (js/Math.round (* 1000 (- s 10))) 1 true))]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 0 1 true)
    (reset! log [])
    ;; ten values in 100 ms, the mix with the last ones
    (doseq [i (range 1 11)]
      (at (+ 10 (* i 0.01)) (+ 1 (* i 0.1)) (if (> i 5) 0.6 0.3)))
    (t/is (= [0 0 0] [(made log "convolver") (off log "convolver") (count (starts log))])
          "no chain while it moves")
    (t/is (= 0.6 (value (chain-nodes id) :reverb-mix "gain")) "its mix glides at once")
    (at 10.2 2 0.6)
    (t/is (= 0 (made log "convolver")) "100 ms after the last move")
    (at 10.3 2 0.6)
    (t/is (= [1 0 1] [(made log "convolver") (off log "convolver") (count (starts log))])
          "once it has stayed put: one chain, the old one ringing out")
    (t/is (= [2 48000 96000]
             (let [^js impulse (.-buffer ^js (:reverb (chain-nodes id)))]
               [(.-numberOfChannels impulse) (.-sampleRate impulse) (.-length impulse)]))
          "with the decay it stayed at")
    (reset! log [])
    (at 10.4 2 0.6)
    (t/is (empty? @log) "and then nothing")
    (t/testing "a decay moved back before it waited out makes none"
      (at 10.45 3 0.6)
      (at 10.5 2 0.6)
      (at 10.8 2 0.6)
      (t/is (= 0 (made log "convolver")))
      (at 10.9 3 0.6)
      (t/is (= 0 (made log "convolver")) "and it waits again from the start"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest each-voice-has-its-own-chains
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        board (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :pan -1)
        copy  (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :pan -1)]
    (audio/use-context! (live-context clock log))
    (audio/follow! board 0 1 true)
    (audio/follow! :copy copy 0 1 true)
    (t/is (= 2 (made log "splitter")))
    (audio/follow! :copy copy 0 1 false)
    (reset! clock 10.1)
    (audio/follow! board 100 1 true)
    (t/is (= 1 (off log "splitter")) "one voice stops, the other one plays on")
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest the-way-back-of-ping-pong-is-heard-as-silence
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :ping-pong})
                  (with-clip beat :start 800 :duration 400))]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 900 1 true)
    (t/is (= [[:start "beat" 10 0.1 0.1] [:start "beat" 11.9 0 0.2] [:start "beat" 13.9 0 0.1]]
             (starts log))
          "to the end of the timeline, and on each way there after")
    (reset! log [])
    (reset! clock 10.3)
    (audio/follow! tl 800 -1 true)
    (t/is (empty? @log) "the turn as scheduled")
    (reset! clock 10.4)
    (audio/follow! tl 700 1 true)
    (t/is (seq (stops log)) "a change of direction starts it again")
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-clip-played-again-crossfades-where-it-is
  (let [clock (atom 10.0)
        log   (atom [])
        a     (decoded "a" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) a :duration 2000)
        id    (-> tl :audio-clips keys first)
        reverb (ctau/set-audio-clip-effects tl id {:reverb {:decay 1 :mix 0.3}})]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 0 1 true)
    (t/is (= [nil []] (let [[part] (parts)] [(:fade-in part) (fader-events part)]))
          "from the start of its clip, no fade")
    (reset! clock 10.5)
    (audio/follow! reverb 500 1 true)
    (let [[old new] (parts)]
      (t/is (= [1 0] [(.-value (.-gain (:fader old))) (.-value (.-gain (:fader new)))])
            "the new one silent before its fade, should its source start a frame early")
      (t/is (= [[:cancel 10530] [:set 1000 10530] [:ramp 0 10545]] (fader-events old))
            "the old sound fades out a little ahead")
      (t/is (= [true 10545] [(:fading? old) (ms (.-stopped (:source old)))]) "and stops once silent")
      (t/is (= [[:set 0 10530] [:ramp 1000 10545]] (fader-events new)) "the new one fades in meanwhile")
      (t/is (= [:start "a" 10530 530 1470] (last (starts-ms log)))
            "from the same place in the file as the old one there")
      (t/testing "a part still fading in fades out from where it is"
        (reset! clock 10.51)
        (audio/follow! reverb 900 1 true)
        (t/is (= [[:set 0 10530] [:ramp 1000 10545] [:cancel 10540] [:ramp 667 10540] [:ramp 0 10555]]
                 (fader-events new)))
        (t/is (= [[:cancel 10530] [:set 1000 10530] [:ramp 0 10545]] (fader-events old))
              "one faded out already is left as it is")))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest an-echo-time-dragged-while-it-plays-takes-a-new-delay-at-its-end
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                  (with-clip song :duration 2000 :echo {:time 300 :feedback 0.4 :mix 0.5}))
        id    (-> tl :audio-clips keys first)
        at    (fn [s time]
                (reset! clock s)
                (audio/follow! (ctau/set-audio-clip-effects tl id {:echo {:time time}})
                               (js/Math.round (* 1000 (- s 10))) 1 true))]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 0 1 true)
    (let [old (chain-nodes id)]
      (reset! log [])
      ;; ten values in 100 ms
      (doseq [i (range 1 11)]
        (at (+ 10 (* i 0.01)) (+ 300 (* i 10))))
      (t/is (= [0 0] [(made log "delay") (count (starts log))]) "no new delay while it moves")
      (t/is (empty? (glides log)) "nor does the old one bend")
      (at 10.3 400)
      (t/is (= [1 0 1] [(made log "delay") (off log "delay") (count (starts log))])
            "once it has stayed put: a new one, the old one ringing out")
      (t/is (= [0.4 0.3] [(value (chain-nodes id) :echo-delay "delayTime") (value old :echo-delay "delayTime")])
            "each with its own time"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-chain-replaced-rings-out-before-it-goes
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                  (with-clip song :duration 3000 :echo {:time 300 :feedback 0 :mix 0.5}))
        id    (-> tl :audio-clips keys first)
        plain (ctau/set-audio-clip-effects tl id {:echo nil})
        play  (fn [tl s time] (reset! clock s) (audio/follow! tl time 1 true))]
    (audio/use-context! (live-context clock log))
    (play tl 10.0 0)
    (play plain 10.5 500)
    (t/is (= 0 (off log "delay")) "it rings on as the clip plays on without it")
    (play plain 12.6 2600)
    (t/is (= 1 (off log "delay")) "let go once its echo has died away")
    (audio/stop-all!)
    (audio/use-context! nil)))

(defn- plays-again?
  "Whether the sound of a timeline of 1000 ms played as `playback`, from
  `from` at 10 s of the context, plays again when the picture shows
  `time` going in `direction` at `s` s."
  [playback from time direction s]
  (let [clock (atom 10.0)
        log   (atom [])
        beat  (decoded "beat" 4000)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback playback})
                  (with-clip beat :duration 1000))]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl from 1 true)
    (reset! log [])
    (reset! clock s)
    (audio/follow! tl time direction true)
    (let [again? (boolean (seq (stops log)))]
      (audio/stop-all!)
      (audio/use-context! nil)
      again?)))

(t/deftest the-end-of-a-loop-or-a-turn-is-no-jump
  (doseq [[what playback time direction s again?]
          [["10 ms apart: the picture before the end of a loop, the sound past it" :loop 995 1 11.005 false]
           ["10 ms apart: the picture past it, the sound before" :loop 5 1 10.995 false]
           ["10 ms apart: the picture before a turn, the sound past it" :ping-pong 995 1 11.005 false]
           ["10 ms apart: the picture past the turn back at the start, the sound before it"
            :ping-pong 5 1 11.995 false]
           ["50 ms apart across the end of a loop: too far" :loop 975 1 11.025 true]
           ["50 ms apart across a turn: too far" :ping-pong 975 1 11.025 true]]]
    (t/is (= again? (plays-again? playback 0 time direction s)) what)))

(t/deftest a-playhead-past-the-end-of-a-loop-counts-from-its-cycle
  (t/is (plays-again? :loop 300 1800 1 10.0) "at 800 of its next cycle: 500 ms off the sound")
  (t/is (not (plays-again? :loop 300 1300 1 10.0)) "where the sound is, a cycle on"))

(t/deftest a-stop-fades-out
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song
                :reverb {:decay 1 :mix 0.3})]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 0 1 true)
    (let [{:keys [bus sources]} (get @@#'audio/playing ::audio/main)]
      (reset! clock 10.5)
      (audio/follow! tl 500 1 false)
      (t/is (= [[:set 1000 10530] [:ramp 0 10545]] (gain-events bus))
            "its sound fades out, what its reverb rings on with it")
      (t/is (= [10545] (mapv #(ms (.-stopped (:source %))) sources)) "stopped once silent")
      (t/is (= 0 (off log "convolver")) "kept while it fades")
      (reset! clock 10.6)
      (audio/stop-all!)
      (t/is (= 1 (off log "convolver")) "let go once faded")
      (t/is (= 1 (count (stops log))) "not stopped again"))
    (audio/use-context! nil)))

(t/deftest a-stopped-sound-is-let-go-once-faded-with-nothing-else-to-play
  (t/async
    done
    (let [clock (atom 10.0)
          log   (atom [])
          song  (decoded "song" 4000)
          tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song
                  :reverb {:decay 1 :mix 0.3})
          ;; past the sweep after a stop
          wait  #(p/delay (+ @#'audio/sweep-after-ms 50))]
      (audio/use-context! (live-context clock log))
      (audio/follow! tl 0 1 true)
      (audio/stop-all!)
      (t/is (= 0 (off log "convolver")) "kept while it fades")
      (reset! clock 10.1)
      (-> (wait)
          (p/then (fn []
                    (t/is (= 1 (off log "convolver")) "let go once faded, with no other call")
                    (t/is (empty? @@#'audio/stopping))
                    ;; as leaving the workspace or the viewer does
                    (audio/follow! tl 100 1 true)
                    (audio/forget-all!)
                    (reset! clock 10.2)
                    (wait)))
          (p/then (fn []
                    (t/is (= 2 (off log "convolver")) "the same after forgetting all")
                    (t/is (empty? @@#'audio/stopping))
                    (audio/use-context! nil)
                    (done)))
          (p/catch (fail done))))))

(t/deftest a-stop-without-a-running-context-stops-at-once
  (doseq [[what stop] [["paused" #(audio/follow! % 500 1 false)]
                       ["all stopped" (fn [_] (audio/stop-all!))]]]
    (t/testing what
      (let [clock (atom 10.0)
            log   (atom [])
            song  (decoded "song" 4000)
            tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song)
            ctx   (live-context clock log)]
        (audio/use-context! ctx)
        (audio/follow! tl 0 1 true)
        ;; as a phone call interrupts it
        (set! (.-state ctx) "suspended")
        (stop tl)
        (t/is (= [[:stop "song"]] (stops log)) "its sources stopped, not only let go of")
        (audio/use-context! nil)))))

(t/deftest a-seek-crossfades-where-it-lands
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :duration 2000)]
    (audio/use-context! (live-context clock log))
    (audio/follow! tl 0 1 true)
    (reset! clock 10.5)
    (audio/follow! tl 1500 1 true)
    (let [[old new] (parts)]
      (t/is (= [[:cancel 10530] [:set 1000 10530] [:ramp 0 10545]] (fader-events old))
            "the sound before the jump fades out a little ahead")
      (t/is (= [[:set 0 10530] [:ramp 1000 10545]] (fader-events new))
            "the sound after it fades in meanwhile")
      (t/is (= 0 (.-value (.-gain (:fader new)))) "silent before its fade")
      (t/is (= [:start "song" 10530 1530 470] (last (starts-ms log))) "from where the jump lands"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest a-scrub-while-it-plays-keeps-few-parts
  (let [clock (atom 10.0)
        log   (atom [])
        song  (decoded "song" 4000)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song :duration 2000)
        ;; a move of the playhead at each frame, far off the sound
        seek  (fn [i]
                (reset! clock (+ 10 (* i 0.016)))
                (audio/follow! tl (if (even? i) 200 1200) 1 true))]
    (audio/use-context! (live-context clock log))
    (run! seek (range 5))
    (let [few (count (parts))]
      (run! seek (range 5 61))
      (t/is (= 61 (count (starts log))) "each move plays it again")
      (t/is (<= few 5) "the new sound and those still fading out")
      (t/is (= few (count (parts))) "no more after many moves")
      (t/is (every? #(>= (:end %) @clock) (parts)) "those heard to their end let go of"))
    (audio/stop-all!)
    (audio/use-context! nil)))

(t/deftest the-audible-time-lags-behind-the-output-latency
  (let [ctx (live-context (atom 10.0) (atom []) :output-latency 0.2)]
    (audio/use-context! ctx)
    (t/is (= 9800 (js/Math.round (audio/now-ms))))
    (audio/use-context! nil)
    (t/is (nil? (audio/now-ms)) "without a context, none")))

;; Safari on an iPad keeps the time of the output timestamp at its first
;; value as the context runs on: playback that kept time with it stood
;; still, and its sound started again at each frame
(t/deftest a-stale-output-timestamp-is-not-the-audible-time
  (let [clock (atom 0.2)
        stamp (atom 0.009)
        ctx   (live-context clock (atom []) :output-latency 0.003)]
    (set! (.-getOutputTimestamp ctx) (fn [] #js {:contextTime @stamp :performanceTime 0}))
    (audio/use-context! ctx)
    (t/is (= 9 (js/Math.round (audio/now-ms))) "where the speakers are, as it says")
    (reset! clock 0.23)
    (t/is (= 9 (js/Math.round (audio/now-ms))) "a frame on, it may not have moved yet")
    (reset! clock 0.3)
    (t/is (= 297 (js/Math.round (audio/now-ms))) "standing still while the context ran on: its current time")
    (reset! clock 0.4)
    (t/is (= 397 (js/Math.round (audio/now-ms))) "and so on, for that context")
    (reset! stamp 0.39)
    (t/is (= 397 (js/Math.round (audio/now-ms))) "though it moves again")

    (let [moving (live-context (atom 5.0) (atom []))]
      (set! (.-getOutputTimestamp moving) (fn [] #js {:contextTime 4.98 :performanceTime 0}))
      (audio/use-context! moving)
      (t/is (= 4980 (js/Math.round (audio/now-ms))) "another context: its stamp counts again"))

    (let [behind (live-context (atom 15.0) (atom []) :output-latency 0.003)]
      (set! (.-getOutputTimestamp behind) (fn [] #js {:contextTime 0.009 :performanceTime 0}))
      (audio/use-context! behind)
      (t/is (= 14997 (js/Math.round (audio/now-ms)))
            "further behind than any output latency: stale at once, no jump later"))
    (audio/use-context! nil)))

(t/deftest an-output-timestamp-at-0-is-none-yet
  ;; a context reports 0 until its first samples reach the speakers, which
  ;; takes a while through Bluetooth: that is no stamp standing still
  (let [clock (atom 0.2)
        stamp (atom 0)
        ctx   (live-context clock (atom []) :output-latency 0.2)]
    (set! (.-getOutputTimestamp ctx) (fn [] #js {:contextTime @stamp :performanceTime 0}))
    (audio/use-context! ctx)
    (t/is (zero? (js/Math.round (audio/now-ms))) "its current time less its latency, at 0")
    (reset! clock 0.3)
    (t/is (= 100 (js/Math.round (audio/now-ms))) "still none after a while")
    (reset! stamp 0.11)
    (t/is (= 110 (js/Math.round (audio/now-ms))) "then its stamp, which moves")
    (reset! clock 0.4)
    (reset! stamp 0.21)
    (t/is (= 210 (js/Math.round (audio/now-ms))) "and keeps it")
    (audio/use-context! nil)))

(t/deftest stale-stamps
  (let [ctx #js {}]
    (t/is (not (audio/stale-stamp? nil ctx 0.009 0.2)) "seen first")
    (t/is (audio/stale-stamp? nil ctx 0.009 15) "seconds behind")
    (t/is (not (audio/stale-stamp? {:ctx ctx :stamp 0.009 :current 0.2} ctx 0.009 0.23)) "a frame")
    (t/is (audio/stale-stamp? {:ctx ctx :stamp 0.009 :current 0.2} ctx 0.009 0.3) "a few frames")
    (t/is (not (audio/stale-stamp? {:ctx ctx :stamp 0.2 :current 0.2} ctx 0.29 0.3)) "moving on")
    (t/is (not (audio/stale-stamp? {:ctx #js {} :stamp 0.009 :current 0.2} ctx 0.009 0.3))
          "another context")))

;; THE DECODED FILES KEPT

(defn- mono
  "What decoding `ms` of mono audio at 48 kHz gives."
  [ms]
  (let [data (js/Float32Array. (* 48 ms))]
    #js {:sampleRate 48000 :length (.-length data) :numberOfChannels 1 :getChannelData (fn [_] data)}))

(t/deftest the-files-kept-take-at-most-the-cap
  (audio/forget-all!)
  (with-redefs [audio/max-cache-bytes (audio/buffer-bytes (mono 3000))]
    (let [[a b c d e] (repeatedly 5 uuid/next)]
      (audio/remember! a (mono 1000))
      (audio/remember! b (mono 1000))
      (audio/remember! c (mono 1000))
      (t/is (every? audio/decoded? [a b c]) "as many as fit")
      (audio/load! (clip :audio-id a))
      (audio/remember! d (mono 1500))
      (t/is (= [true false false true] (mapv audio/decoded? [a b c d]))
            "the ones used longest ago go first")
      (t/is (<= (audio/cached-bytes) audio/max-cache-bytes))
      (t/is (some? (audio/waveform b)) "their waveforms stay")
      (audio/remember! e (mono 4000))
      (t/is (not (audio/decoded? e)) "one larger than all of it is not kept")
      (t/is (= :too-much (audio/failure e)))
      (t/is (= [true true] (mapv audio/decoded? [a d])) "and nothing goes for it")))
  (audio/forget-all!))

(t/deftest the-files-playing-stay
  (audio/forget-all!)
  (let [clock (atom 10.0)
        log   (atom [])
        [song other] (repeatedly 2 uuid/next)
        tl    (with-clip (cta/make-timeline {:board-id (uuid/next) :duration 3000}) song)]
    (with-redefs [audio/max-cache-bytes (audio/buffer-bytes (mono 2000))]
      (audio/remember! song (mono 1500))
      (audio/use-context! (live-context clock log))
      (audio/follow! tl 0 1 true)
      (audio/remember! other (mono 1000))
      (t/is (audio/decoded? song) "playing, it stays")
      (t/is (= :too-much (audio/failure other)) "no room for another one")
      (audio/stop-all!)
      (audio/remember! other (mono 1000))
      (t/is (= [false true] (mapv audio/decoded? [song other])) "stopped, it goes first"))
    (audio/use-context! nil)
    (audio/forget-all!)))

(t/deftest a-file-that-failed-is-not-tried-each-frame
  (t/async
    done
    (audio/forget-all!)
    (let [fetched (atom 0)
          [song lost] (repeatedly 2 uuid/next)
          tl      (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                      (with-clip song)
                      (with-clip lost :start 2000 :duration 1000))
          opts    {:fetch (fn [audio-id]
                            (swap! fetched inc)
                            (if (= audio-id lost)
                              (p/rejected (js/TypeError. "Failed to fetch"))
                              (p/resolved (js/ArrayBuffer. 4))))
                   :decode (fn [_] (p/rejected (js/Error. "EncodingError")))}]
      (audio/load-clips! tl opts)
      (-> (p/delay 10)
          (p/then (fn []
                    (t/is (= [:undecodable :not-loaded] (mapv audio/failure [song lost])))
                    (audio/load-clips! tl opts)
                    (t/is (= 2 @fetched) "not again so soon")
                    (audio/forget-all!)
                    (t/is (nil? (audio/failure song)) "forgotten with the rest")
                    (done)))
          (p/catch (fail done))))))

(t/deftest what-loads-while-all-is-forgotten-is-not-kept
  (t/async
    done
    (audio/forget-all!)
    (let [song    (uuid/next)
          release (atom nil)
          loading (audio/load! (clip :audio-id song)
                               {:fetch (fn [_] (p/create (fn [resolve _] (reset! release resolve))))
                                :decode (fn [_] (p/resolved (mono 100)))})]
      (audio/forget-all!)
      (@release (js/ArrayBuffer. 4))
      (-> loading
          (p/then (fn [buffer]
                    (t/is (some? buffer) "who asked for it gets it")
                    (t/is (not (audio/decoded? song)) "but it is not kept")
                    (done)))
          (p/catch (fail done))))))

(t/deftest playback-waits-for-the-sound-to-run
  (t/async done
    (let [calls  (atom [])
          resume (atom nil)
          paused #js {:state "suspended"
                      :resume (fn [] (js/Promise. (fn [ok _] (reset! resume ok))))}]
      (t/testing "without a context, or with a running one, at once"
        (audio/use-context! nil)
        (audio/when-running #(swap! calls conj :none) 50)
        (audio/use-context! #js {:state "running"})
        (audio/when-running #(swap! calls conj :running) 50)
        (t/is (= [:none :running] @calls)))
      (audio/use-context! paused)
      (audio/when-running #(swap! calls conj :resumed) 1000)
      (t/is (= [:none :running] @calls) "a suspended one first resumes")
      (@resume nil)
      (js/setTimeout
       (fn []
         (t/is (= [:none :running :resumed] @calls))
         (audio/when-running #(swap! calls conj :late) 20)
         (js/setTimeout
          (fn []
            (t/is (= [:none :running :resumed :late] @calls) "one that does not resume: after the timeout, once")
            (audio/use-context! nil)
            (done))
          80))
       10))))
