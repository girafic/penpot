;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.viewer-playback-test
  (:require
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.components :as cthc]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.common.types.modifiers :as ctm]
   [app.common.uuid :as uuid]
   [app.main.data.viewer :as dv]
   [app.main.ui.viewer.interactions :as vi]
   [app.util.audio :as audio]
   [app.util.timers :as ts]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [potok.v2.core :as ptk]))

(t/deftest the-view-mode-plays-in-real-time
  (let [frames (atom [])
        times  (atom [])]
    (with-redefs [ts/raf        (fn [f] (swap! frames conj f) (count @frames))
                  ts/cancel-af! (fn [_] nil)]
      (let [sub (rx/subs! #(swap! times conj %) (dv/frame-times 1000))]
        ;; animation frames at these times (ms), each scheduling the next
        (doseq [now [0 16 116 5116 5132]]
          ((peek @frames) now))
        (rx/dispose! sub)))
    (t/is (= [1016 1116 1616 1632] @times)
          "as far as the time that passed, a long pause (a hidden tab) 500 ms at most")))

;; SOUND

(defn- sounding-context
  "A fake running `AudioContext` whose current time (s) is `clock`, an
  atom: the starts and stops of its sources go to `log`, a start with
  its offset (s)."
  [clock log]
  (let [ctx #js {:state "running"
                 :destination #js {}
                 :createBufferSource
                 (fn []
                   #js {:connect (fn [_]) :disconnect (fn [])
                        :playbackRate #js {:value 1}
                        :start (fn [_ offset _] (swap! log conj [:start offset]))
                        :stop (fn [] (swap! log conj [:stop]))})
                 :createGain
                 (fn []
                   #js {:gain #js {:setValueAtTime (fn [_ _]) :linearRampToValueAtTime (fn [_ _])
                                   :cancelScheduledValues (fn [_])}
                        :connect (fn [_]) :disconnect (fn [])})}]
    (js/Object.defineProperty ctx "currentTime" #js {:get (fn [] @clock)})
    ctx))

(defn- viewer-state
  "A view of a board whose timeline of 3 s (of `playback`) plays a clip,
  2 s from 0 unless given, the time of its playback at `time`."
  [playback time & {:keys [start duration] :or {start 0 duration 2000}}]
  (let [page-id  (uuid/next)
        board-id (uuid/next)
        audio-id (uuid/next)
        n        96000]
    (audio/remember! audio-id #js {:duration 2 :length n :sampleRate 48000 :numberOfChannels 1
                                   :getChannelData (fn [_] (js/Float32Array. n))})
    {:board-id board-id
     :state {:route {:params {:query {:page-id (str page-id)}}}
             :viewer {:pages {page-id {:objects {}
                                       :timelines {board-id (-> (cta/make-timeline {:board-id board-id :duration 3000
                                                                                    :playback playback})
                                                                (ctau/add-audio-clip {:audio-id audio-id :name "x"
                                                                                      :source-duration 2000
                                                                                      :start start
                                                                                      :duration duration}))}}}}
             :viewer-local {:timeline {:time time}}}}))

(defn- play-frames
  "Play the board of `state` for frames at the times `seconds` of the
  context; what the sound did."
  [{:keys [state board-id]} seconds]
  (let [frames (atom [])
        clock  (atom (first seconds))
        log    (atom [])]
    (audio/use-context! (sounding-context clock log))
    (with-redefs [ts/raf        (fn [f] (swap! frames conj f) (count @frames))
                  ts/cancel-af! (fn [_] nil)]
      (let [sub (rx/subs! (fn [_]) (ptk/watch (dv/play-timeline board-id) state (rx/subject)))]
        (doseq [s seconds]
          (reset! clock s)
          ((peek @frames) 0))
        (rx/dispose! sub)))
    (audio/stop-all!)
    (audio/use-context! nil)
    @log))

(t/deftest playing-starts-the-sound-where-it-is
  (let [log (play-frames (viewer-state :once 500) [10 10.016])]
    (t/is (= [:start 0.516] (first log)) "500 ms in, and the frame after")))

(t/deftest the-way-back-of-ping-pong-plays-no-sound
  ;; a clip from 2 to 2.8 s, played from 2.9 s: to the end and back,
  ;; where the clip plays not
  (let [log (play-frames (viewer-state :ping-pong 2900 :start 2000 :duration 800) [10 10.016 10.2 10.9])]
    (t/is (empty? log))))

(t/deftest pausing-stops-the-sound
  (let [clock (atom 10)
        log   (atom [])
        {:keys [state]} (viewer-state :once 0)
        pages (get-in state [:viewer :pages])
        tl    (first (vals (:timelines (first (vals pages)))))]
    (audio/use-context! (sounding-context clock log))
    (audio/follow! tl 0 1 true)
    (t/is (= [[:start 0]] @log))
    (ptk/effect (dv/pause-timeline) state (rx/subject))
    (t/is (= [[:start 0] [:stop]] @log))
    (t/testing "showing a moment plays no sound"
      (reset! log [])
      (t/is (= [::dv/pause-timeline ::dv/seek-timeline]
               (let [types (atom [])]
                 (->> (ptk/watch (dv/show-moment (uuid/next) 500) state (rx/subject))
                      (rx/subs! #(swap! types conj (ptk/type %))))
                 @types)))
      (t/is (empty? @log)))
    (audio/use-context! nil)))

(t/deftest an-overlay-keeps-the-board-playing
  ;; a hover state opened and closed over a board that plays
  (let [{:keys [state]} (viewer-state :once 500)
        types (fn [event]
                (if (satisfies? ptk/WatchEvent event)
                  (let [types (atom [])]
                    (->> (ptk/watch event state (rx/subject))
                         (rx/subs! #(swap! types conj (ptk/type %))))
                    @types)
                  []))
        id    (uuid/next)]
    (t/is (not-any? #{::dv/pause-timeline}
                    (types (dv/open-overlay id (gpt/point 0 0) nil false false nil false :screen))))
    (t/is (not-any? #{::dv/pause-timeline} (types (dv/close-overlay id))))))

(t/deftest a-looping-copy-sounds-on-after-the-board
  ;; board B plays 500 ms once; the copy in it of a main of 1 s that
  ;; loops a clip of 300 ms goes on
  (cthi/reset-idmap!)
  (let [audio-id (uuid/next)
        n        48000
        _        (audio/remember! audio-id #js {:duration 1 :length n :sampleRate 48000 :numberOfChannels 1
                                                :getChannelData (fn [_] (js/Float32Array. n))})
        file     (-> (cthf/sample-file :file1)
                     (ctho/add-simple-component :anim :main :main-rect
                                                :root-params {:x 0 :y 0 :width 200 :height 200}
                                                :child-params {:x 10 :y 20 :width 50 :height 50})
                     (ctho/add-frame :board-b :x 1000 :y 100 :width 400 :height 300)
                     (cthc/instantiate-component :anim :copy :parent-label :board-b))
        main     (cthi/id :main)
        board    (cthi/id :board-b)
        file     (cthf/apply-changes
                  file
                  (-> (pcb/empty-changes nil)
                      (pcb/with-page (cthf/current-page file))
                      (pcb/set-timeline main (-> (cta/make-timeline {:board-id main :duration 1000 :playback :loop})
                                                 (ctau/add-audio-clip {:audio-id audio-id :name "ping"
                                                                       :source-duration 1000
                                                                       :start 0 :duration 300})))
                      (pcb/set-timeline board (-> (cta/make-timeline {:board-id board :duration 500})
                                                  (cta/add-keyframe board {:time 0 :property :opacity :value 1})))))
        page     (cthf/current-page file)
        files    {(:id file) file}
        state    {:route {:params {:query {:page-id (str (:id page))}}}
                  :viewer {:pages {(:id page) page}}
                  :files files
                  :viewer-local {:timeline {:time 0}}}
        frames   (atom [])
        clock    (atom 10)
        log      (atom [])]
    (t/is (dv/board-sound? page files board) "the sound of the main")
    (t/is (dv/board-sound? page files main) "its own")
    (t/is (not (dv/board-sound? page (assoc-in files [(:id file) :data :pages-index (:id page) :timelines main :audio-clips] {})
                                board))
          "no sound of the main, none")
    (audio/use-context! (sounding-context clock log))
    (with-redefs [ts/raf        (fn [f] (swap! frames conj f) (count @frames))
                  ts/cancel-af! (fn [_] nil)]
      (let [sub (rx/subs! (fn [_]) (ptk/watch (dv/play-timeline board) state (rx/subject)))]
        (doseq [s [10 10.016 10.6 11.1]]
          (reset! clock s)
          ((peek @frames) 0))
        (rx/dispose! sub)))
    (t/is (= [:start 0.016] (first @log)) "on the clock of the copy")
    (t/is (= 5 (count (filter #(= :start (first %)) @log))) "each round, scheduled ahead")
    (t/is (not-any? #(= :stop (first %)) @log) "past the end of the board, on")
    (ptk/effect (dv/pause-timeline) state (rx/subject))
    (t/is (= 5 (count (filter #(= :stop (first %)) @log))) "paused, silent")
    (audio/use-context! nil)))

(t/deftest the-layers-of-an-animated-board-follow-it
  (cthi/reset-idmap!)
  (let [file    (-> (cthf/sample-file :file1)
                    (ctho/add-frame :board :x 0 :y 0 :width 400 :height 300)
                    (ctho/add-frame :arm :parent-label :board :x 100 :y 100 :width 80 :height 80)
                    (ctho/add-rect :moon :parent-label :arm :x 130 :y 90 :width 20 :height 20))
        objects (:objects (cthf/current-page file))
        shown   (vi/animated-objects objects {(cthi/id :arm) {:modifiers (ctm/move-modifiers (gpt/point 50 0))}})]
    (t/is (= 150 (get-in shown [(cthi/id :arm) :x])))
    (t/is (= 180 (get-in shown [(cthi/id :moon) :x])) "the layer of the board follows it")))

(t/deftest an-animation-that-ends-leaves-the-others-running
  (let [[f o1 o2] [(uuid/next) (uuid/next) (uuid/next)]
        state     {:viewer-animations {f  {:kind :go-to-frame :orig-frame-id f}
                                       o1 {:kind :open-overlay :overlay-id o1}
                                       o2 {:kind :close-overlay :overlay-id o2}}}
        done      #(ptk/update (dv/complete-animation %) %2)]
    (t/testing "an overlay that opens or closes while the board changes"
      (t/is (= #{f o2} (set (keys (:viewer-animations (done :open-overlay state))))))
      (t/is (= #{f o1} (set (keys (:viewer-animations (done o2 state)))))))
    (t/is (= #{o1 o2} (set (keys (:viewer-animations (done :go-to-frame state))))))
    (t/is (not (contains? (done :go-to-frame {:viewer-animations {f {:kind :go-to-frame}}}) :viewer-animations))
          "none left")
    (t/is (not (contains? (ptk/update (dv/complete-animation) state) :viewer-animations)) "all")))

(t/deftest the-board-change-moves-with-transforms
  (let [moved #(mapv (fn [^js kf] (js->clj kf)) (#'vi/moved-keyframes %))]
    (t/is (= [{"transform" "translate(-1280px, 0px)"} {"transform" "translate(0px, 0px)"}]
             (moved [#js {:left "-1280px"} #js {:left "0"}])))
    (t/is (= [{"transform" "translate(1280px, 0px)"} {"transform" "translate(0px, 0px)"}]
             (moved [#js {:right "-1280px"} #js {:right "0"}]))
          "right and bottom the other way")
    (t/is (= [{"transform" "translate(0px, 0px)" "opacity" "100%"} {"transform" "translate(0px, -144px)" "opacity" "0"}]
             (moved [#js {:bottom "0" :opacity "100%"} #js {:bottom "144px" :opacity "0"}]))
          "opacity as it is")
    (t/is (= [{"opacity" "0%"} {"opacity" "100%"}]
             (moved [#js {:opacity "0%"} #js {:opacity "100%"}]))
          "no move, no transform")))

(t/deftest a-board-that-comes-in-is-cued-at-its-start
  (let [board (uuid/next)
        state {:viewer-local {:timeline {:timeline-id (uuid/next) :time 900 :elapsed 900 :playing? true}}}]
    (t/is (= {:timeline-id board :time 0 :elapsed 0 :playing? false}
             (get-in (ptk/update (dv/cue-timeline board) state) [:viewer-local :timeline]))
          "at its first frame, not playing until it shows")))

;; PLAY TO A MARKER (a prototype action)

(defn- marker-board
  "A view of a board with a timeline of 1.8 s and markers at 0, 900 and
  1800, its playback as `local` says."
  [local]
  (let [page-id  (uuid/next)
        board-id (uuid/next)
        timeline (-> (cta/make-timeline {:board-id board-id :duration 1800})
                     (cta/add-marker {:time 0 :name "One"})
                     (cta/add-marker {:time 900 :name "Two"})
                     (cta/add-marker {:time 1800 :name "Three"}))]
    {:board-id board-id
     :state {:route {:params {:query {:page-id (str page-id)}}}
             :viewer {:pages {page-id {:objects {} :timelines {board-id timeline}}}}
             :viewer-local {:timeline (merge {:timeline-id board-id} local)}}}))

(defn- emitted
  [event state]
  (let [out (atom [])]
    (->> (ptk/watch event state (rx/subject))
         (rx/subs! #(swap! out conj %)))
    @out))

(t/deftest a-prototype-plays-to-the-next-or-previous-marker
  (let [{:keys [state board-id]} (marker-board {:time 900})
        target (fn [state step]
                 (when-let [event (first (emitted (dv/play-to-marker board-id {:marker-step step}) state))]
                   (get-in (ptk/update event state) [:viewer-local :timeline :target])))]
    (t/is (= 1800 (target state :next)))
    (t/is (= 0 (target state :previous)))
    (t/testing "while it plays to one, from that one"
      (let [state (update-in state [:viewer-local :timeline] assoc :time 1200 :playing? true :target 1800)]
        (t/is (nil? (target state :next)) "none past the last")
        (t/is (= 900 (target state :previous)))))))

(t/deftest playing-to-a-marker-stops-there-either-way
  (let [{:keys [state board-id]} (marker-board {:time 900})
        play (fn [state target frames]
               (let [raf (atom [])
                     out (atom [])]
                 (with-redefs [ts/raf        (fn [f] (swap! raf conj f) (count @raf))
                               ts/cancel-af! (fn [_] nil)]
                   (let [sub (rx/subs! #(swap! out conj %) (ptk/watch (dv/play-to board-id target) state (rx/subject)))]
                     (doseq [now frames]
                       ((peek @raf) now))
                     (rx/dispose! sub)))
                 (mapv (fn [event]
                         (if (= ::dv/seek-timeline (ptk/type event))
                           (get-in (ptk/update event state) [:viewer-local :timeline :time])
                           (ptk/type event)))
                       @out)))]
    ;; frames 100 and 400 ms in, then as far again: there
    (t/is (= [1000 1300 1800 ::dv/pause-timeline] (play state 1800 [0 100 400 900])))
    (t/is (= [1700 1400 900 ::dv/pause-timeline]
             (play (assoc-in state [:viewer-local :timeline :time] 1800) 900 [0 100 400 900]))
          "backwards")
    (t/is (nil? (get-in (ptk/update (dv/pause-timeline)
                                    (assoc-in state [:viewer-local :timeline :target] 1800))
                        [:viewer-local :timeline :target]))
          "a pause leaves no marker to go on from")))

(t/deftest a-board-plays-from-the-start-of-its-animation
  ;; it plays once WASM drew it, in that frame, stamped with the time it
  ;; began: its whole length skipped the start of the animation
  (let [{:keys [state board-id]} (marker-board {:time 0})
        raf (atom [])
        out (atom [])]
    (with-redefs [ts/raf        (fn [f] (swap! raf conj f) (count @raf))
                  ts/cancel-af! (fn [_] nil)]
      (let [sub (rx/subs! #(swap! out conj %) (ptk/watch (dv/play-timeline board-id) state (rx/subject)))]
        (doseq [now [0 400 416 516]]
          ((peek @raf) now))
        (rx/dispose! sub)))
    (t/is (= [16 32 132] (mapv #(get-in (ptk/update % state) [:viewer-local :timeline :time]) @out))
          "a frame on (in whole ms), then as the time passes")))

(t/deftest a-jump-over-several-markers-plays-faster
  (let [{:keys [state board-id]} (marker-board {:time 0})
        tl (-> (get-in state [:viewer :pages]) vals first :timelines vals first)
        frames (fn [speed]
                 (let [raf (atom [])
                       out (atom [])]
                   (with-redefs [ts/raf        (fn [f] (swap! raf conj f) (count @raf))
                                 ts/cancel-af! (fn [_] nil)]
                     (let [sub (rx/subs! #(swap! out conj %)
                                         (ptk/watch (dv/play-to board-id 1800 speed) state (rx/subject)))]
                       (doseq [now [0 100 400 700 1000]]
                         ((peek @raf) now))
                       (rx/dispose! sub)))
                   (into [] (keep #(when (= ::dv/seek-timeline (ptk/type %))
                                     (get-in (ptk/update % state) [:viewer-local :timeline :time])))
                         @out)))]
    (t/is (= 1 (dv/marker-jump-speed tl 0 900)) "one stretch: its pace")
    (t/is (= (js/Math.sqrt 2) (dv/marker-jump-speed tl 0 1800)) "two: √2 as fast")
    (t/is (= (js/Math.sqrt 2) (dv/marker-jump-speed tl 1800 0)) "backwards too")
    (t/is (= (js/Math.sqrt 2) (dv/marker-jump-speed tl 450 1800)) "from between two")
    (t/is (= [200 800 1400 1800] (frames 2)) "twice as fast, there all the same")))

