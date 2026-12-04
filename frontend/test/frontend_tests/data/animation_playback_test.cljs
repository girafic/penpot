;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-playback-test
  (:require
   [app.common.data :as d]
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.components :as thc]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.types.animation :as cta]
   [app.common.types.animation-follow :as ctaf]
   [app.common.types.audio-clip :as ctau]
   [app.common.types.modifiers :as ctm]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.edition :as dwe]
   [app.main.data.workspace.modifiers :as dwm]
   [app.main.data.workspace.pages :as dwp]
   [app.main.data.workspace.shortcuts :as wsc]
   [app.main.data.workspace.viewport :as dwv]
   [app.main.data.workspace.zoom :as dwz]
   [app.main.ui.workspace.timeline.keys :as tlk]
   [app.render-wasm.modifiers :as wasm.modifiers]
   [app.util.audio :as audio]
   [app.util.storage :as storage]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [potok.v2.core :as ptk]))

(defn- steps
  "How far playback moves on in frames `dts` ms apart."
  [dts]
  (first (reduce (fn [[steps carry] dt]
                   (let [[step carry] (dwa/frame-step carry dt)]
                     [(conj steps step) carry]))
                 [[] 0]
                 dts)))

(t/deftest playback-keeps-to-the-time-that-passes
  (t/testing "a slow frame moves on by all the time it took"
    (t/is (= [16 210 16] (steps [16 210 16]))))
  (t/testing "the fractions of a ms carry over"
    (let [steps (steps (repeat 60 16.5))]
      (t/is (every? #{16 17} steps))
      (t/is (= 990 (reduce + steps)))))
  (t/testing "back in a hidden tab, it goes on where it was"
    (t/is (= [500] (steps [60000]))))
  (t/is (= [0] (steps [-5])) "a clock going back does not")
  (t/testing "keeping time with its sound, it catches up"
    (t/is (= [2000 0] (dwa/frame-step 0 2000 false)))
    (t/is (= [500 0] (dwa/frame-step 0 2000 true)))))

;; SOUND

(defn- sounding
  "A fake running `AudioContext` that writes down in `log` the sources it
  starts and stops, with a clip playing in it from `follow!`."
  [log]
  (let [ctx #js {:state "running"
                 :currentTime 10
                 :destination #js {}
                 :createBufferSource (fn []
                                       #js {:connect (fn [_]) :disconnect (fn [])
                                            :playbackRate #js {:value 1}
                                            :start (fn [& _] (swap! log conj :start))
                                            :stop (fn [] (swap! log conj :stop))})
                 :createGain (fn []
                               #js {:gain #js {:setValueAtTime (fn [_ _]) :linearRampToValueAtTime (fn [_ _])
                                               :cancelScheduledValues (fn [_])}
                                    :connect (fn [_]) :disconnect (fn [])})}
        id  (uuid/next)
        n   4800]
    (audio/use-context! ctx)
    (audio/remember! id #js {:duration 0.1 :length n :sampleRate 48000 :numberOfChannels 1
                             :getChannelData (fn [_] (js/Float32Array. n))})
    (audio/follow! (ctau/add-audio-clip (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                                        {:audio-id id :name "x" :source-duration 100 :duration 100})
                   0 1 true)))

(t/deftest pausing-and-leaving-the-page-stop-the-sound
  (doseq [[label event] [["pause" (dwa/pause)]
                         ["stop and clear-preview, through pause" (dwa/pause)]
                         ["page change" (dwp/finalize-page (uuid/next) (uuid/next))]]]
    (let [log (atom [])]
      (sounding log)
      (t/is (= [:start] @log) label)
      (ptk/effect event {} (rx/empty))
      (t/is (= [:start :stop] @log) label)))
  (audio/use-context! nil))

(t/deftest the-sound-stays-muted-once-muted
  (let [before (get @storage/user ::dwa/audio-muted)
        state  (ptk/update (dwa/toggle-audio-muted) {})]
    (ptk/effect (dwa/toggle-audio-muted) state (rx/empty))
    (t/is (true? (dwa/audio-muted? (:workspace-animation state))))
    (t/is (true? (dwa/audio-muted? {})) "the next time too")
    (swap! storage/user assoc ::dwa/audio-muted before)))

(t/deftest the-rows-stay-as-tall-as-made
  (let [before (get @storage/user ::dwa/row-height)
        event  (dwa/set-row-height 44)
        state  (ptk/update event {})]
    (ptk/effect event state (rx/empty))
    (t/is (= 44 (dwa/row-height (:workspace-animation state))))
    (t/is (= 44 (dwa/row-height {})) "the next time too")
    (swap! storage/user assoc ::dwa/row-height before)))

(defn- watched
  "The events `event` emits on `state` as `stream` goes, in an atom."
  [event state stream]
  (let [events (atom [])]
    (->> (ptk/watch event state stream)
         (rx/subs! #(swap! events conj %)))
    events))

(t/deftest the-timeline-maximizes-in-motion-mode
  (let [motion    {:workspace-layout #{:animation-timeline}}
        maximized (assoc-in motion [:workspace-animation :maximized?] true)
        types     #(mapv ptk/type @(watched (dwa/toggle-timeline-maximized) % (rx/empty)))]
    (t/is (= [::dwa/maximize-timeline] (types motion)))
    (t/is (= [::dwa/dock-timeline] (types maximized)) "and back")
    (t/is (= [::dwa/toggle-motion-mode ::dwa/maximize-timeline] (types {}))
          "out of motion mode, it enters it maximized")
    (t/is (= ::dwa/dock-timeline
             (ptk/type (first @(watched (dwa/close-timeline) maximized (rx/empty)))))
          "leaving motion mode docks it again")
    (t/is (not (dwa/timeline-maximized?
                (:workspace-animation (ptk/update (dwa/dock-timeline) maximized)))))))

(def ^:private canvas-view
  {:vbox {:x 0 :y 0 :width 1000 :height 800} :zoom 1 :zoom-inverse 1})

(def ^:private page-id (uuid/next))

(def ^:private kept-view
  "`canvas-view` as maximizing keeps it, with its page."
  (assoc canvas-view :page-id page-id))

(defn- with-board
  "`state` on a page `page-id` holding a board `board-id`."
  [state board-id]
  (let [file-id (uuid/next)
        board   (cts/setup-shape {:id board-id :type :frame :x 0 :y 0 :width 100 :height 100})]
    (assoc state
           :current-file-id file-id
           :current-page-id page-id
           :files {file-id {:id file-id
                            :data {:pages-index {page-id {:id page-id
                                                          :objects {board-id board}}}}}})))

(t/deftest alt-shift-m-maximizes-the-timeline-too
  ;; For where the system takes Ctrl + Space, as macOS does to switch
  ;; input sources: a key without Space, which pans and moves an area
  ;; selection whatever is held with it. Ctrl + Space plays nothing.
  (let [{:keys [command tooltip]} (get wsc/shortcuts :toggle-timeline-maximized)]
    (t/is (= ["ctrl+space" "alt+shift+m"] command))
    (t/is (not-any? #(re-find #"shift\+space" %) command) "nothing a pan with Shift held sends")
    (t/is (and (re-find #"Space" tooltip) (re-find #"M" tooltip)) "both told")
    (thd/with-dom
      (fn [{:keys [document]}]
        (let [key (fn [mods]
                    (doto (clj->js (merge {:key " " :code "Space"} mods))
                      (unchecked-set "target" (.createElement document "div"))))]
          (t/is (tlk/plain-space? (key {})) "Space plays")
          (t/is (not (tlk/plain-space? (key {:ctrlKey true})))))))))

(t/deftest the-timeline-maximizes-with-a-board-to-show
  ;; Without one, it stays docked, so a board can be picked on the
  ;; canvas, and the canvas is no window.
  (let [board-id (uuid/next)
        motion   {:workspace-layout #{:animation-timeline}
                  :workspace-animation {:board-id board-id}}
        maximize (first @(watched (dwa/toggle-timeline-maximized) (with-board motion board-id) (rx/empty)))
        with     (ptk/update maximize (with-board motion board-id))
        without  (ptk/update maximize (with-board motion (uuid/next)))]
    (t/is (dwa/canvas-in-window? with))
    (t/is (not (dwa/timeline-maximized? (:workspace-animation without))))
    (t/is (not (dwa/canvas-in-window? without)))
    (t/is (not (dwa/canvas-in-window? (update with :workspace-layout disj :animation-timeline)))
          "nor out of motion mode")
    (t/is (not (dwa/canvas-in-window? (assoc-in with [:workspace-animation :board-id] (uuid/next))))
          "nor once its board is gone")))

(t/deftest the-maximized-timeline-fits-the-board-in-the-canvas
  ;; The canvas goes into a small window over it: once the window has its
  ;; size, the board the timeline shows fits in it.
  (t/async done
    (let [board-id (uuid/next)
          state  (with-board {:workspace-layout #{:animation-timeline}
                              :workspace-local canvas-view
                              :workspace-animation {:board-id board-id}}
                   board-id)
          event  (first @(watched (dwa/toggle-timeline-maximized) state (rx/empty)))
          state' (ptk/update event state)
          stream (rx/subject)
          types  (atom [])]
      (t/is (dwa/timeline-maximized? (:workspace-animation state')))
      (t/is (= kept-view (get-in state' [:workspace-animation :restore-view])) "where the canvas was")
      (->> (ptk/watch event state' stream)
           (rx/subs! #(swap! types conj (ptk/type %))
                     (fn [cause] (t/is false (str cause)) (done))
                     (fn []
                       (t/is (= [::dwz/fit-to-shapes] @types))
                       (done))))
      (rx/push! stream (dwv/update-viewport-size :both {:width 400 :height 252})))))

(t/deftest the-docked-timeline-puts-the-canvas-back
  (t/async done
    (let [state  {:workspace-layout #{:animation-timeline}
                  :current-page-id page-id
                  :workspace-local (assoc-in canvas-view [:vbox :x] 640)
                  :workspace-animation {:maximized? true :restore-view kept-view}}
          state' (ptk/update (dwa/dock-timeline) state)
          stream (rx/subject)
          events (atom [])]
      (->> (ptk/watch (dwa/dock-timeline) state' stream)
           (rx/subs! #(swap! events conj %)
                     (fn [cause] (t/is false (str cause)) (done))
                     (fn []
                       (let [restored (ptk/update (first @events) state')]
                         (t/is (= canvas-view (:workspace-local restored)) "where it was")
                         (t/is (nil? (get-in restored [:workspace-animation :restore-view])))
                         (let [again (ptk/update (first @events) state)]
                           (t/is (= (:workspace-local state) (:workspace-local again))
                                 "not while it is maximized again")
                           (t/is (= kept-view (get-in again [:workspace-animation :restore-view]))
                                 "kept for the next time it docks")))
                       (done))))
      (rx/push! stream (dwv/update-viewport-size :both {:width 1000 :height 800})))))

(t/deftest the-docked-timeline-fits-the-canvas-back-in-less-room
  ;; Maximized out of motion mode, the canvas was kept before the dock
  ;; took its room: back, it shows as much as it now can, at the zoom it
  ;; had, around the same centre.
  (let [state    {:workspace-layout #{:animation-timeline}
                  :current-page-id page-id
                  :workspace-local {:vport {:width 1000 :height 600}}
                  :workspace-animation {:restore-view (assoc kept-view :zoom 2 :zoom-inverse 0.5)}}
        restored (:workspace-local (ptk/update (#'dwa/restore-view) state))]
    (t/is (= {:x 250 :y 250 :width 500 :height 300} (:vbox restored)))
    (t/is (= 2 (:zoom restored)))
    (t/is (= {:width 1000 :height 600} (:vport restored)))
    (t/is (not (contains? restored :page-id)))))

(t/deftest another-file-opens-with-the-timeline-docked
  (let [state  {:workspace-animation {:maximized? true :restore-view kept-view :board-id page-id}}
        state' (ptk/update (dw/finalize-workspace (uuid/next) (uuid/next)) state)]
    (t/is (not (dwa/timeline-maximized? (:workspace-animation state'))))
    (t/is (nil? (get-in state' [:workspace-animation :restore-view])) "nor the view of this one kept")))

(t/deftest the-canvas-goes-back-only-on-its-page
  ;; Another page shows since it was maximized: its view stays.
  (let [local {:vbox {:x 640 :y 0 :width 1000 :height 800} :vport {:width 1000 :height 800} :zoom 1}
        state {:workspace-layout #{:animation-timeline}
               :current-page-id (uuid/next)
               :workspace-local local
               :workspace-animation {:restore-view kept-view}}
        state' (ptk/update (#'dwa/restore-view) state)]
    (t/is (= local (:workspace-local state')))
    (t/is (nil? (get-in state' [:workspace-animation :restore-view])) "nor is the view kept")))

(t/deftest the-canvas-window-stays-where-it-was-left
  (let [before (get @storage/user ::dwa/canvas-window)
        frame  {:x 100 :y 200 :w 300 :h 200}
        state  {:workspace-animation {:board-id (uuid/next)}}
        event  (dwa/set-canvas-window frame :now)
        state' (ptk/update event state)
        types  #(mapv ptk/type @(watched (dwa/set-canvas-window frame %) state (rx/empty)))]
    (ptk/effect event state' (rx/empty))
    (t/is (= frame (dwa/canvas-window (:workspace-animation state'))))
    (t/is (= frame (dwa/canvas-window {})) "the next time too")
    (t/is (= [::dwz/fit-to-shapes] (types :now)) "resized, the board fits in it again")
    (t/is (= [] (types nil)) "moved, it stays as it is")
    (t/is (nil? (dwa/canvas-window {:canvas-window nil})) "put back where it starts")
    (swap! storage/user assoc ::dwa/canvas-window before)))

(t/deftest the-canvas-window-hides-and-shows-again
  (let [before (get @storage/user ::dwa/canvas-window-hidden)
        _      (swap! storage/user dissoc ::dwa/canvas-window-hidden)
        event  (dwa/toggle-canvas-window)
        state  (ptk/update event {})]
    (t/is (not (dwa/canvas-window-hidden? {})) "shown at first")
    (ptk/effect event state (rx/empty))
    (t/is (dwa/canvas-window-hidden? (:workspace-animation state)))
    (t/is (dwa/canvas-window-hidden? {}) "the next time too")
    (let [state' (ptk/update (dwa/toggle-canvas-window) state)]
      (t/is (not (dwa/canvas-window-hidden? (:workspace-animation state'))) "and back"))
    (swap! storage/user assoc ::dwa/canvas-window-hidden before)))

(t/deftest a-board-with-only-clips-plays
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 100 :height 100})
        id    (:id board)
        page  {:objects {uuid/zero {:id uuid/zero :type :frame :shapes [id]}
                         id (assoc board :parent-id uuid/zero :frame-id uuid/zero)}
               :timelines {id (ctau/add-audio-clip (cta/make-timeline {:board-id id})
                                                   {:audio-id (uuid/next) :name "x"
                                                    :source-duration 1000 :duration 1000})}}]
    (t/is (= #{id} (dwa/animated-board-ids page {})) "its title shows the play button")
    (t/is (= #{} (dwa/animated-board-ids (assoc-in page [:timelines id :audio-clips] {}) {})))))

(t/deftest the-dock-rests-while-playing
  (let [anim {:playing? true :playhead 1234 :play-start 500 :direction -1
              :preview {:time 1234} :selected-kfs #{:a}}]
    (t/is (= {:playing? true :playhead 500 :play-start 500 :selected-kfs #{:a}}
             (dwa/dock-state anim))
          "at the playhead it started from")
    (t/is (= (dwa/dock-state anim)
             (dwa/dock-state (assoc anim :playhead 2000 :preview {:time 2000})))
          "the same as it plays on")
    (t/is (= {:playing? false :playhead 1234}
             (dwa/dock-state (-> anim
                                 (assoc :playing? false)
                                 (dissoc :play-start :selected-kfs))))
          "and where it is once it stops")))

(t/deftest the-panels-show-where-playback-started
  (let [state {:workspace-animation {:playing? true :playhead 1234 :play-start 500}}]
    (t/is (= 500 (dwa/shown-playhead state)))
    (t/is (= 1234 (dwa/shown-playhead (assoc-in state [:workspace-animation :playing?] false))))
    (t/is (= 0 (dwa/shown-playhead {})))))

(t/deftest only-the-board-that-plays-shows-its-animation
  (let [file-id (uuid/next)
        page-id (uuid/next)
        a       (uuid/next)
        b       (uuid/next)
        state   {:current-file-id file-id
                 :current-page-id page-id
                 :workspace-layout #{:animation-timeline}
                 :workspace-animation {:preview {:board-id a :time 500}}
                 :files {file-id {:data {:pages-index {page-id {:timelines {a {:board-id a}
                                                                            b {:board-id b}}}}}}}}]
    (t/is (= {:timelines {a {:board-id a}} :board-id a :time 500}
             (dsh/lookup-animation-preview state))
          "the other boards stay as they are")
    (t/is (nil? (dsh/lookup-animation-preview (update state :workspace-layout disj :animation-timeline)))
          "none outside motion mode")))

(t/deftest each-board-keeps-its-playhead
  (let [a      (uuid/next)
        b      (uuid/next)
        switch (fn [state board-id] (ptk/update (dwa/set-active-board board-id) state))
        at     #(get-in % [:workspace-animation :playhead])
        start  {:workspace-animation {:board-id a :playhead 700}}
        on-b   (switch start b)]
    (t/is (= 0 (at on-b)) "a board shows from the start the first time")
    (let [back (-> on-b
                   (assoc-in [:workspace-animation :playhead] 250)
                   (switch a))]
      (t/is (= 700 (at back)) "back where it was left")
      (t/is (= 250 (at (switch back b))) "and so is the other one"))
    (t/is (= 700 (at (switch start a))) "the same board stays where it is")))

(t/deftest another-board-stops-what-plays
  (let [a      (uuid/next)
        b      (uuid/next)
        state  {:workspace-animation {:board-id a :playhead 700 :playing? true
                                      :preview {:board-id a :time 700}}}
        types  (fn [event state]
                 (let [types (atom [])]
                   (->> (ptk/watch event state (rx/empty))
                        (rx/subs! #(swap! types conj (ptk/type %))))
                   @types))]
    (t/is (= [::dwa/pause] (types (dwa/set-active-board b) state)))
    (t/is (= [] (types (dwa/set-active-board a) state)) "not the board that plays")))

(t/deftest out-of-motion-mode-the-boards-show-as-they-are
  ;; an edit of a timeline there (the plugin API, an export) poses
  ;; nothing, which no dock would settle in full quality, but a board
  ;; that plays from its title does
  (let [file-id (uuid/next)
        page-id (uuid/next)
        board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 300 :height 200})
        bid     (:id board)
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe bid {:time 0 :property :opacity :value 0})
                    (cta/add-keyframe bid {:time 1000 :property :opacity :value 1}))
        state   {:current-file-id file-id
                 :current-page-id page-id
                 :workspace-animation {:board-id bid :playhead 500 :preview {:board-id bid :time 500}}
                 :files {file-id {:data {:pages-index {page-id {:id page-id
                                                                :objects {bid board}
                                                                :timelines {bid tl}}}}}}}
        types   (fn [state]
                  (let [types (atom [])]
                    (->> (ptk/watch (dwa/apply-preview) state (rx/empty))
                         (rx/subs! #(swap! types conj (ptk/type %))))
                    @types))
        posed?  #(some? (get-in (ptk/update (dwa/apply-preview) %) [:workspace-animation :preview]))
        motion  (assoc state :workspace-layout #{:animation-timeline})
        playing (assoc-in state [:workspace-animation :playing?] true)]
    (t/is (= [::dwm/clear-local-transform] (types state)) "out of motion mode")
    (t/is (not (posed? state)))
    (t/is (not= [::dwm/clear-local-transform] (types motion)) "in motion mode")
    (t/is (posed? motion))
    (t/is (not= [::dwm/clear-local-transform] (types playing)) "while a board plays from its title")
    (t/is (posed? playing))))

(t/deftest clearing-the-preview-sets-back-what-it-changed
  ;; a board that played out of motion mode shows as it is again: the
  ;; opacity it faded to set back, though the update drops what the
  ;; effect reads
  (let [id    (uuid/next)
        props [[id {:type :change-property :property :opacity :value 0.8}]]
        seen  (atom nil)
        event (dwm/clear-local-transform)
        state {:features #{"render-wasm/v1"} :wasm-props props}]
    (with-redefs [dwm/set-wasm-props! (fn [_ prev next] (reset! seen [prev next]))]
      (ptk/effect event (ptk/update event state) nil))
    (t/is (= [props []] @seen))))

;; TEXT SPLITS

(defn- split-texts
  "A board with two texts, each fading in word by word in its first
  500 ms."
  []
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 300 :height 200})
        content (fn [text]
                  {:type "root"
                   :children [{:type "paragraph-set"
                               :children [{:type "paragraph" :children [{:text text}]}]}]})
        text-a  (assoc (cts/setup-shape {:type :text :x 10 :y 10 :width 200 :height 20})
                       :content (content "Hi you"))
        text-b  (assoc (cts/setup-shape {:type :text :x 10 :y 50 :width 200 :height 20})
                       :content (content "and you"))
        bid     (:id board)
        [a b]   (map :id [text-a text-b])]
    {:a a
     :b b
     :objects  {bid (assoc board :shapes [a b])
                a   (assoc text-a :parent-id bid :frame-id bid)
                b   (assoc text-b :parent-id bid :frame-id bid)}
     :timeline (reduce #(cta/add-animation %1 %2 {:type :fade :split :word :start 0 :duration 500})
                       (cta/make-timeline {:board-id bid :duration 1000})
                       [a b])}))

(defn- units-of
  "The `:text-units` `modif-tree` gives the shape `id`, `::none` without."
  [modif-tree id]
  (get (cta/appearance-changes (get-in modif-tree [id :modifiers])) :text-units ::none))

(t/deftest the-text-in-edition-shows-at-rest
  (let [{:keys [a b objects timeline]} (split-texts)
        tree (ctaf/timeline->modif-tree timeline objects 100)]
    (t/is (seq (units-of tree a)))
    (let [shown (dwa/texts-at-rest tree {:workspace-local {:edition a}})]
      (t/is (= [] (units-of shown a)))
      (t/is (= (units-of tree b) (units-of shown b)) "the other texts play on"))
    (t/is (= tree (dwa/texts-at-rest tree {})) "out of edition, as it plays")))

(t/deftest a-text-no-more-posed-is-set-at-rest
  (let [{:keys [a b objects timeline]} (split-texts)
        posed   (ctaf/timeline->modif-tree timeline objects 100)
        ;; what the canvas was given for that frame
        props   (vec (wasm.modifiers/extract-property-changes posed))
        ;; the split animations of `a` removed
        without (ctaf/timeline->modif-tree (update-in timeline [:tracks a] dissoc :animations) objects 100)
        shown   (dwa/texts-at-rest without {:wasm-props props})]
    (t/is (= ::none (units-of without a)))
    (t/is (= [] (units-of shown a)) "its pose clears")
    (t/is (= (units-of without b) (units-of shown b)))
    (t/is (= without (dwa/texts-at-rest without {:wasm-props (vec (wasm.modifiers/extract-property-changes shown))}))
          "once at rest, nothing more to clear")))

(t/deftest the-pose-of-a-text-clears-once-its-split-ends
  (let [{:keys [a objects timeline]} (split-texts)
        frame   #(vec (wasm.modifiers/extract-property-changes (ctaf/timeline->modif-tree timeline objects %)))
        [changed changes] (wasm.modifiers/property-changes objects (frame 100) (frame 600))]
    (t/is (contains? (get changes a) :text-units))
    (t/is (= [] (get-in changed [a :text-units])) "the text is restored")))

(t/deftest entering-and-leaving-edition-shows-the-animation-again
  (let [stream (rx/subject)
        types  (atom [])
        sub    (->> (ptk/watch (dwa/start-canvas-keyframes) {} stream)
                    (rx/subs! #(swap! types conj (ptk/type %))))]
    (rx/push! stream (dwe/start-edition-mode (uuid/next)))
    (rx/push! stream (dwe/clear-edition-mode))
    (rx/push! stream (dwa/stop-canvas-keyframes))
    (rx/dispose! sub)
    (t/is (= [::dwa/restore-preview ::dwa/restore-preview] @types))))

(t/deftest an-edit-of-the-text-in-edition-shows-it-at-rest
  ;; as typing grows the text: an edit over the animation (see
  ;; `cltl/edit-preview`)
  (let [{:keys [a b objects timeline]} (split-texts)
        file-id (uuid/next)
        page-id (uuid/next)
        bid     (:board-id timeline)
        state   {:current-file-id file-id
                 :current-page-id page-id
                 :workspace-layout #{:animation-timeline}
                 :workspace-animation {:preview {:board-id bid :time 100}}
                 :workspace-local {:edition a}
                 :files {file-id {:data {:pages-index {page-id {:id page-id
                                                                :objects objects
                                                                :timelines {bid timeline}}}}}}}
        edit    {a {:modifiers (ctm/move (ctm/empty) (gpt/point 5 0))}}
        units   (fn [state id]
                  (some (fn [[shape-id {:keys [property value]}]]
                          (when (and (= id shape-id) (= :text-units property)) value))
                        (:wasm-props (ptk/update (dwm/set-wasm-modifiers edit) state))))]
    (t/is (= [] (units state a)))
    (t/is (seq (units state b)) "the other texts play on")
    (t/is (seq (units (update state :workspace-local dissoc :edition) a)) "out of edition, posed")))

(t/deftest the-animation-preview-is-not-rounded-to-the-pixel-grid
  ;; a small layer that scales would jump from pixel to pixel and off its
  ;; center (see `dwm/snap-pixel-preview?`)
  (let [state {:workspace-layout #{:snap-pixel-grid}}]
    (t/is (true? (dwm/snap-pixel-preview? state false false)) "an edit snaps")
    (t/is (false? (dwm/snap-pixel-preview? state false true)) "the animation does not")
    (t/is (false? (dwm/snap-pixel-preview? state true false)))
    (t/is (false? (dwm/snap-pixel-preview? {:workspace-layout #{}} false false)))))

(t/deftest times-show-in-frames-too
  (t/is (= 30 (dwa/frame-rate nil)) "as the export panel offers it")
  (t/is (= 24 (dwa/frame-rate (assoc (cta/make-timeline {:board-id (uuid/next)}) :export {:fps 24}))))
  (t/is (= 37.5 (dwa/time->frames 1250 30)))
  (t/is (= 1250 (dwa/frames->time 37.5 30)))
  (t/is (= 1233 (dwa/frame-time 1240 30)) "on the nearest whole frame")
  (t/is (= "37.5 f" (dwa/format-time 1250 :frames 30)))
  (t/is (= "1.25 s" (dwa/format-time 1250 :s 30)))
  (t/is (= "1250 ms" (dwa/format-time 1250 :ms)))
  (let [next-unit #(dwa/time-unit (:workspace-animation (ptk/update (dwa/toggle-time-unit)
                                                                    {:workspace-animation {:time-unit %}})))]
    (t/is (= [:s :frames :ms] (mapv next-unit [:ms :s :frames])) "the unit button goes round")))

(t/deftest the-motion-path-follows-a-drag
  ;; Dragged at the playhead, the layer gets a keyframe there once
  ;; dropped (see `cta/record-edit`): its path shows it meanwhile.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 300 :height 200})
        bid   (:id board)
        rect  (cts/setup-shape {:type :rect :x 10 :y 10 :width 20 :height 20 :parent-id bid :frame-id bid})
        rid   (:id rect)
        objs  {bid (assoc board :shapes [rid]) rid rect}
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe rid {:time 0 :property :x :value 10})
                  (cta/add-keyframe rid {:time 0 :property :y :value 10})
                  (cta/add-keyframe rid {:time 1000 :property :x :value 110})
                  (cta/add-keyframe rid {:time 1000 :property :y :value 10}))
        edit  {rid {:modifiers (ctm/move-modifiers (gpt/point 100 0))}}
        plain (dwa/motion-path tl objs rid)
        moved (dwa/edited-motion-path tl objs rid 1000 edit)]
    (t/is (= (first (:points plain)) (first (:points moved))) "it starts where it did")
    (t/is (= [100 0] (mapv - (last (:points moved)) (last (:points plain)))) "and ends where the layer is dragged")))

;; KEYS OF THE TIMELINE

(defn- keys-state
  "A board with two layers, `a` with keyframes at 200 and 900 ms and `b`
  at 500 ms, at 30 frames per second (or `fps`), its playhead at
  `playhead` and `selected` selected on the canvas; its timeline changed
  by `change` when given."
  [{:keys [board a b]} playhead selected & {:keys [fps change] :or {fps 30 change identity}}]
  (let [file-id  (uuid/next)
        page-id  (uuid/next)
        objects  {uuid/zero {:id uuid/zero :type :frame :parent-id uuid/zero :frame-id uuid/zero
                             :shapes [board]}
                  board     {:id board :type :frame :parent-id uuid/zero :frame-id uuid/zero
                             :shapes [a b]}
                  a         {:id a :type :rect :parent-id board :frame-id board}
                  b         {:id b :type :rect :parent-id board :frame-id board}}
        timeline (-> (cta/make-timeline {:board-id board :duration 2000})
                     (assoc :export {:fps fps})
                     (cta/add-keyframe a {:time 200 :property :x :value 0})
                     (cta/add-keyframe a {:time 900 :property :x :value 10})
                     (cta/add-keyframe b {:time 500 :property :opacity :value 1})
                     (change))]
    {:current-file-id file-id
     :current-page-id page-id
     :workspace-layout #{:animation-timeline}
     :workspace-local {:selected (into (d/ordered-set) selected)}
     :workspace-animation {:board-id board :playhead playhead}
     :files {file-id {:data {:pages-index {page-id {:objects objects
                                                    :timelines {board timeline}}}}}}}))

(defn- state-after
  "`state` once the first event `event` emits applies, nil when it emits
  none."
  [event state]
  (let [out (atom nil)]
    (->> (ptk/watch event state (rx/empty))
         (rx/subs! #(reset! out %)))
    (some-> @out (ptk/update state))))

(defn- playhead-after
  "Where `event` puts the playhead of `state`, nil when it leaves it."
  [event state]
  (some-> (state-after event state) (get-in [:workspace-animation :playhead])))

(defn- copies-state
  "Board B with only a copy of an animated component in it, whose main
  plays 1500 ms: no timeline of its own, the dock keeps the time of the
  copy. Its playhead at `playhead`."
  [playhead]
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-simple-component :anim :main :main-rect
                                           :root-params {:x 0 :y 0 :width 200 :height 200}
                                           :child-params {:x 10 :y 20 :width 50 :height 50})
                 (tho/add-frame :board-b :x 1000 :y 100 :width 400 :height 300)
                 (thc/instantiate-component :anim :copy :parent-label :board-b))
        tl   (-> (cta/make-timeline {:board-id (thi/id :main) :duration 1500})
                 (cta/add-keyframe (thi/id :main-rect) {:time 0 :property :x :value 10})
                 (cta/add-keyframe (thi/id :main-rect) {:time 1500 :property :x :value 60}))
        file (thf/apply-changes file (-> (pcb/empty-changes nil)
                                         (pcb/with-page (thf/current-page file))
                                         (pcb/set-timeline (thi/id :main) tl)))]
    {:current-file-id (:id file)
     :current-page-id (:id (thf/current-page file))
     :files {(:id file) file}
     :workspace-layout #{:animation-timeline}
     :workspace-local {:selected (d/ordered-set)}
     :workspace-animation {:board-id (thi/id :board-b) :playhead playhead}}))

(t/deftest the-arrows-step-a-frame
  (let [ids {:board (uuid/next) :a (uuid/next) :b (uuid/next)}
        at  #(playhead-after (dwa/step-frames %2) (keys-state ids %1 []))]
    (t/is (= 33 (at 0 1)) "a frame at 30 fps")
    (t/is (= 333 (at 0 10)) "ten with Shift")
    (t/is (= 1033 (at 1000 1)))
    (t/is (= 1000 (at 1033 -1)) "back to the frame before, though no whole ms")
    (t/is (= 1033 (at 1020 1)) "between two frames: on to the next one")
    (t/is (= 1000 (at 1020 -1)) "and back to the one before")
    (t/is (= 0 (at 10 -1)) "never before the start")
    (t/is (= 2000 (at 1990 10)) "nor past the end")
    (t/is (= 2000 (at 2000 1)) "at the end it stays")))

(t/deftest the-arrows-step-whole-frames-at-any-frame-rate
  (let [ids {:board (uuid/next) :a (uuid/next) :b (uuid/next)}
        at  #(playhead-after (dwa/step-frames %3) (keys-state ids %2 [] :fps %1))]
    (t/testing "24 fps: frames of 41.7 ms"
      (t/is (= 42 (at 24 0 1)))
      (t/is (= 83 (at 24 42 1)) "on from a frame rounded to the ms")
      (t/is (= 42 (at 24 83 -1)) "and back")
      (t/is (= 417 (at 24 0 10))))
    (t/testing "60 fps"
      (t/is (= 17 (at 60 0 1)))
      (t/is (= 33 (at 60 17 1)))
      (t/is (= 17 (at 60 33 -1))))))

(t/deftest the-playhead-keys-keep-the-time-of-the-copies
  ;; a board animated by its component copies alone: the clock the dock
  ;; shows is theirs, 1500 ms
  (t/is (= 1500 (playhead-after (dwa/go-to-end) (copies-state 0))))
  (t/is (= 33 (playhead-after (dwa/step-frames 1) (copies-state 0))) "a frame at 30 fps")
  (t/is (= 1467 (playhead-after (dwa/step-frames -1) (copies-state 1500))))
  (t/is (= 1500 (playhead-after (dwa/step-frames 10) (copies-state 1490))) "not past their end")
  (t/is (= 0 (playhead-after (dwa/go-to-start) (copies-state 900)))))

(t/deftest up-and-down-jump-to-the-keyframes
  (let [{:keys [a b] :as ids} {:board (uuid/next) :a (uuid/next) :b (uuid/next)}
        at #(playhead-after (dwa/jump-to-keyframe %3) (keys-state ids %1 %2))]
    (t/is (= 200 (at 0 [] 1)) "of all the layers, with none selected")
    (t/is (= 500 (at 200 [] 1)))
    (t/is (= 200 (at 500 [] -1)))
    (t/is (nil? (at 900 [] 1)) "none after the last")
    (t/is (nil? (at 200 [] -1)) "nor before the first")
    (t/is (= 900 (at 200 [a] 1)) "of the selected layer")
    (t/is (= 500 (at 0 [b] 1)))
    (t/is (= 500 (at 200 [(:board ids)] 1)) "the board has none: all of them")
    (t/testing "a keyframe before the start is no target"
      (let [before #(cta/add-keyframe % a {:time -100 :property :x :value -5})
            at     #(playhead-after (dwa/jump-to-keyframe %2) (keys-state ids %1 [] :change before))]
        (t/is (nil? (at 200 -1)))
        (t/is (nil? (at 0 -1)))
        (t/is (= 200 (at 0 1)) "on to the next one")))))

(t/deftest home-and-end-go-to-the-start-and-the-end
  (let [ids   {:board (uuid/next) :a (uuid/next) :b (uuid/next)}
        state (keys-state ids 700 [])]
    (t/is (= 0 (playhead-after (dwa/go-to-start) state)))
    (t/is (= 2000 (playhead-after (dwa/go-to-end) state)))
    (t/is (nil? (playhead-after (dwa/go-to-end) (assoc-in state [:workspace-animation :board-id] (uuid/next))))
          "nothing without a board")
    (t/testing "playing, Home and End only move the playhead: it plays on"
      (let [playing (assoc-in state [:workspace-animation :playing?] true)]
        (t/is (= [0 true] (-> (state-after (dwa/go-to-start) playing)
                              (get :workspace-animation)
                              ((juxt :playhead :playing?)))))
        (t/is (= [2000 true] (-> (state-after (dwa/go-to-end) playing)
                                 (get :workspace-animation)
                                 ((juxt :playhead :playing?)))))))))
