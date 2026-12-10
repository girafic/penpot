;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-keying-test
  "How an edit in motion mode keys the properties it changes that are
  animated already (see `dwa/keying`): always, as After Effects, or, as
  Blender, only the keyframes at the playhead while not recording, the
  other changes pending there until the playhead moves or a diamond keys
  them (see `dwa/pending`)."
  (:require
   [app.common.files.changes :as cpc]
   [app.common.files.changes-builder :as pcb]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.changes :as dch]
   [app.main.data.workspace.animation :as dwa]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before thi/reset-idmap!})

(defn- turning-file
  "Board A with the rectangles :a and :b; :a turns linearly from 0 at 0
  to 90 at 1000, `f` adds to the timeline."
  ([] (turning-file identity))
  ([f]
   (let [file (-> (thf/sample-file :file1)
                  (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                        :x 10 :y 10 :width 50 :height 50)
                  (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                        :x 100 :y 10 :width 50 :height 50))
         tl   (-> (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})
                  (cta/add-keyframe (thi/id :a) {:time 0 :property :rotation :value 0 :easing :linear})
                  (cta/add-keyframe (thi/id :a) {:time 1000 :property :rotation :value 90 :easing :linear})
                  (f))]
     (thf/apply-changes file (-> (pcb/empty-changes nil)
                                 (pcb/with-page (thf/current-page file))
                                 (pcb/set-timeline (thi/id :board-a) tl))))))

(defn- workspace-state
  "Motion mode on board A at `playhead`, keying `keying`, recording or not
  (`rec?`)."
  [file playhead keying rec?]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected #{(thi/id :a)}}
   :workspace-animation {:board-id (thi/id :board-a)
                         :playhead playhead
                         :keying keying
                         :auto-keyframe? rec?}})

(defn- ^:async emitted
  [event state]
  (let [events (atom [])]
    (await (async/observe (ptk/watch event state (rx/empty)) :on-next #(swap! events conj %)))
    @events))

(defn- commits
  [events]
  (filter #(= ::dch/commit-changes (ptk/type %)) events))

(defn- ^:async timeline-after
  "The timeline of board A once the commits of `events` are applied to
  `file`."
  [events state file]
  (let [done    (await (js/Promise.all (into-array (map #(emitted % state) (commits events)))))
        changes (into [] (comp (mapcat identity) (map deref)) done)
        data    (reduce #(cpc/process-changes %1 (:redo-changes %2) false) (:data file) changes)]
    (get-in data [:pages-index (:id (thf/current-page file)) :timelines (thi/id :board-a)])))

(defn- updated
  "`state` once the update of each of `events` has run."
  [state events]
  (reduce (fn [state event]
            (if (satisfies? ptk/UpdateEvent event)
              (ptk/update event state)
              state))
          state
          events))

(defn- turned
  "A commit turning :a from `from` to `to` degrees, as an edit on the
  canvas makes it."
  [from to]
  {:redo-changes [{:type :mod-obj :id (thi/id :a) :operations [{:type :set :attr :rotation :val to}]}]
   :undo-changes [{:type :mod-obj :id (thi/id :a) :operations [{:type :set :attr :rotation :val from}]}]
   :undo-group (random-uuid)})

(defn- rotation-at
  [timeline time]
  (:value (dwa/keyframe-at timeline (thi/id :a) :rotation time)))

;; THE MODE

(t/deftest the-mode-is-after-effects-unless-chosen
  (t/is (= :rec-only (dwa/keying {:workspace-animation {:keying :rec-only}})))
  (t/is (= :always (dwa/keying {:workspace-animation {:keying :always}})))
  (t/is (= :always (dwa/keying {:workspace-animation {:keying :whatever}})) "an unknown one counts as none"))

(t/deftest only-blender-while-not-recording-leaves-changes-pending
  (t/is (true? (dwa/keys-pending? {:workspace-animation {:keying :rec-only}})))
  (t/is (false? (dwa/keys-pending? {:workspace-animation {:keying :rec-only :auto-keyframe? true}})))
  (t/is (false? (dwa/keys-pending? {:workspace-animation {:keying :always}}))))

;; AN EDIT ON THE CANVAS

(t/deftest ^:async after-effects-keys-an-edit-between-keyframes
  (let [file   (turning-file)
        state  (workspace-state file 500 :always false)
        events (await (emitted (#'dwa/record-canvas-edit (turned 0 10)) state))
        tl     (await (timeline-after events state file))]
    (t/is (= 1 (count (commits events))))
    (t/is (= 55 (rotation-at tl 500)) "the 45 shown there, turned 10 more")
    (t/is (nil? (dwa/pending (updated state events))) "nothing pending")))

(t/deftest ^:async blender-leaves-an-edit-between-keyframes-pending
  (let [file   (turning-file)
        state  (workspace-state file 500 :rec-only false)
        events (await (emitted (#'dwa/record-canvas-edit (turned 0 10)) state))
        state' (updated state events)]
    (t/is (empty? (commits events)) "no keyframe saved")
    (t/is (= {:board-id (thi/id :board-a) :time 500 :slots {[(thi/id :a) :rotation nil] 55}}
             (dwa/pending state'))
          "the change waits at the playhead")
    (t/testing "the layers show it there"
      (t/is (= 55 (rotation-at (dwa/posed-timeline state') 500)))
      (t/is (nil? (rotation-at (dwa/current-timeline state') 500)) "the saved timeline has none"))
    (t/testing "a second edit builds on it"
      (let [events (await (emitted (#'dwa/record-canvas-edit (turned 10 20)) state'))]
        (t/is (= 65 (get-in (dwa/pending (updated state' events)) [:slots [(thi/id :a) :rotation nil]])))))))

(t/deftest ^:async blender-changes-a-keyframe-at-the-playhead
  (let [file   (turning-file #(cta/add-keyframe % (thi/id :a) {:time 500 :property :rotation :value 40}))
        state  (workspace-state file 500 :rec-only false)
        events (await (emitted (#'dwa/record-canvas-edit (turned 0 10)) state))
        tl     (await (timeline-after events state file))]
    (t/is (= 1 (count (commits events))))
    (t/is (= 50 (rotation-at tl 500)) "the keyframe there takes the change")
    (t/is (nil? (dwa/pending (updated state events))))))

(t/deftest ^:async blender-recording-keys-as-after-effects
  (let [file   (turning-file)
        state  (workspace-state file 500 :rec-only true)
        events (await (emitted (#'dwa/record-canvas-edit (turned 0 10)) state))
        tl     (await (timeline-after events state file))]
    (t/is (= 55 (rotation-at tl 500)))
    (t/is (nil? (dwa/pending (updated state events))))))

;; A VALUE TYPED

(t/deftest ^:async blender-leaves-a-value-typed-between-keyframes-pending
  (let [file   (turning-file)
        state  (workspace-state file 500 :rec-only false)
        events (await (emitted (dwa/set-values-at-playhead [(thi/id :a)] :rotation 30) state))]
    (t/is (empty? (commits events)))
    (t/is (= 30 (get-in (dwa/pending (updated state events)) [:slots [(thi/id :a) :rotation nil]]))))
  (t/testing "on a keyframe it changes it"
    (let [file   (turning-file #(cta/add-keyframe % (thi/id :a) {:time 500 :property :rotation :value 40}))
          state  (workspace-state file 500 :rec-only false)
          events (await (emitted (dwa/set-values-at-playhead [(thi/id :a)] :rotation 30) state))
          tl     (await (timeline-after events state file))]
      (t/is (= 30 (rotation-at tl 500)))
      (t/is (nil? (dwa/pending (updated state events)))))))

;; HOW LONG THEY WAIT

(defn- pending-state
  "Blender keying on the turning file at 500, :a turned to 55 there,
  pending."
  []
  (-> (workspace-state (turning-file) 500 :rec-only false)
      (assoc-in [:workspace-animation :pending]
                {:board-id (thi/id :board-a) :time 500 :slots {[(thi/id :a) :rotation nil] 55}})))

(t/deftest moving-the-playhead-drops-them
  (let [state (pending-state)]
    (t/is (some? (dwa/pending (ptk/update (dwa/set-playhead 500) state))) "not moved, they stay")
    (t/is (nil? (dwa/pending (ptk/update (dwa/set-playhead 600) state))))
    (t/is (nil? (dwa/pending (ptk/update (dwa/set-playhead 500) (ptk/update (dwa/set-playhead 600) state))))
          "nor come back with it")))

(t/deftest they-count-on-their-board-at-their-time-in-motion-mode
  (let [state (pending-state)]
    (t/is (nil? (dwa/pending (assoc-in state [:workspace-animation :playhead] 700))))
    (t/is (nil? (dwa/pending (assoc-in state [:workspace-animation :pending :board-id] (thi/id :b))))
          "left on another board")
    (t/is (nil? (dwa/pending (assoc state :workspace-layout #{}))) "out of motion mode")))

(t/deftest another-mode-drops-them
  (let [state (ptk/update (dwa/set-keying :always) (pending-state))]
    (t/is (nil? (dwa/pending state)))
    (t/is (= :always (dwa/keying state)))))

(t/deftest ^:async forgetting-them-shows-the-animation-again
  (let [state  (pending-state)
        events (await (emitted (dwa/forget-pending) state))]
    (t/is (nil? (dwa/pending (updated state events))))
    (t/is (empty? (await (emitted (dwa/forget-pending) (updated state events)))) "with none, nothing")))

;; THE SELECTION

(t/deftest the-selection-shows-a-pending-change-where-the-canvas-does
  (let [timelines (:timelines (thf/current-page (turning-file)))
        waiting   {:board-id (thi/id :board-a) :time 500 :slots {[(thi/id :a) :rotation nil] 55}}
        board-a   #(get % (thi/id :board-a))]
    (t/is (nil? (rotation-at (board-a timelines) 500)) "no keyframe there on the page")
    (t/is (= 55 (rotation-at (board-a (dwa/with-pending-at timelines waiting 500 {})) 500))
          "at their time the change shows")
    (t/is (identical? timelines (dwa/with-pending-at timelines waiting 600 {}))
          "at another time the animation")
    (t/is (identical? timelines (dwa/with-pending-at timelines (assoc waiting :board-id (thi/id :b)) 500 {}))
          "nor on a board the canvas does not show")
    (t/is (identical? timelines (dwa/with-pending-at timelines nil 500 {})) "with none, the same")))

;; THE DIAMOND

(t/deftest the-diamond-of-a-pending-change-says-so
  (let [state   (pending-state)
        tl      (dwa/current-timeline state)
        objects (get-in state [:files (:current-file-id state) :data :pages-index
                               (:current-page-id state) :objects])
        diamond (fn [ids properties]
                  (dwa/keyframe-state tl objects ids properties nil 500 :pending (dwa/pending state)))]
    (t/is (true? (:pending? (diamond [(thi/id :a)] [:rotation]))))
    (t/is (= :none (:keyed (diamond [(thi/id :a)] [:rotation]))) "no keyframe there")
    (t/is (false? (:pending? (diamond [(thi/id :a)] [:opacity]))) "another property")
    (t/is (false? (:pending? (diamond [(thi/id :b)] [:rotation]))) "another layer")))

(t/deftest ^:async the-diamond-keys-a-pending-change
  (let [state  (pending-state)
        file   (get-in state [:files (:current-file-id state)])
        events (await (emitted (dwa/toggle-keyframes [(thi/id :a)] [:rotation]) state))
        tl     (await (timeline-after events state file))]
    (t/is (= 1 (count (commits events))))
    (t/is (= 55 (rotation-at tl 500)) "the keyframe keeps the change")
    (t/is (= :linear (:easing (dwa/keyframe-at tl (thi/id :a) :rotation 500)))
          "with the timing of the segment it splits")
    (t/is (nil? (dwa/pending (updated state events))) "it waits no more")))
