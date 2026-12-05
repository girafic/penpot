;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-multi-test
  "Several layers or keyframes at once in motion mode: the Design tab
  shows and edits the selected layers at the playhead, the timeline
  sets the value and the easing of several selected keyframes."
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
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.undo :as dwu]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [potok.v2.core :as ptk]
   [promesa.core :as p]))

(t/use-fixtures :each
  {:before thi/reset-idmap!})

(defn- timeline-of
  "The timeline of board A, empty, as `f` makes it."
  [f]
  (f (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})))

(defn- fade
  "`timeline` with `label` fading linearly from `from` at 0 to `to` at
  1000."
  [timeline label from to]
  (-> timeline
      (cta/add-keyframe (thi/id label) {:time 0 :property :opacity :value from :easing :linear})
      (cta/add-keyframe (thi/id label) {:time 1000 :property :opacity :value to :easing :linear})))

(defn- layers-file
  "Board A with the rectangles :a, :b and :still, its timeline as `f`
  makes it from an empty one."
  ([] (layers-file identity))
  ([f]
   (let [file (-> (thf/sample-file :file1)
                  (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                        :x 10 :y 10 :width 50 :height 50)
                  (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                        :x 100 :y 10 :width 50 :height 50)
                  (ths/add-sample-shape :still :type :rect :parent-label :board-a
                                        :x 200 :y 10 :width 50 :height 50))]
     (thf/apply-changes file (-> (pcb/empty-changes nil)
                                 (pcb/with-page (thf/current-page file))
                                 (pcb/set-timeline (thi/id :board-a) (timeline-of f)))))))

(defn- objects-of
  [file]
  (:objects (thf/current-page file)))

(defn- workspace-state
  [file labels playhead]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected (into #{} (map thi/id) labels)}
   :workspace-animation {:board-id (thi/id :board-a) :playhead playhead}})

(defn- ^:async emitted
  [event state]
  (let [events (atom [])]
    (await (async/observe (ptk/watch event state (rx/empty)) :on-next #(swap! events conj %)))
    @events))

(defn- commits
  [events]
  (filter #(= ::dch/commit-changes (ptk/type %)) events))

(defn- ^:async committed
  "The timeline of board A once the commits `event` emits on `state` are
  applied to `file`, with how many commits it took."
  [event state file]
  (let [events  (await (emitted event state))
        done    (await (js/Promise.all (into-array (map #(emitted % state) (commits events)))))
        changes (into [] (comp (mapcat identity) (map deref)) done)
        data    (reduce #(cpc/process-changes %1 (:redo-changes %2) false) (:data file) changes)]
    {:timeline (get-in data [:pages-index (:id (thf/current-page file)) :timelines (thi/id :board-a)])
     :commits (count (commits events))}))

(defn- keyframes
  "`[label time value]` of the keyframes of `property` in `timeline`."
  [timeline property]
  (into #{}
        (for [label [:a :b :still]
              kf    (get-in timeline [:tracks (thi/id label) :keyframes])
              :when (= property (:property kf))]
          [label (:time kf) (:value kf)])))

;; SHOWN AT THE PLAYHEAD

(t/deftest several-layers-show-at-the-playhead
  (let [file    (layers-file #(-> % (fade :a 0 1) (fade :b 1 0)))
        objects (objects-of file)
        tl      (get-in (thf/current-page file) [:timelines (thi/id :board-a)])
        shapes  (mapv #(get objects (thi/id %)) [:a :b :still])
        posed   (dwa/shapes-at tl objects shapes 250)]
    (t/is (= [0.25 0.75] (mapv :opacity (take 2 posed))) "each as it is there")
    (t/is (= (get objects (thi/id :still)) (nth posed 2)) "one not animated as it is")
    (t/is (= (mapv #(dwa/shape-at tl objects % 250) shapes) posed) "as one at a time")))

;; EDITED AT THE PLAYHEAD

(defn- turn
  "`timeline` with `label` turning from 0 at 0 to 90 at 1000."
  [timeline label]
  (-> timeline
      (cta/add-keyframe (thi/id label) {:time 0 :property :rotation :value 0 :easing :linear})
      (cta/add-keyframe (thi/id label) {:time 1000 :property :rotation :value 90 :easing :linear})))

(t/deftest the-layers-that-animate-a-property
  (let [tl (timeline-of #(-> % (turn :a) (fade :b 0 1)))]
    (t/is (= #{(thi/id :a)} (dwa/animated-ids tl (mapv thi/id [:a :b :still]) :rotation)))
    (t/is (= #{} (dwa/animated-ids nil [(thi/id :a)] :rotation)) "no timeline, none")))

(t/deftest ^:async a-value-at-the-playhead-for-several-layers
  (let [file  (layers-file #(-> % (turn :a) (turn :b)
                                (cta/add-keyframe (thi/id :b) {:time 500 :property :rotation :value 10})))
        state (workspace-state file [:a :b] 500)
        {:keys [timeline commits]}
        (await (committed (dwa/set-values-at-playhead [(thi/id :a) (thi/id :b)] :rotation 30) state file))]
    (t/is (= 1 commits) "one undo step")
    (t/is (= #{[:a 0 0] [:a 500 30] [:a 1000 90] [:b 0 0] [:b 500 30] [:b 1000 90]}
             (keyframes timeline :rotation))
          "B's keyframe there takes it, A gets one")
    (t/is (= :linear (:easing (dwa/keyframe-at timeline (thi/id :a) :rotation 500)))
          "with the timing of the segment it splits")))

(t/deftest ^:async a-locked-keyframe-keeps-its-value
  (let [file  (layers-file #(-> % (turn :a)
                                (cta/add-keyframe (thi/id :a) {:time 500 :property :rotation :value 10})
                                (cta/toggle-slot-flag (thi/id :a) :locked :rotation nil)))
        state (workspace-state file [:a] 500)]
    (t/is (empty? (commits (await (emitted (dwa/set-values-at-playhead [(thi/id :a)] :rotation 30) state))))
          "nothing to save")))

(t/deftest ^:async the-design-tab-sets-animated-layers-at-the-playhead-and-the-others-at-rest
  (let [file   (layers-file #(-> % (turn :a)))
        state  (workspace-state file [:a :b] 500)
        ids    [(thi/id :a) (thi/id :b)]
        others #(vector (dwsh/update-shapes % identity))
        types  (fn [motion-ids]
                 (p/->> (emitted (dwa/set-at-playhead ids motion-ids :rotation 30 others) state)
                        (mapv ptk/type)))]
    (t/is (= [::dwu/start-undo-transaction ::dwa/set-values-at-playhead ::dwsh/update-shapes
              ::dwu/commit-undo-transaction]
             (await (types ids)))
          "A animated at the playhead, B at rest, in one undo step")
    (t/is (= [::dwsh/update-shapes] (await (types nil)))
          "outside motion mode both at rest")
    (t/is (= [::dwa/set-values-at-playhead]
             (await (p/->> (emitted (dwa/set-at-playhead [(thi/id :a)] ids :rotation 30 others) state)
                           (mapv ptk/type))))
          "an animated one alone")))

;; SEVERAL KEYFRAMES

(t/deftest ^:async several-keyframes-take-their-values-at-once
  (let [file  (layers-file #(-> % (fade :a 0 1) (fade :b 1 0)
                                (cta/toggle-slot-flag (thi/id :b) :locked :opacity nil)))
        ref   (fn [label time]
                {:shape-id (thi/id label)
                 :keyframe-id (:id (dwa/keyframe-at (get-in (thf/current-page file) [:timelines (thi/id :board-a)])
                                                    (thi/id label) :opacity time))})
        state (workspace-state file [:a] 0)
        {:keys [timeline commits]}
        (await (committed (dwa/set-keyframe-values {(ref :a 0) 0.5 (ref :a 1000) 0.5 (ref :b 1000) 0.5})
                          state file))]
    (t/is (= 1 commits) "one undo step")
    (t/is (= #{[:a 0 0.5] [:a 1000 0.5] [:b 0 1] [:b 1000 0]} (keyframes timeline :opacity))
          "B, locked, keeps its own")))

(t/deftest ^:async several-keyframes-take-an-easing-at-once
  (let [file      (layers-file #(-> % (fade :a 0 1) (fade :b 1 0)))
        page      (thf/current-page file)
        ref       (fn [label time]
                    {:shape-id (thi/id label)
                     :keyframe-id (:id (dwa/keyframe-at (get-in page [:timelines (thi/id :board-a)])
                                                        (thi/id label) :opacity time))})
        refs      #{(ref :a 0) (ref :b 0)}
        state     (workspace-state file [:a] 0)
        at-0      (fn [timeline label] (dwa/keyframe-at timeline (thi/id label) :opacity 0))
        eased     (await (committed (dwa/set-keyframes-easing refs :ease-in) state file))
        held      (await (committed (dwa/set-keyframes-easing refs :hold) state file))
        bound     (await (committed (dwa/bind-keyframes-easing refs "motion.snappy"
                                                               {:type :bezier :curve [0.2 0 0 1]})
                                    state file))]
    (t/is (= 1 (:commits eased)) "one undo step")
    (t/is (= [:ease-in :ease-in] (mapv #(:easing (at-0 (:timeline eased) %)) [:a :b])))
    (t/is (= [:step :step] (mapv #(:interpolation (at-0 (:timeline held) %)) [:a :b]))
          "a hold for both")
    (t/is (= ["motion.snappy" "motion.snappy"]
             (mapv #(get-in (at-0 (:timeline bound) %) [:applied-tokens :easing]) [:a :b]))
          "both bound to the token")))
