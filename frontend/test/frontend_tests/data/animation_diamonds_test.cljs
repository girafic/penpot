;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-diamonds-test
  "The keyframe diamonds of the Design tab: a diamond keys only what the
  layer has (a group shows the menus of its layers). Whether its
  property is animated is `cta/animated-property?`, tested in common."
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

(defn- group-file
  "Board A with the group :group holding the dashed rectangle :dashed,
  and an empty timeline."
  []
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                 (tho/add-group :group :parent-label :board-a)
                 (ths/add-sample-shape :dashed :type :rect :parent-label :group
                                       :x 10 :y 10 :width 100 :height 60
                                       :fills [{:fill-color-gradient {:type :linear :start-x 0 :start-y 0 :end-x 1 :end-y 0 :width 1
                                                                      :stops [{:color "#ff0000" :opacity 1 :offset 0}
                                                                              {:color "#0000ff" :opacity 1 :offset 1}]}}]
                                       :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2
                                                  :stroke-style :dashed :stroke-alignment :center}]))]
    (thf/apply-changes file (-> (pcb/empty-changes nil)
                                (pcb/with-page (thf/current-page file))
                                (pcb/set-timeline (thi/id :board-a)
                                                  (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000}))))))

(defn- workspace-state
  [file selected]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected #{selected}}
   :workspace-animation {:board-id (thi/id :board-a) :playhead 250}})

(defn- ^:async emitted
  [event state]
  (let [events (atom [])]
    (await (async/observe (ptk/watch event state (rx/empty)) :on-next #(swap! events conj %)))
    @events))

(defn- commits
  [events]
  (filter #(= ::dch/commit-changes (ptk/type %)) events))

(defn- ^:async committed
  "The page once the commits `event` emits on `state` are applied to
  `file`."
  [event state file]
  (let [events  (await (emitted event state))
        done    (await (js/Promise.all (into-array (map #(emitted % state) (commits events)))))
        changes (into [] (comp (mapcat identity) (map deref)) done)
        data    (reduce #(cpc/process-changes %1 (:redo-changes %2) false) (:data file) changes)]
    (get-in data [:pages-index (:id (thf/current-page file))])))

(t/deftest ^:async a-group-keys-none-of-the-paint-of-its-layers
  (let [file  (group-file)
        state (workspace-state file (thi/id :group))]
    (doseq [[properties index] [[[:stroke-dash :stroke-gap :stroke-dash-offset] 0]
                                [[:fill-gradient] 0]
                                [[:font-size] nil]]]
      (t/is (empty? (commits (await (emitted (dwa/toggle-keyframes (thi/id :group) properties index) state))))
            (str properties ": no keyframe of the group, nothing to save")))))

(t/deftest ^:async the-layer-itself-keys-them
  (let [file  (group-file)
        page  (await (committed (dwa/toggle-keyframes (thi/id :dashed) [:stroke-dash :stroke-gap] 0)
                                (workspace-state file (thi/id :dashed)) file))
        kfs   (get-in page [:timelines (thi/id :board-a) :tracks (thi/id :dashed) :keyframes])]
    (t/is (= #{[250 :stroke-dash 12] [250 :stroke-gap 12]}
             (into #{} (map (juxt :time :property :value)) kfs))
          "its dash and gap as it draws them")))

;; SEVERAL LAYERS

(defn- layers-file
  "Board A with the rectangles :a (red) and :b and the group :group
  holding :inner, board B with the red rectangle :c, and the timeline of
  A as `timeline-fn` makes it from an empty one."
  ([] (layers-file identity))
  ([timeline-fn]
   (let [red  [{:fill-color "#ff0000" :fill-opacity 1}]
         file (-> (thf/sample-file :file1)
                  (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                        :x 10 :y 10 :width 50 :height 50 :fills red)
                  (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                        :x 100 :y 10 :width 50 :height 50)
                  (tho/add-group :group :parent-label :board-a)
                  (ths/add-sample-shape :inner :type :rect :parent-label :group
                                        :x 200 :y 10 :width 50 :height 50)
                  (tho/add-frame :board-b :x 500 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :c :type :rect :parent-label :board-b
                                        :x 510 :y 10 :width 50 :height 50 :fills red))]
     (thf/apply-changes file (-> (pcb/empty-changes nil)
                                 (pcb/with-page (thf/current-page file))
                                 (pcb/set-timeline (thi/id :board-a)
                                                   (timeline-fn (cta/make-timeline {:board-id (thi/id :board-a)
                                                                                    :duration 1000}))))))))

(defn- layers-state
  "The workspace of `file` with the layers `labels` selected."
  [file labels]
  (-> (workspace-state file (thi/id (first labels)))
      (assoc-in [:workspace-local :selected] (into #{} (map thi/id) labels))))

(defn- opacity-at
  "`timeline` with an opacity keyframe of `value` at 250 for `label`."
  [timeline label value]
  (cta/add-keyframe timeline (thi/id label) {:time 250 :property :opacity :value value}))

(defn- keyed
  "`[label time value]` of the keyframes of `property` in the timeline of
  board A of `page`."
  [page property]
  (let [tracks (get-in page [:timelines (thi/id :board-a) :tracks])]
    (into #{}
          (for [label [:a :b :group :inner :c]
                kf    (get-in tracks [(thi/id label) :keyframes])
                :when (= property (:property kf))]
            [label (:time kf) (:value kf)]))))

(defn- ^:async toggled
  "The keyframes of `property` once the diamond of `property` (optional
  `index`) of the layers `labels` of `file` is clicked."
  ([file labels property] (toggled file labels property nil))
  ([file labels property index]
   (let [ids (mapv thi/id labels)]
     (keyed (await (committed (dwa/toggle-keyframes ids [property] index)
                              (layers-state file labels) file))
            property))))

(t/deftest ^:async several-layers-key-together
  (let [file   (layers-file)
        state  (layers-state file [:a :b])
        events (await (emitted (dwa/toggle-keyframes [(thi/id :a) (thi/id :b)] [:opacity]) state))]
    (t/is (= 1 (count (commits events))) "one change, one undo step")
    (t/is (= #{[:a 250 1] [:b 250 1]} (await (toggled file [:a :b] :opacity)))
          "each with the value it shows there")))

(t/deftest ^:async a-half-keyed-diamond-adds-the-rest
  (t/is (= #{[:a 250 0.5] [:b 250 1]}
           (await (toggled (layers-file #(opacity-at % :a 0.5)) [:a :b] :opacity)))
        "A keeps its own, B gets one"))

(t/deftest ^:async a-keyed-diamond-removes-them-all
  (t/is (= #{}
           (await (toggled (layers-file #(-> % (opacity-at :a 0.5) (opacity-at :b 0.2)))
                           [:a :b] :opacity)))))

(t/deftest ^:async a-locked-row-keeps-its-keyframe-and-does-not-count
  (let [locked #(-> % (opacity-at :a 0.5) (cta/toggle-slot-flag (thi/id :a) :locked :opacity nil))]
    (t/is (= #{[:a 250 0.5] [:b 250 1]}
             (await (toggled (layers-file locked) [:a :b] :opacity)))
          "B alone counts: it has none, so it gets one")
    (t/is (= #{[:a 250 0.5]}
             (await (toggled (layers-file #(-> % locked (opacity-at :b 0.2))) [:a :b] :opacity)))
          "B alone counts: it has one, so it goes")
    (t/is (= #{[:a 0 0.5]}
             (await (toggled (layers-file #(-> %
                                               (cta/add-keyframe (thi/id :a) {:time 0 :property :opacity :value 0.5})
                                               (cta/toggle-slot-flag (thi/id :a) :locked :opacity nil)
                                               (opacity-at :b 0.2)))
                             [:a :b] :opacity)))
          "A, locked with none there, does not make it half keyed")))

(t/deftest ^:async only-the-layers-of-the-board-that-have-it-key
  (t/is (= #{[:a 250 "#ff0000"]}
           (await (toggled (layers-file) [:a :group :c] :fill-color 0)))
        "the group has no fill, C is in another board"))

(t/deftest the-state-of-a-diamond-of-several-layers
  (let [objects  (:objects (thf/current-page (layers-file)))
        ids      (mapv thi/id [:a :b :c])
        state    (fn [timeline]
                   (dwa/keyframe-state timeline objects ids [:opacity] nil 250))
        empty-tl (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})
        animated (cta/add-keyframe empty-tl (thi/id :b) {:time 0 :property :opacity :value 0})]
    (t/is (= [(thi/id :a) (thi/id :b)] (:ids (state empty-tl))) "not C, of another board")
    (t/is (= :none (:keyed (state empty-tl))))
    (t/is (false? (:animated? (state empty-tl))))
    (t/is (true? (:animated? (state animated))) "B animates it elsewhere")
    (t/is (= :some (:keyed (state (opacity-at empty-tl :a 0.5)))))
    (t/is (= :all (:keyed (state (-> empty-tl (opacity-at :a 0.5) (opacity-at :b 0.5))))))
    (t/is (false? (:animated? (state (-> empty-tl (opacity-at :a 0.5) (opacity-at :b 0.5)))))
          "all keyed shows filled, no dot")
    ;; a row locks once the layer has a track
    (let [locked (-> animated
                     (opacity-at :a 0.5)
                     (cta/toggle-slot-flag (thi/id :a) :locked :opacity nil)
                     (cta/toggle-slot-flag (thi/id :b) :locked :opacity nil))]
      (t/is (true? (:locked? (state locked))) "every layer locked")
      (t/is (= :some (:keyed (state locked))) "shown as they are"))
    (t/is (= :all (:keyed (dwa/keyframe-state (opacity-at empty-tl :a 0.5) objects [(thi/id :a)] [:opacity] nil 250)))
          "one layer as before")))
