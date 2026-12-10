;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-pivot-test
  "Edits that change a layer for its whole animation in motion mode (a
  commit tagged `::dwa/keep-path`): its X and Y keyframes move along, so
  its path stays."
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

(defn- moving-file
  "Board A with the rectangles :a (at 10,10) and :b (at 100,10), 50 by 50;
  the X of :a goes from 10 at 0 to 110 at 1000, `f` adds to the
  timeline."
  ([] (moving-file identity))
  ([f]
   (let [file (-> (thf/sample-file :file1)
                  (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                        :x 10 :y 10 :width 50 :height 50)
                  (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                        :x 100 :y 10 :width 50 :height 50))
         tl   (-> (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})
                  (cta/add-keyframe (thi/id :a) {:time 0 :property :x :value 10 :easing :linear})
                  (cta/add-keyframe (thi/id :a) {:time 1000 :property :x :value 110 :easing :linear})
                  (f))]
     (thf/apply-changes file (-> (pcb/empty-changes nil)
                                 (pcb/with-page (thf/current-page file))
                                 (pcb/set-timeline (thi/id :board-a) tl))))))

(defn- workspace-state
  "Motion mode on board A at `playhead`, keying `keying`, recording or not
  (`rec?`), `label` selected."
  ([file playhead keying rec?]
   (workspace-state file playhead keying rec? :a))
  ([file playhead keying rec? label]
   {:current-file-id (:id file)
    :current-page-id (:id (thf/current-page file))
    :files {(:id file) file}
    :permissions {:can-edit true}
    :workspace-layout #{:animation-timeline}
    :workspace-local {:selected #{(thi/id label)}}
    :workspace-animation {:board-id (thi/id :board-a)
                          :playhead playhead
                          :keying keying
                          :auto-keyframe? rec?}}))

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

(defn- moved
  "A commit moving `label` of `file` by `dx`, `dy`, as an edit makes it,
  tagged `tags`."
  [file label dx dy tags]
  (let [shape   (ths/get-shape file label)
        selrect (:selrect shape)
        id      (thi/id label)]
    {:redo-changes [{:type :mod-obj :id id
                     :operations [{:type :set :attr :selrect
                                   :val (-> selrect (update :x + dx) (update :y + dy))}]}]
     :undo-changes [{:type :mod-obj :id id
                     :operations [{:type :set :attr :selrect :val selrect}]}]
     :undo-group (random-uuid)
     :tags tags}))

(defn- values
  [timeline label property]
  (mapv (juxt :time :value) (cta/property-keyframes timeline (thi/id label) property)))

;; A COMMIT THAT KEEPS THE PATH

(t/deftest ^:async a-kept-path-moves-every-x-keyframe-and-keys-none
  (doseq [[keying rec?] [[:always false] [:rec-only false] [:always true] [:rec-only true]]]
    (let [file   (moving-file)
          state  (workspace-state file 500 keying rec?)
          events (await (emitted (#'dwa/record-canvas-edit (moved file :a 30 0 #{::dwa/keep-path})) state))
          tl     (await (timeline-after events state file))]
      (t/is (= [[0 40] [1000 140]] (values tl :a :x)) (str "every one 30 along, " keying " " rec?))
      (t/is (empty? (values tl :a :y)) "nothing for Y")
      (t/is (nil? (dwa/pending (updated state events))) "nothing pending"))))

(t/deftest ^:async a-kept-path-without-x-or-y-keyframes-records-nothing
  (let [file   (moving-file)
        state  (workspace-state file 500 :always true :b)
        events (await (emitted (#'dwa/record-canvas-edit (moved file :b 30 20 #{::dwa/keep-path})) state))]
    (t/is (empty? (commits events)) "with REC too")))

(t/deftest ^:async an-edit-not-tagged-keys-as-before
  (let [file   (moving-file)
        state  (workspace-state file 500 :always false)
        events (await (emitted (#'dwa/record-canvas-edit (moved file :a 30 0 nil)) state))
        tl     (await (timeline-after events state file))]
    (t/is (= [[0 10] [500 90] [1000 110]] (values tl :a :x)) "the 60 shown there, 30 more")))

(t/deftest ^:async a-kept-path-leaves-locked-rows
  (let [file   (moving-file #(cta/toggle-slot-flag % (thi/id :a) :locked :x))
        state  (workspace-state file 500 :always false)
        events (await (emitted (#'dwa/record-canvas-edit (moved file :a 30 0 #{::dwa/keep-path})) state))]
    (t/is (empty? (commits events)))))

(t/deftest ^:async a-kept-path-moves-the-changes-pending
  (let [file   (moving-file)
        state  (-> (workspace-state file 500 :rec-only false)
                   (assoc-in [:workspace-animation :pending]
                             {:board-id (thi/id :board-a) :time 500
                              :slots {[(thi/id :a) :x nil] 77}}))
        events (await (emitted (#'dwa/record-canvas-edit (moved file :a 30 0 #{::dwa/keep-path})) state))
        tl     (await (timeline-after events state file))]
    (t/is (= [[0 40] [1000 140]] (values tl :a :x)))
    (t/is (= {[(thi/id :a) :x nil] 107} (:slots (dwa/pending (updated state events)))))))
