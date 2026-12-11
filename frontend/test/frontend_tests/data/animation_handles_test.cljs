;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-handles-test
  "The handles on the canvas in motion mode: a drag shows its values at
  the playhead while it goes on (`dwa/show-gesture`) and keeps them in
  the way of the design tab once let go: about the pivot, keys only for
  what is keyed, the path kept for the rest."
  (:require
   [app.common.files.changes-builder :as pcb]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.workspace.animation :as dwa]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.wasm :as thw]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before (fn [] (thi/reset-idmap!) (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

(defn- sizing-file
  "Board A (400 by 300) with the rectangle :a, 100 by 40 at 100,100;
  `f` makes the timeline of board A."
  [f]
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                 (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                       :x 100 :y 100 :width 100 :height 40))
        tl   (f (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000}))]
    (thf/apply-changes file (-> (pcb/empty-changes nil)
                                (pcb/with-page (thf/current-page file))
                                (pcb/set-timeline (thi/id :board-a) tl)))))

(defn- keys-of
  "`timeline` with keyframes of `property` of `label` at 0 and 1000."
  [timeline label property from to]
  (-> timeline
      (cta/add-keyframe (thi/id label) {:time 0 :property property :value from :easing :linear})
      (cta/add-keyframe (thi/id label) {:time 1000 :property property :value to :easing :linear})))

(defn- workspace-state
  "Motion mode on board A at `playhead`, keying `keying`, :a selected."
  [file playhead keying]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected #{(thi/id :a)}}
   :workspace-animation {:board-id (thi/id :board-a)
                         :playhead playhead
                         :keying keying
                         :auto-keyframe? false}})

(defn- values
  [timeline label property]
  (mapv (juxt :time :value) (cta/property-keyframes timeline (thi/id label) property)))

(defn- with-pending-width
  "`state` with the width of :a pending at the playhead, `value`."
  [state value]
  (assoc-in state [:workspace-animation :pending]
            {:board-id (thi/id :board-a)
             :time     (get-in state [:workspace-animation :playhead])
             :slots    {[(thi/id :a) :width nil] value}}))

;; THE VALUES OF A DRAG

(t/deftest the-values-of-a-drag-show-at-the-playhead
  (let [file  (sizing-file #(keys-of % :a :width 100 100))
        state (ptk/update (dwa/show-gesture {[(thi/id :a) :width nil] 180})
                          (workspace-state file 500 :always))]
    (t/is (= [[0 100] [500 180] [1000 100]] (values (dwa/posed-timeline state) :a :width)))
    (t/is (= [[0 100] [1000 100]] (values (dwa/current-timeline state) :a :width)) "nothing kept")
    (t/is (nil? (dwa/pending state)) "nothing pending either")))

(t/deftest the-values-of-a-drag-show-over-those-pending
  (let [file    (sizing-file #(keys-of % :a :width 100 100))
        pending (with-pending-width (workspace-state file 500 :rec-only) 150)
        state   (ptk/update (dwa/show-gesture {[(thi/id :a) :width nil] 180}) pending)]
    (t/is (= [[0 100] [500 180] [1000 100]] (values (dwa/posed-timeline state) :a :width)))
    (t/is (= (dwa/pending pending) (dwa/pending state)) "the pending ones as they were")))

(t/deftest the-values-of-a-drag-go-when-it-ends-or-the-playhead-moves
  (let [file  (sizing-file #(keys-of % :a :width 100 100))
        state (ptk/update (dwa/show-gesture {[(thi/id :a) :width nil] 180})
                          (workspace-state file 500 :always))]
    (t/is (nil? (dwa/gesture (ptk/update (dwa/drop-gesture) state))))
    (t/is (nil? (dwa/gesture (ptk/update (dwa/set-playhead 600) state))))
    (t/is (= [[0 100] [1000 100]]
             (values (dwa/posed-timeline (ptk/update (dwa/drop-gesture) state)) :a :width)))))
