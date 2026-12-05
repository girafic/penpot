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
   [app.common.files.changes-builder :as pcb]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.workspace.animation :as dwa]
   [cljs.test :as t :include-macros true]))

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
