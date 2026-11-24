;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.selection-press-test
  "A press on the box of the selection (see
  `app.main.ui.workspace.viewport.actions/press-moves-selection?`): it
  moves the selection, unless the selection tilts and nothing of it shows
  at the pointer."
  (:require
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.main.refs :as refs]
   [app.main.ui.workspace.viewport.actions :as actions]
   [app.main.ui.workspace.viewport.selection :as selection]
   [app.util.touch :as touch]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private pack-id (uuid/custom 3 1))
(def ^:private face-id (uuid/custom 3 2))
(def ^:private other-id (uuid/custom 3 3))

(defn- objects
  "A pack (a board, `pack-attrs`) holding a face (`face-attrs`), and
  another shape on the canvas."
  [& {:keys [pack-attrs face-attrs]}]
  (let [root  (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 0 :height 0})
                  (merge {:id uuid/zero :parent-id uuid/zero :frame-id uuid/zero :shapes [pack-id other-id]}))
        pack  (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 60 :height 90})
                  (merge {:id pack-id :parent-id uuid/zero :frame-id uuid/zero :shapes [face-id]} pack-attrs))
        face  (-> (cts/setup-shape {:type :rect :x 0 :y 0 :width 60 :height 90})
                  (merge {:id face-id :parent-id pack-id :frame-id pack-id} face-attrs))
        other (-> (cts/setup-shape {:type :rect :x 200 :y 0 :width 50 :height 50})
                  (merge {:id other-id :parent-id uuid/zero :frame-id uuid/zero}))]
    (into {} (map (juxt :id identity)) [root pack face other])))

(t/deftest a-press-on-the-box-of-a-flat-selection-moves-it
  (let [objs (objects)]
    (t/is (true? (actions/press-moves-selection? objs #{pack-id} [])) "where nothing shows too")
    (t/is (true? (actions/press-moves-selection? objs #{pack-id} [other-id])))))

(t/deftest a-press-beside-a-tilted-selection-goes-to-the-canvas
  (t/testing "the selection turned"
    (let [objs (objects :pack-attrs {:rotate-y 35})]
      (t/is (false? (actions/press-moves-selection? objs #{pack-id} [])) "nothing of it at the pointer")
      (t/is (false? (actions/press-moves-selection? objs #{pack-id} [other-id])) "another shape there")
      (t/is (true? (actions/press-moves-selection? objs #{pack-id} [face-id])) "what it holds shows there")
      (t/is (true? (actions/press-moves-selection? objs #{pack-id} [pack-id])))))

  (t/testing "what it holds leaves the plane"
    (let [objs (objects :face-attrs {:translate-z 16})]
      (t/is (false? (actions/press-moves-selection? objs #{pack-id} [])))
      (t/is (true? (actions/press-moves-selection? objs #{pack-id} [face-id])))))

  (t/testing "a shape in a turned board"
    (let [objs (objects :pack-attrs {:rotate-y 35})]
      (t/is (false? (actions/press-moves-selection? objs #{face-id} [])))
      (t/is (true? (actions/press-moves-selection? objs #{face-id} [face-id]))))))

(t/deftest the-top-handle-of-several-selected-follows-the-grab-of-a-finger
  ;; the same shapes at the same zoom: the band of the top handle grows
  ;; for a finger (`touch/grab-scale`) and reaches the name of a board
  ;; 15 px below the top, the side then has no handle
  (let [rect     (-> (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
                     (merge {:id (uuid/custom 5 1) :parent-id uuid/zero :frame-id uuid/zero}))
        board    (-> (cts/setup-shape {:type :frame :x 150 :y 15 :width 100 :height 100})
                     (merge {:id (uuid/custom 5 2) :parent-id uuid/zero :frame-id uuid/zero}))
        ;; the same values at each render, as the selection gives them
        shapes   [rect board]
        selected #{(:id rect) (:id board)}
        handlers @#'selection/multiple-handlers*
        finger?  @touch/touch-ui]
    ;; the refs of the handles mocked: other tests replace the store they
    ;; derive from (`set! st/state`)
    (try
      (with-redefs [refs/workspace-layout  (l/atom #{:display-artboard-names})
                    refs/workspace-selrect (l/atom nil)
                    refs/current-transform (l/atom nil)]
        (thd/with-dom
          (fn [{:keys [root document]}]
            (let [render (fn []
                           (thd/render! root (mf/html [:svg [:> handlers {:shapes shapes
                                                                          :selected selected
                                                                          :zoom 1
                                                                          :color "red"
                                                                          :disabled false}]])))
                  top?   #(some? (.querySelector document "[data-position=\"top\"]"))]
              (reset! touch/touch-ui false)
              (render)
              (t/is (top?) "a mouse: the name lies below the band of the top handle")
              (thd/act #(reset! touch/touch-ui true))
              (render)
              (t/is (not (top?)) "a finger: the band reaches the name")
              (thd/act #(reset! touch/touch-ui false))
              (render)
              (t/is (top?) "a mouse again")))))
      (finally
        (reset! touch/touch-ui finger?)))))
