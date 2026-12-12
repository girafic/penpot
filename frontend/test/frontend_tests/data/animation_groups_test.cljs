;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-groups-test
  "Groups in motion mode: a group shows around its layers as they are
  animated (`cltl/shown-shapes`, `dwa/shape-at`) and turns and scales
  about where its own animation puts it (`cltl/turning-shape`)."
  (:require
   [app.common.data :as d]
   [app.common.files.changes :as cpc]
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.point :as gpt]
   [app.common.logic.timelines :as cltl]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.changes :as dch]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.snap :as snap]
   [app.main.streams :as ms]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.mock :as mock]
   [frontend-tests.helpers.state :as fths]
   [frontend-tests.helpers.wasm :as thw]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before (fn [] (thi/reset-idmap!) (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

(defn- keys-of
  "`timeline` with keyframes of `property` of `label` at 0 and 1000."
  [timeline label property from to]
  (-> timeline
      (cta/add-keyframe (thi/id label) {:time 0 :property property :value from :easing :linear})
      (cta/add-keyframe (thi/id label) {:time 1000 :property property :value to :easing :linear})))

(defn- group-file
  "Board A (600 by 400) with the group :g of the rectangles :a at 100,100
  and :b at 300,100, 100 by 40; the X of :a goes from 100 at 0 to 200 at
  1000, `f` adds to the timeline."
  ([] (group-file identity))
  ([f]
   (let [file (-> (thf/sample-file :file1)
                  (tho/add-frame :board-a :x 0 :y 0 :width 600 :height 400)
                  (tho/add-group :g :parent-label :board-a :x 100 :y 100 :width 300 :height 40)
                  (ths/add-sample-shape :a :type :rect :parent-label :g
                                        :x 100 :y 100 :width 100 :height 40)
                  (ths/add-sample-shape :b :type :rect :parent-label :g
                                        :x 300 :y 100 :width 100 :height 40))
         tl   (-> (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})
                  (keys-of :a :x 100 200)
                  (f))]
     (thf/apply-changes file (-> (pcb/empty-changes nil)
                                 (pcb/with-page (thf/current-page file))
                                 (pcb/set-timeline (thi/id :board-a) tl))))))

(defn- workspace-state
  "Motion mode on board A at `playhead`, keying `keying`, recording or not
  (`rec?`), `label` selected."
  [file playhead keying rec? label]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected #{(thi/id label)}}
   :workspace-animation {:board-id (thi/id :board-a)
                         :playhead playhead
                         :keying keying
                         :auto-keyframe? rec?}})

(defn- page-timeline
  [file]
  (get-in (thf/current-page file) [:timelines (thi/id :board-a)]))

(defn- objects-of
  [file]
  (:objects (thf/current-page file)))

(defn- values
  [timeline label property]
  (mapv (juxt :time :value) (cta/property-keyframes timeline (thi/id label) property)))

(defn- canvas
  "`label` of `file` as the canvas shows it at `time` with `timeline` (that
  of the file without one)."
  ([file label time]
   (canvas file (page-timeline file) label time))
  ([file timeline label time]
   (let [objects (objects-of file)
         id      (thi/id label)]
     (get (cltl/shown-shapes {(thi/id :board-a) timeline} objects time) id (get objects id)))))

(defn- design-tab
  "`label` of `file` as the design tab shows it at `time` with `timeline`."
  [file timeline label time]
  (let [objects (objects-of file)]
    (dwa/shape-at timeline objects (get objects (thi/id label)) time)))

(defn- close?
  [a b]
  (< (js/Math.abs (- a b)) 0.01))

;; WHAT THE DESIGN TAB SHOWS

(t/deftest a-group-shows-in-the-design-tab-around-its-animated-layers
  (let [file    (group-file)
        tl      (page-timeline file)
        objects (objects-of file)
        group   (get objects (thi/id :g))]
    (t/is (close? 200 (get-in (design-tab file tl :g 1000) [:selrect :x])) "around :a moved 100")
    (t/is (close? 200 (get-in (design-tab file tl :g 1000) [:selrect :width])))
    (t/is (close? 100 (get-in (design-tab file tl :g 0) [:selrect :x])) "at rest at the start")
    (t/is (close? 200 (get-in (first (dwa/shapes-at tl objects [group] 1000)) [:selrect :x]))
          "a group with no keyframes of its own too")))

(def ^:private nested
  "The events of the design tab that emit those that change the timeline."
  #{::dwa/set-values-at-playhead ::dwa/record-at-playhead ::dwa/set-at-playhead})

(defn- ^:async emitted
  [event state]
  (let [events (atom [])]
    (await (async/observe (ptk/watch event state (rx/empty)) :on-next #(swap! events conj %)))
    @events))

(defn- ^:async emitted-deep
  "The events `event` emits, each of `nested` by those it emits."
  [event state]
  (let [events (await (emitted event state))
        parts  (await (js/Promise.all
                       (into-array (map #(if (contains? nested (ptk/type %))
                                           (emitted-deep % state)
                                           (js/Promise.resolve [%]))
                                        events))))]
    (into [] (mapcat identity) parts)))

(defn- ^:async timeline-after
  "The timeline of board A once the commits of `events` are applied to
  `file`."
  [events state file]
  (let [commits (filter #(= ::dch/commit-changes (ptk/type %)) events)
        done    (await (js/Promise.all (into-array (map #(emitted % state) commits))))
        changes (into [] (comp (mapcat identity) (map deref)) done)
        data    (reduce #(cpc/process-changes %1 (:redo-changes %2) false) (:data file) changes)]
    (get-in data [:pages-index (:id (thf/current-page file)) :timelines (thi/id :board-a)])))

(t/deftest ^:async a-width-typed-for-a-keyed-group-scales-its-shown-box-about-its-pivot
  (let [file   (group-file #(keys-of % :g :width 300 300))
        state  (workspace-state file 1000 :always false :g)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :g)] [(thi/id :g)] :width 400) state))
        tl     (await (timeline-after events state file))
        box    (:selrect (design-tab file tl :g 1000))]
    (t/is (= [[0 300] [1000 600]] (values tl :g :width)) "twice the box it shows")
    (t/is (close? 400 (:width box)))
    (t/is (close? 150 (:x box)) "about the middle of the group as its own keyframes pose it")))

;; THE HANDLES

(defn- in-motion
  "`state` in motion mode on board A at `playhead`, the canvas showing
  its animation there, keying `keying`, `labels` selected."
  [state playhead keying labels]
  (-> state
      (update :workspace-layout (fnil conj #{}) :animation-timeline)
      (assoc :workspace-animation {:board-id (thi/id :board-a) :playhead playhead
                                   :keying keying :auto-keyframe? false
                                   :preview {:board-id (thi/id :board-a) :time playhead}})
      (assoc-in [:workspace-local :selected] (into (d/ordered-set) (map thi/id) labels))))

(defn- ^:async drag
  "`[state commits]` of a store of `file` in motion mode at `playhead`, :g
  selected, once the gesture `(start shown)` (`shown`, :g where the canvas
  shows it) is dragged from `from` to `to` (fns of `shown`) and let go."
  [file playhead start from to]
  (let [store   (fths/setup-store file)
        commits (atom [])
        sub     (->> (ptk/input-stream store)
                     (rx/filter dch/commit?)
                     (rx/subs! #(swap! commits conj (deref %))))
        shape   (canvas file :g playhead)]
    (await
     (mock/with-mocks*
       {snap/closest-snap-point (fn [_ _ _ _ _ _ point] (rx/of point))}
       (try
         (ptk/emit! store #(in-motion % playhead :always [:g]))
         (rx/push! ms/mouse-position-shift false)
         (rx/push! ms/mouse-position (from shape))
         (ptk/emit! store (start shape))
         (rx/push! ms/mouse-position (to shape))
         (await (async/wait-for-store store #(some? (dwa/gesture @store)) "the drag shows its values"))
         (ptk/emit! store :interrupt)
         (await (async/settle))
         (finally
           (rx/push! ms/mouse-position nil)
           (rx/push! ms/mouse-position-shift nil)
           (rx/dispose! sub)))))
    [@store @commits]))

(t/deftest ^:async the-right-handle-of-a-group-scales-it-about-its-own-pivot
  (let [file      (group-file #(keys-of % :g :width 300 300))
        ;; the box around :a moved spans 200 to 400; its own pose 100 to 400
        edge      (fn [_] (gpt/point 400 120))
        past      (fn [_] (gpt/point 500 120))
        [state _] (await (drag file 1000 #(dw/start-resize :right #{(thi/id :g)} %) edge past))
        file'     (fths/get-file-from-state state)
        box       (:selrect (canvas file' :g 1000))]
    (t/is (close? 500 (+ (:x box) (:width box))) "the edge dragged follows the pointer")
    (t/is (close? 500 (second (last (values (page-timeline file') :g :width))))
          "about x 250, the middle of its own pose")))

(t/deftest ^:async the-rotation-handles-of-a-group-turn-it-about-its-own-pivot
  (let [file      (group-file #(keys-of % :g :rotation 0 0))
        ;; round the middle of its own pose, 250,120
        round     (fn [angle]
                    (let [rad (/ (* angle js/Math.PI) 180)]
                      (fn [_] (gpt/point (+ 250 (* 200 (js/Math.cos rad))) (+ 120 (* 200 (js/Math.sin rad)))))))
        [state _] (await (drag file 1000 #(dw/start-rotate [%]) (round 0) (round 90)))
        file'     (fths/get-file-from-state state)]
    (t/is (close? 90 (second (last (values (page-timeline file') :g :rotation)))))))

(t/deftest a-layer-not-in-a-group-turns-where-it-is-shown
  (let [file  (group-file)
        shown (canvas file :a 1000)]
    (t/is (identical? shown (cltl/turning-shape shown)))))
