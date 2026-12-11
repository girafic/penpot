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
   [app.common.data :as d]
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.changes :as dch]
   [app.main.data.persistence.lock :as plk]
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

;; A HANDLE DRAGGED

(defn- in-motion
  "`state` in motion mode on board A at `playhead`, the canvas showing
  its animation there, recording or not (`rec?`), keying `keying`,
  `labels` selected."
  [state playhead rec? keying labels]
  (-> state
      (update :workspace-layout (fnil conj #{}) :animation-timeline)
      (assoc :workspace-animation {:board-id (thi/id :board-a) :playhead playhead
                                   :keying keying :auto-keyframe? rec?
                                   :preview {:board-id (thi/id :board-a) :time playhead}})
      (assoc-in [:workspace-local :selected] (into (d/ordered-set) (map thi/id) labels))))

(defn- page-timeline
  [file]
  (get-in (thf/current-page file) [:timelines (thi/id :board-a)]))

(defn- objects-of
  [file]
  (:objects (thf/current-page file)))

(defn- shown
  "`label` of `file` as its timeline of board A shows it at `time`."
  [file label time]
  (let [objects (objects-of file)]
    (dwa/shape-at (page-timeline file) objects (get objects (thi/id label)) time)))

(defn- along
  "The page point at `(dx, dy)` from the middle of `shape` along its
  sides, turned as it is."
  [shape dx dy]
  (let [sr     (:selrect shape)
        center (gpt/point (+ (:x sr) (/ (:width sr) 2)) (+ (:y sr) (/ (:height sr) 2)))]
    (gmt/transform-point-center (gpt/add center (gpt/point dx dy)) center (:transform shape))))

(def ^:private failed-save
  "Saves fail for good: the gestures going on are cancelled."
  (ptk/reify ::failed-save
    ptk/UpdateEvent
    (update [_ state]
      (assoc state :persistence {:status :error}))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (plk/sync-failure-lock)))))

(defn- ^:async drag
  "`[state commits]` of a store of `file` in motion mode at `playhead`
  (`opts`: `:rec?`, `:keying`, `:labels`, `:shift?`, `:stop`), once the
  gesture `(start shown)` (`shown`, :a where the canvas shows it) is
  dragged from `from` to `to` (fns of `shown`) and let go."
  [file playhead start from to & {:keys [rec? keying labels shift? stop]
                                  :or {keying :always labels [:a] stop :interrupt}}]
  (let [store   (fths/setup-store file)
        commits (atom [])
        sub     (->> (ptk/input-stream store)
                     (rx/filter dch/commit?)
                     (rx/subs! #(swap! commits conj (deref %))))
        shape   (shown file :a playhead)]
    (await
     (mock/with-mocks*
       {snap/closest-snap-point (fn [_ _ _ _ _ _ point] (rx/of point))}
       (try
         (ptk/emit! store #(in-motion % playhead rec? keying labels))
         (rx/push! ms/mouse-position-shift (boolean shift?))
         (rx/push! ms/mouse-position (from shape))
         (ptk/emit! store (start shape))
         (rx/push! ms/mouse-position (to shape))
         (await (async/wait-for-store store #(some? (dwa/gesture @store)) "the drag shows its values"))
         (ptk/emit! store stop)
         (await (async/settle))
         (finally
           (rx/push! ms/mouse-position nil)
           (rx/push! ms/mouse-position-shift nil)
           (rx/dispose! sub)))))
    [@store @commits]))

(defn- right-handle
  "A drag of the right handle of :a from its edge to `dx` past it."
  [dx]
  {:start (fn [shape] (dw/start-resize :right #{(thi/id :a)} shape))
   :from  (fn [shape] (along shape (/ (get-in shape [:selrect :width]) 2) 0))
   :to    (fn [shape] (along shape (+ (/ (get-in shape [:selrect :width]) 2) dx) 0))})

(defn- middle
  [shape]
  (let [sr (:selrect shape)]
    (gpt/point (+ (:x sr) (/ (:width sr) 2)) (+ (:y sr) (/ (:height sr) 2)))))

(defn- close?
  [a b]
  (< (js/Math.abs (- a b)) 0.01))

(defn- close-points?
  [a b]
  (and (close? (:x a) (:x b)) (close? (:y a) (:y b))))

(defn- ^:async drag-right
  [file playhead dx & opts]
  (let [{:keys [start from to]} (right-handle dx)]
    (await (apply drag file playhead start from to opts))))

(t/deftest ^:async a-handle-of-a-keyed-size-keys-it-about-the-pivot
  (let [file           (sizing-file #(-> (keys-of % :a :width 100 150)
                                         (keys-of :a :rotation 0 30)))
        ;; 150 wide and turned 30 at 1000: 20 past the right edge
        [state made]   (await (drag-right file 1000 20))
        file'          (fths/get-file-from-state state)
        tl             (page-timeline file')]
    (t/is (= [0 1000] (mapv first (values tl :a :width))))
    (t/is (close? 190 (second (last (values tl :a :width)))) "the handle follows, about the middle")
    (t/is (close? 100 (get-in (objects-of file') [(thi/id :a) :selrect :width])) "the layer itself stays")
    (t/is (close-points? (middle (shown file :a 1000)) (middle (shown file' :a 1000))) "about its pivot")
    (t/is (= (:selrect (shown file :a 0)) (:selrect (shown file' :a 0))) "the start as it was")
    (t/is (= 1 (count made)) "one commit")
    (t/is (nil? (dwa/gesture state)) "its values go")
    (t/is (nil? (get-in state [:workspace-local :transform])))))

(t/deftest ^:async a-handle-of-a-still-size-grows-the-layer-about-its-pivot-on-its-path
  (let [file           (sizing-file #(keys-of % :a :x 100 200))
        [state made]   (await (drag-right file 500 20))
        file'          (fths/get-file-from-state state)
        id             (thi/id :a)
        commit         (last made)]
    (t/is (close? 140 (get-in (objects-of file') [id :selrect :width])) "40 wider, 20 on each side")
    (t/is (close? 80 (get-in (objects-of file') [id :selrect :x])))
    (t/is (contains? (:tags commit) ::dwa/keep-path) "its path kept")
    (t/is (empty? (values (page-timeline file') :a :width)) "no size keyframes")))

(t/deftest ^:async recording-a-handle-keys-the-size-and-leaves-the-layer
  (let [file           (sizing-file identity)
        [state _]      (await (drag-right file 500 20 :rec? true))
        file'          (fths/get-file-from-state state)]
    (t/is (= [[0 100] [500 140]] (values (page-timeline file') :a :width)))
    (t/is (close? 100 (get-in (objects-of file') [(thi/id :a) :selrect :width])))))

(t/deftest ^:async a-handle-between-blender-keys-leaves-the-size-pending
  (let [file           (sizing-file #(keys-of % :a :width 100 100))
        [state made]   (await (drag-right file 500 20 :keying :rec-only))]
    (t/is (empty? made) "nothing kept")
    (t/is (= {[(thi/id :a) :width nil] 140} (:slots (dwa/pending state))))))

(t/deftest ^:async shift-on-a-side-handle-keeps-the-proportion
  (let [file           (sizing-file identity)
        [state _]      (await (drag-right file 500 20 :rec? true :shift? true))
        file'          (fths/get-file-from-state state)]
    (t/is (= [[0 100] [500 140]] (values (page-timeline file') :a :width)))
    (t/is (= [[0 40] [500 56]] (values (page-timeline file') :a :height)))))

(t/deftest ^:async a-failed-save-drops-the-drag
  (let [file           (sizing-file #(keys-of % :a :width 100 150))
        [state made]   (await (drag-right file 1000 20 :stop failed-save))]
    (t/is (empty? made) "nothing kept")
    (t/is (nil? (dwa/gesture state)))
    (t/is (= [[0 100] [1000 150]] (values (page-timeline (fths/get-file-from-state state)) :a :width)))))

(t/deftest the-handles-of-several-layers-or-of-another-board-work-as-outside-motion-mode
  (let [file  (-> (sizing-file identity)
                  (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                        :x 100 :y 200 :width 100 :height 40)
                  (tho/add-frame :board-b :x 500 :y 0 :width 400 :height 300)
                  (ths/add-sample-shape :c :type :rect :parent-label :board-b
                                        :x 600 :y 100 :width 100 :height 40))
        state (-> (workspace-state file 500 :always)
                  (assoc-in [:workspace-animation :preview] {:board-id (thi/id :board-a) :time 500}))]
    (t/is (= (thi/id :a) (dwa/handle-layer state [(thi/id :a)])))
    (t/is (nil? (dwa/handle-layer state [(thi/id :a) (thi/id :b)])) "several")
    (t/is (nil? (dwa/handle-layer state [(thi/id :c)])) "another board")
    (t/is (nil? (dwa/handle-layer (update state :workspace-layout disj :animation-timeline) [(thi/id :a)]))
          "outside motion mode")))

;; THE ROTATION HANDLES DRAGGED

(defn- turn-by
  "A drag of the rotation handles of :a round its pivot at `origin` by
  `degrees`."
  [origin degrees]
  (let [round (fn [shape angle]
                (let [pivot (cta/origin-point shape origin)
                      rad   (/ (* angle js/Math.PI) 180)]
                  (gpt/point (+ (:x pivot) (* 200 (js/Math.cos rad)))
                             (+ (:y pivot) (* 200 (js/Math.sin rad))))))]
    {:start (fn [shape] (dw/start-rotate [shape]))
     :from  (fn [shape] (round shape 0))
     :to    (fn [shape] (round shape degrees))}))

(defn- ^:async drag-turn
  [file playhead origin degrees & opts]
  (let [{:keys [start from to]} (turn-by origin degrees)]
    (await (apply drag file playhead start from to opts))))

(defn- left-middle
  [shape]
  (let [[tl _ _ bl] (:points shape)]
    (gpt/point (/ (+ (:x tl) (:x bl)) 2) (/ (+ (:y tl) (:y bl)) 2))))

(t/deftest ^:async a-rotation-handle-of-a-keyed-rotation-keys-it-about-the-pivot
  (let [file           (sizing-file #(-> (keys-of % :a :rotation 0 0)
                                         (cta/set-track-origin (thi/id :a) 0 0.5)))
        [state made]   (await (drag-turn file 1000 {:x 0 :y 0.5} 30))
        file'          (fths/get-file-from-state state)]
    (t/is (= [0 1000] (mapv first (values (page-timeline file') :a :rotation))))
    (t/is (close? 30 (second (last (values (page-timeline file') :a :rotation)))) "turned 30 there")
    (t/is (close? 0 (or (get-in (objects-of file') [(thi/id :a) :rotation]) 0)) "the layer itself stays")
    (t/is (close-points? (left-middle (shown file :a 1000)) (left-middle (shown file' :a 1000)))
          "about its pivot")
    (t/is (= 1 (count made)) "one commit")
    (t/is (nil? (dwa/gesture state)))))

(t/deftest ^:async a-rotation-handle-of-a-still-layer-turns-it-about-its-pivot-on-its-path
  (let [file           (sizing-file #(-> (keys-of % :a :x 100 200)
                                         (cta/set-track-origin (thi/id :a) 0 0.5)))
        [state made]   (await (drag-turn file 500 {:x 0 :y 0.5} 30))
        file'          (fths/get-file-from-state state)
        id             (thi/id :a)]
    (t/is (close? 30 (get-in (objects-of file') [id :rotation])) "the layer itself turns")
    (t/is (close-points? (gpt/point 100 120) (left-middle (get (objects-of file') id))) "about its pivot at rest")
    (t/is (contains? (:tags (last made)) ::dwa/keep-path) "its path kept")
    (t/is (empty? (values (page-timeline file') :a :rotation)) "no rotation keyframes")))

(t/deftest ^:async shift-snaps-a-turn-to-steps-of-15
  (let [file           (sizing-file #(keys-of % :a :rotation 0 0))
        [state _]      (await (drag-turn file 1000 {:x 0.5 :y 0.5} 37 :shift? true))]
    (t/is (close? 30 (second (last (values (page-timeline (fths/get-file-from-state state)) :a :rotation)))))))
