;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-pivot-test
  "The pivot in motion mode: edits that change a layer for its whole
  animation (a commit tagged `::dwa/keep-path`) move its X and Y
  keyframes along, so its path stays; a size typed in the design tab
  grows a layer about its pivot."
  (:require
   [app.common.data :as d]
   [app.common.files.changes :as cpc]
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.main.data.changes :as dch]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.transforms :as-alias dwt]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.state :as fths]
   [frontend-tests.helpers.wasm :as thw]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before (fn [] (thi/reset-idmap!) (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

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

;; A SIZE TYPED IN THE DESIGN TAB

(defn- sizing-file
  "Board A (400 by 300) with the rectangle :a, 100 by 40 at 100,100 (its
  middle at 150,120), and the board B with :c; `f` makes the timeline of
  board A."
  [f]
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                 (ths/add-sample-shape :a :type :rect :parent-label :board-a
                                       :x 100 :y 100 :width 100 :height 40)
                 (tho/add-frame :board-b :x 500 :y 0 :width 400 :height 300)
                 (ths/add-sample-shape :c :type :rect :parent-label :board-b
                                       :x 600 :y 100 :width 100 :height 40))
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

(def ^:private nested
  "The events of the design tab that emit those that change the timeline."
  #{::dwa/set-values-at-playhead ::dwa/record-at-playhead ::dwa/set-at-playhead})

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

(defn- resizes?
  "Whether `events` change a layer itself."
  [events]
  (some #(contains? #{::dwt/queue-sidebar-transform ::dwt/update-dimensions} (ptk/type %)) events))

(defn- objects-of
  [file]
  (:objects (thf/current-page file)))

(defn- posed
  "The box of `label` of `file` as `timeline` shows it at `time`, as it is
  without one."
  [timeline file label time]
  (let [objects (objects-of file)
        shape   (get objects (thi/id label))]
    (:selrect (if (some? timeline) (dwa/shape-at timeline objects shape time) shape))))

(defn- middle
  [rect]
  (gpt/point (+ (:x rect) (/ (:width rect) 2)) (+ (:y rect) (/ (:height rect) 2))))

(defn- close?
  [a b]
  (< (js/Math.abs (- a b)) 0.01))

(defn- close-points?
  [a b]
  (and (close? (:x a) (:x b)) (close? (:y a) (:y b))))

(defn- close-boxes?
  [a b]
  (every? #(close? (get a %) (get b %)) [:x :y :width :height]))

(t/deftest ^:async a-size-typed-where-it-is-keyed-grows-about-the-pivot
  (let [file   (sizing-file #(keys-of % :a :width 100 100))
        state  (workspace-state file 1000 :always false)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 200) state))
        tl     (await (timeline-after events state file))
        before (dwa/current-timeline state)]
    (t/is (not (resizes? events)) "the layer itself stays as it is")
    (t/is (= [[0 100] [1000 200]] (values tl :a :width)))
    (t/is (close-points? (middle (posed before file :a 1000)) (middle (posed tl file :a 1000)))
          "about its middle")
    (t/is (close? 200 (:width (posed tl file :a 1000))))
    (t/is (close-boxes? (posed before file :a 0) (posed tl file :a 0)) "the start as it was")))

(t/deftest ^:async a-pivot-in-the-corner-grows-the-size-to-the-right
  (let [file   (sizing-file #(-> (keys-of % :a :width 100 100)
                                 (cta/set-track-origin (thi/id :a) 0 0)))
        state  (workspace-state file 1000 :always false)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 200) state))
        box    (posed (await (timeline-after events state file)) file :a 1000)]
    (t/is (close-boxes? {:x 100 :y 100 :width 200 :height 40} box))))

(t/deftest ^:async a-size-typed-between-blender-keys-waits
  (let [file   (sizing-file #(keys-of % :a :width 100 100))
        state  (workspace-state file 500 :rec-only false)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 200) state))]
    (t/is (empty? (commits events)))
    (t/is (not (resizes? events)))
    (t/is (= {[(thi/id :a) :width nil] 200} (:slots (dwa/pending (updated state events)))))))

(t/deftest ^:async recording-keys-a-size-not-animated-yet
  (let [file   (sizing-file identity)
        state  (workspace-state file 500 :always true)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 200) state))
        tl     (await (timeline-after events state file))]
    (t/is (not (resizes? events)) "the layer as it is starts the animation")
    (t/is (= [[0 100] [500 200]] (values tl :a :width)))
    (t/is (close-boxes? (posed nil file :a 0) (posed tl file :a 0)))))

(t/deftest ^:async a-locked-proportion-keys-the-other-side-by-the-ratio-shown
  (let [file   (sizing-file #(-> (keys-of % :a :width 100 100)
                                 (keys-of :a :height 40 40)))
        file   (update-in file [:data :pages-index (thf/current-page-id file) :objects (thi/id :a)]
                          assoc :proportion-lock true :proportion 2.5)
        state  (workspace-state file 1000 :always false)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 200) state))
        tl     (await (timeline-after events state file))]
    (t/is (= [[0 100] [1000 200]] (values tl :a :width)))
    (t/is (= [[0 40] [1000 80]] (values tl :a :height)))))

(t/deftest ^:async recording-keys-a-typed-rotation-not-animated-yet
  (let [file   (sizing-file #(cta/set-track-origin % (thi/id :a) 0 0.5))
        state  (workspace-state file 500 :always true)
        others (fn [_] (throw (js/Error. "the layer itself turns")))
        events (await (emitted-deep (dwa/set-at-playhead [(thi/id :a)] [(thi/id :a)] :rotation 30 others
                                                         {:rec-keys? true})
                                    state))
        tl     (await (timeline-after events state file))]
    (t/is (= [[0 0] [500 30]] (values tl :a :rotation)))
    (t/is (close-boxes? (posed nil file :a 0) (posed tl file :a 0)))))

(defn- in-motion
  "`state` in motion mode on board A at `playhead`, `labels` selected."
  [state playhead labels]
  (-> state
      (update :workspace-layout (fnil conj #{}) :animation-timeline)
      (assoc :workspace-animation {:board-id (thi/id :board-a) :playhead playhead
                                   :keying :always :auto-keyframe? false})
      (assoc-in [:workspace-local :selected] (into (d/ordered-set) (map thi/id) labels))))

(defn- ^:async run-motion
  "`[state commits]` of a store of `file` in motion mode on board A at
  `playhead`, `labels` selected, once `events` ran."
  [file playhead labels events]
  (let [store   (fths/setup-store file)
        commits (atom [])]
    (->> (ptk/input-stream store)
         (rx/filter dch/commit?)
         (rx/subs! #(swap! commits conj (deref %))))
    (ptk/emit! store #(in-motion % playhead labels))
    (doseq [event events]
      (ptk/emit! store event))
    ;; the trailing flush of the size fields
    (await (js/Promise. (fn [resolve] (js/setTimeout resolve 150))))
    [@store @commits]))

(t/deftest ^:async a-size-not-animated-grows-the-layer-about-its-pivot-on-its-path
  (let [file     (sizing-file #(keys-of % :a :x 100 200))
        id       (thi/id :a)
        [state commits] (await (run-motion file 500 [:a] [(dwa/set-size-at-playhead [id] [id] :width 200)]))
        file'    (fths/get-file-from-state state)
        rest     (get-in (objects-of file') [id :selrect])
        commit   (last (filter #(seq (:redo-changes %)) commits))]
    (t/is (close-boxes? {:x 50 :y 100 :width 200 :height 40} rest) "50 more on each side")
    (t/is (contains? (:tags commit) ::dwa/keep-path))
    (t/testing "recorded, every X keyframe moves along and the path stays"
      (let [wstate (workspace-state file' 500 :always false)
            events (await (emitted (#'dwa/record-canvas-edit commit) wstate))
            tl     (await (timeline-after events wstate file'))
            before (dwa/current-timeline (workspace-state file 500 :always false))]
        (t/is (= [[0 50] [1000 150]] (values tl :a :x)))
        (doseq [time [0 500 1000]]
          (t/is (close-points? (middle (posed before file :a time)) (middle (posed tl file' :a time)))
                (str "the middle at " time)))))))

(t/deftest ^:async a-layer-of-another-board-grows-as-outside-motion-mode
  (let [file     (sizing-file identity)
        id       (thi/id :c)
        ;; the timeline is of the board of the first layer selected
        [state commits] (await (run-motion file 500 [:a :c]
                                           [(dwa/set-size-at-playhead [id] [(thi/id :a) id] :width 200)]))
        rest     (get-in (objects-of (fths/get-file-from-state state)) [id :selrect])]
    (t/is (close-boxes? {:x 600 :y 100 :width 200 :height 40} rest) "from its left")
    (t/is (not-any? #(contains? (:tags %) ::dwa/keep-path) commits))))

(t/deftest ^:async a-layer-its-auto-layout-places-grows-as-outside-motion-mode
  (let [file     (-> (sizing-file identity)
                     (ths/add-sample-shape :row :type :frame :parent-label :board-a
                                           :x 0 :y 200 :width 300 :height 60
                                           :layout :flex :layout-flex-dir :row)
                     (ths/add-sample-shape :f :type :rect :parent-label :row
                                           :x 0 :y 200 :width 50 :height 50))
        id       (thi/id :f)
        [state commits] (await (run-motion file 500 [:f]
                                           [(dwa/set-size-at-playhead [id] [id] :width 100)]))
        rest     (get-in (objects-of (fths/get-file-from-state state)) [id :selrect])]
    (t/is (close-boxes? {:x 0 :y 200 :width 100 :height 50} rest) "from its left")
    (t/is (not-any? #(contains? (:tags %) ::dwa/keep-path) commits))))

;; MOVING THE PIVOT

(defn- posed-points
  "The corners of `label` of `file` as its timeline of board A shows it
  at `time`."
  [file label time]
  (let [objects  (objects-of file)
        timeline (get-in (thf/current-page file) [:timelines (thi/id :board-a)])]
    (:points (dwa/shape-at timeline objects (get objects (thi/id label)) time))))

(defn- close-corners?
  [a b]
  (and (= (count a) (count b)) (every? true? (map close-points? a b))))

(defn- with-timeline
  "`file` with the timeline `timeline` on board A."
  [file timeline]
  (thf/apply-changes file (-> (pcb/empty-changes nil)
                              (pcb/with-page (thf/current-page file))
                              (pcb/set-timeline (thi/id :board-a) timeline))))

(t/deftest ^:async a-pivot-moved-at-rest-only-moves-the-pivot
  (let [file            (sizing-file #(keys-of % :a :rotation 0 90))
        [state made] (await (run-motion file 0 [:a] [(dwa/set-track-origin (thi/id :a) 0 0.5)]))
        file'           (fths/get-file-from-state state)]
    (t/is (= (get-in (objects-of file) [(thi/id :a) :selrect])
             (get-in (objects-of file') [(thi/id :a) :selrect]))
          "the layer stays")
    (t/is (= 1 (count made)) "the pivot alone")))

(t/deftest ^:async a-pivot-moved-where-the-layer-is-turned-keeps-it-there
  (let [file            (sizing-file #(keys-of % :a :rotation 0 90))
        id              (thi/id :a)
        [state made] (await (run-motion file 1000 [:a] [(dwa/set-track-origin id 0 0.5)]))
        file'           (fths/get-file-from-state state)
        moved           (first (filter #(some (fn [change] (= :mod-obj (:type change))) (:redo-changes %)) made))
        before          (get-in (objects-of file) [id :selrect])
        after           (get-in (objects-of file') [id :selrect])]
    (t/is (= {:x 0.0 :y 0.5} (get-in (thf/current-page file') [:timelines (thi/id :board-a) :tracks id :origin])))
    (t/is (not (close-points? before after)) "the layer at rest moves")
    (t/is (close-corners? (posed-points file :a 1000) (posed-points file' :a 1000))
          "where it is turned, it stays")
    (t/is (contains? (:tags moved) ::dwa/keep-path))
    (t/is (apply = (map :undo-group made)) "one undo step")
    (t/testing "recording, no X or Y keyframes"
      (let [wstate (workspace-state file' 1000 :always true)
            events (await (emitted (#'dwa/record-canvas-edit moved) wstate))]
        (t/is (empty? (commits events)))))))

(t/deftest ^:async a-pivot-moved-moves-the-path-along
  (doseq [keying [:always :rec-only]]
    (let [file            (sizing-file #(-> (keys-of % :a :rotation 0 90)
                                            (keys-of :a :x 100 200)
                                            (keys-of :a :y 100 100)))
          id              (thi/id :a)
          [state made] (await (run-motion file 1000 [:a] [(dwa/set-track-origin id 0 0.5)]))
          file'           (fths/get-file-from-state state)
          moved           (first (filter #(some (fn [change] (= :mod-obj (:type change))) (:redo-changes %)) made))
          dx              (- (get-in (objects-of file') [id :selrect :x]) 100)
          dy              (- (get-in (objects-of file') [id :selrect :y]) 100)
          wstate          (workspace-state file' 1000 keying false)
          events          (await (emitted (#'dwa/record-canvas-edit moved) wstate))
          tl              (await (timeline-after events wstate file'))
          file''          (with-timeline file' tl)]
      (t/is (= [0 1000] (mapv first (values tl :a :x))) (str "none added, " keying))
      (t/is (every? true? (map close? (mapv second (values tl :a :x)) [(+ 100 dx) (+ 200 dx)])))
      (t/is (every? true? (map close? (mapv second (values tl :a :y)) [(+ 100 dy) (+ 100 dy)])))
      (t/is (close-corners? (posed-points file :a 1000) (posed-points file'' :a 1000))
            "where it is turned, it stays"))))

(defn- shown-points
  "The corners of `label` of `file` as its timeline of board A shows it at
  `time`, as they are without one."
  [file label time]
  (let [objects  (:objects (thf/current-page file))
        timeline (get-in (thf/current-page file) [:timelines (thi/id :board-a)])
        shape    (get objects (thi/id label))]
    (:points (if (some? timeline) (dwa/shape-at timeline objects shape time) shape))))

;; WHAT IS SHOWN: A SCALED LAYER, A SIZE KEYED UNLIKE THE REST

(t/deftest ^:async a-size-typed-where-the-layer-is-scaled-is-the-size-shown
  (let [file     (sizing-file #(-> (keys-of % :a :scale-x 1 1.25)
                                   (keys-of :a :scale-y 1 1.25)))
        id       (thi/id :a)
        ;; 100 wide at rest, 125 shown at 1000
        [state made] (await (run-motion file 1000 [:a] [(dwa/set-size-at-playhead [id] [id] :width 150)]))
        file'    (fths/get-file-from-state state)
        tl       (get-in (thf/current-page file') [:timelines (thi/id :board-a)])
        commit   (last (filter #(seq (:redo-changes %)) made))]
    (t/is (close? 120 (get-in (objects-of file') [id :selrect :width])) "the layer itself, before its scale")
    (t/is (close? 150 (:width (posed tl file' :a 1000))) "the size typed shows")
    (t/is (contains? (:tags commit) ::dwa/keep-path))))

(t/deftest ^:async a-size-keyed-unlike-the-rest-takes-the-value-typed
  (let [file   (sizing-file #(keys-of % :a :width 100 150))
        state  (workspace-state file 1000 :always false)
        events (await (emitted-deep (dwa/set-size-at-playhead [(thi/id :a)] [(thi/id :a)] :width 190) state))
        tl     (await (timeline-after events state file))]
    (t/is (not (resizes? events)) "the layer itself stays as it is")
    (t/is (= [[0 100] [1000 190]] (values tl :a :width)))))

;; A ROTATION TYPED IN THE DESIGN TAB

(defn- left-middle
  "The middle of the left side of `label` as `file`'s timeline of board A
  shows it at `time`."
  [file label time]
  (let [[tl _ _ bl] (shown-points file label time)]
    (gpt/point (/ (+ (:x tl) (:x bl)) 2) (/ (+ (:y tl) (:y bl)) 2))))

(t/deftest ^:async a-rotation-typed-on-a-still-layer-turns-it-about-its-pivot-on-its-path
  (let [file     (sizing-file #(-> (keys-of % :a :x 100 200)
                                   (cta/set-track-origin (thi/id :a) 0 0.5)))
        id       (thi/id :a)
        others   (fn [_] (throw (js/Error. "turned as outside motion mode")))
        [state made] (await (run-motion file 500 [:a] [(dwa/set-rotation-at-playhead [id] [id] 30 others)]))
        file'    (fths/get-file-from-state state)
        commit   (last (filter #(seq (:redo-changes %)) made))]
    (t/is (close? 30 (get-in (objects-of file') [id :rotation])) "the layer itself turns")
    (t/is (contains? (:tags commit) ::dwa/keep-path))
    (t/testing "recorded, the path stays and the pivot with it"
      (let [wstate (workspace-state file' 500 :always false)
            events (await (emitted (#'dwa/record-canvas-edit commit) wstate))
            tl     (await (timeline-after events wstate file'))
            file'' (with-timeline file' tl)]
        (t/is (= [0 1000] (mapv first (values tl :a :x))) "no X keyframe added")
        (t/is (empty? (values tl :a :rotation)) "no rotation keyframe")
        (doseq [time [0 500 1000]]
          (t/is (close-points? (left-middle file :a time) (left-middle file'' :a time))
                (str "the pivot at " time)))))))

(t/deftest ^:async layers-turned-together-turn-each-about-its-pivot
  (let [file     (-> (sizing-file #(cta/set-track-origin % (thi/id :a) 0 0.5))
                     (ths/add-sample-shape :b :type :rect :parent-label :board-a
                                           :x 100 :y 200 :width 100 :height 40))
        [a b]    [(thi/id :a) (thi/id :b)]
        [state _] (await (run-motion file 0 [:a :b] [(dwa/turn-at-playhead {a 90 b 90})]))
        file'    (fths/get-file-from-state state)
        shape    #(get (objects-of file') %)]
    (t/is (close-points? (gpt/point 100 120) (let [[tl _ _ bl] (:points (shape a))]
                                               (gpt/point (/ (+ (:x tl) (:x bl)) 2) (/ (+ (:y tl) (:y bl)) 2))))
          ":a about the middle of its left side")
    (t/is (close-points? (gpt/point 150 220) (middle (:selrect (shape b)))) ":b about its middle")))
