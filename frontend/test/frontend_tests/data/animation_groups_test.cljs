;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.animation-groups-test
  "Groups in motion mode: a group shows around its layers as they are
  animated (`cltl/shown-shapes`, `dwa/shape-at`), turns and scales about
  where its own animation puts it (`cltl/turning-shape`), and an edit
  keeps the animation of what it carries along and of the groups it
  changes (`cta/edit-roles`)."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.changes :as cpc]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.logic.timelines :as cltl]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.common.types.modifiers :as ctm]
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

(defn- updated
  "`state` once the update of each of `events` has run."
  [state events]
  (reduce (fn [state event]
            (if (satisfies? ptk/UpdateEvent event)
              (ptk/update event state)
              state))
          state
          events))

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

;; AN EDIT OF A GROUP OR OF A LAYER IN IT (see `cta/edit-roles`)

(def ^:private geometry-attrs
  [:selrect :points :rotation :transform :transform-inverse :x :y :width :height :flip-x :flip-y])

(defn- regrouped
  "`objects` with the group `id` and those above it boxed around their
  layers again, as a commit leaves them."
  [objects id]
  (reduce (fn [objects gid]
            (assoc objects gid (gsh/update-group-selrect (get objects gid)
                                                         (keep objects (get-in objects [gid :shapes])))))
          objects
          (filter #(cfh/group-shape? objects %) (cons id (cfh/get-parent-ids objects id)))))

(defn- changed
  "`objects` of `file` once `label` changes by `modifiers` (its layers
  along), the groups above it boxed again."
  [file label modifiers]
  (let [id    (thi/id label)
        after (cltl/edited-objects (objects-of file) {id {:modifiers modifiers}})]
    (regrouped after (dm/get-in after [id :parent-id]))))

(defn- edited
  "`[file commit]`: `file` with the objects `after`, and the commit an edit
  on the canvas makes from its objects to them, tagged `tags`."
  ([file after] (edited file after #{}))
  ([file after tags]
   (let [before (objects-of file)
         ids    (filter #(and (contains? after %) (not= (get before %) (get after %))) (keys before))
         change (fn [objects id]
                  {:type :mod-obj :id id
                   :operations (mapv (fn [attr] {:type :set :attr attr :val (get-in objects [id attr])})
                                     geometry-attrs)})]
     [(assoc-in file [:data :pages-index (:id (thf/current-page file)) :objects] after)
      {:redo-changes (mapv #(change after %) ids)
       :undo-changes (mapv #(change before %) ids)
       :undo-group (random-uuid)
       :tags tags}])))

(defn- ^:async recorded
  "`[state timeline]` once `commit`, an edit on the canvas of `file` (the
  objects as it leaves them) with `label` selected, is recorded in motion
  mode at `playhead` keying `keying`, recording or not (`rec?`)."
  [file commit playhead keying rec? label]
  (let [state  (workspace-state file playhead keying rec? label)
        events (await (emitted (#'dwa/record-canvas-edit commit) state))
        tl     (await (timeline-after events state file))]
    [(updated state events) (or tl (page-timeline file))]))

(defn- posed
  "The corners of `label` of `objects` as `timeline` shows it at `time`."
  [objects timeline label time]
  (let [id (thi/id label)]
    (:points (get (cltl/shown-shapes {(thi/id :board-a) timeline} objects time :groups? false) id (get objects id)))))

(defn- near-points?
  [as bs]
  (and (= (count as) (count bs))
       (every? (fn [[p q]] (and (close? (:x p) (:x q)) (close? (:y p) (:y q)))) (map vector as bs))))

(defn- moved-points
  [points dx dy]
  (map #(gpt/add % (gpt/point dx dy)) points))

(t/deftest ^:async dragging-a-still-group-carries-its-animated-layers
  (let [file          (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))
        [state tl]    (await (recorded file' commit 500 :always false :g))]
    (t/is (= [[0 160] [1000 260]] (values tl :a :x)) "its X keyframes moved along, none added")
    (t/is (nil? (dwa/pending state)) "nothing pending")
    (doseq [time [0 500 1000]]
      (t/is (near-points? (moved-points (posed (objects-of file) (page-timeline file) :a time) 60 0)
                          (posed (objects-of file') tl :a time))
            (str "moved along at " time)))))

(t/deftest ^:async recording-a-group-keys-it-and-carries-its-layers
  (let [file           (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))
        [_ tl]         (await (recorded file' commit 500 :always true :g))]
    (t/is (= [[0 100] [500 160]] (values tl :g :x)) "the group keyed")
    (t/is (= [[0 160] [1000 260]] (values tl :a :x)) "its layer carried, not keyed")
    (t/is (near-points? (posed (objects-of file) (page-timeline file) :a 0) (posed (objects-of file') tl :a 0))
          "as it was at the start")
    (t/is (near-points? (moved-points (posed (objects-of file) (page-timeline file) :a 500) 60 0)
                        (posed (objects-of file') tl :a 500))
          "moved at the playhead")))

(t/deftest ^:async a-group-edited-between-blender-keys-comes-back-once-the-playhead-moves
  (let [file           (group-file #(keys-of % :g :x 100 100))
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))
        [state tl]     (await (recorded file' commit 500 :rec-only false :g))]
    (t/is (= {[(thi/id :g) :x nil] 160} (:slots (dwa/pending state))) "the group waits")
    (t/is (= [[0 100] [1000 100]] (values tl :g :x)))
    (doseq [time [0 500 1000]]
      (t/is (near-points? (posed (objects-of file) (page-timeline file) :a time) (posed (objects-of file') tl :a time))
            (str "the pending move dropped, as before at " time)))))

(t/deftest ^:async a-layer-moved-in-an-animated-group-leaves-the-others-where-they-play
  (let [file           (group-file #(keys-of % :g :x 100 150))
        ;; :b to the left of :a: the box of the group starts 100 more to the left
        [file' commit] (edited file (changed file :b (ctm/move-modifiers (gpt/point -300 30))))
        [_ tl]         (await (recorded file' commit 500 :always false :b))]
    (t/is (= [[0 0] [1000 50]] (values tl :g :x)) "no key for the group, its X with its box")
    (doseq [time [0 500 1000]]
      (t/is (near-points? (posed (objects-of file) (page-timeline file) :a time) (posed (objects-of file') tl :a time))
            (str "its sibling where it was at " time)))))

(t/deftest ^:async a-layer-deleted-from-an-animated-group-leaves-the-others-where-they-play
  (let [file           (group-file #(keys-of % :g :x 100 150))
        objects        (objects-of file)
        g              (thi/id :g)
        ;; without :a, the box of the group starts at :b
        after          (-> objects
                           (dissoc (thi/id :a))
                           (update-in [g :shapes] (partial filterv #(not= (thi/id :a) %)))
                           (regrouped g))
        [file' commit] (edited file after)
        [_ tl]         (await (recorded file' commit 500 :always false :a))]
    (t/is (= [[0 300] [1000 350]] (values tl :g :x)) "its X with its box")
    (doseq [time [0 500 1000]]
      (t/is (near-points? (posed objects (page-timeline file) :b time) (posed (objects-of file') tl :b time))
            (str "its sibling where it was at " time)))))

(t/deftest ^:async turning-a-still-group-turns-its-animated-layers-along
  (let [file           (group-file #(-> (keys-of % :a :rotation 0 30)))
        group          (get (objects-of file) (thi/id :g))
        center         (gsh/shape->center group)
        [file' commit] (edited file (changed file :g (ctm/rotation-modifiers group center 90)) #{::dwa/keep-path})
        [_ tl]         (await (recorded file' commit 500 :always false :g))]
    (t/is (= [[0 90] [1000 120]] (values tl :a :rotation)))
    (doseq [time [0 500 1000]]
      (t/is (near-points? (map #(gpt/rotate % center 90) (posed (objects-of file) (page-timeline file) :a time))
                          (posed (objects-of file') tl :a time))
            (str "turned along at " time)))))

(t/deftest ^:async the-changes-pending-of-a-layer-carried-go-along
  (let [file           (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))
        state          (-> (workspace-state file' 500 :rec-only false :g)
                           (assoc-in [:workspace-animation :pending]
                                     {:board-id (thi/id :board-a) :time 500 :slots {[(thi/id :a) :x nil] 175}}))
        events         (await (emitted (#'dwa/record-canvas-edit commit) state))]
    (t/is (= {[(thi/id :a) :x nil] 235} (:slots (dwa/pending (updated state events)))))))

(defn- ^:async run-motion
  "`[state commits]` of a store of `file` in motion mode on board A at
  `playhead`, :g selected, once `event` ran."
  [file playhead event]
  (let [store   (fths/setup-store file)
        commits (atom [])]
    (->> (ptk/input-stream store)
         (rx/filter dch/commit?)
         (rx/subs! #(swap! commits conj (deref %))))
    ;; the layers of a group resized along, which the mocks of render-wasm
    ;; leave out
    (ptk/emit! store #(-> (in-motion % playhead :always [:g])
                          (update :features disj "render-wasm/v1")))
    (ptk/emit! store event)
    ;; the trailing flush of the size fields
    (await (js/Promise. (fn [resolve] (js/setTimeout resolve 150))))
    [@store @commits]))

(t/deftest ^:async a-width-typed-for-a-still-group-scales-it-with-its-animated-layers
  (let [file            (group-file)
        g               (thi/id :g)
        [state commits] (await (run-motion file 1000 (dwa/set-size-at-playhead [g] [g] :width 400)))
        file'           (fths/get-file-from-state state)
        commit          (last (filter #(seq (:redo-changes %)) commits))
        events          (await (emitted (#'dwa/record-canvas-edit commit) state))
        tl              (await (timeline-after events state file'))
        box             (:selrect (canvas file' tl :g 1000))]
    (t/is (= [[0 -50] [1000 150]] (mapv (fn [[t v]] [t (js/Math.round v)]) (values tl :a :x)))
          ":a scaled along about the pivot of the group")
    (t/is (close? 400 (:width box)) "the box shown as wide as typed")
    (t/is (close? 150 (:x box)) "about the pivot of the group, at 250")))

;; AN EDIT OUTSIDE MOTION MODE (see `dwa/start-design-edits`)

(defn- design-state
  "Design mode (no timeline dock) with `selected` (labels) selected."
  [file & selected]
  (-> (workspace-state file 0 :always false :g)
      (assoc :workspace-layout #{})
      (assoc-in [:workspace-local :selected] (into #{} (map thi/id) selected))))

(defn- ^:async carried-out-of-motion-mode
  "`[commits timeline]`: the commits `commit`, an edit of `file` (the
  objects as it leaves them), makes outside motion mode with `state`,
  and the timeline of board A once they are applied."
  [file commit state]
  (let [events  (await (emitted (#'dwa/carry-design-edit commit) state))
        commits (filter #(= ::dch/commit-changes (ptk/type %)) events)
        done    (await (js/Promise.all (into-array (map #(emitted % state) commits))))
        tl      (await (timeline-after events state file))]
    [(into [] (comp (mapcat identity) (map deref)) done) (or tl (page-timeline file))]))

(t/deftest ^:async moving-a-group-outside-motion-mode-carries-its-animated-layers
  (let [file           (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 20))))
        [commits tl]   (await (carried-out-of-motion-mode file' commit (design-state file' :g)))]
    (t/is (= [[0 160] [1000 260]] (values tl :a :x)) "its X keyframes moved along")
    (t/is (= [(:undo-group commit)] (mapv :undo-group commits)) "one undo step with the edit")
    (doseq [time [0 500 1000]]
      (t/is (near-points? (moved-points (posed (objects-of file) (page-timeline file) :a time) 60 20)
                          (posed (objects-of file') tl :a time))
            (str "moved along at " time)))))

(t/deftest ^:async moving-an-animated-layer-outside-motion-mode-moves-its-animation
  (let [file           (group-file #(keys-of % :g :rotation 0 45))
        [file' commit] (edited file (changed file :a (ctm/move-modifiers (gpt/point -40 0))))
        [_ tl]         (await (carried-out-of-motion-mode file' commit (design-state file' :a)))
        group          #(get (objects-of %) (thi/id :g))]
    (t/is (= [[0 60] [1000 160]] (values tl :a :x)))
    (t/is (= [[0 0] [1000 45]] (values tl :g :rotation)) "the group around it keeps its turn")
    (t/is (gpt/close? (cta/pivot-point (page-timeline file) (group file))
                      (cta/pivot-point tl (group file')))
          "and its pivot")))

(t/deftest ^:async an-edit-in-motion-mode-or-of-nothing-selected-carries-nothing-here
  (let [file           (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))]
    (t/is (empty? (await (emitted (#'dwa/carry-design-edit commit)
                                  (assoc (design-state file' :g) :workspace-layout #{:animation-timeline}))))
          "motion mode records it at the playhead")
    (t/is (empty? (await (emitted (#'dwa/carry-design-edit commit) (design-state file'))))
          "a plugin, say")))

(t/deftest ^:async the-edits-outside-motion-mode-are-those-of-the-user
  (let [file           (group-file)
        [file' commit] (edited file (changed file :g (ctm/move-modifiers (gpt/point 60 0))))
        stream         (rx/subject)
        seen           (atom [])
        commit-of      #(dch/commit (merge {:file-id (:id file') :source :local :save-undo? true
                                            :features #{} :tags #{}}
                                           commit %))
        sub            (rx/sub! (ptk/watch (dwa/start-design-edits) (design-state file' :g) stream)
                                #(swap! seen conj (ptk/type %)))]
    (rx/push! stream (commit-of {}))
    (rx/push! stream (commit-of {:source :remote}))
    (rx/push! stream (commit-of {:save-undo? false}))
    (rx/push! stream (commit-of {:tags #{::dwa/keep-path}}))
    (rx/push! stream (dwa/stop-design-edits))
    (rx/push! stream (commit-of {}))
    (rx/dispose! sub)
    (t/is (= [::dwa/carry-design-edit] @seen))))
