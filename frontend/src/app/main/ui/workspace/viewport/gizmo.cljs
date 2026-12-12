;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.viewport.gizmo
  "The 3D gizmo on the canvas (Penpot Motion, see `app.common.geom.tilt`):
  three rings about the pivot of the selected layers, each turning them
  about one axis as it is dragged along it (red `:rotate-x`, green
  `:rotate-y`, blue `:rotation`, the turn in the plane), an arrow that
  moves them in depth (`:translate-z`), the pivot of a layer (the point
  its 3D rotation turns it about, `:tilt-origin`; in motion mode the one
  its animations turn it about) and the vanishing point of its board.
  With Shift in steps (15°, 10 px; the pivot to the edges and the
  middle). A drag is one undo step; in motion mode an animated value
  takes the one at the playhead. Several layers turn by the same amount,
  each about its own pivot.

  It shows for layers in 3D, and for any layer while the layout flag
  `:gizmo` is on (see `shown-parts`)."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes.transforms :as gtr]
   [app.common.geom.tilt :as gtl]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.common.uuid :as uuid]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.undo :as dwu]
   [app.main.store :as st]
   [app.main.ui.workspace.viewport.touch :as vtouch]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [app.util.keyboard :as kbd]
   [app.util.touch :as touch]
   [cuerdas.core :as str]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ring-radius
  "How big the rings are on screen, px."
  56)

(defn- shown-radius
  "How big the rings are on screen, px: bigger for a finger."
  []
  (if (touch/touch-ui?) (* 1.4 ring-radius) ring-radius))

(def ^:private degrees-per-px
  "How far a drag of a px along a ring turns it, as the 3D tool's pad."
  0.6)

(def ^:private angle-step 15)
(def ^:private depth-step 10)

(def ^:private edge-on-ratio
  "How thin a ring shows at most, across against along, to count as seen
  edge on (see `edge-on?`)."
  0.15)

(def depth-direction
  "The way on screen the arrow of the depth points, towards the viewer
  (down to the right): the axis of depth itself points at the viewer,
  a dot near the vanishing point."
  [0.7071067811865476 0.7071067811865476])

(def ^:private axis-attr
  {:x :rotate-x :y :rotate-y :z :rotation})

;; the gestures

(defn shown-parts
  "What of the gizmo shows for the selected `shapes` (as they show) and
  the board the first of them is seen with, `board` (see `seen-board`):
  `:rings` (and the arrow of the depth) unless they are all locked, when
  one leaves the plane or `always?` (the layout flag `:gizmo`); `:pivot`
  too for one layer (in motion mode, `motion?`, the pivot of its
  animations); `:vanishing-point` when there is such a board and it is
  not locked."
  [shapes board always? _motion?]
  (let [free  (remove :blocked shapes)
        rings (and (seq free) (or always? (some gtl/three-d? free)))]
    (cond-> #{}
      rings                                         (conj :rings)
      (and rings (= 1 (count shapes)))              (conj :pivot)
      (and (some? board) (not (:blocked board)))    (conj :vanishing-point))))

(defn edge-on?
  "Whether the ring `runs` (see `gtl/gizmo`) shows nearly as a line: its
  points spread across it less than `edge-on-ratio` of along it."
  [runs]
  (let [pts (into [] cat runs)
        n   (count pts)]
    (or (< n 3)
        (let [mx  (/ (reduce + (map :x pts)) n)
              my  (/ (reduce + (map :y pts)) n)
              sxx (reduce + (map #(let [d (- (:x %) mx)] (* d d)) pts))
              syy (reduce + (map #(let [d (- (:y %) my)] (* d d)) pts))
              sxy (reduce + (map #(* (- (:x %) mx) (- (:y %) my)) pts))
              half (/ (+ sxx syy) 2)
              disc (mth/sqrt (max 0 (- (* half half) (- (* sxx syy) (* sxy sxy)))))
              along (+ half disc)
              across (max 0 (- half disc))]
          (or (mth/almost-zero? along)
              (< (mth/sqrt (/ across along)) edge-on-ratio))))))

(defn ring-direction
  "The unit way `[x y]` the point of the ring `runs` nearest to `grab`
  moves on screen as the value of the ring grows; of a ring seen nearly
  edge on (see `edge-on?`), which turns about an axis across the screen,
  the way its point nearest the viewer moves. Nil when it does not move
  on screen."
  [runs grab]
  (let [indexed (for [[ri run] (d/enumerate runs)
                      [pi p]   (d/enumerate run)]
                  [ri pi p])]
    (when (seq indexed)
      (let [[ri pi _] (if (edge-on? runs)
                        (apply max-key #(:z (nth % 2) 0) indexed)
                        (apply min-key #(let [p (nth % 2)]
                                          (mth/hypot (- (:x p) (:x grab)) (- (:y p) (:y grab))))
                               indexed))
            run (nth runs ri)
            a   (nth run (max 0 (dec pi)))
            b   (nth run (min (dec (count run)) (inc pi)))
            dx  (- (:x b) (:x a))
            dy  (- (:y b) (:y a))
            l   (mth/hypot dx dy)]
        (when (> l 1e-9)
          [(/ dx l) (/ dy l)])))))

(defn- segment-distance
  [p a b]
  (let [ax (:x a) ay (:y a)
        dx (- (:x b) ax) dy (- (:y b) ay)
        l2 (+ (* dx dx) (* dy dy))
        t  (if (zero? l2) 0 (mth/clamp (/ (+ (* (- (:x p) ax) dx) (* (- (:y p) ay) dy)) l2) 0 1))]
    (mth/hypot (- (:x p) (+ ax (* t dx))) (- (:y p) (+ ay (* t dy))))))

(defn nearest-ring
  "The ring of `rings` (axis → runs, see `gtl/gizmo`) nearest to `point`:
  where rings meet or pass near each other, the one the pointer is on, not
  the one drawn last."
  [rings point]
  (let [distance (fn [runs]
                   (reduce min ##Inf (for [run runs [a b] (partition 2 1 run)]
                                       (segment-distance point a b))))]
    (when (seq rings)
      (key (apply min-key #(distance (val %)) rings)))))

(defn clockwise?
  "Whether the ring `runs` goes round clockwise on screen (y down) as its
  value grows."
  [runs]
  (pos? (reduce (fn [s [a b]] (+ s (- (* (:x a) (:y b)) (* (:x b) (:y a)))))
                0
                (mapcat #(partition 2 1 %) runs))))

(defn swept-degrees
  "The angle, degrees, `from` turns to `to` about `pivot` on screen,
  clockwise (y down), within ±180."
  [pivot from to]
  (let [a (mth/atan2 (- (:y from) (:y pivot)) (- (:x from) (:x pivot)))
        b (mth/atan2 (- (:y to) (:y pivot)) (- (:x to) (:x pivot)))
        d (mth/degrees (- b a))]
    (cond
      (> d 180)  (- d 360)
      (< d -180) (+ d 360)
      :else      d)))

(defn ring-turn
  "How far, degrees, a drag turns the ring `axis`: the ring in the plane
  (`:z`) by the angle the pointer went round its pivot (`swept`, see
  `swept-degrees`) the way it goes round (`clockwise?`), unless it shows
  edge on (`edge-on?`); a ring by the move `dx` `dy` (screen px) along
  the way it goes (`direction`, see `ring-direction`), 0.6° a px; with no
  such way as the pad of the 3D tool: across about Y, down about X back."
  [axis {:keys [swept clockwise? edge-on? direction dx dy]}]
  (cond
    (and (= :z axis) (not edge-on?) (some? swept))
    (if clockwise? swept (- swept))

    (some? direction)
    (* degrees-per-px (+ (* (nth direction 0) dx) (* (nth direction 1) dy)))

    (= :x axis) (- (* degrees-per-px dy))
    :else       (* degrees-per-px dx)))

(defn- stepped
  [value step snap?]
  (if snap?
    (* step (mth/round (/ value step)))
    (mth/precision value 1)))

(defn turned-values
  "The values of the layers of `starts` (id → value as the drag began)
  once the drag moved the one the gizmo shows, `first-id`, by `raw`: each
  by the same amount, the first landing on a step of `step` with `snap?`,
  to a tenth."
  [starts first-id raw step snap?]
  (let [v0    (get starts first-id 0)
        delta (- (stepped (+ v0 raw) step snap?) v0)]
    (update-vals starts #(mth/precision (+ % delta) 1))))

(defn depth-move
  "How far, px of the page, a drag of `dx` `dy` (px of the page) moves a
  layer towards the viewer: along the arrow of the depth (see
  `depth-direction`)."
  [dx dy]
  (+ (* (nth depth-direction 0) dx) (* (nth depth-direction 1) dy)))

(defn pivot-fractions
  "The fractions of the box of `shape` of `objects` whose point shows at
  `point` (see `gtl/plane-point`), each between 0 and 1, with `snap?` at
  an edge or the middle; nil where no point of it shows."
  [objects shape point snap?]
  (when-let [p (gtl/plane-point objects shape point)]
    (let [p  (gpt/transform p (gtr/inverse-transform-matrix shape))
          sr (:selrect shape)]
      (when (and (pos? (:width sr)) (pos? (:height sr)))
        (let [fit (fn [v] (let [v (mth/clamp v 0 1)]
                            (if snap? (/ (mth/round (* v 2)) 2) (mth/precision v 3))))]
          [(fit (/ (- (:x p) (:x sr)) (:width sr)))
           (fit (/ (- (:y p) (:y sr)) (:height sr)))])))))

(defn untilted
  "`shape` without its own 3D rotation: the plane its tilt origin stays in
  (see `gtl/tilt-origin`), whatever it turns by."
  [shape]
  (dissoc shape :rotate-x :rotate-y :tilt-pivot))

(defn tilt-origin-point
  "The point `shape` turns about in 3D at rest (see `gtl/tilt-origin`),
  flat (page)."
  [shape]
  (let [[fx fy] (gtl/tilt-origin shape)]
    (cta/origin-point shape {:x fx :y fy})))

(defn rotation-events
  "The events that turn the layers of `values` (id → turn in the plane,
  `:rotation`) there from `applied` (id → turn they have now): in motion
  mode (`motion?`) each by its own turn as motion mode turns them (see
  `dwa/turn-at-playhead`): an animated turn takes its value at the
  playhead, a still layer turns about its pivot with its path kept;
  outside it they turn by the same amount about `center` (the point a
  single layer tilts about, where the gizmo shows it), else about their
  middles."
  ([values applied motion? timeline]
   (rotation-events values applied motion? timeline nil))
  ([values applied motion? _timeline center]
   (if motion?
     (let [deltas (into {}
                        (keep (fn [[id value]]
                                (let [delta (- value (get applied id value))]
                                  (when-not (mth/almost-zero? delta) [id delta]))))
                        values)]
       (if (seq deltas) [(dwa/turn-at-playhead deltas)] []))
     (let [ids   (vec (keys values))
           delta (when (seq ids)
                   (- (get values (first ids)) (get applied (first ids))))]
       (cond-> []
         (and (some? delta) (not (mth/almost-zero? delta)))
         (conj (dw/increase-rotation ids delta (cond-> {:delta? true}
                                                 (some? center) (assoc :center center)))))))))

;; what it is drawn with

(defn seen-board
  "The board whose vanishing point the canvas shows for `shape` of
  `objects`: `shape`, a board that sees layers in 3D, or the board of
  `shape` in 3D; none for an orthographic one, which sees without
  perspective."
  [objects shape]
  (let [board (if (cfh/frame-shape? shape)
                (when (some #(let [child (get objects %)]
                               (and (= (:id shape) (:frame-id child)) (gtl/three-d? child)))
                            (cfh/get-children-ids objects (:id shape)))
                  shape)
                (when (gtl/three-d? shape)
                  (let [board (get objects (:frame-id shape))]
                    (when (and (cfh/frame-shape? board) (not= uuid/zero (:id board)))
                      board))))]
    (when-not (true? (:orthographic board))
      board)))

(defn- selection-middle
  "The middle of the box `shapes` of `objects` show in."
  [objects shapes]
  (let [pts (into [] (mapcat #(or (gtl/projected-points objects %) (:points %))) shapes)]
    (when (seq pts)
      (let [xs (map :x pts)
            ys (map :y pts)]
        (gpt/point (/ (+ (apply min xs) (apply max xs)) 2)
                   (/ (+ (apply min ys) (apply max ys)) 2))))))

(defn- moved-runs
  [runs dx dy]
  (mapv (fn [run] (mapv #(assoc % :x (+ (:x %) dx) :y (+ (:y %) dy)) run)) runs))

(defn- front-parts
  "The run `run` in parts nearer the viewer than its pivot and farther,
  `{:front? :points}`, meeting where one ends."
  [run]
  (reduce (fn [parts [a b]]
            (let [front? (and (:front? a) (:front? b))
                  part   (peek parts)]
              (if (and (some? part) (= front? (:front? part)))
                (conj (pop parts) (update part :points conj b))
                (conj parts {:front? front? :points [a b]}))))
          []
          (partition 2 1 run)))

(defn- points-attr
  [points]
  (str/join " " (map #(dm/str (:x %) "," (:y %)) points)))

(defn- event->page
  "The point of the page under the pointer of `event`, on an element of
  the canvas."
  [^js event]
  (let [^js target (dom/get-current-target event)
        ^js svg    (or (.-ownerSVGElement target) target)
        ^js ctm    (.getScreenCTM target)]
    (if (and (some? ctm) (some? svg))
      (let [^js pt (.createSVGPoint svg)]
        (set! (.-x pt) (.-clientX event))
        (set! (.-y pt) (.-clientY event))
        (let [^js p (.matrixTransform pt (.inverse ctm))]
          (gpt/point (.-x p) (.-y p))))
      (gpt/point (.-clientX event) (.-clientY event)))))

(def ^:private ref:timeline
  (l/derived dwa/current-timeline st/state))

(def ^:private ref:active-board
  (l/derived dwa/active-board-id st/state))

(defn- use-drag
  "Pointer handlers of a part of the gizmo: `on-start` with the part (its
  `data-part`, see `pick`) and the point of the page it is grabbed at,
  then `on-move` with the point the pointer is at and whether Shift is
  down, in one undo step; `on-end` once it lets go. `pick` takes the part
  under the pointer and the point and gives the part it grabs (the
  nearest ring); `on-hover` the part a pointer that is not dragging is
  over, nil once it leaves."
  [on-start on-move on-end pick on-hover]
  (let [drag-ref (mf/use-ref nil)

        ;; the end of a drag, once, whoever hears it first: the part it
        ;; grabbed, the window (the part can go from under the pointer: a
        ;; ring of a layer turned flat), a move with no button down, or
        ;; the gizmo going
        on-pointer-up
        (mf/use-fn
         (mf/deps on-end)
         (fn [_]
           (when-let [{:keys [undo-id unlisten]} (mf/ref-val drag-ref)]
             (mf/set-ref-val! drag-ref nil)
             (unlisten)
             (on-end)
             (st/emit! (dwu/commit-undo-transaction undo-id)))))

        on-pointer-down
        (mf/use-fn
         (mf/deps on-start pick on-pointer-up)
         (fn [event]
           (when (zero? (.-button event))
             (dom/stop-propagation event)
             (dom/prevent-default event)
             (let [native  (dom/event->native-event event)
                   target  (dom/get-current-target event)
                   undo-id (js/Symbol)
                   ended   (fn [_] (on-pointer-up nil))]
               (cond
                 ;; a tap: its press comes once the finger lifted (see
                 ;; `vtouch/replay!`), with no pointer to capture and no
                 ;; drag to end, whose undo step would stay open; what is
                 ;; under it hears none of it
                 (vtouch/lifted-replay? native)
                 (vtouch/take-replay! native)

                 ;; a drag ends once the pointer is let go
                 (not (dom/capture-pointer event target))
                 nil

                 :else
                 (do
                   (.addEventListener js/window "pointerup" ended)
                   (.addEventListener js/window "pointercancel" ended)
                   (mf/set-ref-val! drag-ref
                                    {:undo-id undo-id
                                     :unlisten (fn []
                                                 (.removeEventListener js/window "pointerup" ended)
                                                 (.removeEventListener js/window "pointercancel" ended))})
                   (st/emit! (dwu/start-undo-transaction undo-id))
                   (let [point (event->page event)]
                     (on-start (pick (keyword (dom/get-data target "part")) point) point))))))))

        on-pointer-move
        (mf/use-fn
         (mf/deps on-move pick on-hover on-pointer-up)
         (fn [event]
           (when (and (some? (mf/ref-val drag-ref)) (zero? (.-buttons event)))
             (on-pointer-up nil))
           (if (some? (mf/ref-val drag-ref))
             (on-move (event->page event) (kbd/shift? event))
             (let [target (dom/get-current-target event)]
               (on-hover (pick (keyword (dom/get-data target "part")) (event->page event)))))))

        on-pointer-leave
        (mf/use-fn
         (mf/deps on-hover)
         (fn [_]
           (when (nil? (mf/ref-val drag-ref))
             (on-hover nil))))]

    ;; a drag the gizmo leaves (its layers unselected) ends, its undo step
    ;; closed (`on-end` holds no state that changes)
    (mf/with-effect []
      #(on-pointer-up nil))

    {:on-pointer-down on-pointer-down
     :on-pointer-move on-pointer-move
     :on-pointer-leave on-pointer-leave
     :on-pointer-up on-pointer-up
     :on-lost-pointer-capture on-pointer-up}))

(mf/defc ring*
  "The ring `axis` of the gizmo, its `runs` (see `gtl/gizmo`) in `color`:
  the half behind its pivot fainter, thicker while `active`."
  {::mf/private true}
  [{:keys [axis runs color zoom active handlers]}]
  (let [width  (/ (if active 4 3) zoom)
        halo   (+ width (/ 2 zoom))
        hit    (/ (* 12 (touch/grab-scale)) zoom)
        part   (name axis)
        title  (case axis
                 :x (tr "workspace.viewport.gizmo.ring-x")
                 :y (tr "workspace.viewport.gizmo.ring-y")
                 (tr "workspace.viewport.gizmo.ring-z"))]
    [:g {:data-testid (dm/str "gizmo-ring-" part)}
     (for [[i run] (d/enumerate runs)]
       [:g {:key i}
        (for [[j {:keys [front? points]}] (d/enumerate (front-parts run))]
          [:g {:key j :opacity (if front? 1 0.45)}
           [:polyline {:points (points-attr points)
                       :fill "none"
                       :stroke "var(--app-white)"
                       :stroke-opacity 0.8
                       :stroke-width halo
                       :stroke-linecap "round"
                       :pointer-events "none"}]
           [:polyline {:points (points-attr points)
                       :fill "none"
                       :stroke color
                       :stroke-width width
                       :stroke-linecap "round"
                       :pointer-events "none"}]])
        [:polyline {:points (points-attr run)
                    :fill "none"
                    :stroke "transparent"
                    :stroke-width hit
                    :data-part part
                    :style {:cursor "grab"}
                    :on-pointer-leave (:on-pointer-leave handlers)
                    :on-pointer-down (:on-pointer-down handlers)
                    :on-pointer-move (:on-pointer-move handlers)
                    :on-pointer-up (:on-pointer-up handlers)
                    :on-lost-pointer-capture (:on-lost-pointer-capture handlers)}
         [:title title]]])]))

(mf/defc depth-arrow*
  "The arrow that moves the layers in depth (see `depth-direction`), out
  of the rings about `pivot`."
  {::mf/private true}
  [{:keys [pivot radius zoom active handlers]}]
  (let [[ux uy] depth-direction
        from    (/ (+ radius 8) zoom)
        to      (/ (+ radius 40) zoom)
        head    (/ 10 zoom)
        width   (/ (if active 4 3) zoom)
        x1      (+ (:x pivot) (* ux from))
        y1      (+ (:y pivot) (* uy from))
        x2      (+ (:x pivot) (* ux to))
        y2      (+ (:y pivot) (* uy to))
        color   "var(--color-accent-tertiary)"]
    [:g {:data-testid "gizmo-depth"}
     [:line {:x1 x1 :y1 y1 :x2 x2 :y2 y2
             :stroke "var(--app-white)"
             :stroke-opacity 0.8
             :stroke-width (+ width (/ 2 zoom))
             :stroke-linecap "round"
             :pointer-events "none"}]
     [:line {:x1 x1 :y1 y1 :x2 x2 :y2 y2
             :stroke color
             :stroke-width width
             :stroke-linecap "round"
             :pointer-events "none"}]
     [:polygon {:points (points-attr [{:x (+ x2 (* ux head)) :y (+ y2 (* uy head))}
                                      {:x (+ x2 (* uy head 0.6)) :y (- y2 (* ux head 0.6))}
                                      {:x (- x2 (* uy head 0.6)) :y (+ y2 (* ux head 0.6))}])
                :fill color
                :stroke "var(--app-white)"
                :stroke-opacity 0.8
                :stroke-width (/ 1 zoom)
                :pointer-events "none"}]
     [:line {:x1 x1 :y1 y1 :x2 (+ x2 (* ux head)) :y2 (+ y2 (* uy head))
             :stroke "transparent"
             :stroke-width (/ (* 14 (touch/grab-scale)) zoom)
             :data-part "depth"
             :style {:cursor "nwse-resize"}
             :on-pointer-leave (:on-pointer-leave handlers)
             :on-pointer-down (:on-pointer-down handlers)
             :on-pointer-move (:on-pointer-move handlers)
             :on-pointer-up (:on-pointer-up handlers)
             :on-lost-pointer-capture (:on-lost-pointer-capture handlers)}
      [:title (tr "workspace.viewport.gizmo.depth")]]]))

(mf/defc pivot-dot*
  "The pivot of the layer at `point`, that moves as it is dragged: the one
  its 3D rotation turns it about (see `dwa/set-tilt-origin`), or with
  `motion?` the one its animations turn it about (see
  `dwa/set-track-origin`)."
  {::mf/private true}
  [{:keys [point zoom handlers motion?]}]
  [:circle {:cx (:x point)
            :cy (:y point)
            :r (/ (* 5 (touch/grab-scale)) zoom)
            :fill "var(--app-white)"
            :stroke "var(--color-accent-tertiary)"
            :stroke-width (/ 1.5 zoom)
            :data-part "pivot"
            :data-testid "gizmo-pivot"
            :style {:cursor "move"}
            :on-pointer-down (:on-pointer-down handlers)
            :on-pointer-move (:on-pointer-move handlers)
            :on-pointer-up (:on-pointer-up handlers)
            :on-lost-pointer-capture (:on-lost-pointer-capture handlers)}
   [:title (if motion?
             (tr "workspace.viewport.gizmo.pivot")
             (tr "workspace.viewport.gizmo.tilt-origin"))]])

(mf/defc vanishing-point*
  "The vanishing point of `board` as a crosshair that moves it as it is
  dragged (see `dwa/move-vanishing-point`)."
  {::mf/private true}
  [{:keys [board zoom handlers]}]
  (let [point (gtl/vanishing-point board)
        x     (dm/get-prop point :x)
        y     (dm/get-prop point :y)
        arm   (/ 10 zoom)
        width (/ 1.5 zoom)
        color "var(--color-accent-tertiary)"]
    [:g {:data-testid "vanishing-point"}
     [:line {:x1 (- x arm) :y1 y :x2 (+ x arm) :y2 y
             :stroke color :stroke-width width :pointer-events "none"}]
     [:line {:x1 x :y1 (- y arm) :x2 x :y2 (+ y arm)
             :stroke color :stroke-width width :pointer-events "none"}]
     [:circle {:cx x :cy y :r (/ (* 5 (touch/grab-scale)) zoom)
               :fill "transparent"
               :stroke color
               :stroke-width width
               :data-part "vanishing-point"
               :style {:cursor "move"}
               :on-pointer-down (:on-pointer-down handlers)
               :on-pointer-move (:on-pointer-move handlers)
               :on-pointer-up (:on-pointer-up handlers)
               :on-lost-pointer-capture (:on-lost-pointer-capture handlers)}
      [:title (tr "workspace.viewport.vanishing-point")]]]))

(mf/defc gizmo*
  "The 3D gizmo of the selected `shapes` of `objects` (the shapes as they
  show), see the namespace; in motion mode (`motion?`) an animated value
  takes the one at the playhead; `always?` shows it on flat layers too."
  [{:keys [shapes objects zoom motion? always?]}]
  (let [free     (mf/with-memo [shapes] (into [] (remove :blocked) shapes))
        ;; a group boxed around its animated layers turns where its own
        ;; animation puts it
        primary  (some-> (first free) cltl/turning-shape)
        board    (mf/with-memo [objects shapes]
                   (some->> (first shapes) (seen-board objects)))
        parts    (shown-parts shapes board always? motion?)
        active*  (mf/use-state nil)
        active   (deref active*)
        ;; a ring or the arrow stays while it turns the layers, through flat
        rings?   (or (contains? parts :rings) (contains? #{:x :y :z :depth} active))
        radius   (shown-radius)
        geometry (mf/with-memo [objects primary zoom rings? radius]
                   (when (and rings? (some? primary))
                     (gtl/gizmo objects primary (/ radius zoom))))
        offset   (mf/with-memo [objects free geometry]
                   (let [middle (when (and (some? geometry) (> (count free) 1))
                                  (selection-middle objects free))]
                     (if (some? middle)
                       (gpt/subtract middle (:pivot geometry))
                       (gpt/point 0 0))))
        rings    (mf/with-memo [geometry offset]
                   (update-vals (:rings geometry) #(moved-runs % (:x offset) (:y offset))))
        pivot    (some-> (:pivot geometry) (gpt/add offset))
        timeline (mf/deref ref:timeline)
        ;; the board motion mode shows: the pivot of a layer of it, whose
        ;; timeline it goes into
        stage    (mf/deref ref:active-board)
        pivot?   (and (contains? parts :pivot)
                      (some? primary)
                      (or (not motion?)
                          (and (some? stage)
                               (= stage (cfh/get-shape-id-root-frame objects (:id primary))))))
        ;; its tilt origin stays where it shows in its plane untilted
        origin   (mf/with-memo [objects primary timeline pivot? motion?]
                   (when (and pivot? (some? primary))
                     (if motion?
                       (gtl/shown-point objects primary (cta/pivot-point timeline primary))
                       (gtl/shown-point objects (untilted primary) (tilt-origin-point primary)))))

        hover*   (mf/use-state nil)
        hover    (deref hover*)
        drag-ref (mf/use-ref nil)

        on-hover (mf/use-fn #(reset! hover* %))

        on-start
        (mf/use-fn
         (mf/deps free primary rings pivot board objects motion? timeline)
         (fn [part point]
           (reset! active* part)
           (let [attr   (case part
                          (:x :y :z) (get axis-attr part)
                          :depth     :translate-z
                          nil)
                 starts (when (some? attr)
                          (into {} (map (juxt :id #(or (get % attr) 0))) free))
                 runs   (get rings part)]
             (mf/set-ref-val! drag-ref
                              {:part part :attr attr :start point :last point :swept 0
                               :starts starts :applied starts :ids (mapv :id free)
                               :first-id (:id primary)
                               :pivot pivot
                               ;; a single layer turns in the plane about
                               ;; its pivot, where the rings are
                               :center (when (= 1 (count free))
                                         (if motion?
                                           (cta/pivot-point timeline primary)
                                           (tilt-origin-point primary)))
                               :direction (when (some? runs) (ring-direction runs point))
                               :edge-on? (when (some? runs) (edge-on? runs))
                               :clockwise? (when (some? runs) (clockwise? runs))
                               :shape primary
                               :objects objects
                               :board board
                               :vp (some-> board gtl/vanishing-point)}))))

        on-move
        (mf/use-fn
         (mf/deps zoom motion? timeline)
         (fn [point snap?]
           (when-let [{:keys [part attr start last starts applied first-id] :as drag} (mf/ref-val drag-ref)]
             (let [dx (- (:x point) (:x start))
                   dy (- (:y point) (:y start))]
               (case part
                 (:x :y :z)
                 (let [swept  (+ (:swept drag) (swept-degrees (:pivot drag) last point))
                       raw    (ring-turn part (assoc drag :swept swept :dx (* dx zoom) :dy (* dy zoom)))
                       values (turned-values starts first-id raw angle-step snap?)]
                   (mf/set-ref-val! drag-ref (assoc drag :last point :swept swept :applied values))
                   (when (not= values applied)
                     (if (= :rotation attr)
                       (apply st/emit! (rotation-events values applied motion? timeline (:center drag)))
                       (st/emit! (dwa/set-layer-values values motion? attr)))))

                 :depth
                 (let [values (turned-values starts first-id (depth-move dx dy) depth-step snap?)]
                   (when (not= values applied)
                     (mf/set-ref-val! drag-ref (assoc drag :applied values))
                     (st/emit! (dwa/set-layer-values values motion? :translate-z))))

                 :pivot
                 (let [shape (cond-> (:shape drag) (not motion?) untilted)]
                   (when-let [[fx fy] (pivot-fractions (:objects drag) shape point snap?)]
                     (when (not= [fx fy] (:origin drag))
                       (mf/set-ref-val! drag-ref (assoc drag :origin [fx fy]))
                       (st/emit! (if motion?
                                   (dwa/set-track-origin first-id fx fy)
                                   (dwa/set-tilt-origin [first-id] fx fy))))))

                 :vanishing-point
                 (let [board (:board drag)
                       p     (-> (gpt/add (:vp drag) (gpt/point dx dy))
                                 (gpt/transform (gtr/inverse-transform-matrix board)))
                       sr    (:selrect board)]
                   (when (and (pos? (:width sr)) (pos? (:height sr)))
                     (st/emit! (dwa/move-vanishing-point
                                (:id board) motion?
                                [(/ (- (:x p) (:x sr)) (:width sr))
                                 (/ (- (:y p) (:y sr)) (:height sr))]))))

                 nil)))))

        on-end
        (mf/use-fn
         (fn []
           (mf/set-ref-val! drag-ref nil)
           (reset! active* nil)))

        ;; a ring grabbed is the nearest one to the pointer
        pick
        (mf/use-fn
         (mf/deps rings)
         (fn [part point]
           (if (contains? axis-attr part)
             (or (nearest-ring rings point) part)
             part)))

        handlers (use-drag on-start on-move on-end pick on-hover)
        shown    (or active hover)]

    [:g {:class "gizmo" :data-testid "gizmo"}
     (when (contains? parts :vanishing-point)
       [:> vanishing-point* {:board board :zoom zoom :handlers handlers}])

     (when (and rings? (some? pivot))
       [:*
        ;; the ring in the plane last: where the rings meet on its
        ;; outline it takes the pointer, the others are inside it
        [:> ring* {:axis :x :runs (:x rings) :color "var(--color-accent-error)" :zoom zoom
                   :active (= :x shown) :handlers handlers}]
        [:> ring* {:axis :y :runs (:y rings) :color "var(--color-accent-success)" :zoom zoom
                   :active (= :y shown) :handlers handlers}]
        [:> ring* {:axis :z :runs (:z rings) :color "var(--color-accent-info)" :zoom zoom
                   :active (= :z shown) :handlers handlers}]
        [:> depth-arrow* {:pivot pivot :radius radius :zoom zoom :active (= :depth shown)
                          :handlers handlers}]])

     (when (some? origin)
       [:> pivot-dot* {:point origin :zoom zoom :handlers handlers :motion? motion?}])]))
