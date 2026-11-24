;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.geom.tilt
  "The 3D rotation of layers (Penpot Motion): a layer tilts about its own
  X and Y axes (`:rotate-x`, `:rotate-y`, degrees), seen with the
  perspective of its board (`:perspective`, px). It is drawn, not kept in
  its geometry: `:transform`, `:points` and `:selrect` stay flat.

  As CSS draws `perspective(d) rotate(r) rotateX(a) rotateY(b)`: the tilt
  turns the layer in its own axes, before its turn in the plane, the top
  edge going back for a positive `:rotate-x`, the right edge for a
  positive `:rotate-y`; a point `z` towards the viewer shows at
  `vp + (p - vp) * d / (d - z)`, `vp` the vanishing point of the board
  (`:perspective-x`, `:perspective-y`, fractions of it, its middle
  without; CSS `perspective-origin`).

  A layer also comes `:translate-z` px towards the viewer, in the space
  of its parent: nearer, it shows bigger, away from the vanishing point.

  What a shape is drawn through is a homography of the page (`own-matrix`),
  a vector of 9 numbers by rows mapping `[x y 1]`. The layers in a tilted
  group or board are drawn through its homography too, after their own
  (`projection`): each tilted layer flattens what it holds, as CSS does
  without `preserve-3d`. A group that is a 3D space (`:preserve-depth`, see
  `three-d-space?`) does not: what it holds keeps its depth in its space,
  its tilt and depth in theirs, seen once (CSS `transform-style:
  preserve-3d`); the layers of a 3D space are drawn back to front
  (`depth`). A board that is a 3D space draws what it holds back to front
  too, seen with its own perspective; in another 3D space, with nothing of
  its own to draw, it opens into it as a group does (`open-board?`): the
  main of a component, always a board, keeps its depth in a scene. A
  layer that reaches the viewer shows cut where it passes it
  (`visible-points`). The WASM renderer does the same sums
  (`render-wasm/src/math/tilt.rs`).

  A board can light the layers in it that leave the plane and give them
  depth cues (`scene-effects`): its light shades each by how its face
  turns to it, its depth cues fade those behind their focus and blur
  those off it."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes.common :as gco]
   [app.common.geom.shapes.transforms :as gtr]
   [app.common.math :as mth]
   [app.common.types.path.helpers :as path.helpers]
   [app.common.uuid :as uuid]))

(def default-perspective
  "The distance of the viewer, px, of a board with no `:perspective`."
  1000)

(def min-perspective 100)
(def max-perspective 100000)

(def orthographic-distance
  "How far the viewer of the tilted layers of an orthographic board (see
  `perspective-of`) is, px: far enough to see them without perspective,
  and finite, so that the planes of the depth sort stay numbers."
  1e7)

(def ^:private min-w
  "The least depth factor a point shows at: a point nearer the viewer
  (or behind) does not show."
  0.01)

(def ^:private clip-w
  "The depth factor `visible-points` cuts a layer at: a little nearer the
  plane than `min-w`, so that every point it keeps projects."
  (* 2 min-w))

(defn tilted?
  "Whether `shape` tilts out of the plane."
  [shape]
  (or (not (mth/almost-zero? (or (:rotate-x shape) 0)))
      (not (mth/almost-zero? (or (:rotate-y shape) 0)))))

(defn lifted?
  "Whether `shape` comes out of the plane of its parent, towards the
  viewer or away (`:translate-z`)."
  [shape]
  (not (mth/almost-zero? (or (:translate-z shape) 0))))

(defn three-d?
  "Whether `shape` leaves the plane: it tilts or comes out of it."
  [shape]
  (or (tilted? shape) (lifted? shape)))

(def ^:private flattener-checks
  "What flattens a group or board into its plane, as CSS flattens a
  `preserve-3d` element, each with whether `shape` has it: a clip (a board
  that clips its content), a mask (a masked group), an opacity, a shadow,
  a blur (a filter) and a blend mode."
  [[:clip    #(and (= :frame (:type %)) (not (true? (:show-content %))))]
   [:mask    #(and (= :group (:type %)) (boolean (:masked-group %)))]
   [:opacity #(< (or (:opacity %) 1) 0.999)]
   [:shadow  #(boolean (some (fn [s] (not (:hidden s))) (:shadow %)))]
   [:blur    #(let [blur (:blur %)]
                (and (some? blur) (not (:hidden blur)) (pos? (:value blur 0))))]
   [:blend   #(not (contains? #{nil :normal} (:blend-mode %)))]])

(defn- space-kind?
  "Whether `shape` is a group or a board set to be a 3D space
  (`:preserve-depth`)."
  [shape]
  (and (true? (:preserve-depth shape))
       (contains? #{:group :frame} (:type shape))))

(defn flatteners
  "What flattens the group or board `shape`, set to be a 3D space
  (`:preserve-depth`), into its plane (see `three-d-space?`), in this
  order: `:clip`, `:mask`, `:opacity`, `:shadow`, `:blur`, `:blend`. None
  of a shape not set to be one."
  [shape]
  (if (space-kind? shape)
    (into [] (keep (fn [[kind check]] (when (check shape) kind))) flattener-checks)
    []))

(defn three-d-space?
  "Whether `shape` is a 3D space: a group or a board set
  `:preserve-depth` with nothing that would flatten what it holds into its
  plane (see `flatteners`)."
  [shape]
  (and (space-kind? shape)
       (not-any? (fn [[_ check]] (check shape)) flattener-checks)))

(defn unflatten
  "`shape` without what flattens it (see `flatteners`) and can go: it
  clips nothing, its opacity is full (no token sets it again), its
  shadows and its blur are hidden (kept), its blend is normal. A mask
  stays: it is what the group is."
  [shape]
  (let [kinds (set (flatteners shape))]
    (cond-> shape
      (kinds :clip)    (assoc :show-content true)
      (kinds :opacity) (-> (assoc :opacity 1)
                           (d/update-when :applied-tokens dissoc :opacity))
      (kinds :shadow)  (update :shadow #(mapv (fn [s] (assoc s :hidden true)) %))
      (kinds :blur)    (assoc-in [:blur :hidden] true)
      (kinds :blend)   (assoc :blend-mode :normal))))

(def hideable-attrs
  "What hiding the 3D of a layer keeps aside (see `hide-tilt`): its tilt
  and its depth."
  [:rotate-x :rotate-y :translate-z])

(defn tilt-hidden?
  "Whether the 3D of `shape` is hidden (see `hide-tilt`)."
  [shape]
  (some? (:tilt-hidden shape)))

(defn hide-tilt
  "`shape` shown flat: its tilt and depth (see `hideable-attrs`) and the
  tokens applied to them go aside into `:tilt-hidden`, to come back by
  `show-tilt`. With none of them it has nothing to draw, hit or export in
  3D. A shape with none stays as it is."
  [shape]
  (let [values (select-keys shape hideable-attrs)
        tokens (select-keys (:applied-tokens shape) hideable-attrs)]
    (if (and (empty? values) (empty? tokens))
      shape
      (cond-> (-> (apply dissoc shape hideable-attrs)
                  (assoc :tilt-hidden
                         (cond-> (merge (:tilt-hidden shape) values)
                           (seq tokens)
                           (update :applied-tokens merge tokens))))
        (seq tokens)
        (update :applied-tokens #(apply dissoc % hideable-attrs))))))

(defn show-tilt
  "`shape` with the tilt, depth and tokens `hide-tilt` kept aside back; a
  value or token it got while hidden stays."
  [shape]
  (if-let [kept (:tilt-hidden shape)]
    (let [tokens (:applied-tokens kept)]
      (cond-> (reduce-kv (fn [shape attr value]
                           (cond-> shape
                             (not (contains? shape attr)) (assoc attr value)))
                         (dissoc shape :tilt-hidden)
                         (dissoc kept :applied-tokens))
        (seq tokens)
        (update :applied-tokens #(merge tokens %))))
    shape))

(defn set-tilt-value
  "`shape` with its `attr` (`:rotate-x`, `:rotate-y` or `:translate-z`) at
  `value`, none at 0: a hidden 3D (see `hide-tilt`) shows again first, so
  an edit shows. A token applied to `attr` goes, the one kept aside while
  hidden too: it would set the value it has again (the unapply of tokens
  compares with the shape before, which had none applied)."
  [shape attr value]
  (let [shape (-> (show-tilt shape)
                  (d/update-when :applied-tokens dissoc attr))]
    (if (mth/almost-zero? value)
      (dissoc shape attr)
      (assoc shape attr value))))

(defn- space-group?
  "Whether `shape` is a group that is a 3D space (see `three-d-space?`):
  it draws nothing of its own, its tilt and depth go into those of what
  it holds."
  [shape]
  (and (= :group (:type shape)) (three-d-space? shape)))

(defn open-board?
  "Whether the board `shape` of `objects` opens into the 3D space it is in,
  as a 3D space group does (see `space-node?`): a 3D space itself (see
  `three-d-space?`, so it clips nothing), with no fill or stroke of its
  own to draw, in a group or a board that is a 3D space. Such as the main
  of a component built as a 3D space, which is always a board: in the
  space of another, it keeps its depth instead of showing flat, seen by the
  camera of that space, not its own (CSS: a `preserve-3d` element in a
  `preserve-3d` one)."
  [objects shape]
  (and (= :frame (:type shape))
       (three-d-space? shape)
       (empty? (:fills shape))
       (empty? (:strokes shape))
       (let [parent (get objects (:parent-id shape))]
         (and (some? parent) (not= uuid/zero (:id parent)) (three-d-space? parent)))))

(defn space-node?
  "Whether `shape` of `objects` passes its tilt and depth to what it holds
  in the 3D space it is in, drawing nothing of its own: a 3D space group
  (see `space-group?`) or a board that opens into the space (see
  `open-board?`)."
  [objects shape]
  (or (space-group? shape) (open-board? objects shape)))

;; 4×4 matrices, by rows, turning column vectors [x y z 1]

(defn- mul44
  [a b]
  (vec (for [r (range 4) c (range 4)]
         (+ (* (nth a (* r 4)) (nth b c))
            (* (nth a (+ (* r 4) 1)) (nth b (+ 4 c)))
            (* (nth a (+ (* r 4) 2)) (nth b (+ 8 c)))
            (* (nth a (+ (* r 4) 3)) (nth b (+ 12 c)))))))

(defn- translate44
  [x y z]
  [1 0 0 x
   0 1 0 y
   0 0 1 z
   0 0 0 1])

(defn- rotate-x44
  [deg]
  (let [r (mth/radians deg)
        c (mth/cos r)
        s (mth/sin r)]
    [1 0 0 0
     0 c (- s) 0
     0 s c 0
     0 0 0 1]))

(defn- rotate-y44
  [deg]
  (let [r (mth/radians deg)
        c (mth/cos r)
        s (mth/sin r)]
    [c 0 s 0
     0 1 0 0
     (- s) 0 c 0
     0 0 0 1]))

(defn- rotate-z44
  [deg]
  (let [r (mth/radians deg)
        c (mth/cos r)
        s (mth/sin r)]
    [c (- s) 0 0
     s c 0 0
     0 0 1 0
     0 0 0 1]))

(defn- perspective44
  [d]
  [1 0 0 0
   0 1 0 0
   0 0 1 0
   0 0 (/ -1 d) 1])

(defn- matrix->m44
  "The plane matrix `m` (`gmt/matrix`) in space: depth stays."
  [m]
  [(dm/get-prop m :a) (dm/get-prop m :c) 0 (dm/get-prop m :e)
   (dm/get-prop m :b) (dm/get-prop m :d) 0 (dm/get-prop m :f)
   0 0 1 0
   0 0 0 1])

(defn- apply44
  "`[x y z]` moved by the affine `m`."
  [m [x y z]]
  [(+ (* (nth m 0) x) (* (nth m 1) y) (* (nth m 2) z) (nth m 3))
   (+ (* (nth m 4) x) (* (nth m 5) y) (* (nth m 6) z) (nth m 7))
   (+ (* (nth m 8) x) (* (nth m 9) y) (* (nth m 10) z) (nth m 11))])

(defn- restrict
  "The homography `m` makes of the plane `z = 0`: its rows and columns of
  x, y and w."
  [m]
  [(nth m 0) (nth m 1) (nth m 3)
   (nth m 4) (nth m 5) (nth m 7)
   (nth m 12) (nth m 13) (nth m 15)])

;; homographies

(defn mul
  "The homography of `a` after `b`; either nil is no change."
  [a b]
  (cond
    (nil? a) b
    (nil? b) a
    :else
    (vec (for [r (range 3) c (range 3)]
           (+ (* (nth a (* r 3)) (nth b c))
              (* (nth a (+ (* r 3) 1)) (nth b (+ 3 c)))
              (* (nth a (+ (* r 3) 2)) (nth b (+ 6 c))))))))

(defn det
  "The determinant of the homography `h`."
  [h]
  (let [[a b c d e f g h' i] h]
    (- (+ (* a (- (* e i) (* f h')))
          (* c (- (* d h') (* e g))))
       (* b (- (* d i) (* f g))))))

(defn project-point
  "`point` through the homography `h`, nil where it reaches the viewer."
  [h point]
  (let [x (dm/get-prop point :x)
        y (dm/get-prop point :y)
        w (+ (* (nth h 6) x) (* (nth h 7) y) (nth h 8))]
    (when (> w min-w)
      (gpt/point (/ (+ (* (nth h 0) x) (* (nth h 1) y) (nth h 2)) w)
                 (/ (+ (* (nth h 3) x) (* (nth h 4) y) (nth h 5)) w)))))

;; layers

(defn vanishing-point
  "The vanishing point of the tilted layers of `board`: the point at the
  fractions `:perspective-x`, `:perspective-y` of its box (its middle
  without), as the board lies."
  [board]
  (let [sr (:selrect board)
        fx (or (:perspective-x board) 0.5)
        fy (or (:perspective-y board) 0.5)]
    (gpt/transform (gpt/point (+ (:x sr) (* (:width sr) fx)) (+ (:y sr) (* (:height sr) fy)))
                   (gtr/transform-matrix board))))

(defn camera-board
  "The board `shape` of `objects` is seen from, nil at the root of the
  page: the board it is in, but one that opens into a 3D space (see
  `open-board?`), which the camera of that space sees through."
  [objects shape]
  (loop [board (get objects (:frame-id shape))]
    (when (and (some? board) (not= uuid/zero (:id board)) (= :frame (:type board)))
      (if (open-board? objects board)
        (recur (get objects (:frame-id board)))
        board))))

(defn perspective-of
  "How the tilted layers of the board of `shape` are seen: the distance
  of the viewer (`:perspective` of the board, `default-perspective`
  without; `orthographic-distance` for an `:orthographic` board, which
  sees them without perspective, `:orthographic?`) and the vanishing
  point (see `vanishing-point`; the middle of `shape` at the root of the
  page)."
  [objects shape]
  (if-let [board (camera-board objects shape)]
    {:distance      (if (true? (:orthographic board))
                      orthographic-distance
                      (or (:perspective board) default-perspective))
     :orthographic? (true? (:orthographic board))
     :vp            (vanishing-point board)}
    {:distance default-perspective
     :vp       (gco/shape->center shape)}))

(def camera-attrs
  "Where the camera of a board is and where it looks, from where it rests
  (see `camera-view`): its offset, px, in the axes of the board (x to the
  right, y down, z towards the viewer, as `:translate-z`: a negative z
  goes into the scene), and its turn, degrees: `:camera-pan` to the
  right, `:camera-tilt` up, `:camera-roll` clockwise."
  [:camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll])

(defn camera-moved?
  "Whether the camera of `board` left where it rests."
  [board]
  (boolean (some #(not (mth/almost-zero? (or (get board %) 0))) camera-attrs)))

(defn- camera-turn44
  "How the camera of `board` turns what it sees: the turn of the camera
  (its pan, tilt and roll, see `camera-attrs`) undone, no move."
  [board]
  (mul44 (rotate-z44 (- (or (:camera-roll board) 0)))
         (mul44 (rotate-x44 (or (:camera-tilt board) 0))
                (rotate-y44 (or (:camera-pan board) 0)))))

(defn camera-view
  "Where the camera of `board` takes the points of its space (see
  `camera-attrs`), nil while it rests: the scene as the viewer, back where
  the camera rests, sees it from where the camera is and looks. It turns
  around its own place, the viewer of the board (at the vanishing point,
  `:perspective` px away; an orthographic board around its vanishing
  point). CSS has no camera: the turn and move undone on what it holds."
  [board]
  (when (camera-moved? board)
    (let [vp (vanishing-point board)
          vx (dm/get-prop vp :x)
          vy (dm/get-prop vp :y)
          d  (if (true? (:orthographic board)) 0 (or (:perspective board) default-perspective))]
      (reduce mul44
              [(translate44 vx vy d)
               (camera-turn44 board)
               (translate44 (- (+ vx (or (:camera-x board) 0)))
                            (- (+ vy (or (:camera-y board) 0)))
                            (- (+ d (or (:camera-z board) 0))))]))))

(declare space-chain)

(defn nearest-depth
  "How far the layers `board` of `objects` sees (see `camera-board`) come
  towards its viewer at most, px, as they rest: the corners of each
  through its tilt and depth and those of the 3D space groups it is in
  (see `space-chain`), the camera aside; 0 while they stay in its plane."
  [objects board]
  (let [bid (:id board)]
    (loop [ids     (seq (:shapes board))
           nearest 0]
      (if-let [shape (some->> (first ids) (get objects))]
        (let [ids     (concat (:shapes shape) (rest ids))
              m       (when (= bid (:id (camera-board objects shape)))
                        (first (space-chain objects shape)))
              nearest (if (some? m)
                        (reduce (fn [z p]
                                  (max z (nth (apply44 m [(dm/get-prop p :x) (dm/get-prop p :y) 0]) 2)))
                                nearest
                                (:points shape))
                        nearest)]
          (recur (seq ids) nearest))
        (if (seq ids)
          (recur (next ids) nearest)
          nearest)))))

(defn perspective-range
  "How near and how far the viewer of `board` of `objects` (its
  `:perspective`) makes sense, `{:min :max}` px, as a slider offers it:
  near, a little in front of its nearest layer (see `nearest-depth`),
  where nothing reaches the viewer; far, ten times its larger side,
  where its layers barely show perspective. Within `min-perspective` and
  `max-perspective`, the far end 4 times the near one at least."
  [objects board]
  (let [{:keys [width height]} (:selrect board)
        side (max (or width 0) (or height 0) 1)
        near (mth/clamp (+ (nearest-depth objects board) (max 50 (* 0.1 side)))
                        min-perspective max-perspective)
        far  (min max-perspective (max (* 4 near) (* 10 side)))]
    {:min (mth/round near) :max (mth/round far)}))

(defn perspective->share
  "Where the perspective `distance` lies between the ends of `range` (see
  `perspective-range`), 0 to 1: by ratio, as the eye sees a change of
  it, so the near end, where it shows most, has the room."
  [{lo :min hi :max} distance]
  (if (<= hi lo)
    0
    (/ (mth/log10 (/ (mth/clamp distance lo hi) lo))
       (mth/log10 (/ hi lo)))))

(defn share->perspective
  "The perspective at `share` (0 to 1) of `range` (see
  `perspective->share`), px, whole."
  [{lo :min hi :max} share]
  (mth/round (* lo (mth/pow (/ hi lo) (mth/clamp share 0 1)))))

(defn- rotation44
  [rx ry]
  (mul44 (rotate-x44 (or rx 0)) (rotate-y44 (or ry 0))))

(defn- about44
  "`m` around the point `[x y z]`."
  [m [x y z]]
  (mul44 (translate44 x y z) (mul44 m (translate44 (- x) (- y) (- z)))))

(defn- box-point
  "The point at the fractions `fx`, `fy` of the box of `shape` before it
  turns."
  [shape fx fy]
  (let [sr (:selrect shape)]
    [(+ (:x sr) (* (:width sr) fx)) (+ (:y sr) (* (:height sr) fy)) 0]))

(defn tilt-origin
  "The point `shape` tilts about at rest, `[fx fy]` fractions of its box
  before it turns (`:tilt-origin`): its middle without one."
  [shape]
  (let [origin (:tilt-origin shape)]
    [(or (:x origin) 0.5) (or (:y origin) 0.5)]))

(defn lift
  "How far the point at the fractions `fx`, `fy` of the box of `shape`
  (before it turns) moves, `[dx dy dz]` (dz towards the viewer), when it
  tilts by `rest-x`, `rest-y` around its origin (see `tilt-origin`): the
  place an animation turns it from, around that point, so that its
  values at rest show it as it rests."
  [shape fx fy rest-x rest-y]
  (let [o       (box-point shape fx fy)
        [ox oy] (tilt-origin shape)
        moved   (apply44 (about44 (rotation44 rest-x rest-y) (box-point shape ox oy)) o)]
    (mapv - moved o)))

(defn- tilt44
  "The tilt of `shape` in the space of its box: around its origin (see
  `tilt-origin`), or, while an animation plays it (`:tilt-pivot`,
  fractions of its box and the tilt it rests at), around its pivot placed
  where it rests."
  [shape]
  (let [rotation (rotation44 (:rotate-x shape) (:rotate-y shape))]
    (if-let [{:keys [x y rest-x rest-y]} (:tilt-pivot shape)]
      (let [o      (box-point shape x y)
            [dx dy dz] (lift shape x y rest-x rest-y)]
        (mul44 (translate44 (+ (nth o 0) dx) (+ (nth o 1) dy) dz)
               (mul44 rotation (translate44 (- (nth o 0)) (- (nth o 1)) 0))))
      (let [[ox oy] (tilt-origin shape)]
        (about44 rotation (box-point shape ox oy))))))

(defn- model44
  "Where `shape` takes the points of the page in space: its tilt (in its
  own axes, after its transform) and then its depth, nil when it stays in
  the plane."
  [shape]
  (when (three-d? shape)
    (let [z (or (:translate-z shape) 0)]
      (reduce mul44
              [(translate44 0 0 z)
               (matrix->m44 (gtr/transform-matrix shape))
               (tilt44 shape)
               (matrix->m44 (gtr/inverse-transform-matrix shape))]))))

(defn- seen
  "The homography of the page the points of `m44` show at, seen as
  `perspective` says (see `perspective-of`)."
  [m44 {:keys [distance vp]}]
  (let [vx (dm/get-prop vp :x)
        vy (dm/get-prop vp :y)]
    (restrict (mul44 (about44 (perspective44 distance) [vx vy 0]) m44))))

(defn seen-tilt-matrix
  "The homography of the page `shape` is drawn through for its own tilt
  and depth, seen as `perspective` says (see `perspective-of`), nil when
  it stays in the plane."
  [shape perspective]
  (some-> (model44 shape) (seen perspective)))

(defn- space-chain
  "`[m44 top]`: where `shape` and the 3D space groups it is in (see
  `space-group?`) take the points of the page, nil when all stay in the
  plane, and the outermost of them."
  [objects shape]
  (loop [m   (model44 shape)
         top shape]
    (let [parent (get objects (:parent-id top))]
      (if (and (some? parent) (not= uuid/zero (:id parent)) (space-node? objects parent))
        (recur (if-let [pm (model44 parent)] (if m (mul44 pm m) pm) m) parent)
        [m top]))))

(defn- camera-of
  "The board whose camera sees `top`, the outermost of a space chain (see
  `space-chain`), when it moved (see `camera-view`): the board it is in
  right away. The layers of a group that is no 3D space are seen in its
  plane, flat, which the camera sees."
  [objects top]
  (let [parent (get objects (:parent-id top))]
    (when (and (some? parent) (not= uuid/zero (:id parent)) (= :frame (:type parent))
               (camera-moved? parent))
      parent)))

(defn- viewed-chain
  "`[m44 top]` as `space-chain`, the camera of the board that sees it
  after (see `camera-of`): a layer in the plane leaves it while the
  camera moves."
  [objects shape]
  (let [[m top] (space-chain objects shape)]
    (if-let [v (some-> (camera-of objects top) camera-view)]
      [(if m (mul44 v m) v) top]
      [m top])))

(defn space-ids
  "The ids of `shape` and of the 3D space groups it is in (see
  `space-chain`): the layers whose tilt and depth move it in its space."
  [objects shape]
  (loop [ids [(:id shape)]
         top shape]
    (let [parent (get objects (:parent-id top))]
      (if (and (some? parent) (not= uuid/zero (:id parent)) (space-node? objects parent))
        (recur (conj ids (:id parent)) parent)
        ids))))

(defn own-matrix
  "The homography of the page `shape` of `objects` is drawn through in
  the plane of the layer it is in: its tilt and depth and those of the 3D
  space groups it is in (see `space-chain`), seen from the board of the
  outermost (see `perspective-of`); nil when it stays in the plane, and
  for a 3D space group, which passes its own to what it holds."
  [objects shape]
  (when-not (space-node? objects shape)
    (let [[m top] (viewed-chain objects shape)]
      (when (some? m)
        (seen m (perspective-of objects top))))))

(defn tilt-matrix
  "The homography of the page `shape` of `objects` is drawn through for
  its own tilt and depth (see `own-matrix`)."
  [objects shape]
  (own-matrix objects shape))

(defn projection
  "The homography of the page `shape` is drawn through: its own (see
  `own-matrix`), then that of each group or board it is in, nil when
  none leaves the plane."
  [objects shape]
  (loop [h      (own-matrix objects shape)
         parent (get objects (:parent-id shape))]
    (if (or (nil? parent) (= uuid/zero (:id parent)))
      h
      (recur (mul (own-matrix objects parent) h)
             (get objects (:parent-id parent))))))

(defn depth
  "How far the middle of `shape` comes towards the viewer in the 3D space
  it is in (see `space-chain`), px: what draws it before or after the
  other layers of a 3D space."
  [objects shape]
  (let [[m _] (viewed-chain objects shape)
        c     (gco/shape->center shape)]
    (if (some? m)
      (nth (apply44 m [(:x c) (:y c) 0]) 2)
      0)))

(defn- sub3 [[ax ay az] [bx by bz]] [(- ax bx) (- ay by) (- az bz)])
(defn- dot3 [[ax ay az] [bx by bz]] (+ (* ax bx) (* ay by) (* az bz)))
(defn- cross3
  [[ax ay az] [bx by bz]]
  [(- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))])

;; light and depth cues

(def default-light
  "The light a board gets when it is lit: from the top left, halfway up,
  a third of it all round."
  {:angle 315 :height 45 :ambient 0.3})

(def ^:private max-shade
  "The most a light brightens a layer by."
  3)

(def max-depth-blur
  "The most blur the depth cues of a board give a layer, px."
  100)

(defn scene
  "The light and the depth cues of `board`: its `:light` (`{:angle
  :height :ambient}`, see `shade`), `:fade` and `:blur` (its `:depth-fade`
  and `:depth-blur`, see `fade-share` and `focus-blur`) and the depth they
  count from, `:focus` (its `:depth-focus`); nil when it has none."
  [board]
  (let [light (:light board)
        fade  (or (:depth-fade board) 0)
        blur  (or (:depth-blur board) 0)]
    (when (or (some? light) (pos? fade) (pos? blur))
      {:light light :fade fade :blur blur :focus (or (:depth-focus board) 0)})))

(defn- facing-normal
  "The normal, of length 1, of the plane the affine `m` takes the page
  to, on the side of `eye` from `c`, a point of it: the side that shows."
  [m c eye]
  (let [o   (apply44 m [0 0 0])
        n   (cross3 (sub3 (apply44 m [1 0 0]) o) (sub3 (apply44 m [0 1 0]) o))
        len (mth/sqrt (dot3 n n))]
    (when (> len 1e-9)
      (let [n (mapv #(/ % len) n)]
        (if (neg? (dot3 n (sub3 eye c))) (mapv - n) n)))))

(defn light-direction
  "Where `light` comes from, a vector of length 1 (z towards the viewer):
  `:angle` degrees round the view, clockwise from its top, `:height`
  degrees above the plane."
  [{:keys [angle height]}]
  (let [a (mth/radians (or angle 0))
        h (mth/radians (or height 0))]
    [(* (mth/sin a) (mth/cos h)) (- (* (mth/cos a) (mth/cos h))) (mth/sin h)]))

(defn shade
  "How much brighter `light` shows a face with the normal `n` (of length
  1, see `facing-normal`) than one that looks at the viewer: diffuse
  light, `:ambient` (0 to 1) of it from all round. A face that looks at
  the viewer keeps its colours (1). With `turn`, the turn of a camera
  (see `camera-turn44`), the light stays in the scene as the camera
  turns: `n` is seen from the camera, the light too."
  ([light n] (shade light n nil))
  ([light n turn]
   (let [ambient (mth/clamp (or (:ambient light) 0) 0 1)
         l0      (light-direction light)
         l       (if (some? turn) (apply44 turn l0) l0)
         lit     (fn [cos] (+ ambient (* (- 1 ambient) (max 0 cos))))]
     (mth/clamp (/ (lit (dot3 n l)) (max 0.05 (lit (nth l0 2)))) 0 max-shade))))

(defn cast-shadow
  "`shadow` (a drop or an inner one) cast by `light` (see `scene`, with
  `:shadows`): its offset turned away from where the light comes from,
  its length kept."
  [light shadow]
  (let [ox  (or (:offset-x shadow) 0)
        oy  (or (:offset-y shadow) 0)
        len (mth/hypot ox oy)
        a   (mth/radians (or (:angle light) 0))]
    (assoc shadow
           :offset-x (mth/precision (* len (- (mth/sin a))) 2)
           :offset-y (mth/precision (* len (mth/cos a)) 2))))

(defn fade-share
  "The share of its opacity a layer `z` px off the plane (towards the
  viewer) keeps by the depth cues of its board: `fade` (0 to 1) of it
  gone each 1000 px behind `focus` (px, towards the viewer), none in
  front."
  [fade focus z]
  (if (or (>= z focus) (<= fade 0))
    1
    (mth/pow (- 1 (min fade 1)) (/ (- focus z) 1000))))

(defn focus-blur
  "The blur, px, the depth cues of its board give a layer `z` px off the
  plane: `blur` px each 100 px off `focus` (px, towards the viewer), up to
  `max-depth-blur`."
  [blur focus z]
  (min max-depth-blur (* (max 0 blur) (/ (mth/abs (- z focus)) 100))))

(defn- face
  "`[corners eye]`: the corners of `shape` in the 3D space it is in (see
  `space-chain`), and where the viewer of that space is."
  [objects shape]
  (let [[m top] (viewed-chain objects shape)
        {:keys [distance vp]} (perspective-of objects top)]
    [(mapv (fn [p] (let [q [(:x p) (:y p) 0]] (if m (apply44 m q) q))) (:points shape))
     [(dm/get-prop vp :x) (dm/get-prop vp :y) distance]]))

(defn scene-effects
  "How the light and the depth cues of its board (see `scene`) show the
  layer `shape` of `objects` that leaves the plane, it or a 3D space
  group it is in (see `space-chain`): `:shade` (its brightness, see
  `shade`), `:fade` (the share of its opacity kept, see `fade-share`) and
  `:blur` (px, see `focus-blur`, by the depth of its middle), those that
  change it. Nil for a layer in the plane and for a 3D space, which draws
  nothing in a light of its own: its layers do. The WASM renderer does
  the same sums (`Shape::scene_effects`)."
  [objects shape]
  (when-not (three-d-space? shape)
    (let [[m top] (viewed-chain objects shape)]
      (when (some? m)
        (when-let [{:keys [light fade blur focus]} (scene (camera-board objects top))]
          (let [{:keys [distance vp]} (perspective-of objects top)
                camera (camera-of objects top)
                c (gco/shape->center shape)
                c (apply44 m [(:x c) (:y c) 0])
                z (nth c 2)
                n (when (some? light)
                    (facing-normal m c [(dm/get-prop vp :x) (dm/get-prop vp :y) distance]))
                s (if (some? n) (shade light n (some-> camera camera-turn44)) 1)
                f (fade-share fade focus z)
                b (focus-blur blur focus z)]
            (not-empty
             (cond-> {}
               (> (mth/abs (- s 1)) 1e-4) (assoc :shade s)
               (< f 0.9999)               (assoc :fade f)
               (> b 0.01)                 (assoc :blur b)))))))))

(def ^:private plane-tolerance
  "How far, px, a corner can be off a plane and count as in it."
  0.01)

(defn- eye-sides
  "How far `points` are from the plane of the layer with the corners
  `corners`, px, positive on the side of `eye`; nil for a layer with no
  area."
  [[c0 c1 _ c3] points eye]
  (let [n   (cross3 (sub3 c1 c0) (sub3 c3 c0))
        len (mth/sqrt (dot3 n n))]
    (when (> len 1e-9)
      (let [side (fn [p] (/ (dot3 n (sub3 p c0)) len))
            e    (side eye)]
        (when-not (mth/almost-zero? e)
          (mapv #(if (pos? e) (side %) (- (side %))) points))))))

(defn- coplanar?
  "Whether the layers with the corners `a` and `b` lie in one plane."
  [[c0 c1 _ c3] b]
  (let [n   (cross3 (sub3 c1 c0) (sub3 c3 c0))
        len (mth/sqrt (dot3 n n))]
    (and (> len 1e-9)
         (every? #(< (mth/abs (/ (dot3 n (sub3 % c0)) len)) plane-tolerance) b))))

(defn fronts
  "Which of the layers with the corners `a` and `b` shows in front of the
  other by their planes, of the parts that show (`a-shown`, `b-shown`, see
  `visible-corners`), seen from `eye`: `[b-in-front? a-in-front?]`. Both
  for two that meet at an edge, a corner that turns to the viewer or away
  (the front and the lid of a box): they cover nothing of each other
  (`tilt::fronts`)."
  [a a-shown b b-shown eye]
  (let [on-eye-side? (fn [sides] (and (some? sides)
                                      (every? #(> % (- plane-tolerance)) sides)
                                      (some #(> % plane-tolerance) sides)))
        behind?      (fn [sides] (and (some? sides)
                                      (every? #(< % plane-tolerance) sides)
                                      (some #(< % (- plane-tolerance)) sides)))
        b-to-a       (eye-sides a b-shown eye)
        a-to-b       (eye-sides b a-shown eye)]
    [(boolean (or (on-eye-side? b-to-a) (behind? a-to-b)))
     (boolean (or (behind? b-to-a) (on-eye-side? a-to-b)))]))

(defn in-front-shown?
  "Whether the layer with the corners `b` shows in front of the one with
  the corners `a`, of the parts that show (see `fronts`): nil when their
  planes cross, lie in one or meet at an edge (`tilt::in_front_shown`)."
  [a a-shown b b-shown eye]
  (let [[b-front a-front] (fronts a a-shown b b-shown eye)]
    (cond
      (and b-front (not a-front)) true
      (and a-front (not b-front)) false
      :else nil)))

(defn in-front?
  "Whether the layer with the corners `b` shows in front of the one with
  the corners `a`, seen from `eye`: true when `b` is all on the side of
  the plane of `a` the viewer is on, or `a` all behind the plane of `b`;
  false the other way round; nil when they cross or lie in one plane."
  [a b eye]
  (in-front-shown? a a b b eye))

(defn visible-corners
  "The part of the layer with the corners `corners` of a 3D space that
  shows, seen from `eye` (`[x y distance]` of the viewer): its corners cut
  where they come too near the viewer (as `visible-points` cuts its plane),
  empty when it lies behind the viewer (`tilt::visible_corners`)."
  [corners [_ _ d]]
  (let [pts (vec corners)
        ws  (mapv (fn [[_ _ z]] (- 1 (/ z d) clip-w)) pts)]
    (if (every? pos? ws)
      pts
      (let [n (count pts)]
        (reduce (fn [out i]
                  (let [j  (mod (inc i) n)
                        wa (nth ws i)
                        wb (nth ws j)
                        a  (nth pts i)
                        b  (nth pts j)]
                    (cond-> out
                      (pos? wa) (conj a)
                      (not= (pos? wa) (pos? wb))
                      (conj (let [t (/ wa (- wa wb))]
                              (mapv (fn [ca cb] (+ ca (* t (- cb ca)))) a b))))))
                []
                (range n))))))

(defn screen-box
  "The box, on the board, the points `points` of a 3D space show in (the
  part of a layer that shows, see `visible-corners`), seen from `eye`
  (`[x y distance]` of the viewer): `[left top right bottom]`; empty
  (inverted, meeting none) without points (`tilt::screen_box`)."
  [points [vx vy d]]
  (reduce (fn [[l t r b] [x y z]]
            (let [w  (max clip-w (- 1 (/ z d)))
                  sx (+ vx (/ (- x vx) w))
                  sy (+ vy (/ (- y vy) w))]
              [(min l sx) (min t sy) (max r sx) (max b sy)]))
          [##Inf ##Inf ##-Inf ##-Inf]
          points))

(defn screen-polygon
  "Where the points `points` of a 3D space show on the board, seen from
  `eye` (as `screen-box` takes them): the part of a layer that shows (see
  `visible-corners`) as a polygon of the board, convex as the layer is
  (`tilt::screen_polygon`)."
  [points [vx vy d]]
  (mapv (fn [[x y z]]
          (let [w (max clip-w (- 1 (/ z d)))]
            [(+ vx (/ (- x vx) w)) (+ vy (/ (- y vy) w))]))
        points))

(defn clip-polygon
  "The part of the convex polygon `polygon` inside the convex polygon
  `clip` (Sutherland–Hodgman), as convex: empty when none of it is
  (`tilt::clip_polygon`)."
  [polygon clip]
  (let [n    (count clip)
        sign (if (neg? (reduce + (map (fn [i]
                                        (let [[ax ay] (nth clip i)
                                              [bx by] (nth clip (mod (inc i) n))]
                                          (- (* ax by) (* bx ay))))
                                      (range n))))
               -1 1)
        cut  (fn [[px py] [qx qy] sp sq]
               (let [t (/ sp (- sp sq))]
                 [(+ px (* t (- qx px))) (+ py (* t (- qy py)))]))]
    (reduce (fn [out i]
              (if (empty? out)
                (reduced out)
                (let [[ax ay] (nth clip i)
                      [bx by] (nth clip (mod (inc i) n))
                      side    (fn [[x y]] (* sign (- (* (- bx ax) (- y ay)) (* (- by ay) (- x ax)))))
                      m       (count out)]
                  (reduce (fn [acc k]
                            (let [p  (nth out k)
                                  q  (nth out (mod (inc k) m))
                                  sp (side p)
                                  sq (side q)]
                              (cond
                                (>= sq 0) (cond-> acc (neg? sp) (conj (cut p q sp sq)) :always (conj q))
                                (>= sp 0) (conj acc (cut p q sp sq))
                                :else     acc)))
                          []
                          (range m)))))
            (vec polygon)
            (range n))))

(defn polygon-box
  "The box of `polygon`, `[left top right bottom]`; empty (inverted,
  meeting none) without points."
  [polygon]
  (reduce (fn [[l t r b] [x y]] [(min l x) (min t y) (max r x) (max b y)])
          [##Inf ##Inf ##-Inf ##-Inf]
          polygon))

(def ^:private cover-tolerance
  "How far, px, two layers have to cover each other on the screen to
  need an order: layers that only touch need none."
  0.1)

(defn- parts?
  "Whether an edge of `edges-of` parts the polygons `a` and `b`."
  [edges-of a b]
  (let [n (count edges-of)]
    (boolean
     (some (fn [i]
             (let [[px py] (nth edges-of i)
                   [qx qy] (nth edges-of (mod (inc i) n))
                   nx  (- qy py)
                   ny  (- px qx)
                   len (mth/hypot nx ny)]
               (when (> len 1e-9)
                 (let [proj   (fn [[x y]] (/ (+ (* nx x) (* ny y)) len))
                       extent (fn [pts] (let [vs (map proj pts)] [(apply min vs) (apply max vs)]))
                       [alo ahi] (extent a)
                       [blo bhi] (extent b)]
                   (or (<= ahi (+ blo cover-tolerance))
                       (<= bhi (+ alo cover-tolerance)))))))
           (range n)))))

(defn polygons-meet?
  "Whether the convex polygons `a` and `b` of the board cover each other
  (by more than `cover-tolerance`): no edge of either parts them
  (`tilt::polygons_meet`)."
  [a b]
  (and (>= (count a) 3) (>= (count b) 3)
       (not (parts? a a b))
       (not (parts? b a b))))

(defn- boxes-meet?
  [[al at ar ab] [bl bt br bb]]
  (and (<= al br) (<= bl ar) (<= at bb) (<= bt ab)))

(declare ^:private circles)

(defn sorted-by-constraints
  "The `n` layers of a 3D space, by their indices from the back, in the
  order they draw, back first: of each two whose boxes (`boxes`, see
  `screen-box`) meet, the one `before?` says first (nil: they need none);
  the others need no order. Those orders sort them (Kahn's), the lowest index first of those
  free to draw, so that layers that need none keep theirs. Where the
  orders go round in a circle (a strongly connected part, see `circles`),
  its layers draw together, furthest back first (`depth`, then the lowest
  index): every order between layers in no circle together holds. Only
  pairs whose boxes meet are compared: a sweep over the boxes from the
  left. As render-wasm sorts them (`tilt::sorted_by_constraints`)."
  [boxes before? depth]
  (let [n        (count boxes)
        by-left  (vec (sort-by #(nth (nth boxes %) 0) (range n)))
        after
        (reduce (fn [after k]
                  (let [i     (nth by-left k)
                        right (nth (nth boxes i) 2)]
                    (loop [after after k2 (inc k)]
                      (if (>= k2 n)
                        after
                        (let [j (nth by-left k2)]
                          (cond
                            (> (nth (nth boxes j) 0) right) after
                            (not (boxes-meet? (nth boxes i) (nth boxes j))) (recur after (inc k2))
                            :else
                            (case (before? i j)
                              true  (recur (update after i conj j) (inc k2))
                              false (recur (update after j conj i) (inc k2))
                              (recur after (inc k2)))))))))
                (vec (repeat n []))
                (range n))
        ;; the circles of orders: layers that each wait for the others,
        ;; furthest back first in each
        [comp-of parts] (circles after)
        parts    (mapv (fn [part] (vec (sort-by (juxt depth identity) part))) parts)
        lowest   (mapv #(reduce min %) parts)
        c-after  (reduce (fn [acc [a b]]
                           (let [ca (nth comp-of a) cb (nth comp-of b)]
                             (cond-> acc (not= ca cb) (update ca conj cb))))
                         (vec (repeat (count parts) []))
                         (for [a (range n) b (nth after a)] [a b]))
        c-in     (reduce (fn [acc cs] (reduce #(update %1 %2 inc) acc cs))
                         (vec (repeat (count parts) 0))
                         c-after)]
    (loop [ready (into (sorted-set)
                       (comp (filter #(zero? (nth c-in %))) (map #(vector (nth lowest %) %)))
                       (range (count parts)))
           c-in  c-in
           order []]
      (if-let [[_ c :as entry] (first ready)]
        (let [[ready c-in]
              (reduce (fn [[ready c-in] d]
                        (let [c-in (update c-in d dec)]
                          [(cond-> ready (zero? (nth c-in d)) (conj [(nth lowest d) d])) c-in]))
                      [(disj ready entry) c-in]
                      (nth c-after c))]
          (recur ready c-in (into order (nth parts c))))
        order))))

(defn- circles
  "The strongly connected parts of the graph `after` (the nodes each node
  comes before): `[part-of-each-node nodes-of-each-part]`, by Kosaraju's
  two walks, without recursion (`tilt::circles`)."
  [after]
  (let [n        (count after)
        finished (loop [start 0 seen #{} finished []]
                   (if (>= start n)
                     finished
                     (if (contains? seen start)
                       (recur (inc start) seen finished)
                       (let [[seen finished]
                             (loop [stack [[start 0]] seen (conj seen start) finished finished]
                               (if-let [[node next] (peek stack)]
                                 (let [stack (pop stack)]
                                   (if (< next (count (nth after node)))
                                     (let [child (nth (nth after node) next)
                                           stack (conj stack [node (inc next)])]
                                       (if (contains? seen child)
                                         (recur stack seen finished)
                                         (recur (conj stack [child 0]) (conj seen child) finished)))
                                     (recur stack seen (conj finished node))))
                                 [seen finished]))]
                         (recur (inc start) seen finished)))))
        before   (reduce (fn [acc [a b]] (update acc b conj a))
                         (vec (repeat n []))
                         (for [a (range n) b (nth after a)] [a b]))]
    (loop [starts (rseq finished) comp-of (vec (repeat n nil)) comps []]
      (if-let [start (first starts)]
        (if (some? (nth comp-of start))
          (recur (rest starts) comp-of comps)
          (let [c (count comps)
                [comp-of comp]
                (loop [stack [start] comp-of (assoc comp-of start c) comp []]
                  (if-let [node (peek stack)]
                    (let [prevs (remove #(some? (nth comp-of %)) (nth before node))]
                      (recur (into (pop stack) prevs)
                             (reduce #(assoc %1 %2 c) comp-of prevs)
                             (conj comp node)))
                    [comp-of comp]))]
            (recur (rest starts) comp-of (conj comps comp))))
        [comp-of comps]))))

(defn depth-sorted
  "`ids`, layers of `objects` in the parent `parent` from the back to the
  front, as they show: in a 3D space (see `three-d-space?`) of each two
  that cover each other on the screen (what shows of them, within their
  board when it clips, see `visible-corners`, `screen-polygon`,
  `polygons-meet?`) the one behind
  first: the other shows in front of it (see `in-front?`), as layers
  parallel to each other need; where two lie in one plane as they are,
  where they cross by how far their middle comes towards the viewer (see
  `depth`); the rest as they are (see `sorted-by-constraints`); else as
  they are."
  [objects parent ids]
  (if (three-d-space? parent)
    (let [;; what shows of them within the board that sees them, when it clips:
          ;; long layers near the viewer spread far off the board, and the
          ;; orders of what covers nothing there went round in circles (a
          ;; plank drawn over the packs on it)
          board   (some->> (first ids) (get objects) (camera-board objects))
          clip    (when (and (some? board) (not (:show-content board)))
                    (mapv (fn [p] [(:x p) (:y p)]) (:points board)))
          layers  (mapv (fn [id]
                          (let [shape (get objects id)
                                [corners eye :as face] (face objects shape)
                                shown   (visible-corners corners eye)
                                polygon (cond-> (screen-polygon shown eye)
                                          (some? clip) (clip-polygon clip))]
                            {:id id :depth (depth objects shape) :face face :shown shown
                             :polygon polygon :box (polygon-box polygon)}))
                        ids)
          before? (fn [i j]
                    (let [x (nth layers i)
                          y (nth layers j)
                          [fx eye] (:face x)
                          [fy _]   (:face y)
                          [y-front x-front] (fronts fx (:shown x) fy (:shown y) eye)]
                      (cond
                        ;; what does not cover each other needs no order
                        (not (polygons-meet? (:polygon x) (:polygon y))) nil
                        (and y-front (not x-front)) true
                        (and x-front (not y-front)) false
                        ;; meeting at an edge, they cover nothing of each other
                        (and x-front y-front) nil
                        (coplanar? fx fy) (< i j)
                        (< (:depth x) (:depth y)) true
                        (> (:depth x) (:depth y)) false
                        :else (< i j))))]
      (mapv #(:id (nth layers %))
            (sorted-by-constraints (mapv :box layers) before? #(:depth (nth layers %)))))
    ids))

(defn- opens-into-space?
  "Whether a walk of a 3D space goes through `shape` to what it holds: a
  3D space group or a board that opens into the space (see `space-node?`)
  draws nothing of its own, so what it holds sorts with the other layers
  of the space it is in, as CSS sorts the elements of one 3D rendering
  context. Not one that is hidden, nor one whose fills its layers take."
  [objects shape]
  (and (space-node? objects shape) (not (:hidden shape)) (empty? (:fills shape))))

(defn space-layers
  "`ids`, layers of a 3D space of `objects`, with each 3D space group
  among them that opens into it (see `opens-into-space?`) replaced by what
  it holds, as deep as they go, in their order, for `depth-sorted`: as
  render-wasm sorts them (`space_layers`). Returns `[layers groups]`, the
  groups gone through too."
  [objects ids]
  (reduce (fn [[layers groups] id]
            (let [shape (get objects id)]
              (if (and (some? shape) (opens-into-space? objects shape))
                (let [[inner deeper] (space-layers objects (:shapes shape))]
                  [(into layers inner) (into (conj groups id) deeper)])
                [(conj layers id) groups])))
          [[] []]
          ids))

(defn- shown-projection
  "The homography the box of `shape` shows through (see `projection`); of
  a 3D space group or an open board (see `space-node?`), which draws
  nothing itself, as if it drew, through its own tilt and depth too."
  [objects shape]
  (if (space-node? objects shape)
    (let [[m top] (viewed-chain objects shape)
          parent  (get objects (:parent-id top))]
      (mul (when (and (some? parent) (not= uuid/zero (:id parent)))
             (projection objects parent))
           (some-> m (seen (perspective-of objects top)))))
    (projection objects shape)))

(defn- view-w
  "How far in front of the cut of `visible-points` `point` is through the
  homography `h`: positive where it shows."
  [h point]
  (- (+ (* (nth h 6) (dm/get-prop point :x)) (* (nth h 7) (dm/get-prop point :y)) (nth h 8))
     clip-w))

(defn- cut-point
  [a b wa wb]
  (let [t (/ wa (- wa wb))]
    (gpt/point (+ (dm/get-prop a :x) (* t (- (dm/get-prop b :x) (dm/get-prop a :x))))
               (+ (dm/get-prop a :y) (* t (- (dm/get-prop b :y) (dm/get-prop a :y)))))))

(defn visible-points
  "The part of the polygon `points` (closed) of the plane the homography
  `h` maps that shows: where it stays in front of the viewer, cut along
  the line where it comes too near (w is linear in the plane, so that
  line is straight), as a camera cuts what passes it; empty when none of
  it shows. As render-wasm cuts it (`tilt::visible_polygon`)."
  [h points]
  (let [pts (vec points)
        ws  (mapv #(view-w h %) pts)]
    (if (every? pos? ws)
      pts
      (let [n (count pts)]
        (reduce (fn [out i]
                  (let [j  (mod (inc i) n)
                        wa (nth ws i)
                        wb (nth ws j)]
                    (cond-> out
                      (pos? wa)                    (conj (nth pts i))
                      (not= (pos? wa) (pos? wb))   (conj (cut-point (nth pts i) (nth pts j) wa wb)))))
                []
                (range n))))))

(defn- visible-lines
  "The parts of the open polyline `points` of the plane `h` maps that show
  (see `visible-points`): each run in front of the viewer, cut where it
  comes too near."
  [h points]
  (let [pts (vec points)
        ws  (mapv #(view-w h %) pts)]
    (if (every? pos? ws)
      [pts]
      (let [[lines line]
            (reduce (fn [[lines line] i]
                      (let [wa (nth ws i)
                            a  (nth pts i)
                            line (cond-> line (pos? wa) (conj a))]
                        (if (< (inc i) (count pts))
                          (let [b  (nth pts (inc i))
                                wb (nth ws (inc i))]
                            (cond
                              (and (pos? wa) (not (pos? wb)))
                              [(conj lines (conj line (cut-point a b wa wb))) []]

                              (and (not (pos? wa)) (pos? wb))
                              [lines [(cut-point a b wa wb)]]

                              :else [lines line]))
                          [lines line])))
                    [[] []]
                    (range (count pts)))]
        (filterv #(> (count %) 1) (cond-> lines (seq line) (conj line)))))))

(defn project-outline
  "`points` of the flat `shape` (a polygon) as they show, tilted (see
  `projection`), cut where they reach the viewer (see `visible-points`):
  nil when nothing tilts it or none of it shows."
  [objects shape points]
  (when-let [h (shown-projection objects shape)]
    (let [shown (visible-points h points)]
      (when (seq shown)
        (mapv #(project-point h %) shown)))))

(defn projected-points
  "The corners of `shape` as they show, tilted (see `project-outline`)."
  [objects shape]
  (project-outline objects shape (:points shape)))

(defn back-facing?
  "Whether `shape` shows its back: what tilts it (see `projection`)
  turns it over. A flip in the plane is no back."
  [objects shape]
  (boolean
   (when-let [h (projection objects shape)]
     (neg? (det h)))))

;; outlines

(def ^:private curve-steps 12)
(def ^:private ellipse-steps 48)

(defn- ellipse-polyline
  [shape]
  (let [{:keys [x y width height]} (:selrect shape)
        rx  (/ width 2)
        ry  (/ height 2)
        cx  (+ x rx)
        cy  (+ y ry)
        mtx (gtr/transform-matrix shape)]
    {:points (mapv (fn [i]
                     (let [a (/ (* 2 mth/PI i) ellipse-steps)]
                       (gpt/transform (gpt/point (+ cx (* rx (mth/cos a))) (+ cy (* ry (mth/sin a)))) mtx)))
                   (range ellipse-steps))
     :closed? true}))

(defn- path-polylines
  "The subpaths of the path `content` as polylines, their curves in
  `curve-steps` lines."
  [content]
  (let [finish (fn [lines line] (cond-> lines (seq (:points line)) (conj line)))
        [lines line]
        (reduce
         (fn [[lines line] {:keys [command params]}]
           (let [pt (when (some? (:x params)) (gpt/point (:x params) (:y params)))]
             (case command
               :move-to    [(finish lines line) {:points [pt] :closed? false}]
               :line-to    [lines (update line :points (fnil conj []) pt)]
               :curve-to   (let [start (or (peek (:points line)) pt)
                                 h1    (gpt/point (:c1x params) (:c1y params))
                                 h2    (gpt/point (:c2x params) (:c2y params))]
                             [lines (update line :points (fnil into [])
                                            (map #(path.helpers/curve-values start pt h1 h2 (/ % curve-steps)))
                                            (range 1 (inc curve-steps)))])
               :close-path [lines (assoc line :closed? true)]
               [lines line])))
         [[] {:points [] :closed? false}]
         (seq content))]
    (finish lines line)))

(defn outline-polylines
  "The outline of `shape` as it lies flat, polylines of points of the
  page (`{:points :closed?}`): the corners of its box, the points of an
  ellipse, the subpaths of a path or of a boolean."
  [shape]
  (case (:type shape)
    :circle       [(ellipse-polyline shape)]
    (:path :bool) (path-polylines (:content shape))
    [{:points (vec (:points shape)) :closed? true}]))

(defn polyline-length
  "The length of a polyline of `outline-polylines`, px, back to its first
  point when closed."
  [{:keys [points closed?]}]
  (let [pts   (vec points)
        pairs (cond-> (partition 2 1 pts)
                (and closed? (> (count pts) 2)) (concat [[(peek pts) (first pts)]]))]
    (reduce (fn [l [a b]] (+ l (gpt/distance a b))) 0 pairs)))

(defn outline-length
  "The length of the outline of `shape` (see `outline-polylines`), px:
  how much of it a trim draws."
  [shape]
  (reduce + 0 (map polyline-length (outline-polylines shape))))

(defn projected-outline
  "The outline of `shape` (see `outline-polylines`) as it shows, tilted,
  cut where it reaches the viewer (see `visible-points`): a closed line
  stays closed, an open one may come apart; nil when nothing tilts it or
  none of it shows."
  [objects shape]
  (when-let [h (shown-projection objects shape)]
    (let [project (fn [pts] (mapv #(project-point h %) pts))
          lines   (into []
                        (mapcat (fn [{:keys [points closed?] :as line}]
                                  (if closed?
                                    (let [shown (visible-points h points)]
                                      (when (seq shown) [(assoc line :points (project shown))]))
                                    (map (fn [pts] {:points (project pts) :closed? false})
                                         (visible-lines h points)))))
                        (outline-polylines shape))]
      (when (seq lines)
        lines))))

;; the gizmo of the canvas

(defn invert
  "The homography that undoes `h`, nil when `h` folds the plane onto a
  line."
  [h]
  (let [[a b c d e f g h' i] h
        dt (det h)]
    (when-not (mth/almost-zero? dt)
      (mapv #(/ % dt)
            [(- (* e i) (* f h')) (- (* c h') (* b i)) (- (* b f) (* c e))
             (- (* f g) (* d i)) (- (* a i) (* c g)) (- (* c d) (* a f))
             (- (* d h') (* e g)) (- (* b g) (* a h')) (- (* a e) (* b d))]))))

(defn shown-point
  "`point` of the plane `shape` of `objects` lies in, flat (page), where it
  shows (see `projection`), nil when it reaches the viewer."
  [objects shape point]
  (if-let [h (shown-projection objects shape)]
    (project-point h point)
    point))

(defn plane-point
  "The point of the flat plane of `shape` of `objects` (page) that shows
  at `point` (see `shown-point`): the way back from the canvas to the
  layer, nil where no point of it shows."
  [objects shape point]
  (if-let [h (shown-projection objects shape)]
    (when-let [back (invert h)]
      (let [x (dm/get-prop point :x)
            y (dm/get-prop point :y)
            w (+ (* (nth back 6) x) (* (nth back 7) y) (nth back 8))]
        (when-not (mth/almost-zero? w)
          (let [p (gpt/point (/ (+ (* (nth back 0) x) (* (nth back 1) y) (nth back 2)) w)
                             (/ (+ (* (nth back 3) x) (* (nth back 4) y) (nth back 5)) w))]
            (when (some? (project-point h p))
              p)))))
    point))

;; what a point of the canvas hits

(defn- space-layer
  "`[space-id layer]`: the 3D space `shape` of `objects` sorts in by depth
  (see `depth-sorted`), the nearest one it is in, and the layer of it that
  holds `shape`, it or a group or board it is in. A space that opens into
  the one it is in draws nothing (see `space-layers`): its layers sort
  with those of that one. Nil for a shape in none, and for one that opens
  into its space, which draws nothing of its own."
  [objects shape]
  (let [in-space? (fn [shape]
                    (let [parent (get objects (:parent-id shape))]
                      (and (opens-into-space? objects shape)
                           (some? parent)
                           (three-d-space? parent))))]
    (when-not (in-space? shape)
      (loop [layer  shape
             parent (get objects (:parent-id shape))]
        (cond
          (or (nil? parent) (= uuid/zero (:id parent)))
          nil

          (and (three-d-space? parent) (in-space? parent))
          (recur layer (get objects (:parent-id parent)))

          (three-d-space? parent)
          [(:id parent) layer]

          :else
          (recur parent (get objects (:parent-id parent))))))))

(defn- depth-at
  "How far the point of the layer `shape` of `objects` that shows at
  `point` (page, see `plane-point`) comes towards the viewer of its 3D
  space, px (see `depth`): of the layers of one space that show at a
  point, the one that comes furthest shows. Nil where none of it shows."
  [objects shape point]
  (when-let [p (plane-point objects shape point)]
    (let [[m _] (viewed-chain objects shape)]
      (if (some? m)
        (nth (apply44 m [(dm/get-prop p :x) (dm/get-prop p :y) 0]) 2)
        0))))

(defn- back-hidden?
  "Whether `shape` of `objects`, or a group or board it is in below the
  space `space-id`, hides its back and shows it (see `back-facing?`):
  none of it shows."
  [objects shape space-id]
  (loop [shape shape]
    (cond
      (or (nil? shape) (= space-id (:id shape))) false
      (and (:backface-hidden shape) (back-facing? objects shape)) true
      :else (recur (get objects (:parent-id shape))))))

(defn- sorting-spaces
  "The 3D spaces `shape` of `objects` sorts in by depth, the outermost
  first, each as `[space-id layer]` (see `space-layer`): a space that does
  not open into the one it is in (a board with a fill) sorts its own
  layers and is one layer of that one. Empty for a shape in none."
  [objects shape]
  (loop [shape shape
         chain ()]
    (if-let [[space-id :as found] (space-layer objects shape)]
      (recur (get objects space-id) (conj chain found))
      (vec chain))))

(defn- compare-in-front
  "Which of two shapes a point hits shows in front, by their keys of
  `front-first`: negative for `a`. Compared in the outermost space they
  share: the layer that comes further, or, in one layer, in the next
  space down; equal (their order kept) where they part into two spaces,
  one ends, or two layers lie in one plane."
  [a b]
  (cond
    (= a b) 0
    (= :hidden a) 1
    (= :hidden b) -1
    :else
    (loop [[[space-a layer-a depth-a] & a] a
           [[space-b layer-b depth-b] & b] b]
      (cond
        (or (nil? space-a) (nil? space-b) (not= space-a space-b)) 0
        (= layer-a layer-b) (recur a b)
        :else (compare depth-b depth-a)))))

(defn front-first
  "`ids`, shapes of `objects` that `point` (page) hits, from the top one
  down, with those of a 3D space in the order they show there: of the
  layers of one space (see `space-layer`), the one that comes furthest
  towards the viewer at `point` first (see `depth-at`), as the renderer
  draws them by depth, crossing layers too; one that shows nothing there,
  or hides its back and shows it, last. A space in a space (see
  `sorting-spaces`) sorts as one layer of it, what it holds among
  themselves. The others, and the shapes of one layer among themselves,
  keep their places. `ids` itself when nothing changes."
  [objects ids point]
  (let [chains (when (some? point)
                 (into {}
                       (keep (fn [id]
                               (let [chain (some->> (get objects id) (sorting-spaces objects))]
                                 (when (seq chain)
                                   [id chain]))))
                       ids))]
    (if (empty? chains)
      ids
      (let [order  (vec ids)
            outer  #(ffirst (get chains %))
            ;; the shapes of each outermost space, one alone keeping its place
            groups (->> (filter #(contains? chains %) order)
                        (group-by outer)
                        (filter (fn [[_ members]] (next members))))]
        (if (empty? groups)
          ids
          (let [depths (volatile! {})
                ;; by the hundredth of a px: layers in one plane keep their order
                depth  (fn [layer]
                         (let [id (:id layer)]
                           (if (contains? @depths id)
                             (get @depths id)
                             (let [z (or (some-> (depth-at objects layer point) (* 100) mth/round)
                                         ##-Inf)]
                               (vswap! depths assoc id z)
                               z))))
                ;; hidden where it, or a group or board it is in below the
                ;; outermost space, turns its hidden back to the viewer
                key-of (fn [id]
                         (let [chain (get chains id)]
                           (if (back-hidden? objects (get objects id) (ffirst chain))
                             :hidden
                             (mapv (fn [[space-id layer]] [space-id (:id layer) (depth layer)]) chain))))
                ;; once a shape, not once a comparison
                front-keys (into {} (comp (mapcat second) (map (juxt identity key-of))) groups)
                result (reduce (fn [out [space-id members]]
                                 ;; the places of its shapes, filled from the front
                                 (let [slots (keep-indexed (fn [i id] (when (= space-id (outer id)) i)) order)
                                       front (sort (fn [a b] (compare-in-front (get front-keys a) (get front-keys b))) members)]
                                   (reduce (fn [out [i id]] (assoc out i id)) out (map vector slots front))))
                               order
                               groups)]
            (if (= result order) ids result)))))))

(def ^:private gizmo-steps
  "How many lines a ring of the gizmo is drawn with."
  64)

(defn- parent-chain
  "`[m44 top]` as `viewed-chain`, without the tilt and depth of `shape`
  itself: where the 3D space groups `shape` is in, and the camera that
  sees them, take the points of the space it lies in; nil when they keep
  them."
  [objects shape]
  (let [[m top] (loop [m   nil
                       top shape]
                  (let [parent (get objects (:parent-id top))]
                    (if (and (some? parent) (not= uuid/zero (:id parent)) (space-node? objects parent))
                      (recur (if-let [pm (model44 parent)] (if m (mul44 pm m) pm) m) parent)
                      [m top])))]
    (if-let [v (some-> (camera-of objects top) camera-view)]
      [(if m (mul44 v m) v) top]
      [m top])))

(defn- gizmo-pivot
  "Where `shape` tilts about, `[x y z]` in its box before it turns (see
  `box-point`): its origin (see `tilt-origin`), or while an animation
  plays it the pivot of `:tilt-pivot` where it rests (see `tilt44`)."
  [shape]
  (if-let [{:keys [x y rest-x rest-y]} (:tilt-pivot shape)]
    (let [[ox oy] (box-point shape x y)
          [dx dy dz] (lift shape x y rest-x rest-y)]
      [(+ ox dx) (+ oy dy) dz])
    (let [[ox oy] (tilt-origin shape)]
      (box-point shape ox oy))))

(defn- ring-offsets
  "The points of the ring `axis` of the gizmo, radius `r`, from the pivot
  in the box of `shape` (see `gizmo`), in the way its value grows: `:z`
  in the plane (`:rotation`), `:x` across it about the X axis
  (`:rotate-x`), `:y` across it about the Y axis as the tilt about X
  leaves it (`:rotate-y`, see `rotation44`)."
  [shape axis r]
  (let [rx (rotate-x44 (or (:rotate-x shape) 0))]
    (mapv (fn [i]
            (let [a (/ (* 2 mth/PI i) gizmo-steps)
                  c (* r (mth/cos a))
                  s (* r (mth/sin a))]
              (case axis
                :z [c s 0]
                :x [0 c s]
                :y (apply44 rx [c 0 (- s)]))))
          (range (inc gizmo-steps)))))

(defn- homogeneous
  "`[x y w]` of the point `[x y z]` through the 4×4 `m` (its rows of x, y
  and w)."
  [m [x y z]]
  [(+ (* (nth m 0) x) (* (nth m 1) y) (* (nth m 2) z) (nth m 3))
   (+ (* (nth m 4) x) (* (nth m 5) y) (* (nth m 6) z) (nth m 7))
   (+ (* (nth m 12) x) (* (nth m 13) y) (* (nth m 14) z) (nth m 15))])

(defn- gizmo-sight
  "How the points of the box of `shape` of `objects` show (see `gizmo`):
  `{:view :eye :flat :pivot}`, the box to the space of the viewer, the
  perspective after it, the homography of the flat layers it is in (nil:
  none) and where it tilts about in its box (see `gizmo-pivot`)."
  [objects shape]
  (let [[chain top] (parent-chain objects shape)
        frame       (mul44 (translate44 0 0 (or (:translate-z shape) 0))
                           (matrix->m44 (gtr/transform-matrix shape)))
        persp       (perspective-of objects top)
        vp          (:vp persp)
        parent      (get objects (:parent-id shape))]
    {:view  (if (some? chain) (mul44 chain frame) frame)
     :eye   (about44 (perspective44 (:distance persp)) [(dm/get-prop vp :x) (dm/get-prop vp :y) 0])
     :flat  (when (and (some? parent) (not= uuid/zero (:id parent)))
              (projection objects parent))
     :pivot (gizmo-pivot shape)}))

(defn- sight-point
  "The point `[x y z]` of the box seen through `sight` (see
  `gizmo-sight`), nil when it reaches the viewer."
  [{:keys [view eye flat]} point]
  (let [[x y w] (homogeneous eye (apply44 view point))]
    (when (> w clip-w)
      (cond-> (gpt/point (/ x w) (/ y w))
        (some? flat) (->> (project-point flat))))))

(defn- gizmo-axes
  "How the axes of the box of `shape` of `objects` show at its pivot: the
  three columns `[x y]` of how far a step along each moves it on the page,
  divided by the most the view stretches it there (the larger singular
  value), so that they turn but keep their size: a layer near the viewer,
  shown bigger, or seen through a flat tilted layer keeps a gizmo of one
  size (see `gizmo`). Nil when its pivot reaches the viewer."
  [sight]
  (let [pivot  (:pivot sight)
        center (sight-point sight pivot)
        step   0.5]
    (when (some? center)
      (let [cols (mapv (fn [axis]
                         (if-let [p (sight-point sight (mapv + pivot (mapv #(* step %) axis)))]
                           [(/ (- (:x p) (:x center)) step) (/ (- (:y p) (:y center)) step)]
                           [0 0]))
                       [[1 0 0] [0 1 0] [0 0 1]])
            ;; J·Jᵀ, 2×2, its larger eigenvalue the square of the stretch
            a    (reduce + (map #(* (nth % 0) (nth % 0)) cols))
            d    (reduce + (map #(* (nth % 1) (nth % 1)) cols))
            bc   (reduce + (map #(* (nth % 0) (nth % 1)) cols))
            half (/ (+ a d) 2)
            big  (+ half (mth/sqrt (max 0 (- (* half half) (- (* a d) (* bc bc))))))
            s    (mth/sqrt big)]
        (when (> s 1e-9)
          {:center center
           :cols   (mapv (fn [[x y]] [(/ x s) (/ y s)]) cols)})))))

(defn gizmo
  "The 3D gizmo of `shape` of `objects` on the canvas: its rings, radius
  `r` (px of the page), about where it tilts (see `gizmo-pivot`), turned as
  its box shows there, with no perspective (see `gizmo-axes`): together
  the outline of a ball of radius `r` whatever the layer shows like.
  `{:pivot point :rings {:x runs :y runs :z runs}}`, nil when the pivot
  reaches the viewer. One ring a value, as the renderer turns a layer (CSS
  `rotate(z) rotateX(x) rotateY(y)`): the ring `:z` lies in the plane of
  its parent space, `:x` stands across it on the X axis of the layer turned
  in the plane, `:y` on its Y axis as the tilt about X leaves it; a drag
  along a ring changes its value only. Each ring is a vector of runs of
  points `{:x :y :z :front?}` in the way its value grows, `:z` how much
  nearer the viewer than the pivot the point is, `:front?` when it is no
  farther."
  [objects shape r]
  (let [{:keys [view pivot] :as sight} (gizmo-sight objects shape)]
    (when-let [{:keys [center cols]} (gizmo-axes sight)]
      (let [[[x0 y0] [x1 y1] [x2 y2]] cols
            pivot-z (nth (apply44 view pivot) 2)
            point   (fn [[ox oy oz]]
                      (let [z (- (nth (apply44 view (mapv + pivot [ox oy oz])) 2) pivot-z)]
                        {:x (+ (:x center) (* x0 ox) (* x1 oy) (* x2 oz))
                         :y (+ (:y center) (* y0 ox) (* y1 oy) (* y2 oz))
                         :z z
                         :front? (>= z -1e-6)}))]
        {:pivot center
         :rings (into {}
                      (map (fn [axis] [axis [(mapv point (ring-offsets shape axis r))]]))
                      [:x :y :z])}))))
