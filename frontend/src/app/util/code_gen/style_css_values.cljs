;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL


(ns app.util.code-gen.style-css-values
  (:require
   [app.common.animation.css :as acss]
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.logging :as log]
   [app.common.math :as mth]
   [app.common.types.shape.layout :as ctl]
   [app.main.ui.formats :as fmt]
   [app.util.code-gen.common :as cgc]
   [app.util.color :as uc]
   [cuerdas.core :as str]))

(defn fill->color
  [{:keys [fill-color fill-opacity fill-color-gradient fill-image]}]
  {:color fill-color
   :opacity fill-opacity
   :gradient fill-color-gradient
   :image fill-image})

(defn- missing-parent?
  "True when the parent of `shape` is not in `objects`, which happens in a
  damaged file; the position, relative to the parent, cannot be computed."
  [objects shape]
  (let [missing? (not (contains? objects (:parent-id shape)))]
    (when missing?
      (log/wrn :hint "shape parent not found"
               :shape-id (dm/str (:id shape))
               :parent-id (dm/str (:parent-id shape))))
    missing?))

(defn get-shape-position
  [shape objects coord]

  (when (and (not (cfh/root-frame? shape))
             (or (not (ctl/any-layout-immediate-child? objects shape))
                 (ctl/position-absolute? shape))
             (not (missing-parent? objects shape)))

    (let [parent (get objects (:parent-id shape))

          parent-value (dm/get-in parent [:selrect coord])

          ;; In CSS an absolutely positioned element is placed relative to the
          ;; parent's padding box (i.e. inside its border), but Penpot
          ;; coordinates are relative to the border box. We discount the parent
          ;; border width so the element keeps its position when the parent has
          ;; a border.
          parent-stroke (first (:strokes parent))
          border-width  (if (and (some? parent-stroke)
                                 (not= :none (:stroke-style parent-stroke))
                                 (not (cgc/svg-markup? parent)))
                          (d/nilv (:stroke-width parent-stroke) 0)
                          0)

          [selrect _ _]
          (-> (:points shape)
              (gsh/transform-points (gsh/shape->center parent) (:transform-inverse parent (gmt/matrix)))
              (gsh/calculate-geometry))

          shape-value (get selrect coord)]
      (- shape-value parent-value border-width))))

(defn get-shape-size
  [shape objects type]
  (let [parent (cfh/get-parent objects (:id shape))
        sizing (if (= type :width)
                 (:layout-item-h-sizing shape)
                 (:layout-item-v-sizing shape))]
    (cond
      (and (ctl/flex-layout-immediate-child? objects shape)
           (or (and (= type :height)
                    (contains? #{:row :row-reverse} (:layout-flex-dir parent))
                    (= :fill (:layout-item-v-sizing shape)))
               (and (= type :width)
                    (contains? #{:column :column-reverse} (:layout-flex-dir parent))
                    (= :fill (:layout-item-h-sizing shape)))))
      :fill

      (and (ctl/flex-layout-immediate-child? objects shape) (= sizing :fill))
      nil

      ;; Grid fill children stretch to fill their cell (minus margins) via
      ;; justify-self/align-self: stretch, so we avoid emitting an explicit
      ;; 100% size that would overflow the track when a margin is present.
      (and (ctl/grid-layout-immediate-child? objects shape) (= sizing :fill))
      nil

      (and (ctl/any-layout? shape) (= sizing :auto) (not (cgc/svg-markup? shape)))
      sizing

      (some? (:selrect shape))
      (-> shape :selrect type)

      (some? (get shape type))
      (get shape type))))

(defn get-stroke-data
  [stroke]
  (let [width (:stroke-width stroke)
        style (:stroke-style stroke)
        color {:color (:stroke-color stroke)
               :opacity (:stroke-opacity stroke)
               :gradient (:stroke-color-gradient stroke)}]

    (when (and (some? stroke) (not= :none (:stroke-style stroke)))
      {:color color
       :style style
       :width width})))

(defn area-cell?
  [{:keys [position area-name]}]
  (and (= position :area) (d/not-empty? area-name)))

(defn get-grid-coord
  [shape objects prop span-prop]
  (when (and (ctl/grid-layout-immediate-child? objects shape)
             (not (ctl/position-absolute? shape)))
    (let [parent (get objects (:parent-id shape))
          cell (ctl/get-cell-by-shape-id parent (:id shape))]
      (when (and
             (not (and (= (:position cell) :area) (d/not-empty? (:area-name cell))))
             (or (= (:position cell) :manual)
                 (> (:row-span cell) 1)
                 (> (:column-span cell) 1)))
        (if (> (get cell span-prop) 1)
          (dm/str (get cell prop) " / " (+ (get cell prop) (get cell span-prop)))
          (get cell prop))))))

;; SHAPE VALUES

(defn- prototype-scroll
  "How the board `shape` scrolls its content in the prototype (Penpot
  Motion, see `app.main.data.viewer.scroll`): `:vertical`, `:horizontal`
  or `:both`, a top board vertically only; nil."
  [shape]
  (let [scroll (:scroll-overflow shape)]
    (if (cfh/root-frame? shape)
      (when (contains? #{:vertical :both} scroll) :vertical)
      scroll)))

(defn sticky-axes
  "The axes along which the layer `shape` of `objects`, sticky in the
  prototype (see `cfh/sticky-scroll?`), sticks as CSS `position: sticky`
  does in a flex or grid layout: those of the nearest board around it
  that scrolls its content (see `prototype-scroll`), else the page's,
  vertically. Nil for any other layer and for one placed absolutely: out
  of the flow, it keeps its place."
  [shape objects]
  (when (and (cfh/sticky-scroll? shape)
             (ctl/any-layout-immediate-child? objects shape)
             (not (ctl/position-absolute? shape)))
    (or (some (fn [id]
                (let [board (get objects id)]
                  (when (cfh/frame-shape? board)
                    (case (prototype-scroll board)
                      :vertical   #{:y}
                      :horizontal #{:x}
                      :both       #{:x :y}
                      nil))))
              (cfh/get-parent-ids-seq objects (:id shape)))
        #{:y})))

(defn sticky-side
  "The edge at which the layer `shape` of `objects` sticks as CSS
  `position: sticky` does (see `cfh/sticky-side`), along the axes it
  sticks along (see `sticky-axes`): nil when it does not, and for an edge
  along none of them."
  [shape objects]
  (some->> (sticky-axes shape objects) (cfh/sticky-side shape)))

(defn- sticky-inset
  "The inset of CSS `position: sticky` of the layer `shape` of `objects`
  at the edge `edge` (see `sticky-side`): its offset there, nil at the
  others."
  [shape objects edge]
  (when (= edge (sticky-side shape objects))
    (or (:sticky-offset shape) 0)))

(defn- holds-sticky?
  "Whether a layer in the board `shape` of `objects` sticks as CSS
  `position: sticky` does (see `sticky-axes`) to a board around `shape`
  or the page: one in a board in it that scrolls in the prototype sticks
  there."
  [shape objects]
  (letfn [(holds? [id]
            (when-let [child (get objects id)]
              (or (some? (sticky-side child objects))
                  (and (nil? (prototype-scroll child))
                       (some holds? (:shapes child))))))]
    (boolean (some holds? (:shapes shape)))))

(defn- get-position
  [shape objects]
  (cond
    (some? (sticky-side shape objects))
    :sticky

    (or (and (ctl/any-layout-immediate-child? objects shape)
             (not (ctl/position-absolute? shape))
             (or (cfh/group-like-shape? shape)
                 (cfh/frame-shape? shape)
                 (cgc/svg-markup? shape)))
        (cfh/root-frame? shape))
    :relative

    (and (ctl/any-layout-immediate-child? objects shape)
         (not (ctl/position-absolute? shape)))
    nil

    :else
    :absolute))

(defn- get-left-position
  [shape objects]
  (if (some? (sticky-side shape objects))
    (sticky-inset shape objects :left)
    (get-shape-position shape objects :x)))

(defn- get-top-position
  [shape objects]
  (if (some? (sticky-side shape objects))
    (sticky-inset shape objects :top)
    (get-shape-position shape objects :y)))

(defn- get-flex
  [shape objects]
  (let [parent (cfh/get-parent objects (:id shape))]
    (when (and (ctl/flex-layout-immediate-child? objects shape)
               (or (and (contains? #{:row :row-reverse} (:layout-flex-dir parent))
                        (= :fill (:layout-item-h-sizing shape)))
                   (and (contains? #{:column :column-reverse} (:layout-flex-dir parent))
                        (= :fill (:layout-item-v-sizing shape)))))
      1)))

(defn- get-width
  [shape objects options]
  (let [root? (contains? (:root-shapes options) (:id shape))]
    (if (and root? (ctl/any-layout? shape))
      :fill
      ;; Don't set fixed width for auto-width text shapes
      (when-not (and (cfh/text-shape? shape) (= (:grow-type shape) :auto-width))
        (get-shape-size shape objects :width)))))

(defn- get-height
  [shape objects options]
  (let [root? (contains? (:root-shapes options) (:id shape))]
    (when-not (and root? (ctl/any-layout? shape))
      ;; Don't set fixed height for auto-height text shapes
      (when-not (and (cfh/text-shape? shape) (= (:grow-type shape) :auto-height))
        (get-shape-size shape objects :height)))))

(defn- get-flex-grow
  [shape options]
  (let [root? (contains? (:root-shapes options) (:id shape))]
    (when (and root? (ctl/any-layout? shape))
      1)))

(declare get-flat-transform)

(defn- tilt-transform
  "The depth and 3D rotation of `shape` (see `app.common.geom.tilt`) as
  CSS, after its turn in the plane: towards the viewer, then in its own
  axes, around its origin (see `gtl/tilt-origin`), off its middle (the
  `transform-origin` of the CSS) by a move there and back."
  [shape]
  (when (gtl/three-d? shape)
    (let [[fx fy] (gtl/tilt-origin shape)
          dx      (mth/precision (* (- fx 0.5) (dm/get-in shape [:selrect :width] 0)) 2)
          dy      (mth/precision (* (- fy 0.5) (dm/get-in shape [:selrect :height] 0)) 2)
          off?    (not (and (mth/almost-zero? dx) (mth/almost-zero? dy)))
          move    (fn [x y] (dm/str "translate(" (fmt/format-number x) "px, " (fmt/format-number y) "px)"))]
      (->> [(when (gtl/lifted? shape)
              (dm/str "translateZ(" (fmt/format-number (:translate-z shape)) "px)"))
            (when (gtl/tilted? shape)
              (cond->> (dm/str "rotateX(" (fmt/format-number (or (:rotate-x shape) 0)) "deg) "
                               "rotateY(" (fmt/format-number (or (:rotate-y shape) 0)) "deg)")
                off? (#(dm/str (move dx dy) " " % " " (move (- dx) (- dy))))))]
           (remove nil?)
           (str/join " ")))))

(defn camera-transform
  "The camera of the board `shape` of `objects` is right in, as it rests,
  as CSS functions before its transform (see `acss/camera-transform`),
  turning about its middle: nil while the camera rests. CSS has no camera:
  the layers in the board take its move and turn."
  [shape objects]
  (let [board (get objects (:parent-id shape))]
    (when (and (acss/camera-layer? objects shape) (gtl/camera-moved? board))
      (acss/camera-transform (acss/camera-origin board shape 0.5 0.5) (acss/camera-values board)))))

(defn- get-transform
  "The transform of `shape`: the camera of its board first (see
  `camera-transform`), but with `:no-camera?` (the transform an animation
  keeps, which writes the camera itself) and on a layout child the code
  wraps (its wrapper takes it, see `shape->wrapper-css-properties`); its
  transform in the plane, its tilt and depth."
  [shape objects {:keys [no-camera?]}]
  (let [camera (when-not (or no-camera? (cgc/has-wrapper? objects shape))
                 (camera-transform shape objects))
        parts  (remove nil? [camera (get-flat-transform shape objects) (tilt-transform shape)])]
    (when (seq parts)
      (str/join " " parts))))

(defn- tilted-children
  "The layers of `shape` that leave the plane, or are 3D spaces (see
  `app.common.geom.tilt`): CSS sees them with the perspective of their
  parent element. None for a 3D space group or a board that opens into
  a 3D space, whose layers share the space of its parent element (see
  `gtl/space-node?`)."
  [shape objects]
  (when-not (gtl/space-node? objects shape)
    (into []
          (comp (map #(get objects %))
                (filter #(or (gtl/three-d? %) (gtl/three-d-space? %))))
          (:shapes shape))))

(defn- seen-child
  "A layer of `shape` CSS sees with the perspective of `shape`: a tilted
  one (see `tilted-children`), or, of a board whose camera moved (see
  `camera-transform`), any."
  [shape objects]
  (or (first (tilted-children shape objects))
      (when (and (cfh/frame-shape? shape) (gtl/camera-moved? shape))
        (some #(let [child (get objects %)]
                 (when (and (some? child) (acss/camera-layer? objects child)) child))
              (:shapes shape)))))

(defn- get-perspective
  "The perspective of the board of the tilted layers of `shape`, or of a
  board whose camera moved; none for an orthographic one, which sees them
  without."
  [shape objects]
  (when-let [child (seen-child shape objects)]
    (let [{:keys [distance orthographic?]} (gtl/perspective-of objects child)]
      (when-not orthographic?
        (fmt/format-pixels distance)))))

(defn- get-perspective-origin
  "The vanishing point of the tilted layers of `shape` (the middle of
  their board) in its box."
  [shape objects]
  (when-let [child (seen-child shape objects)]
    (let [{:keys [vp orthographic?]} (gtl/perspective-of objects child)
          box                        (:selrect shape)]
      (when-not orthographic?
        (dm/str (fmt/format-pixels (- (:x vp) (:x box))) " "
                (fmt/format-pixels (- (:y vp) (:y box))))))))

(defn- planar-turn?
  "Whether a tilt of `shape` keeps it in the plane of its parent, front or
  back."
  [shape]
  (and (mth/almost-zero? (mod (or (:rotate-x shape) 0) 180))
       (mth/almost-zero? (mod (or (:rotate-y shape) 0) 180))))

(defn- get-transform-style
  "`preserve-3d` for a 3D space (see `gtl/three-d-space?`), and for a
  tilted `shape` whose layers hide their back faces in its plane, a card
  that flips: CSS judges their backs by its tilt too. Only when it groups
  nothing CSS would flatten it for (a clip, opacity, a filter, a blend or
  a mask)."
  [shape objects]
  (cond
    (gtl/three-d-space? shape)
    "preserve-3d"

    (and (gtl/tilted? shape)
         (some #(and (:backface-hidden %) (planar-turn? %))
               (map #(get objects %) (:shapes shape)))
         (not (and (cfh/frame-shape? shape) (not (:show-content shape))))
         (< (- 1 (or (:opacity shape) 1)) 0.001)
         (empty? (:blur shape))
         (empty? (:shadow shape))
         (contains? #{nil :normal} (:blend-mode shape))
         (not (:masked-group shape)))
    "preserve-3d"))

(defn- get-flat-transform
  [shape objects]
  (if (cgc/svg-markup? shape)
    (let [parent (get objects (:parent-id shape))
          transform
          (:transform-inverse parent (gmt/matrix))

          transform-str (when-not (gmt/unit? transform) (fmt/format-matrix transform))]

      (if (cgc/has-wrapper? objects shape)
        (dm/str "translate(-50%, -50%) " (d/nilv transform-str ""))
        transform-str))

    (let [parent (get objects (:parent-id shape))

          transform
          (gmt/multiply (:transform shape (gmt/matrix))
                        (:transform-inverse parent (gmt/matrix)))

          transform-str (when-not (gmt/unit? transform) (fmt/format-matrix transform))]

      (if (cgc/has-wrapper? objects shape)
        (dm/str "translate(-50%, -50%) " (d/nilv transform-str ""))
        transform-str))))

(defn- get-background
  [{:keys [fills] :as shape}]
  (let [single-fill? (= (count fills) 1)]
    (when (and (not (cgc/svg-markup? shape)) (not (cfh/group-shape? shape)) single-fill?)
      (-> (fill->color (first fills))
          (assoc :size (uc/get-gradient-size shape))))))

(defn stroke-per-side-widths
  "Returns [top right bottom left] when the stroke sides actually
  differ; nil otherwise."
  [stroke]
  (let [width  (:stroke-width stroke)
        top    (d/nilv (:stroke-width-top stroke) width)
        right  (d/nilv (:stroke-width-right stroke) width)
        bottom (d/nilv (:stroke-width-bottom stroke) width)
        left   (d/nilv (:stroke-width-left stroke) width)]
    (when-not (= top right bottom left)
      [top right bottom left])))

(defn- get-border
  [shape]
  (when-not (cgc/svg-markup? shape)
    (some-> (get-stroke-data (first (:strokes shape)))
            (assoc-in [:color :size] (uc/get-gradient-size shape)))))

(defn- get-border-image
  "The border of `shape` when its stroke has a gradient: CSS cannot paint a
  gradient with `border`, so it goes to `border-image`."
  [shape]
  (let [border (get-border shape)]
    (when (some? (get-in border [:color :gradient]))
      border)))

(defn- get-border-side-width
  [shape-or-stroke index]
  (let [stroke (if (contains? shape-or-stroke :strokes)
                 (first (:strokes shape-or-stroke))
                 shape-or-stroke)]
    (when-let [widths (stroke-per-side-widths stroke)]
      {:width (nth widths index)})))

(defn- get-border-radius
  [{:keys [rx r1 r2 r3 r4] :as shape}]
  (cond
    (cfh/circle-shape? shape)
    "50%"

    (some? rx)
    [rx]

    (every? some? [r1 r2 r3 r4])
    [r1 r2 r3 r4]))

(defn- get-corner-radius
  "The radius of the corner `r` of `shape`: half of its box on an ellipse,
  which the code draws as a box, so it shows round; else the corner's,
  when it rounds."
  [shape r]
  (cond
    (cfh/circle-shape? shape) "50%"
    (and r (not= r 0))        [r]))

(defn- get-border-start-start-radius
  [shape]
  (get-corner-radius shape (:r1 shape)))

(defn- get-border-start-end-radius
  [shape]
  (get-corner-radius shape (:r2 shape)))

(defn- get-border-end-start-radius
  [shape]
  (get-corner-radius shape (:r3 shape)))

(defn- get-border-end-end-radius
  [shape]
  (get-corner-radius shape (:r4 shape)))

(defn- get-border-style
  [stroke]
  (when-not (cgc/svg-markup? stroke)
    (get-stroke-data stroke)))

(defn- get-border-width
  [stroke]
  (when-not (cgc/svg-markup? stroke)
    (get-stroke-data stroke)))

(defn- get-border-color
  [stroke]
  (when-not (cgc/svg-markup? stroke)
    (get-stroke-data stroke)))

(defn- get-box-shadow
  [shape]
  (when-not (cgc/svg-markup? shape)
    (:shadow shape)))

(defn- get-filter
  "The blur of `shape`, px (none when hidden), or, when the light or the
  depth cues of its board show it (see `gtl/scene-effects`), `{:blur
  :brightness}`, its blur and theirs (their variances add)."
  [shape objects]
  (when-not (cgc/svg-markup? shape)
    (let [own                     (when-not (get-in shape [:blur :hidden])
                                    (get-in shape [:blur :value]))
          {:keys [shade] :as fx}  (gtl/scene-effects objects shape)
          blur                    (if-let [cued (:blur fx)]
                                    (mth/sqrt (+ (* (or own 0) (or own 0)) (* cued cued)))
                                    own)]
      (if (some? shade)
        {:blur blur :brightness shade}
        blur))))

(defn- get-backdrop-filter
  [shape]
  (when-not (cgc/svg-markup? shape)
    (get-in shape [:background-blur :value])))

(defn- get-display
  [shape]
  (cond
    (:hidden shape) "none"
    (ctl/flex-layout? shape) "flex"
    (ctl/grid-layout? shape) "grid"))

(defn- get-opacity
  "The opacity of `shape`, faded by the depth cues of its board (see
  `gtl/scene-effects`)."
  [shape objects]
  (let [opacity (* (or (:opacity shape) 1) (:fade (gtl/scene-effects objects shape) 1))]
    (when (< opacity 1)
      opacity)))

(defn- get-overflow
  [shape objects]
  (when (and (cfh/frame-shape? shape)
             (not (cgc/svg-markup? shape)))
    (let [scroll (prototype-scroll shape)]
      (case scroll
        :vertical   "hidden auto"
        :horizontal "auto hidden"
        :both       "auto"
        (when-not (:show-content shape)
          ;; `hidden` would make it the box a sticky layer in it sticks
          ;; in, which does not scroll: `clip` clips as well
          (if (holds-sticky? shape objects) "clip" "hidden"))))))

(defn- get-flex-direction
  [shape]
  (:layout-flex-dir shape))

(defn- get-align-items
  [shape]
  (:layout-align-items shape))

(defn- get-align-content
  [shape]
  (:layout-align-content shape))

(defn- get-justify-items
  [shape]
  (:layout-justify-items shape))

(defn- get-justify-content
  [shape]
  (:layout-justify-content shape))

(defn- get-flex-wrap
  [shape]
  (:layout-wrap-type shape))

(defn- get-gap
  [shape]
  (let [[g1 g2] (ctl/gaps shape)]
    (when (and (= g1 g2) (or (not= g1 0) (not= g2 0)))
      [g1])))

(defn- get-row-gap
  [shape]
  (let [[g1 g2] (ctl/gaps shape)]
    (when (and (not= g1 g2) (not= g1 0)) [g1])))

(defn- get-column-gap
  [shape]
  (let [[g1 g2] (ctl/gaps shape)]
    (when (and (not= g1 g2) (not= g2 0)) [g2])))

(defn- get-padding
  [{:keys [layout-padding]}]
  (when (some? layout-padding)
    (let [default-padding {:p1 0 :p2 0 :p3 0 :p4 0}
          {:keys [p1 p2 p3 p4]} (merge default-padding layout-padding)]
      (when (or (not= p1 0) (not= p2 0) (not= p3 0) (not= p4 0))
        [p1 p2 p3 p4]))))

(defn- get-padding-block-start
  [{:keys [layout-padding]}]
  (when (and (:p1 layout-padding) (not= (:p1 layout-padding) 0))
    [(:p1 layout-padding)]))

(defn- get-padding-inline-end
  [{:keys [layout-padding]}]
  (when (and (:p2 layout-padding) (not= (:p2 layout-padding) 0))
    [(:p2 layout-padding)]))

(defn- get-padding-block-end
  [{:keys [layout-padding]}]
  (when (and (:p3 layout-padding) (not= (:p3 layout-padding) 0))
    [(:p3 layout-padding)]))

(defn- get-padding-inline-start
  [{:keys [layout-padding]}]
  (when (and (:p4 layout-padding) (not= (:p4 layout-padding) 0))
    [(:p4 layout-padding)]))

(defn- get-grid-template-rows
  [shape]
  (:layout-grid-rows shape))

(defn- get-grid-template-columns
  [shape]
  (:layout-grid-columns shape))

(defn- get-grid-template-areas
  [shape]
  (when (and (ctl/grid-layout? shape)
             (some area-cell? (vals (:layout-grid-cells shape))))
    (let [result
          (->> (d/enumerate (:layout-grid-rows shape))
               (map
                (fn [[row _]]
                  (dm/str
                   "\""
                   (->> (d/enumerate (:layout-grid-columns shape))
                        (map (fn [[column _]]
                               (let [cell (ctl/get-cell-by-position shape (inc row) (inc column))]
                                 (str/replace (:area-name cell ".") " " "-"))))
                        (str/join " "))
                   "\"")))
               (str/join "\n"))]
      result)))

(defn- get-grid-column
  [shape objects]
  (get-grid-coord shape objects :column :column-span))

(defn- get-grid-row
  [shape objects]
  (get-grid-coord shape objects :row :row-span))

(defn- get-grid-area
  [shape objects]
  (when (and (ctl/grid-layout-immediate-child? objects shape)
             (not (ctl/position-absolute? shape)))
    (let [parent (get objects (:parent-id shape))
          cell (ctl/get-cell-by-shape-id parent (:id shape))]
      (when (and (= (:position cell) :area) (d/not-empty? (:area-name cell)))
        (str/replace (:area-name cell) " " "-")))))

(defn- get-flex-shrink
  [shape objects]
  (when (and (ctl/flex-layout-immediate-child? objects shape)

             (not (and (contains? #{:row :reverse-row} (:layout-flex-dir shape))
                       (= :fill (:layout-item-h-sizing shape))))

             (not (and (contains? #{:column :column-row} (:layout-flex-dir shape))
                       (= :fill (:layout-item-v-sizing shape))))

             ;;(not= :fill (:layout-item-h-sizing shape))
             ;;(not= :fill (:layout-item-v-sizing shape))
             (not= :auto (:layout-item-h-sizing shape))
             (not= :auto (:layout-item-v-sizing shape)))
    0))

(defn- get-margin
  [{:keys [layout-item-margin] :as shape} objects]
  ;; Absolutely positioned children are out of the layout flow, so their
  ;; margin must not be emitted.
  (when (and (ctl/any-layout-immediate-child? objects shape)
             (not (ctl/position-absolute? shape)))
    (let [default-margin {:m1 0 :m2 0 :m3 0 :m4 0}
          {:keys [m1 m2 m3 m4]} (merge default-margin layout-item-margin)]
      (when (or (not= m1 0) (not= m2 0) (not= m3 0) (not= m4 0))
        [m1 m2 m3 m4]))))

(defn- get-margin-block-start
  [{:keys [layout-item-margin] :as shape} objects]
  (when (and (ctl/any-layout-immediate-child? objects shape) (not (ctl/position-absolute? shape)) (:m1 layout-item-margin) (not= (:m1 layout-item-margin) 0))
    [(:m1 layout-item-margin)]))

(defn- get-margin-inline-end
  [{:keys [layout-item-margin] :as shape} objects]
  (when (and (ctl/any-layout-immediate-child? objects shape) (not (ctl/position-absolute? shape)) (:m2 layout-item-margin) (not= (:m2 layout-item-margin) 0))
    [(:m2 layout-item-margin)]))

(defn- get-margin-block-end
  [{:keys [layout-item-margin] :as shape} objects]
  (when (and (ctl/any-layout-immediate-child? objects shape) (not (ctl/position-absolute? shape)) (:m3 layout-item-margin) (not= (:m3 layout-item-margin) 0))
    [(:m3 layout-item-margin)]))

(defn- get-margin-inline-start
  [{:keys [layout-item-margin] :as shape} objects]
  (when (and (ctl/any-layout-immediate-child? objects shape) (not (ctl/position-absolute? shape)) (:m4 layout-item-margin) (not= (:m4 layout-item-margin) 0))
    [(:m4 layout-item-margin)]))


(defn- get-z-index
  [{:keys [layout-item-z-index] :as shape} objects]
  (cond
    (cfh/root-frame? shape)
    0

    ;; over the layers that scroll under it, as in the prototype
    (some? (sticky-side shape objects))
    (or layout-item-z-index 1)

    (ctl/any-layout-immediate-child? objects shape)
    layout-item-z-index))

(defn- get-max-height
  [shape objects]
  (cond
    (ctl/any-layout-immediate-child? objects shape)
    (:layout-item-max-h shape)))

(defn- get-min-height
  [shape objects]
  (cond
    (and (ctl/any-layout-immediate-child? objects shape) (some? (:layout-item-min-h shape)))
    (:layout-item-min-h shape)
    (and (ctl/auto-height? shape) (cfh/frame-shape? shape) (not (:show-content shape)))
    (-> shape :selrect :height)))

(defn- get-max-width
  [shape objects]
  (cond
    (ctl/any-layout-immediate-child? objects shape)
    (:layout-item-max-w shape)))

(defn- get-min-width
  [shape objects]
  (cond
    (and (ctl/any-layout-immediate-child? objects shape) (some? (:layout-item-min-w shape)))
    (:layout-item-min-w shape)

    (and (ctl/auto-width? shape) (cfh/frame-shape? shape) (not (:show-content shape)))
    (-> shape :selrect :width)))

(defn- get-align-self
  [shape objects]
  (cond
    (ctl/flex-layout-immediate-child? objects shape)
    (:layout-item-align-self shape)

    (ctl/grid-layout-immediate-child? objects shape)
    (let [parent (get objects (:parent-id shape))
          cell (ctl/get-cell-by-shape-id parent (:id shape))
          align-self (:align-self cell)]
      (cond
        (not= align-self :auto) align-self
        ;; Fill children rely on stretch to fill the cell minus their margins.
        (= :fill (:layout-item-v-sizing shape)) :stretch))))

(defn- get-justify-self
  [shape objects]
  (cond
    (ctl/grid-layout-immediate-child? objects shape)
    (let [parent (get objects (:parent-id shape))
          cell (ctl/get-cell-by-shape-id parent (:id shape))
          justify-self (:justify-self cell)]
      (cond
        (not= justify-self :auto) justify-self
        ;; Fill children rely on stretch to fill the cell minus their margins.
        (= :fill (:layout-item-h-sizing shape)) :stretch))))

(defn- get-grid-auto-flow
  [shape]
  (when (and (ctl/grid-layout? shape) (= (:layout-grid-dir shape) :column))
    "column"))

(defn get-value
  "Get the value for a given CSS property from a shape"
  [property shape objects options]
  (case property
    ;; Positioning
    :position (get-position shape objects)
    :left (get-left-position  shape objects)
    :top (get-top-position  shape objects)
    :right (sticky-inset shape objects :right)
    :bottom (sticky-inset shape objects :bottom)
    :z-index (get-z-index  shape objects)
    :transform (get-transform shape objects options)
    :perspective (get-perspective shape objects)
    :perspective-origin (get-perspective-origin shape objects)
    :transform-style (get-transform-style shape objects)
    :backface-visibility (when (:backface-hidden shape) "hidden")

    ;; Size
    :width (get-width shape objects options)
    :height (get-height shape objects options)
    (:max-width :max-inline-size) (get-max-width  shape objects)
    (:min-width :min-inline-size) (get-min-width  shape objects)
    (:max-height :max-block-size) (get-max-height  shape objects)
    (:min-height :min-block-size) (get-min-height  shape objects)

    ;; Spacing
    :margin (get-margin shape objects)
    :margin-block-start (get-margin-block-start shape objects)
    :margin-inline-end (get-margin-inline-end shape objects)
    :margin-block-end (get-margin-block-end shape objects)
    :margin-inline-start (get-margin-inline-start shape objects)
    :padding (get-padding shape)
    :padding-block-start (get-padding-block-start shape)
    :padding-inline-end (get-padding-inline-end shape)
    :padding-block-end (get-padding-block-end shape)
    :padding-inline-start (get-padding-inline-start shape)

    ;; Border & Background
    :border (get-border shape)
    :border-image (get-border-image shape)
    :border-style (get-border-style shape)
    :border-width (get-border-width shape)
    :border-color (get-border-color shape)
    :border-block-start-width (get-border-side-width shape 0)
    :border-inline-end-width (get-border-side-width shape 1)
    :border-block-end-width (get-border-side-width shape 2)
    :border-inline-start-width (get-border-side-width shape 3)
    :border-radius (get-border-radius shape)
    :border-start-start-radius (get-border-start-start-radius shape)
    :border-start-end-radius (get-border-start-end-radius shape)
    :border-end-start-radius (get-border-end-start-radius shape)
    :border-end-end-radius (get-border-end-end-radius shape)
    :background (get-background shape)

    ;; Visual Effects
    :opacity (get-opacity shape objects)
    :box-shadow (get-box-shadow shape)
    :filter (get-filter shape objects)
    :backdrop-filter (get-backdrop-filter shape)
    :overflow (get-overflow shape objects)

    ;; Display
    :display (get-display shape)

    ;; Flexbox
    :flex (get-flex shape objects)
    :flex-grow (get-flex-grow shape options)
    :flex-shrink (get-flex-shrink shape objects)
    :flex-direction (get-flex-direction shape)
    :flex-wrap (get-flex-wrap shape)
    :align-items (get-align-items shape)
    :align-content (get-align-content shape)
    :align-self (get-align-self shape objects)
    :justify-content (get-justify-content shape)
    :justify-items (get-justify-items shape)
    :justify-self (get-justify-self shape objects)

    ;; Grid
    :grid-template-rows (get-grid-template-rows shape)
    :grid-template-columns (get-grid-template-columns shape)
    :grid-template-areas (get-grid-template-areas shape)
    :grid-column (get-grid-column shape objects)
    :grid-row (get-grid-row shape objects)
    :grid-area (get-grid-area shape objects)
    :grid-auto-flow (get-grid-auto-flow shape)

    ;; Spacing (Flex/Grid)
    :gap (get-gap shape)
    :row-gap (get-row-gap shape)
    :column-gap (get-column-gap shape)

    ;; Default
    (get shape property)))
