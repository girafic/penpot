;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.types.animation-code
  "The animation of a board as code shows it (Penpot Motion): the layers
  it animates, each on the clock it plays on (see `code-layers`, on
  `cltl/code-timelines`), which the code of the Inspect (CSS, JSON,
  React), its timeline and the plugin API read, so they cannot drift
  apart. Pure, for the workspace, the view mode and the plugins alike."
  (:require
   [app.common.animation.css :as acss]
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.tilt :as gtl]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.common.types.path :as path]
   [clojure.set :as set]
   [cuerdas.core :as str]))

(def property-names
  "The animatable properties as the code and the plugin API name them,
  camelCase."
  {:x "x"
   :y "y"
   :width "width"
   :height "height"
   :rotation "rotation"
   :rotate-x "rotateX"
   :rotate-y "rotateY"
   :translate-z "translateZ"
   :perspective "perspective"
   :perspective-x "perspectiveX"
   :perspective-y "perspectiveY"
   :camera-x "cameraX"
   :camera-y "cameraY"
   :camera-z "cameraZ"
   :camera-pan "cameraPan"
   :camera-tilt "cameraTilt"
   :camera-roll "cameraRoll"
   :light-angle "lightAngle"
   :light-height "lightHeight"
   :light-ambient "lightAmbient"
   :depth-focus "depthFocus"
   :depth-fade "depthFade"
   :depth-blur "depthBlur"
   :scale-x "scaleX"
   :scale-y "scaleY"
   :opacity "opacity"
   :r1 "borderRadiusTopLeft"
   :r2 "borderRadiusTopRight"
   :r3 "borderRadiusBottomRight"
   :r4 "borderRadiusBottomLeft"
   :fill-color "fillColor"
   :fill-opacity "fillOpacity"
   :fill-gradient "fillGradient"
   :stroke-color "strokeColor"
   :stroke-opacity "strokeOpacity"
   :stroke-width "strokeWidth"
   :stroke-gradient "strokeGradient"
   :stroke-width-top "strokeWidthTop"
   :stroke-width-right "strokeWidthRight"
   :stroke-width-bottom "strokeWidthBottom"
   :stroke-width-left "strokeWidthLeft"
   :stroke-dash "strokeDash"
   :stroke-gap "strokeGap"
   :stroke-dash-offset "strokeDashOffset"
   :shadow-offset-x "shadowOffsetX"
   :shadow-offset-y "shadowOffsetY"
   :shadow-blur "shadowBlur"
   :shadow-spread "shadowSpread"
   :shadow-color "shadowColor"
   :shadow-opacity "shadowOpacity"
   :blur "blur"
   :background-blur "backgroundBlur"
   :font-size "fontSize"
   :letter-spacing "letterSpacing"
   :line-height "lineHeight"
   :font-weight "fontWeight"
   ;; as the layouts of the plugin API name them
   :layout-row-gap "rowGap"
   :layout-column-gap "columnGap"
   :layout-padding-top "topPadding"
   :layout-padding-right "rightPadding"
   :layout-padding-bottom "bottomPadding"
   :layout-padding-left "leftPadding"
   :layout-margin-top "topMargin"
   :layout-margin-right "rightMargin"
   :layout-margin-bottom "bottomMargin"
   :layout-margin-left "leftMargin"
   :layout-min-width "minWidth"
   :layout-max-width "maxWidth"
   :layout-min-height "minHeight"
   :layout-max-height "maxHeight"
   :trim-start "trimStart"
   :trim-end "trimEnd"
   :trim-offset "trimOffset"
   :content "path"
   ;; the code has none: it plays a layer riding a path by keyframes
   :path-progress "pathProgress"})

(def token-setting-names
  "The settings of a style entry a design token sets (see
  `cta/schema:animation-tokens`), as the code and the plugin API name
  them."
  {:start "start"
   :duration "duration"
   :easing "easing"
   :amount "amount"
   :offset-x "offsetX"
   :offset-y "offsetY"})

(def property-order
  "The animatable properties in the order of the rows of the dock, which
  the code follows."
  [:x :y :width :height :scale-x :scale-y :rotation :rotate-x :rotate-y :translate-z
   :path-progress
   :perspective :perspective-x :perspective-y
   :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll
   :light-angle :light-height :light-ambient
   :depth-focus :depth-fade :depth-blur
   :opacity :r1 :r2 :r3 :r4
   :fill-color :fill-opacity :fill-gradient
   :stroke-color :stroke-opacity :stroke-width :stroke-gradient
   :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
   :stroke-dash :stroke-gap :stroke-dash-offset
   :shadow-offset-x :shadow-offset-y :shadow-blur
   :shadow-spread :shadow-color :shadow-opacity
   :blur :background-blur
   :font-size :letter-spacing :line-height :font-weight
   :layout-row-gap :layout-column-gap
   :layout-padding-top :layout-padding-right :layout-padding-bottom :layout-padding-left
   :layout-margin-top :layout-margin-right :layout-margin-bottom :layout-margin-left
   :layout-min-width :layout-max-width :layout-min-height :layout-max-height
   :trim-start :trim-end :trim-offset
   :content])

(defn- clock-layers
  "`layers` (by id) with those `timeline` animates and `layers` has not
  yet: their entries (see `code-layers`), `head-id` the copy whose main's
  animation they play."
  [layers timeline head-id objects splits]
  (let [resolved (cta/resolve-animations timeline objects)
        units    (cta/unit-timelines resolved objects)]
    (reduce-kv
     (fn [layers id track]
       (if (contains? layers id)
         layers
         (assoc layers id
                (cond-> {:id     id
                         :shape  (get objects id)
                         :clock  timeline
                         :source (cta/visible-track (dm/get-in timeline [:tracks id]))
                         :track  track
                         :rest   (cta/rest-pose timeline objects id)
                         :origin (cta/track-origin track (get objects id))}
                  (some? head-id)       (assoc :copy {:head-id head-id
                                                      :name (dm/get-in objects [head-id :name])})
                  (contains? splits id) (assoc :split (get splits id))
                  (contains? units id)  (assoc :units (get units id))))))
     layers
     (:tracks resolved))))

(defn code-layers
  "The layers `code` (see `cltl/code-timelines`) animates, in the order
  of the layers panel (the board, then its layers top-most first, depth
  first), only those of `ids` when given. Each is `{:id :shape :clock
  :source :track :rest :origin}`: `:clock` the timeline it plays on,
  `:source` its track as designed (keyframes and presets, the hidden ones
  left out), `:track` as it plays (see `cta/resolve-animations`), `:rest`
  its rest pose (see `cta/rest-pose`) and `:origin` its pivot (see
  `cta/track-origin`); a layer of a component copy playing its main's
  animation has `:copy` `{:head-id :name}`, a text the design plays by
  units `:split`, the kind, and one the code plays by units `:units` (see
  `cta/unit-timelines`)."
  [{:keys [board-id timeline copies splits]} objects & {:keys [ids]}]
  (let [layers (reduce (fn [layers {:keys [timeline head-id]}]
                         (clock-layers layers timeline head-id objects splits))
                       (clock-layers {} timeline nil objects splits)
                       copies)]
    (into []
          (keep (fn [id]
                  (when (or (nil? ids) (contains? ids id))
                    (get layers id))))
          (cltl/layer-ids objects board-id))))

;; JSON

(defn- json-number
  "`v` rounded to 3 decimals, a whole one as an integer, so that the JVM
  and JS give equal data."
  [v]
  (let [v (mth/precision (double v) 3)]
    (if (== v (mth/floor v))
      (long v)
      v)))

(defn- json-gradient
  "A gradient as JSON, with the names of the plugin API."
  [{:keys [type start-x start-y end-x end-y width stops]}]
  (d/ordered-map "type" (name type)
                 "startX" (json-number start-x)
                 "startY" (json-number start-y)
                 "endX" (json-number end-x)
                 "endY" (json-number end-y)
                 "width" (json-number width)
                 "stops" (mapv (fn [{:keys [color opacity offset]}]
                                 (d/ordered-map "color" color
                                                "opacity" (json-number (or opacity 1))
                                                "offset" (json-number offset)))
                               stops)))

(defn- json-value
  "A value as JSON: a number rounded, an outline (see `ctao/outline-of`)
  as its SVG path, in the own frame of its path, a gradient as the plugin
  API gives it, the others as they are."
  [v]
  (cond
    (number? v)                         (json-number v)
    (path/content? v)                   (str v)
    (and (map? v) (contains? v :stops)) (json-gradient v)
    :else                               v))

(defn- json-easing
  "The easing of the segment `keyframe` (or a preset) starts, as the JSON
  gives it: a hold, a spring as stored, or a cubic bezier, named after the
  CSS easing it is; none is linear."
  [{:keys [easing interpolation]}]
  (cond
    (= :step interpolation)
    (d/ordered-map "type" "hold")

    (= :spring (:type easing))
    (d/ordered-map "type" "spring"
                   "stiffness" (json-number (:stiffness easing))
                   "damping" (json-number (:damping easing))
                   "mass" (json-number (:mass easing)))

    :else
    (let [named (if (nil? easing) :linear (when (keyword? easing) easing))]
      (cond-> (d/ordered-map "type" "bezier"
                             "curve" (mapv json-number (cta/easing-curve (or named easing))))
        (some? named) (assoc "name" (name named))))))

(defn- json-keyframes
  "The keyframes of one property, by time: each but the last with the
  easing of the segment it starts, and the token that sets it."
  [keyframes]
  (let [keyframes  (vec (sort-by :time keyframes))
        last-index (dec (count keyframes))]
    (into []
          (map-indexed
           (fn [i {:keys [time value path-in path-out applied-tokens] :as keyframe}]
             (cond-> (d/ordered-map "time" (json-number time)
                                    "value" (json-value value))
               (< i last-index)  (assoc "easing" (json-easing keyframe))
               (and (< i last-index) (:easing applied-tokens))
               (assoc "tokens" (d/ordered-map "easing" (:easing applied-tokens)))
               (some? path-in)   (assoc "pathIn" (json-number path-in))
               (some? path-out)  (assoc "pathOut" (json-number path-out)))))
          keyframes)))

(defn- json-properties
  "The keyframes of `track` by property (and index), in the order of the
  dock; a property that repeats has `loop` and one cycle."
  [{:keys [keyframes loops]}]
  (let [order (into {} (map-indexed (fn [i property] [property i])) property-order)]
    (->> (group-by (juxt :property :index) keyframes)
         (sort-by (fn [[[property index] _]] [(get order property (count order)) (or index -1)]))
         (mapv (fn [[[property index] keyframes]]
                 (cond-> (d/ordered-map "property" (get property-names property (name property)))
                   (some? index)
                   (assoc "index" index)

                   (contains? loops (cta/slot-key property index))
                   (assoc "loop" true)

                   :always
                   (assoc "keyframes" (json-keyframes keyframes))))))))

(defn- json-preset
  "A preset animation as the JSON lists it, with the name of the style it
  comes from and the tokens that set its settings."
  [{:keys [type direction start duration easing amount offset-x offset-y applied-tokens] :as preset}
   style-name]
  (cond-> (d/ordered-map "type" (name type)
                         "direction" (name (or direction :in))
                         "start" (json-number start)
                         "duration" (json-number duration))
    (some? easing)     (assoc "easing" (json-easing preset))
    (some? amount)     (assoc "amount" (json-number amount))
    (some? offset-x)   (assoc "offsetX" (json-number offset-x))
    (some? offset-y)   (assoc "offsetY" (json-number offset-y))
    (some? style-name) (assoc "style" style-name)
    (seq applied-tokens)
    (assoc "tokens" (into (d/ordered-map)
                          (keep (fn [key]
                                  (when-let [token-name (get applied-tokens key)]
                                    [(get token-setting-names key) token-name])))
                          (keys token-setting-names)))))

(defn- json-presets
  "The visible presets of `source`, the track as designed: a use of an
  animation style as the presets it plays, in timeline time. Its keyframe
  entries are no presets: their keyframes are in the properties, which
  give everything as it plays."
  [source]
  (into []
        (mapcat (fn [animation]
                  (if (cta/style-use? animation)
                    (->> (cta/expand-style animation)
                         (remove cta/keys-entry?)
                         (map #(json-preset % (:name animation))))
                    [(json-preset animation nil)])))
        (:animations source)))

(defn- type-name
  "The type of `shape` as the code and the plugin API name it."
  [shape]
  (when-let [type (:type shape)]
    (case type
      :frame  "board"
      :rect   "rectangle"
      :circle "ellipse"
      :bool   "boolean"
      (name type))))

(defn- json-units
  "The units a text plays one by one (see `cta/unit-timelines`): their
  kind, how many, and the keyframes of each, by property, from where it
  rests."
  [{:keys [kind n ids timeline]}]
  (d/ordered-map "kind" (name kind)
                 "count" n
                 "keyframes" (into []
                                   (map-indexed (fn [k id]
                                                  (d/ordered-map "index" k
                                                                 "properties" (json-properties
                                                                               (get-in timeline [:tracks id])))))
                                   ids)))

(defn- json-layer
  [{:keys [id shape clock source track rest origin copy split units]}]
  (cond-> (d/ordered-map "id" (str id)
                         "name" (or (:name shape) "")
                         "type" (type-name shape)
                         "rest" (d/ordered-map "x" (json-number (:x rest))
                                               "y" (json-number (:y rest))
                                               "width" (json-number (:width rest))
                                               "height" (json-number (:height rest))
                                               "rotation" (json-number (:rotation rest)))
                         "origin" (d/ordered-map "x" (json-number (:x origin))
                                                 "y" (json-number (:y origin))))
    (some? split)
    (assoc "split" (name split))

    (some? units)
    (assoc "units" (json-units units))

    (some? copy)
    (assoc "component" (d/ordered-map "copy" (str (:head-id copy))
                                      "name" (or (:name copy) "")
                                      "duration" (json-number (:duration clock))
                                      "playback" (name (cta/playback-mode clock))))

    :always
    (assoc "properties" (json-properties track)
           "presets" (json-presets source))))

(defn- json-clip
  "An audio clip, its effects (see `ctau/effect-keys`) with it: a pan of 0
  and null for an effect it does not have."
  [{:keys [name start duration offset speed volume fade-in fade-out muted
           low-cut high-cut compressor pan echo reverb]}]
  (d/ordered-map "name" (or name "")
                 "start" (json-number start)
                 "duration" (json-number duration)
                 "offset" (json-number (or offset 0))
                 "speed" (json-number (or speed 1))
                 "volume" (json-number (or volume 1))
                 "fadeIn" (json-number (or fade-in 0))
                 "fadeOut" (json-number (or fade-out 0))
                 "muted" (true? muted)
                 "pan" (json-number (or pan 0))
                 "lowCut" (some-> low-cut json-number)
                 "highCut" (some-> high-cut json-number)
                 "compressor" (some-> compressor json-number)
                 "echo" (when-let [{:keys [time feedback mix]} echo]
                          (d/ordered-map "time" (json-number time)
                                         "feedback" (json-number feedback)
                                         "mix" (json-number mix)))
                 "reverb" (when-let [{:keys [decay mix]} reverb]
                            (d/ordered-map "decay" (json-number decay)
                                           "mix" (json-number mix)))))

(defn motion-json
  "The animation of the board of `code` (see `cltl/code-timelines`) as
  JSON data, version 1: string keys in camelCase, in a fixed order, times
  in ms and numbers rounded to 3 decimals (whole ones as integers), so the
  JVM and JS give the same. The board, its duration, playback and markers,
  its animated layers (those of `ids` only when given; see `code-layers`)
  with their rest pose, pivot, keyframes by property (each segment with
  its easing) and presets (those of style uses named after the style and
  with the tokens that set them), a layer of a component copy with the
  clock of its main, a text the design plays by units with the kind (and
  the keyframes of each unit, when the code plays them), and the audio
  clips of the board with their effects. Version 1 only ever gains keys."
  [{:keys [board-id timeline] :as code} objects & {:keys [ids]}]
  (let [board (get objects board-id)]
    (d/ordered-map
     "version" 1
     "generator" "Penpot"
     "board" (d/ordered-map "id" (str board-id)
                            "name" (or (:name board) "")
                            "width" (json-number (or (dm/get-in board [:selrect :width]) 0))
                            "height" (json-number (or (dm/get-in board [:selrect :height]) 0)))
     "duration" (json-number (:duration timeline))
     "playback" (name (cta/playback-mode timeline))
     "markers" (mapv (fn [{:keys [name time]}]
                       (d/ordered-map "name" (or name "") "time" (json-number time)))
                     (sort-by :time (:markers timeline)))
     "layers" (mapv json-layer (code-layers code objects :ids ids))
     "audio" (mapv json-clip (ctau/audio-clips timeline)))))

;; REACT (motion.dev)

(def ^:private react-values
  "The values of motion.dev a layer animates, in this order: their names,
  the properties behind each and the key of `acss/frame-values` they show
  (`:filter`, see `frame-at`). `:scene` is the light and the depth cues
  of its board, as they change (see `acss/scene-layers`)."
  [["x" #{:x} :translate-x]
   ["y" #{:y} :translate-y]
   ["rotate" #{:rotation} :rotate]
   ["rotateX" #{:rotate-x} :rotate-x]
   ["rotateY" #{:rotate-y} :rotate-y]
   ["z" #{:translate-z} :translate-z]
   ["perspective" #{:perspective} :perspective]
   ["perspectiveOrigin" #{:perspective-x :perspective-y} :perspective-origin]
   ["scaleX" #{:width :scale-x} :scale-x]
   ["scaleY" #{:height :scale-y} :scale-y]
   ["opacity" #{:opacity :scene} :opacity]
   ["borderRadius" #{:r1 :r2 :r3 :r4} :border-radius]
   ["backgroundColor" #{:fill-color :fill-opacity} :background-color]
   ["backgroundImage" #{:fill-gradient :fill-opacity} :gradient]
   ["borderColor" #{:stroke-color :stroke-opacity} :border-color]
   ["borderWidth" #{:stroke-width :stroke-width-top :stroke-width-right
                    :stroke-width-bottom :stroke-width-left} :border-width]
   ["boxShadow" #{:shadow-offset-x :shadow-offset-y :shadow-blur
                  :shadow-spread :shadow-color :shadow-opacity} :box-shadow]
   ["filter" #{:blur :scene} :filter]
   ["backdropFilter" #{:background-blur} :backdrop-blur]
   ["fontSize" #{:font-size} :font-size]
   ["letterSpacing" #{:letter-spacing} :letter-spacing]
   ["lineHeight" #{:line-height} :line-height]
   ["fontWeight" #{:font-weight} :font-weight]
   ["gap" #{:layout-row-gap :layout-column-gap} :gap]
   ["padding" #{:layout-padding-top :layout-padding-right :layout-padding-bottom :layout-padding-left} :padding]
   ["margin" #{:layout-margin-top :layout-margin-right :layout-margin-bottom :layout-margin-left} :margin]
   ["minWidth" #{:layout-min-width} :min-width]
   ["maxWidth" #{:layout-max-width} :max-width]
   ["minHeight" #{:layout-min-height} :min-height]
   ["maxHeight" #{:layout-max-height} :max-height]])

(def ^:private text-react-values
  "`react-values` of a text, which paints its glyphs in its fills and
  strokes: its colour and the stroke of its glyphs, no gradient."
  (into []
        (comp (remove #(= "backgroundImage" (first %)))
              (map (fn [[value-name _ _ :as entry]]
                     (case value-name
                       "backgroundColor" ["color" #{:fill-color :fill-opacity} :color]
                       "borderColor"     ["WebkitTextStrokeColor" #{:stroke-color :stroke-opacity} :text-stroke-color]
                       "borderWidth"     ["WebkitTextStrokeWidth" #{:stroke-width} :text-stroke-width]
                       entry))))
        react-values))

(def ^:private trim-react-values
  "The values of motion.dev the trim of a stroke plays on the element that
  paints it, as the CSS does (see `app.common.animation.svg/trim-declarations`):
  its dash and where it starts, on an outline of length 1 (`pathLength`)."
  [["strokeDasharray" #{:trim-start :trim-end :trim-offset} :trim-dasharray]
   ["strokeDashoffset" #{:trim-start :trim-end :trim-offset} :trim-dashoffset]])

(def ^:private camera-react-values
  "The motion.dev values of a board whose camera plays (see
  `acss/camera-plays?`): its custom properties (see `acss/camera-vars`),
  which the layers in it read, the properties behind each and the key of
  `frame-at` they show."
  (mapv (fn [[k var-name _]]
          [(str "\"" var-name "\"")
           (case k
             :eye-x #{:perspective-x}
             :eye-y #{:perspective-y}
             :eye-d #{:perspective}
             #{k})
           k])
        acss/camera-vars))

(def ^:private camera-var-units
  "The units of the motion.dev values of `camera-react-values`, by name."
  (into {}
        (map (fn [[k var-name _]]
               [(str "\"" var-name "\"")
                (if (contains? #{:camera-pan :camera-tilt :camera-roll} k) "deg" "px")]))
        acss/camera-vars))

(def ^:private neutral-values
  "The motion.dev values of a layer that move it nowhere: a value that
  stays at it all along plays nothing, and is left out."
  {"x" 0 "y" 0 "z" 0 "rotate" 0 "rotateX" 0 "rotateY" 0 "scaleX" 1 "scaleY" 1})

(defn- neutral?
  "Whether the frame values `raw` of the motion.dev value `value-name` all
  move the layer nowhere (see `neutral-values`)."
  [value-name raw]
  (when-let [n (get neutral-values value-name)]
    (every? #(and (number? %) (mth/close? % n 1e-6)) raw)))

(def ^:private segment-samples
  "The steps a segment takes when the properties behind a value ease it
  apart (see `value-segments`)."
  8)

(defn- react-number
  [v]
  (acss/format-number v))

(defn- react-time
  "A share of a clock, `times` of motion.dev: rounded to 4 decimals, a
  whole one without a trailing `.0`."
  [v]
  (let [r (mth/precision v 4)]
    (if (== r (mth/round r))
      (str (long r))
      (str r))))

(declare react-literal*)

(defn- react-literal
  "The JS of the frame value `v` of the motion.dev value `value`."
  [value v]
  (if-let [unit (get camera-var-units value)]
    (str "\"" (react-number v) unit "\"")
    (react-literal* value v)))

(defn- react-literal*
  [value v]
  (case value
    "borderRadius" (str "\"" (str/join " " (map #(str (react-number %) "px") v)) "\"")
    ;; a dash and its gap, on an outline of length 1
    "strokeDasharray" (str "\"" (str/join " " (map react-number v)) "\"")
    ("backgroundColor" "borderColor" "boxShadow" "color" "WebkitTextStrokeColor" "perspectiveOrigin") (str "\"" v "\"")
    "filter"         (str "\"" v "\"")
    ;; motion.dev blends two of as many stops, number by number
    "backgroundImage" (str "\"" (if (some? v) (acss/css-gradient-image v) "none") "\"")
    "backdropFilter" (str "\"blur(" (react-number v) "px)\"")
    ;; the gaps of a layout, row then column; its padding and the margins
    ;; of a layer in one, top first
    ("gap" "padding" "margin") (str "\"" (str/join " " (map #(str (react-number %) "px") v)) "\"")
    ;; the widths of the sides of a stroke, top first
    "borderWidth" (if (sequential? v)
                    (str "\"" (str/join " " (map #(str (react-number %) "px") v)) "\"")
                    (react-number v))
    (react-number v)))

(def ^:private linear-ease "\"linear\"")
(def ^:private hold-ease
  "A hold: the value stays, then jumps at the end of the segment, as
  `steps(1, \"end\")` of motion.dev, written out so it needs no import."
  "(p) => (p < 1 ? 0 : 1)")

(defn- react-ease
  "The motion.dev easing of the segment `keyframe` starts: a hold, linear,
  or the cubic bezier of any other curve, CSS names included."
  [{:keys [easing interpolation]}]
  (cond
    (= :step interpolation) hold-ease
    (or (nil? easing) (= :linear easing)) linear-ease
    :else (str "[" (str/join ", " (map react-number (cta/easing-curve easing))) "]")))

(defn- span-ease
  "How the keyframes of one property (by time) ease the span from `a` to
  `b`, consecutive times of the keyframes of a value: nil while it stays
  still, the easing of its segment when the span is that segment (or the
  end of a hold), linear for a part of a linear segment, ::partial for a
  part of a curved one."
  [keyframes a b]
  (let [k (last (filter #(<= (:time %) a) keyframes))
        n (first (filter #(>= (:time %) b) keyframes))]
    (cond
      (or (nil? k) (nil? n))                    nil
      (and (== (:time k) a) (== (:time n) b))   (react-ease k)
      (= :step (:interpolation k))              (when (== (:time n) b) hold-ease)
      (= linear-ease (react-ease k))            linear-ease
      :else                                     ::partial)))

(defn- value-segments
  "`[times eases]` of a value over `duration`: the times of the keyframes
  of the properties behind it within the clock, with 0 and the end, and
  the easing of each segment; a segment the properties ease apart (or one
  of them partly) is cut into `segment-samples` linear steps."
  [keyframes-by-property duration]
  (let [times (into (sorted-set 0 duration)
                    (comp cat (map :time) (filter #(<= 0 % duration)))
                    (vals keyframes-by-property))]
    (reduce (fn [[times eases] [a b]]
              (let [found (into #{} (keep #(span-ease % a b)) (vals keyframes-by-property))]
                (if (or (> (count found) 1) (contains? found ::partial))
                  (let [step (/ (- b a) segment-samples)]
                    [(into times (map #(+ a (* step %))) (range 1 (inc segment-samples)))
                     (into eases (repeat segment-samples linear-ease))])
                  [(conj times b) (conj eases (or (first found) linear-ease))])))
            [[(first times)] []]
            (partition 2 1 times))))

(defn- trim-frame
  "The dash of a trimmed stroke as the trim `values` give it, on an
  outline of length 1 or on a piece of it that starts at `from` of it:
  `{:trim-dasharray [dash gap] :trim-dashoffset offset}` (see
  `trim-react-values`)."
  [values from]
  (let [{:keys [dash gap offset]} (cta/trim-dash values from)]
    {:trim-dasharray [dash gap]
     :trim-dashoffset offset}))

(defn- frame-at
  "The frame values (see `acss/frame-values`) of `layer` at `time` of the
  played `timeline`, in the light and the depth cues of its board (its
  `:scene`, see `acss/scene-layers`), with its CSS `:filter`, the values
  of its camera as `acss/camera-values` keys them, and, when it
  trims its stroke, its dash (see `trim-frame`; `:trim-from` of `layer`
  where the piece of the stroke starts)."
  [timeline objects {:keys [id shape origin scene trim-from]} time]
  (let [values (cond-> (get (cta/values-at timeline time) id {})
                 (map? scene) (assoc :scene scene)
                 (fn? scene)  (assoc :scene (scene time)))
        frame  (acss/frame-values shape values (cta/position-origin timeline objects id) origin)]
    (cond-> (merge frame (:camera frame))
      (or (contains? frame :blur) (contains? frame :brightness))
      (assoc :filter (acss/filter-css frame))

      (some #(contains? values %) (keys cta/trim-properties))
      (merge (trim-frame values (or trim-from 0))))))

(defn- repeat-of
  "The repeat options of a clock: none playing once, forever in a loop,
  back and forth in ping-pong."
  [clock]
  (case (cta/playback-mode clock)
    :loop      ["repeat: Infinity"]
    :ping-pong ["repeat: Infinity" "repeatType: \"reverse\""]
    []))

(defn- native-spring
  "The spring motion.dev plays natively for the keyframes of one property,
  `keyframes` (by time), on `clock`: when the clock plays once and they
  are one spring segment within it, `{:from :to :spring :delay}`, the
  spring rescaled to settle in its segment (see `cta/spring-over`)."
  [keyframes clock]
  (let [[k0 k1 :as kfs] keyframes]
    (when (and (= 2 (count kfs))
               (= :once (cta/playback-mode clock))
               (= :spring (:type (:easing k0)))
               (<= (:time k1) (:duration clock)))
      {:from k0
       :to k1
       :spring (cta/spring-over (:easing k0) (- (:time k1) (:time k0)))
       :delay (:time k0)})))

(defn- layer-animation
  "The motion.dev values of `layer` (see `code-layers`): for each value,
  `{:name :initial :animate :transition}` as JS, from its played clock
  `played` (springs kept) and `sampled` (springs sampled). `specs` are the
  values it looks at (`react-values` by default, see `trim-react-values`)."
  [layer objects played sampled & {:keys [specs]}]
  (let [clock    (:clock layer)
        duration (max 1 (:duration clock))
        repeats  (repeat-of clock)
        animated (into #{} (map :property) (:keyframes (get-in played [:tracks (:id layer)])))
        ;; an orthographic board has no camera to play; the light and the
        ;; depth cues of its board change as the layer moves in 3D
        animated (cond-> animated
                   (true? (get-in layer [:shape :orthographic]))
                   (set/difference #{:perspective :perspective-x :perspective-y})

                   (fn? (:scene layer))
                   (conj :scene))
        ;; they change all along: a linear step each frame
        scene-kfs (mapv (fn [t] {:time t :property :scene :easing :linear})
                        (conj (vec (acss/sample-times 0 duration)) duration))]
    (into []
          (keep
           (fn [[value-name properties frame-key]]
             (let [properties (filter animated properties)]
               (when (seq properties)
                 (let [by-property (fn [timeline]
                                     (let [kfs (:keyframes (get-in timeline [:tracks (:id layer)]))]
                                       (into {}
                                             (map (fn [p] [p (if (= :scene p)
                                                               scene-kfs
                                                               (vec (sort-by :time (filter #(= p (:property %)) kfs))))]))
                                             properties)))
                       ;; a dash is a string, which motion.dev samples
                       spring      (when (and (= 1 (count properties))
                                              (not (contains? #{:trim-dasharray :trim-dashoffset} frame-key)))
                                     (native-spring (val (first (by-property played))) clock))]
                   (if (some? spring)
                     (let [{:keys [from to delay] :as spring} spring
                           value-at #(get (frame-at played objects layer (:time %)) frame-key)
                           {:keys [stiffness damping mass]} (:spring spring)]
                       ;; a value its paint never shows stays out (see below),
                       ;; and so does one that moves it nowhere
                       (when (and (or (some? (value-at from)) (some? (value-at to)))
                                  (not (neutral? value-name [(value-at from) (value-at to)])))
                         {:name value-name
                          :initial (react-literal value-name (value-at from))
                          :animate (react-literal value-name (value-at to))
                          :transition (str "{ type: \"spring\", stiffness: " (react-number stiffness)
                                           ", damping: " (react-number damping)
                                           ", mass: " (react-number mass)
                                           ", delay: " (react-number (/ delay 1000.0)) " }")}))
                     (let [[times eases] (value-segments (by-property sampled) duration)
                           raw    (mapv #(get (frame-at sampled objects layer %) frame-key) times)
                           values (mapv #(react-literal value-name %) raw)]
                       ;; a value its paint never shows stays out: one
                       ;; property plays several (the opacity of a fill the
                       ;; background colour of a flat one, the background
                       ;; image of a gradient); the light and the depth cues
                       ;; alone leave it as it is; a value that moves it
                       ;; nowhere all along plays nothing
                       (when-not (or (not-any? some? raw)
                                     (and (= [:scene] properties) (apply = values))
                                     (neutral? value-name raw))
                         {:name value-name
                          :initial (first values)
                          :animate (str "[" (str/join ", " values) "]")
                          :transition (str "{ "
                                           (str/join ", "
                                                     (concat
                                                      [(str "duration: " (react-number (/ duration 1000.0)))
                                                       (str "times: [" (str/join ", " (map #(react-time (/ % duration)) times)) "]")
                                                       (str "ease: [" (str/join ", " eases) "]")]
                                                      repeats))
                                           " }")})))))))
           (or specs
               (cond-> (if (= :text (:type (:shape layer))) text-react-values react-values)
                 (acss/camera-plays? (:shape layer) (get-in played [:tracks (:id layer)]))
                 (into camera-react-values)))))))

(defn- merge-scale
  "`values` with `scaleX` and `scaleY` as one `scale` when they play
  alike."
  [values]
  (let [x (d/seek #(= "scaleX" (:name %)) values)
        y (d/seek #(= "scaleY" (:name %)) values)]
    (if (and x y (= (dissoc x :name) (dissoc y :name)))
      (into [] (comp (remove #(= "scaleY" (:name %)))
                     (map #(cond-> % (= "scaleX" (:name %)) (assoc :name "scale"))))
            values)
      values)))

(defn- component-name
  "The name of the React component of a board: its name in PascalCase,
  then Motion; `Board` first when it starts with a digit (`01 · Intro`
  gives `Board01IntroMotion`) or has none."
  [board-name]
  (let [words (re-seq #"[A-Za-z0-9]+" (or board-name ""))
        base  (str/join "" (map #(str (str/upper (subs % 0 1)) (subs % 1)) words))]
    (str (when-not (re-find #"^[A-Za-z]" base) "Board") base "Motion")))

(defn- component-names
  "The names of the React components of `boards`, in order: each as
  `component-name` gives it, a number after the ones it gave before."
  [boards]
  (first
   (reduce (fn [[names seen] board]
             (let [base (component-name (:name board))
                   n    (inc (get seen base 0))]
               [(conj names (if (= 1 n) base (str base n))) (assoc seen base n)]))
           [[] {}]
           boards)))

(def ^:private transform-names
  "The motion.dev values that play in the `transform` of a layer."
  #{"x" "y" "z" "rotate" "rotateX" "rotateY" "scale" "scaleX" "scaleY"})

(defn- transform-template
  "Penpot turns a layer, then scales it; motion.dev the other way round.
  motion.dev gives the template the values it has, a turn with its unit
  (`\"90deg\"`), so the units go only to plain numbers (see `with-unit`).
  A `scale` (`scaleX` and `scaleY` alike, see `merge-scale`) sets both.
  `rest`, if any, is the transform the CSS of the layer gives it at rest
  (see `motion-react`), kept after its turn as that CSS keeps it (see
  `acss/timeline->css`). `camera`, if any, is the camera of its board,
  first (see `acss/camera-transform`)."
  [rest camera]
  (str "transformTemplate={({ x = 0, y = 0, rotate = 0, scale = 1, scaleX = scale, scaleY = scale }) =>\n"
       "          `" (when camera (str camera " "))
       "translate(${withUnit(x, \"px\")}, ${withUnit(y, \"px\")}) "
       "rotate(${withUnit(rotate, \"deg\")}) "
       (when-not (str/blank? rest) (str rest " "))
       "scale(${scaleX}, ${scaleY})`}"))

(defn- tilt-template
  "`transform-template` of a layer that tilts (see `app.common.geom.tilt`):
  the tilt in its own axes, after its turn and the transform it rests at
  (`rest`, as `transform-template`), before its scale, lifted to its
  pivot by `lift` (`[dx dy dz]`, see `acss/frame-values`), after the
  camera of its board (`camera`, as `transform-template`)."
  [lift rest camera]
  (str "transformTemplate={({ x = 0, y = 0, z = 0, rotate = 0, rotateX = 0, rotateY = 0, scale = 1, scaleX = scale, scaleY = scale }) =>\n"
       "          `" (when camera (str camera " "))
       "translate(${withUnit(x, \"px\")}, ${withUnit(y, \"px\")}) "
       "translateZ(${withUnit(z, \"px\")}) "
       "rotate(${withUnit(rotate, \"deg\")}) "
       (when-not (str/blank? rest) (str rest " "))
       (when-let [[dx dy dz] lift]
         (str "translate3d(" (react-number dx) "px, " (react-number dy) "px, " (react-number dz) "px) "))
       "rotateX(${withUnit(rotateX, \"deg\")}) rotateY(${withUnit(rotateY, \"deg\")}) "
       "scale(${scaleX}, ${scaleY})`}"))

(defn- unit-tilt-template
  "`transform-template` of a unit of a text that turns in 3D, seen from
  `distance` px in front of its middle (none for an orthographic board),
  as render-wasm draws it (see `acss/unit-perspective`)."
  [distance]
  (str "transformTemplate={({ x = 0, y = 0, rotate = 0, rotateX = 0, rotateY = 0, scale = 1, scaleX = scale, scaleY = scale }) =>\n"
       "            `" (when (some? distance) (str "perspective(" (react-number distance) "px) "))
       "translate(${withUnit(x, \"px\")}, ${withUnit(y, \"px\")}) "
       "rotate(${withUnit(rotate, \"deg\")}) "
       "rotateX(${withUnit(rotateX, \"deg\")}) rotateY(${withUnit(rotateY, \"deg\")}) "
       "scale(${scaleX}, ${scaleY})`}"))

(def ^:private with-unit
  "The helper of `transform-template`."
  "const withUnit = (value, unit) => (typeof value === \"number\" ? `${value}${unit}` : value);")

(defn- react-props
  "The motion.dev props of the animated `values`, indented by `indent`."
  [values indent]
  (str indent "initial={{ " (str/join ", " (map #(str (:name %) ": " (:initial %)) values)) " }}\n"
       indent "animate={{ " (str/join ", " (map #(str (:name %) ": " (:animate %)) values)) " }}\n"
       indent "transition={{\n"
       (str/join "" (map #(str indent "  " (:name %) ": " (:transition %) ",\n") values))
       indent "}}\n"))

(defn- react-units
  "The animation of the units of the text of `layer`, which the code plays
  one by one (see `cta/unit-timelines`): `{:template? :attrs}`, `:attrs`
  the props of the unit `k` (its `motion.span`) as a function of it and
  the indent, nil past its last unit."
  [{:keys [shape units]} objects]
  (let [{units-tl :timeline :keys [ids]} units
        played  (-> units-tl cta/expand-paths cta/cut-timeline)
        sampled (cta/expand-springs played)
        seen    (acss/unit-perspective objects shape)
        spans   (mapv (fn [id]
                        (let [unit   {:id id :shape (cta/unit-shape units-tl objects id) :clock units-tl}
                              values (merge-scale (layer-animation unit objects played sampled))]
                          {:values values
                           :tilt? (some #(contains? #{"rotateX" "rotateY"} (:name %)) values)}))
                      ids)]
    {:template? (some :tilt? spans)
     :attrs (fn [k indent]
              (when-let [{:keys [values tilt?]} (get spans k)]
                (str indent "style={{ display: \"inline-block\" }}\n"
                     (when tilt?
                       (str indent (unit-tilt-template seen) "\n"))
                     (react-props values indent))))}))

(defn- react-layer
  "The animation of `layer` as React: `:attrs`, the props of its element
  (its pivot, its transform template and its values) as a function of the
  indent, nil when nothing plays on it; `:units`, those of the units of a
  text the code plays by units (see `react-units`); and `:trim`, of a
  layer that trims its stroke, the props of an element painting it (its
  dash, see `trim-react-values`) as a function of where its piece of the
  outline starts and the indent. `rest-transform`, if any, gives the
  transform the CSS of the layer gives it at rest, which its template
  keeps: motion.dev writes the `transform` of a layer that plays any of
  it. `camera` (`{:board :vars?}`, see `react-camera`), the camera of the
  board a layer is right in, goes first in it; a board whose camera plays
  (`camera-board?`) sets the custom properties of its camera as it rests,
  and its perspective."
  [layer objects played sampled rest-transform & {:keys [camera camera-board?]}]
  (let [values    (merge-scale (layer-animation layer objects played sampled))
        names     (into #{} (map :name) values)
        origin    (:origin layer)
        shape     (:shape layer)
        units     (when (:units layer) (react-units layer objects))
        moves?    (some transform-names names)
        rest      (when (and (some? rest-transform) moves?)
                    (rest-transform shape))
        lens      (when-let [{:keys [board vars?]} camera]
                    (acss/camera-transform (acss/camera-origin board shape (:x origin) (:y origin))
                                           (when-not vars? (acss/camera-values board))))
        tilt?     (or (contains? names "rotateX") (contains? names "rotateY") (contains? names "z"))
        template? (or tilt?
                      (and (contains? names "rotate") (contains? names "scaleX"))
                      (not (str/blank? rest))
                      (and moves? (some? lens)))
        ;; what its style holds besides its pivot: of a board whose camera
        ;; plays, the camera as it rests; of a layer that sees one playing
        ;; and plays no transform of its own, its transform as it rests
        style     (cond-> []
                    camera-board?
                    (into (map (fn [[var-name value]] (str "\"" var-name "\": \"" value "\"")))
                          (acss/camera-var-literals (acss/camera-values shape)))

                    (and camera-board? (not (true? (:orthographic shape))) (not (contains? names "perspective")))
                    (conj (str "perspective: \"" (react-number (cta/camera-rest shape :perspective)) "px\""))

                    (and camera-board? (not (true? (:orthographic shape))) (not (contains? names "perspectiveOrigin")))
                    (conj (str "perspectiveOrigin: \"" (react-number (* 100 (cta/camera-rest shape :perspective-x))) "% "
                               (react-number (* 100 (cta/camera-rest shape :perspective-y))) "%\""))

                    (and (:vars? camera) (not moves?))
                    (conj (str "transform: \""
                               (acss/camera-rest-transform shape origin (some-> rest-transform (apply [shape])) (:board camera))
                               "\"")))
        trimmed?  (and (not= :text (get-in layer [:shape :type]))
                       (some cta/trim-keyframe?
                             (:keyframes (get-in played [:tracks (:id layer)]))))]
    {:id (:id layer)
     :template? (or template? (:template? units))
     ;; one that plays only its units or the trim of its stroke still sees
     ;; the camera that plays
     :attrs (when (or (seq values) (seq style))
              (fn [indent]
                (str indent "style={{ originX: " (react-number (:x origin)) ", originY: " (react-number (:y origin))
                     (str/join "" (map #(str ", " %) style)) " }}\n"
                     (when template?
                       (str indent
                            (if tilt?
                              (tilt-template (:lift (frame-at played objects layer 0)) rest lens)
                              (transform-template rest lens))
                            "\n"))
                     (react-props values indent))))
     :units units
     :trim (when trimmed?
             (fn [from indent]
               (let [values (layer-animation (assoc layer :trim-from from) objects played sampled
                                             :specs trim-react-values)]
                 (when (seq values)
                   (react-props values indent)))))}))

(defn- react-board
  "The React component `component` of the board of `code`: the JSX
  `markup` gives of `code` and the animation of its animated layers (those
  of `ids` only when given) as `react-layer` gives it, by id (see
  `motion-react`)."
  [{:keys [board-id timeline] :as code} component objects ids markup rest-transform wrapped?]
  (let [board   (get objects board-id)
        played  (memoize (fn [clock]
                           (-> (cta/resolve-animations clock objects) cta/expand-loops cta/expand-paths cta/cut-timeline)))
        scenes  (acss/scene-layers timeline objects)
        layers  (code-layers code objects :ids ids)
        ;; the light and the depth cues of the board, and the layers they
        ;; show anew that play nothing of their own
        layers  (into (mapv #(cond-> % (contains? scenes (:id %)) (assoc :scene (get scenes (:id %)))) layers)
                      (keep (fn [[id scene]]
                              (when (and (fn? scene)
                                         (or (nil? ids) (contains? ids id))
                                         (not (some #(= id (:id %)) layers)))
                                {:id id :shape (get objects id) :clock timeline
                                 :origin cta/default-transform-origin :scene scene})))
                      scenes)
        ;; the boards whose camera plays, and the camera a layer right in a
        ;; board sees (see `acss/camera-transform`)
        cameras (into #{}
                      (keep (fn [layer]
                              (when (acss/camera-plays? (:shape layer)
                                                        (get-in (played (:clock layer)) [:tracks (:id layer)]))
                                (:id layer))))
                      layers)
        wrapped? (or wrapped? (constantly false))
        camera  (fn [shape]
                  (let [parent (get objects (:parent-id shape))]
                    (when (and (acss/camera-layer? objects shape) (not (wrapped? shape)))
                      (cond
                        (contains? cameras (:id parent)) {:board parent :vars? true}
                        (gtl/camera-moved? parent)       {:board parent :vars? false}))))
        divs    (into []
                      (comp (map (fn [layer]
                                   (let [p (played (:clock layer))]
                                     (react-layer layer objects p (cta/expand-springs p) rest-transform
                                                  :camera (camera (:shape layer))
                                                  :camera-board? (contains? cameras (:id layer))))))
                            (filter #(or (:attrs %) (:units %) (:trim %))))
                      layers)
        ;; the layers right in a board whose camera plays that play
        ;; nothing of their own: their transform as they rest, seen by it;
        ;; of a layer the markup wraps (a layout child it turns), the
        ;; wrapper sees it for it, keeping it in 3D
        divs    (into divs
                      (for [bid   cameras
                            :let  [board (get objects bid)]
                            cid   (:shapes board)
                            :let  [child (get objects cid)
                                   wrap? (and (some? child) (wrapped? child))]
                            :when (and (some? child)
                                       (or (nil? ids) (contains? ids cid))
                                       (acss/camera-layer? objects child)
                                       (or wrap? (not (some #(= cid (:id %)) divs))))]
                        {:id cid
                         :wrapper? wrap?
                         :attrs (fn [indent]
                                  (if wrap?
                                    (str indent "style={{ transform: \""
                                         (acss/camera-transform (acss/camera-origin board child 0.5 0.5) nil)
                                         "\", transformStyle: \"preserve-3d\" }}\n")
                                    (str indent "style={{ transform: \""
                                         (acss/camera-rest-transform child cta/default-transform-origin
                                                                     (some-> rest-transform (apply [child])) board)
                                         "\" }}\n")))}))
        markers (sort-by :time (:markers timeline))]
    (when (seq divs)
      {:template? (some :template? divs)
       :code
       (str "/* " (or (:name board) "Board") ": " (:duration timeline) " ms, "
            (name (cta/playback-mode timeline)) "."
            (when (seq markers)
              (str " Markers: " (str/join ", " (map #(str (:name %) " " (:time %) " ms") markers)) "."))
            " Its layers take the CSS of the code of the Inspect."
            " */\n"
            "export function " component "() {\n"
            "  return (\n"
            "    <MotionConfig reducedMotion=\"user\">\n"
            ;; a wrapper by `[:wrapper id]` (see `board-jsx`)
            (markup code (into {} (map (fn [div] [(if (:wrapper? div) [:wrapper (:id div)] (:id div)) div])) divs))
            "\n"
            "    </MotionConfig>\n"
            "  );\n"
            "}")})))

(defn motion-react
  "The animation of the boards of `codes` (see `cltl/code-timelines`; one
  or several) as React code for motion.dev: one component by board,
  holding the JSX `markup` gives, a function of the code of a board and
  the animation of its animated layers (those of `ids` only when given;
  see `react-layer`, by id): the board with all its layers, the animated
  ones as `motion` elements. Each value plays with its keyframes, `times`
  and an easing by segment, the clock of the layer (a copy's, its main's)
  repeating it. A value that is one spring segment on a clock playing
  once is a spring of motion.dev, rescaled to settle where Penpot's does;
  other springs, motion paths and segments the properties behind a value
  ease apart are sampled. `rest-transform`, a function of a shape, gives
  the transform the CSS of a layer gives it at rest, which a layer
  playing its transform keeps (see `transform-template`). `wrapped?`, a
  function of a shape, says whether the markup wraps it (a layout child
  it turns): the wrapper sees the camera of its board for it, by the
  key `[:wrapper id]` of the layers `markup` takes. Nil when nothing
  animates."
  [codes objects & {:keys [ids markup rest-transform wrapped?]}]
  (let [codes  (if (map? codes) [codes] codes)
        names  (component-names (map #(get objects (:board-id %)) codes))
        boards (into [] (keep identity)
                     (map #(react-board %1 %2 objects ids markup rest-transform wrapped?) codes names))]
    (when (seq boards)
      (str "import { MotionConfig, motion } from \"motion/react\";\n"
           "\n"
           (when (some :template? boards)
             (str with-unit "\n\n"))
           (str/join "\n\n" (map :code boards))
           "\n"))))
