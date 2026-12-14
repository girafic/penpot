;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.common.types.animation
  "Keyframe based timeline animations (a.k.a. Penpot Motion).

  A `timeline` is a page level, uuid-keyed object (stored on the page
  under `:timelines`, mirroring `:flows`). Each timeline holds a map of
  `tracks` keyed by the target shape-id, and each track holds a vector of
  `keyframes`. A keyframe animates a single property of a shape at a given
  time.

  This namespace also contains the pure interpolation engine
  (`values-at`, `timeline->opacity`) shared by the editor preview, the
  viewer playback and the exporter, so the animation is computed
  identically everywhere; the layers that follow others and the chains
  that reach play in `app.common.types.animation-follow`, with the
  modifiers of a timeline at a time (`timeline->modif-tree`); the
  outlines of a path as keyframes are held in
  `app.common.types.animation-outline`. The exports that write it out
  are `app.common.animation.css`, `.svg` and `.lottie`."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.tilt :as gtl]
   [app.common.math :as mth]
   [app.common.math.noise :as noise]
   [app.common.schema :as sm]
   [app.common.types.animation-layout :as ctal]
   [app.common.types.animation-outline :as ctao]
   [app.common.types.animation-paint :as ctap]
   [app.common.types.animation-text-style :as ctat]
   [app.common.types.audio-clip :as ctau]
   [app.common.types.color :as clr]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.shape.interactions :as cti]
   [app.common.types.shape.layout :as ctl]
   [app.common.types.shape.radius :as ctsr]
   [app.common.types.text :as txt]
   [app.common.types.text-units :as tu]
   [app.common.types.token :as cto]
   [app.common.uuid :as uuid]
   [clojure.string :as str]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SCHEMA
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Properties that a keyframe can animate. Reuses the existing easing
;; presets from interactions plus a custom cubic-bezier curve.
(def animatable-properties
  #{:x :y :width :height :opacity :rotation :scale-x :scale-y
    ;; the 3D rotation, about the layer's own axes, and the depth (see
    ;; `app.common.geom.tilt`)
    :rotate-x :rotate-y :translate-z
    ;; the camera of a board: how far the viewer of its tilted layers is,
    ;; where their vanishing point is, where it is and looks (see
    ;; `camera-properties`)
    :perspective :perspective-x :perspective-y
    :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll
    ;; the light of a board (see `light-properties`)
    :light-angle :light-height :light-ambient
    ;; the depth cues of a board (see `depth-cue-properties`)
    :depth-focus :depth-fade :depth-blur
    :r1 :r2 :r3 :r4
    :fill-color :fill-opacity
    ;; a gradient fill, whole: its stops, its points and its width (see
    ;; `ctap/lerp-gradient`)
    :fill-gradient
    :stroke-color :stroke-opacity :stroke-width
    ;; a gradient stroke, whole, as a gradient fill
    :stroke-gradient
    ;; the width of each side of a stroke of a rectangle or a board (see
    ;; `ctap/stroke-side-properties`)
    :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
    ;; the dash pattern of a dashed stroke: its dash, its gap and where it
    ;; starts along the stroke (see `ctap/dashed-stroke?`)
    :stroke-dash :stroke-gap :stroke-dash-offset
    :shadow-offset-x :shadow-offset-y :shadow-blur
    :shadow-spread :shadow-color :shadow-opacity
    :blur :background-blur
    ;; the type style of a text (see `ctat/text-style-properties`)
    :font-size :letter-spacing :line-height :font-weight
    ;; the spacing of an auto layout and of the layers in it (see
    ;; `ctal/layout-paths`)
    :layout-row-gap :layout-column-gap
    :layout-padding-top :layout-padding-right :layout-padding-bottom :layout-padding-left
    :layout-margin-top :layout-margin-right :layout-margin-bottom :layout-margin-left
    :layout-min-width :layout-max-width :layout-min-height :layout-max-height
    ;; path trim: the part of the outline the strokes are drawn along
    :trim-start :trim-end :trim-offset
    ;; the outline of a path, in its own frame (see `ctao/outline-of`)
    :content
    ;; how far along the path it rides a layer is, a share of its way
    ;; (see `schema:path-follow`)
    :path-progress})

(def style-properties
  "The properties the keyframe entries of an animation style animate: all
  but the outline of a path, which no value relative to a layer holds,
  and the progress along a path, which only a layer riding one has."
  (disj animatable-properties :content :path-progress))

(def trim-properties
  "Path trim, as fractions of the outline: the strokes are drawn from
  `:trim-start` to `:trim-end`, moved along by `:trim-offset`. A shape has
  no trim of its own: all of it is drawn."
  {:trim-start 0 :trim-end 1 :trim-offset 0})

(defn trim-keyframe?
  "Whether `keyframe` plays the trim of a stroke (see `trim-properties`)."
  [keyframe]
  (contains? trim-properties (:property keyframe)))

(defn trim-dash
  "The dash a trim draws a stroke with, as its `values` (by property, see
  `trim-properties`; a missing one at its default) give it, on an outline
  of length 1 or on a piece of it that starts at `from` of it: `{:dash
  :gap :offset}`, the dash as long as the part drawn (0 to 1), the gap
  the rest, the offset moving it to where the part starts."
  [values from]
  (let [{:keys [trim-start trim-end trim-offset]} (merge trim-properties (select-keys values (keys trim-properties)))
        dash (mth/clamp (- trim-end trim-start) 0 1)]
    {:dash dash
     :gap (- 1 dash)
     :offset (- (or from 0) (+ trim-start trim-offset))}))

(def color-properties
  #{:fill-color :stroke-color :shadow-color})

(def camera-properties
  "The properties of the camera of a board (see `app.common.geom.tilt`):
  the distance of the viewer of its tilted layers, px, their vanishing
  point, fractions of its box, and where the camera is and looks from
  where it rests (see `gtl/camera-attrs`). Only boards have them."
  (into #{:perspective :perspective-x :perspective-y} gtl/camera-attrs))

(defn camera-rest
  "The value of the camera property `property` of `board` without
  keyframes."
  [board property]
  (case property
    :perspective   (or (:perspective board) gtl/default-perspective)
    :perspective-x (or (:perspective-x board) 0.5)
    :perspective-y (or (:perspective-y board) 0.5)
    (or (get board property) 0)))

(def light-properties
  "The properties of the light of a board (see `gtl/shade`): where it
  comes from, degrees round the view and above the plane, and the share of
  it from all round. Only boards with a light have them."
  {:light-angle :angle :light-height :height :light-ambient :ambient})

(def depth-cue-properties
  "The depth cues of a board (see `gtl/scene`): the depth they count from,
  px, the share of their opacity its layers lose each 1000 px behind it
  (0 to 1) and the px of blur they get each 100 px off it (0 to 100).
  Only boards with depth cues have them (see `depth-cued?`)."
  [:depth-focus :depth-fade :depth-blur])

(defn depth-cued?
  "Whether the board `board` has depth cues, as the Design tab turns them
  on: any of them set, a cue at 0 too."
  [board]
  (and (= :frame (:type board))
       (some #(some? (get board %)) depth-cue-properties)))

(defn depth-cue-rest
  "The value of the depth cue `property` of `board` without keyframes."
  [board property]
  (or (get board property) 0))

(defn- depth-cue-value
  "`value` of the depth cue `property` within what a board keeps (see
  `app.common.types.shape`)."
  [property value]
  (case property
    :depth-fade (mth/clamp value 0 1)
    :depth-blur (mth/clamp value 0 100)
    value))

(def property-areas
  "The area of the properties that go together (see `property-area`): the
  geometry of a layer, which its modifiers build in one order about one
  pivot (see `shape->modifiers`), and the groups they write as one value,
  the parts that do not play at rest."
  (merge (zipmap [:x :y :width :height :rotation :scale-x :scale-y
                  :rotate-x :rotate-y :translate-z :path-progress :content]
                 (repeat :geometry))
         (zipmap (keys light-properties) (repeat :light))
         (zipmap depth-cue-properties (repeat :depth-cues))
         (zipmap camera-properties (repeat :camera))
         (zipmap [:fill-color :fill-opacity :fill-gradient] (repeat :fill))
         (zipmap [:stroke-color :stroke-opacity :stroke-width :stroke-gradient
                  :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
                  :stroke-dash :stroke-gap :stroke-dash-offset]
                 (repeat :stroke))
         (zipmap [:shadow-offset-x :shadow-offset-y :shadow-blur
                  :shadow-spread :shadow-color :shadow-opacity]
                 (repeat :shadow))
         (zipmap [:trim-start :trim-end :trim-offset] (repeat :trim))
         (zipmap ctat/text-style-properties (repeat :text-style))
         (zipmap ctal/layout-container-properties (repeat :layout))
         (zipmap ctal/layout-item-properties (repeat :layout-item))
         (zipmap [:r1 :r2 :r3 :r4] (repeat :radius))))

(defn property-area
  "The area `property` belongs to (see `property-areas`): two animations of
  one layer share it only whole, as a component copy and the board it is
  in do (see `app.common.logic.timelines/beside-own`). The property itself
  for the others, as the opacity."
  [property]
  (get property-areas property property))

(defn light-rest
  "The value of the light property `property` of `board` without
  keyframes."
  [board property]
  (let [key (get light-properties property)]
    (get (or (:light board) gtl/default-light) key (get gtl/default-light key))))

(defn played-light
  "The light of `board` as `values` (its values at a time) play its light
  properties, nil when they play none or the board has no light (its
  rows stay, and play again once it has one)."
  [board values]
  (when (and (some? (:light board))
             (some #(contains? values %) (keys light-properties)))
    (reduce-kv (fn [light property key]
                 (cond-> light
                   (contains? values property) (assoc key (get values property))))
               (:light board)
               light-properties)))

(def indexed-properties
  #{:fill-color :fill-opacity :fill-gradient
    :stroke-color :stroke-opacity :stroke-width :stroke-gradient
    :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
    :stroke-dash :stroke-gap :stroke-dash-offset
    :shadow-offset-x :shadow-offset-y :shadow-blur
    :shadow-spread :shadow-color :shadow-opacity})

(defn color-property?
  [property]
  (contains? color-properties property))

(defn indexed-property?
  [property]
  (contains? indexed-properties property))

(defn slot-key
  "The key of the keyframes of `property` (and optional `index`) in the
  `:loops`, `:hidden` and `:locked` sets of a track."
  [property index]
  (if (some? index)
    [property index]
    property))

(def interpolation-types
  #{:linear :bezier :step})

;; A custom cubic-bezier easing curve, expressed as the two control
;; points (x1 y1 x2 y2) like the CSS `cubic-bezier()` function.
(def schema:bezier-easing
  [:map {:title "BezierEasing"}
   [:type [:= :bezier]]
   [:curve [:tuple ::sm/safe-number ::sm/safe-number ::sm/safe-number ::sm/safe-number]]])

;; A damped spring (stiffness, damping and mass, like Figma's), stretched
;; so it settles at the end of the segment.
(def schema:spring-easing
  [:map {:title "SpringEasing"}
   [:type [:= :spring]]
   [:stiffness ::sm/safe-number]
   [:damping ::sm/safe-number]
   [:mass ::sm/safe-number]])

(def schema:easing
  ;; JSON gives the type as a string, and decoding picks the branch before
  ;; turning it into a keyword.
  [:multi {:dispatch (fn [v] (if (map? v) (some-> (:type v) keyword) :preset))
           :title "KeyframeEasing"}
   [:preset [::sm/one-of cti/easing-types]]
   [:bezier schema:bezier-easing]
   [:spring schema:spring-easing]])

(def schema:animation-tokens
  "The design tokens that set settings of a preset animation or of a style
  entry, by their names (see `animation-token-types`). The file of the
  timeline or of the style resolves them and writes their values into the
  settings, which play those values; the uses of a style keep the names,
  as they keep the values."
  [:map {:title "AnimationTokens"}
   [:start {:optional true} cto/schema:token-name]
   [:duration {:optional true} cto/schema:token-name]
   [:easing {:optional true} cto/schema:token-name]
   [:amount {:optional true} cto/schema:token-name]
   [:offset-x {:optional true} cto/schema:token-name]
   [:offset-y {:optional true} cto/schema:token-name]])

(def schema:keyframe-tokens
  "The design token that sets the easing of the segment a keyframe starts,
  by its name: a cubic bezier or a spring token (see `token-setting`)."
  [:map {:title "KeyframeTokens"}
   [:easing {:optional true} cto/schema:token-name]])

(def schema:loop-key
  [:or
   [::sm/one-of animatable-properties]
   [:tuple [::sm/one-of animatable-properties] ::sm/safe-int]])

(def ^:private keyframe-entries
  "The entries of a keyframe but its property and value (see
  `schema:keyframe`)."
  [[:id ::sm/uuid]
   [:time ::sm/safe-int]
   [:index {:optional true} ::sm/safe-int]
   [:easing {:optional true} schema:easing]
   [:interpolation {:optional true} [::sm/one-of interpolation-types]]
   [:applied-tokens {:optional true} schema:keyframe-tokens]])

(def schema:keyframe
  "A keyframe: the value of a property at a time. The outline of a path
  (`:content`) holds path content and no motion path; the colours a hex
  colour, the others a number. JSON gives the property as a string, and
  decoding picks the branch before turning it into a keyword."
  [:multi {:title "Keyframe"
           :dispatch (fn [v]
                       (if (and (map? v) (= "content" (some-> (:property v) name)))
                         :content
                         :value))}
   [:content
    (into [:map {:title "OutlineKeyframe"}
           [:property [::sm/one-of #{:content}]]
           [:value ctao/schema:outline]
           ;; its first point and way round set by hand: not turned to
           ;; fit the keyframe before (see `ctao/matched-outlines`)
           [:fixed-start {:optional true} :boolean]
           ;; no motion path
           [:path-in {:optional true} :nil]
           [:path-out {:optional true} :nil]]
          keyframe-entries)]
   [:value
    (into [:map {:title "ValueKeyframe"}
           ;; all but the outline, the progress along a path too
           [:property [::sm/one-of (disj animatable-properties :content)]]
           ;; a gradient for `:fill-gradient` and `:stroke-gradient`
           [:value [:or ::sm/safe-number clr/schema:hex-color clr/schema:gradient]]
           ;; Motion path: for `:x` and `:y`, how far along its axis the
           ;; curve leaves the keyframe towards the next one (`:path-out`)
           ;; and comes into it from the previous one (`:path-in`), like the
           ;; handles of a bezier node. Without them the position moves in
           ;; a straight line.
           [:path-in {:optional true} ::sm/safe-number]
           [:path-out {:optional true} ::sm/safe-number]]
          keyframe-entries)]])

;; A preset animation (like Figma's animation styles): an effect over a
;; span of time that stays editable. `:in` plays from the effect to the
;; layer's own values, `:out` from them to the effect. Within its span it
;; takes over the keyframes of the properties it animates.
(def animation-types
  #{:fade :move :scale :rotate :blur :flip-x :flip-y})

(def animation-directions
  #{:in :out})

(def schema:preset-animation
  [:map {:title "PresetAnimation"}
   [:id ::sm/uuid]
   [:type [::sm/one-of animation-types]]
   [:direction [::sm/one-of animation-directions]]
   [:start ::sm/safe-int]
   [:duration ::sm/safe-int]
   [:easing {:optional true} schema:easing]
   ;; fade: opacity factor, scale: scale factor, rotate: degrees, blur:
   ;; the radius of a layer blur in px, flip-x and flip-y: the 3D turn
   ;; about the X or Y axis of the layer in degrees (see
   ;; `app.common.geom.tilt`)
   [:amount {:optional true} ::sm/safe-number]
   ;; move: offset in px
   [:offset-x {:optional true} ::sm/safe-number]
   [:offset-y {:optional true} ::sm/safe-number]
   ;; on a text, played by its characters, words or lines one after the
   ;; other (see `app.common.types.text-units`): how far apart they start
   ;; (0..1), in which order and, for a random one, its seed
   [:split {:optional true} [::sm/one-of tu/split-kinds]]
   [:spread {:optional true} ::sm/safe-number]
   [:order {:optional true} [::sm/one-of tu/orders]]
   [:seed {:optional true} ::sm/safe-int]
   ;; the design tokens that set some of its settings
   [:applied-tokens {:optional true} schema:animation-tokens]
   ;; left out of playback and exports / kept from edits
   [:hidden {:optional true} :boolean]
   [:locked {:optional true} :boolean]])

(def schema:style-entry-tokens
  "The design tokens of a style entry (see `schema:animation-tokens`)."
  schema:animation-tokens)

(def max-style-keyframes
  "The most keyframes the keyframe entries of an animation style hold
  together."
  256)

(def schema:entry-keyframe
  "A keyframe of a keyframe entry (see `schema:keys-entry`): as one of a
  track, without its id, property and index, which its entry gives, its
  `:time` counted from the start of the entry."
  [:map {:title "AnimationStyleEntryKeyframe"}
   [:time ::sm/safe-int]
   [:value [:or ::sm/safe-number clr/schema:hex-color clr/schema:gradient]]
   [:easing {:optional true} schema:easing]
   [:interpolation {:optional true} [::sm/one-of interpolation-types]]
   [:path-in {:optional true} ::sm/safe-number]
   [:path-out {:optional true} ::sm/safe-number]
   [:applied-tokens {:optional true} schema:keyframe-tokens]])

(def schema:keys-entry
  "A keyframe entry of an animation style: the keyframes of one property
  (and index, for fills, strokes and shadows) over `:duration` ms from
  `:start`, their times counted from the start of the entry. Their values
  are relative to the layer that plays them (see `keys-entry-keyframes`):
  positions and rotation as offsets from where it rests, sizes as factors
  of its own, the other properties as they are."
  [:map {:title "AnimationStyleKeysEntry"}
   [:id ::sm/uuid]
   [:type [:= :keys]]
   [:property [::sm/one-of style-properties]]
   [:index {:optional true} ::sm/safe-int]
   [:start ::sm/safe-int]
   [:duration ::sm/safe-int]
   [:keyframes [:vector {:min 1 :max max-style-keyframes :gen/max 4} schema:entry-keyframe]]])

(def schema:preset-entry
  "A preset entry of an animation style (see `schema:style-entry`)."
  [:map {:title "AnimationStylePresetEntry"}
   [:id ::sm/uuid]
   [:type [::sm/one-of animation-types]]
   [:direction [::sm/one-of animation-directions]]
   [:start ::sm/safe-int]
   [:duration ::sm/safe-int]
   [:easing {:optional true} schema:easing]
   [:amount {:optional true} ::sm/safe-number]
   [:offset-x {:optional true} ::sm/safe-number]
   [:offset-y {:optional true} ::sm/safe-number]
   [:split {:optional true} [::sm/one-of tu/split-kinds]]
   [:spread {:optional true} ::sm/safe-number]
   [:order {:optional true} [::sm/one-of tu/orders]]
   [:seed {:optional true} ::sm/safe-int]
   [:applied-tokens {:optional true} schema:style-entry-tokens]])

(def schema:style-entry
  "An entry of an animation style (see `app.common.types.animation-style`)
  and of its uses, its `:start` counted from the start of the style: a
  preset animation without the flags of a row, with the design tokens
  that set some of its settings, or a keyframe entry (see
  `schema:keys-entry`). JSON gives the type as a string."
  [:multi {:title "AnimationStyleEntry"
           :dispatch (fn [v]
                       (if (and (map? v)
                                (or (keyword? (:type v)) (string? (:type v)))
                                (= :keys (keyword (:type v))))
                         :keys
                         :preset))}
   [:keys schema:keys-entry]
   [:preset schema:preset-entry]])

(def max-style-entries
  "The most entries an animation style holds."
  32)

(def schema:style-instance
  "A use of an animation style on a track, one of its `:animations`: the
  style it links to, a copy of its name and entries, so it plays without
  the style (as a text keeps the values of its typography), and when it
  plays. Its entries scale in time to its `:duration` (see
  `expand-style`)."
  [:map {:title "AnimationStyleUse"}
   [:id ::sm/uuid]
   [:type [::sm/one-of #{:style}]]
   [:style-ref-id ::sm/uuid]
   [:style-ref-file ::sm/uuid]
   [:name :string]
   [:start ::sm/safe-int]
   [:duration ::sm/safe-int]
   [:entries [:vector {:min 1 :max max-style-entries :gen/max 4} schema:style-entry]]
   [:hidden {:optional true} :boolean]
   [:locked {:optional true} :boolean]])

(def schema:animation
  "An animation of a track: a preset or a use of an animation style. JSON
  gives the type as a string, and a type that is no string or keyword
  takes the preset branch, where it fails as an invalid value."
  [:multi {:title "TrackAnimation"
           :dispatch (fn [v]
                       (if (and (map? v)
                                (or (keyword? (:type v)) (string? (:type v)))
                                (= :style (keyword (:type v))))
                         :style
                         :preset))}
   [:style schema:style-instance]
   [:preset schema:preset-animation]])

(def schema:follow
  "How a layer follows another one of its board, its leader (see
  `follow-of`): it takes what the leader does `:delay` ms later, from
  its first frame on (`:from` `:start`) or from where it rests (`:rest`,
  as a layer of a group does), the parts it takes: where its pivot goes
  (`:position`), how it turns and scales around that pivot
  (`:rotation`, `:scale`), how it tilts (`:tilt`, its 3D rotation, see
  `app.common.geom.tilt`) and its opacity (`:opacity`). The defaults
  (from the first frame; position, rotation, scale and tilt; no opacity;
  no delay) are stored as absence."
  [:map {:title "AnimationFollow"}
   [:leader ::sm/uuid]
   [:from {:optional true} [:enum :start :rest]]
   [:position {:optional true} :boolean]
   [:rotation {:optional true} :boolean]
   [:scale {:optional true} :boolean]
   [:tilt {:optional true} :boolean]
   [:opacity {:optional true} :boolean]
   [:delay {:optional true} ::sm/safe-int]])

(def schema:ik
  "How the layer at the end of a chain of two follows (an arm: the hand
  follows the forearm, which follows the upper arm, see `ctaf/ik-chains`)
  reaches the layer `:goal`: the two links turn so its pivot lands on
  the goal's (inverse kinematics), the elbow bending clockwise (`:cw`)
  or not (`:ccw`), the layer itself turning with the chain (`:chain`),
  keeping its own angle (`:keep`) or taking the turn of the goal
  (`:goal`). The defaults (`:ccw`, `:chain`) are stored as absence."
  [:map {:title "AnimationIk"}
   [:goal ::sm/uuid]
   [:bend {:optional true} [:enum :cw :ccw]]
   [:turn {:optional true} [:enum :chain :keep :goal]]])

(def schema:path-follow
  "How a layer rides the outline of another shape of its board, its path
  (see `path-follow-of`): its pivot on the outline as far along it as its
  `:path-progress` says (a keyframed share of the way, `:progress` at
  rest; past the end of a closed outline it goes round again), turned
  along the outline with `:orient`, by `:turn` degrees more. Its own
  position keyframes do not play while it rides. No orient, no turn and
  the start are stored as absence."
  [:map {:title "AnimationPathFollow"}
   [:path ::sm/uuid]
   [:orient {:optional true} :boolean]
   [:turn {:optional true} ::sm/safe-number]
   [:progress {:optional true} ::sm/safe-number]])

(def link-properties
  "The rows a property link drives and reads (see `schema:link`): those
  of one number each."
  [:x :y :width :height :rotation :scale-x :scale-y :opacity :rotate-x :rotate-y :translate-z :blur])

(def schema:link
  "How a property of a layer plays one of another layer of its board, its
  source (see `links-of`): `rest + factor × (source − source rest) +
  offset`, `:delay` ms after the source, so that linking never moves it
  at rest (an AE pick whip with a linear expression). With a range, the
  source going from the `:input` `[a b]` takes it from the `:output` `[c
  d]` along the `:easing` of a keyframe (a named curve, a bezier or a
  spring, which may swing past the end of the output), the source kept
  within the input unless `:clamp` is false (an AE `linear()` or `ease()`
  expression; factor and offset left aside). A factor of 1, an offset and
  a delay of 0, a clamp and a linear easing are stored as absence."
  [:map {:title "AnimationLink"}
   [:property [::sm/one-of (set link-properties)]]
   [:source ::sm/uuid]
   [:source-property [::sm/one-of (set link-properties)]]
   [:factor {:optional true} ::sm/safe-number]
   [:offset {:optional true} ::sm/safe-number]
   [:delay {:optional true} ::sm/safe-int]
   [:input {:optional true} [:tuple ::sm/safe-number ::sm/safe-number]]
   [:output {:optional true} [:tuple ::sm/safe-number ::sm/safe-number]]
   [:clamp {:optional true} :boolean]
   [:easing {:optional true} schema:easing]])

(def wiggle-properties
  "The properties a wiggle shakes (see `schema:wiggle`): those of one
  number each, and two pairs, `:position` (x and y, each its own way) and
  `:scale` (both scales together)."
  (into [:position :scale] link-properties))

(def min-wiggle-frequency
  "The fewest shakes a second a wiggle makes."
  0.01)

(def max-wiggle-frequency
  "The most shakes a second a wiggle makes."
  30)

(def max-wiggle-amplitude
  "The most a wiggle shakes, in the unit of its property."
  100000)

(def max-wiggle-time
  "The latest time, ms, a wiggle starts or ends at, and its longest fade."
  sm/max-safe-int)

(def schema:wiggle
  "How a property of a layer shakes, at random but the same each time,
  on top of what it plays (an AE `wiggle(frequency, amplitude)`): about
  `:frequency` times a second to a new value within `:amplitude` of it,
  in its unit (px, degrees, a scale, an opacity), as the noise of `:seed`
  goes (see `app.common.math.noise`), with `:octaves` layers of finer
  shakes. It shakes from `:start` to `:end` ms (the end of the timeline
  when absent), growing and fading over `:fade` ms at both ends. One
  octave, a start and a fade of 0 are stored as absence. A copy of its
  layer gets a seed of its own (see `reseed-wiggles`)."
  [:map {:title "AnimationWiggle"}
   [:property [::sm/one-of (set wiggle-properties)]]
   [:frequency [::sm/number {:min min-wiggle-frequency :max max-wiggle-frequency}]]
   [:amplitude [::sm/number {:min 0 :max max-wiggle-amplitude}]]
   [:seed ::sm/safe-int]
   [:octaves {:optional true} [::sm/int {:min 1 :max 4}]]
   [:start {:optional true} [::sm/int {:min 0 :max max-wiggle-time}]]
   [:end {:optional true} [::sm/int {:min 0 :max max-wiggle-time}]]
   [:fade {:optional true} [::sm/int {:min 0 :max max-wiggle-time}]]])

(def valid-wiggle?
  "Whether a wiggle is one a timeline stores (see `schema:wiggle`)."
  (sm/lazy-validator schema:wiggle))

(def schema:track
  [:map {:title "AnimationTrack"}
   [:shape-id ::sm/uuid]
   ;; its outlines within `ctao/max-outline-row-segments` together
   [:keyframes [:and
                [:vector {:gen/max 8} schema:keyframe]
                [:fn {:error/message (str "The outline keyframes of a row hold at most "
                                          ctao/max-outline-row-segments " segments")}
                 ctao/outline-row-fits?]]]
   [:animations {:optional true} [:vector {:gen/max 4} schema:animation]]
   ;; Properties (or `[property index]`) whose keyframes repeat, are left
   ;; out of playback and exports, or are kept from edits.
   [:loops {:optional true} [::sm/set schema:loop-key]]
   [:hidden {:optional true} [::sm/set schema:loop-key]]
   [:locked {:optional true} [::sm/set schema:loop-key]]
   ;; Normalized pivot (0–1) for scale and rotation. Absent is center.
   [:origin {:optional true}
    [:map
     [:x ::sm/safe-number]
     [:y ::sm/safe-number]]]
   [:follow {:optional true} schema:follow]
   [:ik {:optional true} schema:ik]
   ;; its properties that play others (see `schema:link`), one each
   [:links {:optional true} [:vector {:gen/max 2} schema:link]]
   ;; its properties that shake (see `schema:wiggle`), one each
   [:wiggles {:optional true} [:vector {:gen/max 2} schema:wiggle]]
   ;; the outline it rides (see `schema:path-follow`)
   [:path-follow {:optional true} schema:path-follow]
   ;; How the trim of a group draws the layers in it (see
   ;; `play-group-trims`): all at once, the default, or one after another
   [:trim-mode {:optional true} [::sm/one-of #{:together :in-turn}]]
   ;; A helper layer the exports leave out, as a goal ring (see `set-guide`).
   [:guide {:optional true} :boolean]
   ;; The size of the box the outlines of the `:content` keyframes were
   ;; made for, which they scale with (see `ctao/outline->content`).
   [:outline-box {:optional true}
    [:map
     [:width ::sm/safe-number]
     [:height ::sm/safe-number]]]])

;; What playback does at the end of a timeline: stop (`:once`), start
;; over (`:loop`) or play back to the start and on (`:ping-pong`).
(def playback-modes
  #{:once :loop :ping-pong})

;; A timeline is scoped to a board (top-level frame). The page-level
;; `:timelines` map is keyed by `:board-id`, so each board owns at most
;; one timeline (like Figma Motion).
(def schema:marker
  "A named moment of a timeline, see `add-marker`."
  [:map {:title "AnimationMarker"}
   [:id ::sm/uuid]
   [:time ::sm/safe-int]
   [:name :string]])

(def export-formats
  "The formats of an animation export: videos, animated images, the
  frames as an image sequence or a sprite sheet, markup, and the sound of
  the audio clips alone."
  #{:mp4 :webm :gif :avif :sequence :sprite :svg :lottie :dotlottie :audio})

(def export-image-formats
  "The pictures of an image sequence, in menu order."
  [:png :jpg :webp])

(def export-sprite-layouts
  "How a sprite sheet lays out the frames, in menu order: a grid as square
  as it gets, one row, one column (see `sprite-grid`)."
  [:grid :row :column])

(def export-audio-formats
  "The files of an audio-only export, in menu order."
  [:wav :m4a])

(def schema:export
  "How the board of a timeline is exported as an animation, as last set
  in the export panel, which offers it again."
  [:map {:title "AnimationExport"}
   [:format {:optional true} [::sm/one-of export-formats]]
   [:quality {:optional true} [::sm/one-of #{:low :medium :high}]]
   [:fps {:optional true} ::sm/safe-int]
   [:size {:optional true} :string]
   [:loop {:optional true} :boolean]
   ;; whether MP4 and WebM carry the audio clips; absent is yes
   [:audio {:optional true} :boolean]
   ;; SVG: the names of the layers as their `id`s, and a bounding box (see
   ;; `timeline->svg`); absent is no
   [:ids {:optional true} :boolean]
   [:bbox {:optional true} :boolean]
   ;; SVG: texts as the outlines of their glyphs, not as text; absent is no
   [:outline {:optional true} :boolean]
   ;; an image sequence: the kind of its pictures; absent is PNG
   [:image-format {:optional true} [::sm/one-of (set export-image-formats)]]
   ;; a sprite sheet: how it lays out the frames; absent is a grid
   [:sprite-layout {:optional true} [::sm/one-of (set export-sprite-layouts)]]
   ;; audio only: the file; absent is WAV
   [:audio-format {:optional true} [::sm/one-of (set export-audio-formats)]]])

(def max-export-size-factor
  "The largest factor of the board an animation export takes as size."
  10)

(def max-export-size-pixels
  "The largest width or height in pixels an animation export takes as
  size."
  8192)

(defn parse-export-size
  "The `:size` of `schema:export` that `text` names, as the export panel
  takes it: a factor of the board, `2`, `3.5x` or `0,5`, as its number
  (`\"3.5\"`, up to `max-export-size-factor`); a width in pixels, `512w`
  or `w512`, as `\"w512\"`; a height, `720h` or `h720`, as `\"h720\"` (up
  to `max-export-size-pixels`). Nil when it names none."
  [text]
  (let [t      (-> (str text)
                   (str/lower-case)
                   (str/replace "," ".")
                   (str/replace #"\s+" ""))
        pixels (fn [prefix digits]
                 (let [n (d/parse-integer digits)]
                   (when (and (some? n) (<= 1 n max-export-size-pixels))
                     (str prefix n))))]
    (if-let [[_ a b] (re-matches #"(\d+)w|w(\d+)" t)]
      (pixels "w" (or a b))
      (if-let [[_ a b] (re-matches #"(\d+)h|h(\d+)" t)]
        (pixels "h" (or a b))
        (when-let [[_ a b] (re-matches #"(\d*\.?\d+)x?|x(\d*\.?\d+)" t)]
          (let [factor (d/parse-double (or a b))
                ;; three decimals at most
                factor (when (some? factor)
                         (/ (mth/round (* factor 1000)) 1000.0))]
            (when (and (some? factor) (< 0 factor) (<= factor max-export-size-factor))
              (if (== factor (mth/floor factor))
                (str (long factor))
                (str factor)))))))))

(defn export-size-scale
  "The pixel scale of the export size `size` (see `parse-export-size`)
  for a board of `width` × `height`: 1 for a size it does not name."
  [size width height]
  (let [size (or (parse-export-size size) "1")]
    (cond
      (str/starts-with? size "w") (/ (d/parse-double (subs size 1)) (max 1 width))
      (str/starts-with? size "h") (/ (d/parse-double (subs size 1)) (max 1 height))
      :else (d/parse-double size))))

(defn export-size-label
  "How the export panel shows the export size `size` (see
  `parse-export-size`): `3.5x`, `512w`, `720h`."
  [size]
  (cond
    (str/starts-with? size "w") (str (subs size 1) "w")
    (str/starts-with? size "h") (str (subs size 1) "h")
    :else (str size "x")))

(defn sprite-grid
  "How a sprite sheet of `n` frames of `width` × `height` pixels lays them
  out as `layout` (see `export-sprite-layouts`): `{:columns :rows :width
  :height}`, the frames from the top left, row by row. A grid takes the
  columns that make the sheet as square as it gets, and no more than its
  rows need (no column left empty)."
  [n width height layout]
  (let [n       (max 1 n)
        width   (max 1 width)
        height  (max 1 height)
        columns (case layout
                  :row    n
                  :column 1
                  (let [rows (mth/ceil (/ n (max 1 (min n (mth/round (mth/sqrt (/ (* n height) width)))))))]
                    (mth/ceil (/ n rows))))
        rows    (mth/ceil (/ n columns))]
    {:columns columns
     :rows rows
     :width (* columns width)
     :height (* rows height)}))

(defn sprite-too-large?
  "Whether a sprite sheet of `grid` (see `sprite-grid`) is larger than an
  export takes: `max-export-size-pixels` a side."
  [grid]
  (or (> (:width grid) max-export-size-pixels)
      (> (:height grid) max-export-size-pixels)))

(def min-copy-speed
  "The slowest a component copy plays the animation of its main: a
  quarter of its pace."
  0.25)

(def max-copy-speed
  "The fastest a component copy plays the animation of its main: four
  times its pace."
  4)

(def schema:copy-clock
  "When and how fast a component copy in a board plays the animation of
  its main (see `copy-clock`), as a precomposition in After Effects:
  from `:start` ms of the board on, at `:speed` times its pace."
  [:map {:title "AnimationCopyClock"}
   [:start {:optional true} ::sm/safe-int]
   [:speed {:optional true} [::sm/number {:min min-copy-speed :max max-copy-speed}]]])

(def schema:timeline
  [:map {:title "AnimationTimeline"}
   [:board-id ::sm/uuid]
   [:name :string]
   [:duration ::sm/safe-int]
   [:playback {:optional true} [::sm/one-of playback-modes]]
   ;; Timelines saved before `:playback` only say whether they loop.
   [:loop {:optional true} :boolean]
   [:loop-count {:optional true} [:maybe ::sm/safe-int]]
   ;; `false`: the prototype shows the board at rest until it is played
   ;; (see `autoplay?`)
   [:autoplay {:optional true} :boolean]
   [:markers {:optional true} [:vector {:gen/max 3} schema:marker]]
   [:export {:optional true} schema:export]
   [:tracks [:map-of {:gen/max 3} ::sm/uuid schema:track]]
   [:audio-clips {:optional true} [:map-of {:gen/max 2} ::sm/uuid ctau/schema:audio-clip]]
   ;; the clocks of the component copies in the board, by the id of the
   ;; head of each (see `copy-clock`)
   [:copies {:optional true} [:map-of {:gen/max 2} ::sm/uuid schema:copy-clock]]])

(def schema:timeline-attrs
  "Settings of a timeline to change, its board and tracks aside. A nil
  value removes an optional one."
  [:map {:title "AnimationTimelineAttrs"}
   [:name {:optional true} :string]
   [:duration {:optional true} ::sm/safe-int]
   [:playback {:optional true} [:maybe [::sm/one-of playback-modes]]]
   [:loop {:optional true} [:maybe :boolean]]
   [:loop-count {:optional true} [:maybe ::sm/safe-int]]
   [:autoplay {:optional true} [:maybe :boolean]]
   [:markers {:optional true} [:maybe [:vector {:gen/max 3} schema:marker]]]
   [:export {:optional true} [:maybe schema:export]]
   [:copies {:optional true} [:maybe [:map-of {:gen/max 2} ::sm/uuid schema:copy-clock]]]])

(def schema:timelines
  [:map-of {:gen/max 2} ::sm/uuid schema:timeline])

(sm/register! ::keyframe schema:keyframe)
(sm/register! ::preset-animation schema:preset-animation)
(sm/register! ::style-entry schema:style-entry)
(sm/register! ::style-instance schema:style-instance)
(sm/register! ::animation schema:animation)
(sm/register! ::track schema:track)
(sm/register! ::timeline schema:timeline)

(def check-timeline
  (sm/check-fn schema:timeline))

(def valid-timeline?
  (sm/lazy-validator schema:timeline))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HELPERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def default-duration 1000)

(def max-export-frames 1800)

(def ^:private ref-export-pixels (* 1920 1080))

(def ^:private quality-bitrate
  {:low 2500000
   :medium 5000000
   :high 8000000})

(defn frame-times
  "Sample times in ms from 0 through `duration-ms` at `fps`, inclusive.
  Duration or fps of 0 yields `[0]`."
  [duration-ms fps]
  (let [duration (max 0 (int duration-ms))
        fps      (max 0 (int fps))]
    (if (or (zero? duration) (zero? fps))
      [0]
      (let [steps (max 1 (mth/round (* (/ (double duration) 1000.0) fps)))]
        (mapv (fn [i]
                (mth/round (* i (/ (double duration) steps))))
              (range (inc steps)))))))

(defn ping-pong-frames
  "`frames` followed by the same frames backwards, for a ping-pong
  export. A loop leaves out the first frame at the end, as it shows it
  next."
  [frames loop?]
  (let [frames (vec frames)
        back   (rest (rseq frames))]
    (into frames (if loop? (butlast back) back))))

(defn video-bitrate
  "Target bits per second for `quality`, scaled from 1920×1080."
  [width height quality]
  (let [base (get quality-bitrate quality (:medium quality-bitrate))
        area (max 1 (* (max 1 (int width)) (max 1 (int height))))]
    (max 1 (mth/round (* base (/ (double area) ref-export-pixels))))))

(defn gif-colors
  "Palette size for a GIF at `quality`."
  [quality]
  (case quality
    :low 64
    :high 256
    128))

(defn estimated-video-bytes
  [width height quality duration-ms]
  (let [bps  (video-bitrate width height quality)
        secs (/ (max 0 (int duration-ms)) 1000.0)]
    (mth/round (* bps secs 0.125))))

(defn estimated-gif-bytes
  [width height frame-count]
  (mth/round (* (max 1 (int width))
                (max 1 (int height))
                (max 1 (int frame-count))
                0.35)))

(defn painted-children
  "The ids of the children of `id` in the order the canvas paints them,
  the bottom-most first: as `:shapes` lists them, but a flex or grid
  board sorts them by z-index and paints its first one on top."
  [objects id]
  (let [shape (get objects id)
        ids   (get shape :shapes [])]
    (if (ctl/any-layout? shape)
      (mapv :id (ctl/sort-layout-children-z-index (keep #(get objects %) ids)
                                                  (and (ctl/flex-layout? shape) (ctl/reverse? shape))))
      (vec ids))))

(defn export-layer-ids
  "Shape ids that become their own export layer: every tracked shape
  plus its siblings, and the children of `holders`, in paint order (see
  `painted-children`), each before its descendants."
  ([objects board-id tracks]
   (export-layer-ids objects board-id tracks nil))
  ([objects board-id tracks holders]
   (let [tracked (set (keys tracks))
         parents (into (set holders) (keep #(get-in objects [% :parent-id])) tracked)
         layer?  (into #{}
                       (mapcat #(get-in objects [% :shapes] []))
                       parents)]
     (->> (tree-seq (fn [id] (seq (get-in objects [id :shapes])))
                    (fn [id] (painted-children objects id))
                    board-id)
          (remove #{board-id})
          (filter layer?)
          vec))))

(defn make-timeline
  "Create a timeline for `board-id` (a top-level frame). The page-level
  `:timelines` map is keyed by this same board-id."
  [{:keys [board-id name duration playback loop-count autoplay]}]
  (cond-> {:board-id board-id
           :name (or name "Animation")
           :duration (or duration default-duration)
           :tracks {}}
    (some? playback) (assoc :playback playback)
    (some? loop-count) (assoc :loop-count loop-count)
    (false? autoplay) (assoc :autoplay false)))

(defn playback-mode
  "What playback of `timeline` does at its end, one of `playback-modes`."
  [timeline]
  (or (:playback timeline)
      (if (:loop timeline) :loop :once)))

(defn autoplay?
  "Whether the prototype (the view mode) plays `timeline` when its board
  shows, from its start: unless it was turned off."
  [timeline]
  (not (false? (:autoplay timeline))))

(defn with-autoplay
  "`timeline` playing when its board shows in the prototype, or not:
  only the exception is kept (see `autoplay?`)."
  [timeline autoplay]
  (if autoplay
    (dissoc timeline :autoplay)
    (assoc timeline :autoplay false)))

(defn cycle-duration
  "Time in ms until playback of `timeline` is back at its start: twice
  the duration in ping-pong."
  [timeline]
  (cond-> (:duration timeline)
    (= :ping-pong (playback-mode timeline)) (* 2)))

(defn copy-clock
  "When and how fast the board of `timeline` plays the animation of the
  main of its component copy `id` (see `schema:copy-clock`): `{:start
  :speed}`, from 0 at its own pace unless set."
  [timeline id]
  (let [{:keys [start speed]} (dm/get-in timeline [:copies id])]
    {:start (or start 0)
     :speed (or speed 1)}))

(defn set-copy-clock
  "`timeline` with its component copy `id` playing the animation of its
  main from `start` ms on at `speed` (see `copy-clock`); the defaults
  are left out."
  [timeline id {:keys [start speed]}]
  (let [speed (some-> speed (mth/clamp min-copy-speed max-copy-speed))
        clock (cond-> {}
                (and (some? start) (not (zero? start))) (assoc :start (mth/round start))
                (and (some? speed) (not= 1 speed))      (assoc :speed speed))]
    (if (empty? clock)
      (let [timeline (d/dissoc-in timeline [:copies id])]
        (cond-> timeline (empty? (:copies timeline)) (dissoc :copies)))
      (assoc-in timeline [:copies id] clock))))

(defn- clock-elapsed
  "`elapsed` ms of the board as the clock of the animation of a
  component copy counts them (`:clock-start` and `:clock-speed`, see
  `app.common.logic.timelines/instance-timelines`): 0 until it starts,
  then at its pace. A timeline of a board keeps `elapsed`."
  [timeline elapsed]
  (let [start (:clock-start timeline 0)
        speed (:clock-speed timeline 1)]
    (if (and (zero? start) (= 1 speed))
      elapsed
      (* (max 0 (- elapsed start)) speed))))

(defn clock-end
  "When `timeline` is back at its start (see `cycle-duration`), in ms of
  the board: for the animation of a component copy, from its start and
  at its pace (see `clock-elapsed`)."
  [timeline]
  (let [cycle (cycle-duration timeline)
        speed (:clock-speed timeline 1)]
    (+ (:clock-start timeline 0)
       (if (= 1 speed) cycle (int (mth/ceil (/ cycle (double speed))))))))

(defn playback-time
  "The time of `timeline` shown `elapsed` ms after playing from its
  start: held at the end when played once, wrapped when looping, going
  back and forth in ping-pong. The animation of a component copy keeps
  its own clock (see `clock-elapsed`)."
  [timeline elapsed]
  (let [duration (max 1 (:duration timeline))
        elapsed  (clock-elapsed timeline elapsed)]
    (case (playback-mode timeline)
      :loop      (mod elapsed duration)
      :ping-pong (let [t (mod elapsed (* 2 duration))]
                   (if (> t duration) (- (* 2 duration) t) t))
      (min elapsed duration))))

(defn playback-back?
  "Whether `timeline` plays its way back `elapsed` ms after playing from
  its start: the second half of each round of ping-pong (see
  `playback-time`), on the clock of a component copy too."
  [timeline elapsed]
  (and (= :ping-pong (playback-mode timeline))
       (let [duration (max 1 (:duration timeline))]
         (> (mod (clock-elapsed timeline elapsed) (* 2 duration)) duration))))

(defn playback-ended?
  "Whether playback of `timeline` has stopped `elapsed` ms after its
  start, which only happens when it plays once."
  [timeline elapsed]
  (and (= :once (playback-mode timeline))
       (> (clock-elapsed timeline elapsed) (:duration timeline))))

(defn timeline-empty?
  "Whether `timeline` animates nothing and plays no sound: no tracks and
  no audio clips."
  [timeline]
  (and (empty? (:tracks timeline))
       (empty? (:audio-clips timeline))))

(defn audio-plan
  "The parts of the audio clips of `timeline` that sound during the
  `span` ms of playback from `elapsed`, the ms since playback started at
  the start of the timeline: `{:clip-id :audio-id :at :offset :length
  :speed :points}` each, by `:at`, the ms from `elapsed` when the part
  starts, `:length` how long it plays, `:offset` the ms into its file it
  plays from, at `:speed` (so `:length` times `:speed` ms of the file,
  see `ctau/clip-speed`), `:points` its gain (see `ctau/gain-points`)
  and, for a clip with effects, `:effects` (see `ctau/clip-effects`). As
  the keyframes, the clips play on each cycle of a loop and not past the
  end of the timeline; muted ones do not play, and the way back of
  ping-pong is silent (sound does not play backwards). Live playback and
  the exports both schedule by it."
  [timeline elapsed span]
  (let [duration (max 1 (:duration timeline))
        mode     (playback-mode timeline)
        period   (if (= :ping-pong mode) (* 2 duration) duration)
        end      (+ elapsed span)
        clips    (remove :muted (vals (:audio-clips timeline)))
        cycles   (if (= :once mode)
                   [0]
                   (range (* period (int (mth/floor (/ elapsed period)))) end period))]
    (->> (for [cycle cycles
               clip  clips
               :let  [start (+ cycle (:start clip))
                      ;; a clip does not play past the end of the timeline
                      stop  (+ cycle (min (ctau/clip-end clip) duration))
                      ;; nor before its start: a clip that starts before
                      ;; it sounds from there, as far into its file
                      from  (max start cycle elapsed)
                      to    (min stop end)]
               :when (< from to)
               :let  [effects (ctau/clip-effects clip)]]
           (cond-> {:clip-id (:id clip)
                    :audio-id (:audio-id clip)
                    :at (- from elapsed)
                    :offset (+ (:offset clip) (* (- from start) (ctau/clip-speed clip)))
                    :length (- to from)
                    :speed (ctau/clip-speed clip)
                    :points (ctau/gain-points clip (- from start) (- to from))}
             (some? effects) (assoc :effects effects)))
         (sort-by :at)
         (vec))))

(defn advance-playback
  "Where playback of `timeline` is `dt` ms after showing `time` going
  forward (`direction` 1) or, in ping-pong, back (-1): `{:time
  :direction}`, with `:ended?` when it stops at the end of a timeline
  played once. It only reads the timeline as it is now, so a change of
  its duration or playback mode while playing applies right away."
  [timeline time direction dt]
  (let [duration  (max 1 (:duration timeline))
        mode      (playback-mode timeline)
        direction (if (= mode :ping-pong) direction 1)
        t         (+ time (* direction dt))]
    (case mode
      :loop
      {:time (mod t duration) :direction 1}

      :ping-pong
      (cond
        (> t duration) {:time (max 0 (- (* 2 duration) t)) :direction -1}
        (neg? t)       {:time (min duration (- t)) :direction 1}
        :else          {:time t :direction direction})

      (if (< t duration)
        {:time t :direction 1}
        {:time duration :direction 1 :ended? true}))))

(defn make-keyframe
  "A keyframe from `params`, with the design token that sets its easing
  (`:applied-tokens` `{:easing name}`) when it names one."
  [{:keys [id time property value easing interpolation index path-in path-out applied-tokens fixed-start]}]
  (let [easing-token (:easing applied-tokens)]
    (cond-> {:id (or id (uuid/next))
             :time (or time 0)
             :property property
             :value value}
      (some? easing) (assoc :easing easing)
      (some? interpolation) (assoc :interpolation interpolation)
      (and (some? path-in) (not= :content property)) (assoc :path-in path-in)
      (and (some? path-out) (not= :content property)) (assoc :path-out path-out)
      (some? index) (assoc :index index)
      (and (true? fixed-start) (= :content property)) (assoc :fixed-start true)
      (string? easing-token) (assoc :applied-tokens {:easing easing-token}))))

(defn- keyframe-slot
  [keyframe]
  [(:property keyframe) (:index keyframe)])

(defn same-slot?
  "Whether `keyframe` is the same property (and index) as `property` /
  `index`."
  [keyframe property index]
  (and (= (:property keyframe) property)
       (= (:index keyframe) index)))

(defn sort-keyframes
  "Return keyframes sorted by `:time`, then `:property`, then `:index`."
  [keyframes]
  (vec (sort-by (juxt :time #(name (:property %)) :index) keyframes)))

(defn get-track
  [timeline shape-id]
  (dm/get-in timeline [:tracks shape-id]))

;; The keyframes of a property (and index) can repeat over the timeline
;; (`:loops`), be left out of playback and exports (`:hidden`) or be kept
;; from edits (`:locked`). Each flag is a set of slot keys in the track.

(def ^:private slot-flags
  [:loops :hidden :locked])

(defn slot-flag?
  "Whether `flag` (`:loops`, `:hidden` or `:locked`) is set on the
  keyframes of `property` (and optional `index`) of `shape-id`."
  ([timeline shape-id flag property]
   (slot-flag? timeline shape-id flag property nil))
  ([timeline shape-id flag property index]
   (contains? (dm/get-in timeline [:tracks shape-id flag]) (slot-key property index))))

(defn- locked-keyframe?
  [timeline shape-id keyframe]
  (slot-flag? timeline shape-id :locked (:property keyframe) (:index keyframe)))

(defn- update-slot-flag
  "Apply `f` (`conj` or `disj`) with the slot `key` to the `flag` set of
  `track`, dropping the set once empty."
  [track flag f key]
  (let [keys (f (get track flag #{}) key)]
    (if (empty? keys)
      (dissoc track flag)
      (assoc track flag keys))))

(defn- prune-slot-flags
  "`track` without the flags of the properties it has no keyframes of."
  [track]
  (let [keys (into #{} (map #(slot-key (:property %) (:index %))) (:keyframes track))]
    (reduce (fn [track flag]
              (let [kept (into #{} (filter keys) (get track flag))]
                (if (empty? kept)
                  (dissoc track flag)
                  (assoc track flag kept))))
            track
            slot-flags)))

(defn toggle-slot-flag
  "Set or clear `flag` (see `slot-flag?`) on the keyframes of `property`
  (and optional `index`) of `shape-id`."
  ([timeline shape-id flag property]
   (toggle-slot-flag timeline shape-id flag property nil))
  ([timeline shape-id flag property index]
   (let [f (if (slot-flag? timeline shape-id flag property index) disj conj)]
     (d/update-in-when timeline [:tracks shape-id]
                       update-slot-flag flag f (slot-key property index)))))

(def default-transform-origin
  {:x 0.5 :y 0.5})

(def origin-cells
  "Nine snap points for the origin picker, row-major from top-left."
  [[0 0] [0.5 0] [1 0]
   [0 0.5] [0.5 0.5] [1 0.5]
   [0 1] [0.5 1] [1 1]])

(defn track-origin
  "Normalized `{ :x :y }` pivot of `track`, the animation of `shape`: its
  own, else the point `shape` tilts about at rest (its `:tilt-origin`,
  see `app.common.geom.tilt/tilt-origin`), else the middle. Without a
  shape, the middle when the track has none."
  ([track]
   (track-origin track nil))
  ([track shape]
   (let [origin (or (:origin track) (:tilt-origin shape))]
     {:x (double (or (:x origin) 0.5))
      :y (double (or (:y origin) 0.5))})))

(defn box-point
  "The point at the normalized `origin` of the box of `shape` (its
  `:selrect`) before it turns: where its width and height grow from in
  its own space."
  [shape origin]
  (let [sr (:selrect shape)
        ox (or (:x origin) 0.5)
        oy (or (:y origin) 0.5)]
    (gpt/point (+ (or (:x sr) 0) (* (or (:width sr) 0) ox))
               (+ (or (:y sr) 0) (* (or (:height sr) 0) oy)))))

(defn origin-point
  "The point at the normalized `origin` of `shape` as it lies: its box
  turned as the shape is around its middle (its `:rotation`, as the
  exports turn it), where it turns and scales around."
  [shape origin]
  (let [point    (box-point shape origin)
        rotation (or (:rotation shape) 0)]
    (if (mth/almost-zero? (mod rotation 360))
      point
      (gpt/rotate point (box-point shape default-transform-origin) rotation))))

(defn pivot-point
  "Where `shape` turns and scales about as `timeline` plays it: the point
  at its pivot (see `track-origin`) as it lies (see `origin-point`)."
  [timeline shape]
  (origin-point shape (track-origin (get-track timeline (:id shape)) shape)))

(def ^:private least-size
  "The least width or height a handle drag leaves, the least the size
  fields take."
  0.01)

(defn- handle-edges
  "The sides of the box `selrect` the resize `handler` moves: `[x y]`, the
  coordinate of each, nil for a side it leaves."
  [selrect handler]
  (let [{:keys [x y width height]} selrect
        left   x
        right  (+ x width)
        top    y
        bottom (+ y height)]
    (case handler
      :right        [right nil]
      :left         [left nil]
      :top          [nil top]
      :bottom       [nil bottom]
      :top-right    [right top]
      :top-left     [left top]
      :bottom-right [right bottom]
      :bottom-left  [left bottom]
      [nil nil])))

(defn handle-scale
  "The scale (a point, `:x` and `:y`) a drag of the resize `handler`
  (`:right`, `:top-left`…) of `shape` to `point` (page) gives about its
  pivot at the normalized `origin` (see `box-point`), as motion mode
  resizes on the canvas: each side the handler moves scales so that the
  handle follows the point along the side of the shape (turned or not),
  the pivot staying where it is. A side it leaves keeps 1, and so does a
  side whose pivot lies on the edge dragged. With `lock?` both sides take
  one scale: that of the side of a side handle, the larger of a corner.
  The shape never flips: the size stays at least `least-size`. With
  `pivot` (a point of the page) it scales about that point instead: a
  group boxed around its animated layers scales about where its own
  animation puts its pivot."
  [shape origin handler point lock? & {:keys [pivot]}]
  (let [selrect  (:selrect shape)
        center   (gpt/point (+ (:x selrect) (/ (:width selrect) 2))
                            (+ (:y selrect) (/ (:height selrect) 2)))
        local    (fn [point]
                   (if (some? (:transform-inverse shape))
                     (gmt/transform-point-center point center (:transform-inverse shape))
                     point))
        pivot    (if (some? pivot) (local pivot) (box-point shape origin))
        local    (local point)
        [ex ey]  (handle-edges selrect handler)
        axis     (fn [edge pivot pointer size]
                   (let [reach (when (some? edge) (- edge pivot))]
                     (if (or (nil? reach) (< (mth/abs reach) 0.01))
                       1
                       (let [scale (/ (- pointer pivot) reach)]
                         (if (pos? size)
                           (mth/max scale (/ least-size size))
                           scale)))))
        sx       (axis ex (:x pivot) (:x local) (:width selrect))
        sy       (axis ey (:y pivot) (:y local) (:height selrect))]
    (if lock?
      (let [s (cond
                (nil? ey) sx
                (nil? ex) sy
                :else     (mth/max sx sy))]
        (gpt/point s s))
      (gpt/point sx sy))))

(defn- ensure-track
  [timeline shape-id]
  (if (get-track timeline shape-id)
    timeline
    (assoc-in timeline [:tracks shape-id] {:shape-id shape-id :keyframes []})))

(defn empty-track?
  "A track with nothing left: no keyframes, animations, origin, follow,
  goal to reach, links, wiggles nor guide flag."
  [track]
  (and (empty? (:keyframes track))
       (empty? (:animations track))
       (nil? (:origin track))
       (nil? (:follow track))
       (nil? (:ik track))
       (empty? (:links track))
       (empty? (:wiggles track))
       (nil? (:path-follow track))
       (not (:guide track))))

(defn set-track-origin
  "Set the scale/rotation pivot of `shape-id`. Values are 0–1 and
  clamped. The pivot it has without one (see `track-origin`; of `shape`,
  the layer, when given, else the middle) is stored as absence."
  ([timeline shape-id ox oy]
   (set-track-origin timeline shape-id ox oy nil))
  ([timeline shape-id ox oy shape]
   (let [ox       (mth/clamp (double ox) 0.0 1.0)
         oy       (mth/clamp (double oy) 0.0 1.0)
         default  (track-origin nil shape)
         timeline (ensure-track timeline shape-id)]
     (if (and (mth/close? ox (:x default)) (mth/close? oy (:y default)))
       (d/update-in-when timeline [:tracks shape-id] dissoc :origin)
       (assoc-in timeline [:tracks shape-id :origin] {:x ox :y oy})))))

(def ^:private follow-defaults
  {:from :start :position true :rotation true :scale true :tilt true :opacity false :delay 0})

(defn follow-of
  "How `shape-id` follows another layer of the board of `timeline` (see
  `schema:follow`), with the defaults; nil when it follows none."
  [timeline shape-id]
  (when-let [follow (dm/get-in timeline [:tracks shape-id :follow])]
    (merge follow-defaults follow)))

(declare store-track)

(defn unridden
  "`track` riding no path (see `schema:path-follow`), and without the
  keyframes of its progress along one, which play nothing then, nor
  their flags."
  [track]
  (let [progress? #(= :path-progress (:property %))]
    (if (or (some? (:path-follow track)) (some progress? (:keyframes track)))
      (reduce #(update-slot-flag %1 %2 disj :path-progress)
              (-> (dissoc track :path-follow)
                  (update :keyframes (partial filterv (complement progress?))))
              slot-flags)
      track)))

(defn set-follow
  "`timeline` with `shape-id` following the layer `:leader` of `follow`
  (see `schema:follow`), or following none for nil; the defaults are
  left out."
  [timeline shape-id follow]
  (if (some? (:leader follow))
    (let [follow (-> (select-keys follow [:leader :from :position :rotation :scale :tilt :opacity :delay])
                     (d/update-when :delay mth/round))
          stored (into {} (remove (fn [[k v]] (= v (get follow-defaults k ::none)))) follow)]
      ;; a layer follows a leader or rides a path, not both: the keyframes
      ;; of its progress along the path go with it
      (-> (ensure-track timeline shape-id)
          (assoc-in [:tracks shape-id :follow] stored)
          (update-in [:tracks shape-id] unridden)))
    (if-let [track (get-track timeline shape-id)]
      (store-track timeline shape-id (dissoc track :follow))
      timeline)))

(defn- store-track
  "Put back `track` of `shape-id` after something was removed from it:
  without the flags of the properties it has no keyframes of anymore, or
  dropped when nothing is left (no keyframes, animations nor origin)."
  [timeline shape-id track]
  (let [track (prune-slot-flags track)]
    (if (empty-track? track)
      (update timeline :tracks dissoc shape-id)
      (assoc-in timeline [:tracks shape-id] track))))

(def ^:private ik-defaults
  {:bend :ccw :turn :chain})

(defn ik-of
  "How `shape-id`, the end of a chain of two follows, reaches its goal
  (see `schema:ik`), with the defaults; nil when it reaches none."
  [timeline shape-id]
  (when-let [ik (dm/get-in timeline [:tracks shape-id :ik])]
    (merge ik-defaults ik)))

(defn set-ik
  "`timeline` with `shape-id` reaching the layer `:goal` of `ik` (see
  `schema:ik`), or reaching none for nil; the defaults are left out."
  [timeline shape-id ik]
  (if (some? (:goal ik))
    (let [ik     (select-keys ik [:goal :bend :turn])
          stored (into {} (remove (fn [[k v]] (= v (get ik-defaults k ::none)))) ik)]
      (-> (ensure-track timeline shape-id)
          (assoc-in [:tracks shape-id :ik] stored)))
    (if-let [track (get-track timeline shape-id)]
      (store-track timeline shape-id (dissoc track :ik))
      timeline)))

(defn trim-mode-of
  "How the trim of the group `shape-id` of `timeline` draws the layers in
  it (see `play-group-trims`): `:together` or `:in-turn`."
  [timeline shape-id]
  (or (dm/get-in timeline [:tracks shape-id :trim-mode]) :together))

(defn set-trim-mode
  "`timeline` with the trim of the group `shape-id` drawing the layers in
  it `mode` (`:together`, the default, is stored as absence)."
  [timeline shape-id mode]
  (if (= :in-turn mode)
    (-> (ensure-track timeline shape-id)
        (assoc-in [:tracks shape-id :trim-mode] :in-turn))
    (if-let [track (get-track timeline shape-id)]
      (store-track timeline shape-id (dissoc track :trim-mode))
      timeline)))

(def ^:private link-defaults
  {:factor 1 :offset 0 :delay 0 :clamp true :easing :linear})

(defn links-of
  "The links of the properties of `shape-id` in `timeline` (see
  `schema:link`), with the defaults, in their order."
  [timeline shape-id]
  (mapv #(merge link-defaults %) (dm/get-in timeline [:tracks shape-id :links])))

(defn- ranged-link?
  "Whether `link` maps a range of its source (see `schema:link`): with
  both ends, `:input` and `:output`; half a range is none."
  [link]
  (and (some? (:input link)) (some? (:output link))))

(defn link-of
  "The link of `property` of `shape-id` (see `links-of`), or nil."
  [timeline shape-id property]
  (d/seek #(= property (:property %)) (links-of timeline shape-id)))

(defn set-link
  "`timeline` with `property` of `shape-id` playing the property
  `:source-property` of the layer `:source` of `link` (see
  `schema:link`), in place of a link it had; the defaults are left out."
  [timeline shape-id {:keys [property] :as link}]
  (let [link   (-> (select-keys link [:property :source :source-property :factor :offset :delay
                                      :input :output :clamp :easing])
                   (d/update-when :delay mth/round))
        ;; a range takes both ends of both, or none
        link   (cond-> link
                 (not (ranged-link? link))
                 (dissoc :input :output))
        stored (into {} (remove (fn [[k v]] (or (nil? v) (= v (get link-defaults k ::none))))) link)
        links  (dm/get-in timeline [:tracks shape-id :links] [])
        at     (d/index-of-pred links #(= property (:property %)))]
    (-> (ensure-track timeline shape-id)
        (assoc-in [:tracks shape-id :links] (if (some? at) (assoc links at stored) (conj links stored))))))

(defn- links-without
  "`track` without its links (see `schema:link`) of the properties
  `drop?` is true of, and without `:links` when none is left."
  [track drop?]
  (if (seq (:links track))
    (let [links (filterv #(not (drop? (:property %))) (:links track))]
      (if (seq links) (assoc track :links links) (dissoc track :links)))
    track))

(defn remove-link
  "`timeline` without the link of `property` of `shape-id` (see
  `set-link`)."
  [timeline shape-id property]
  (if-let [track (get-track timeline shape-id)]
    (store-track timeline shape-id (links-without track #{property}))
    timeline))

(def ^:private path-follow-defaults
  {:orient false :turn 0 :progress 0})

(defn path-follow-of
  "The outline `shape-id` rides in `timeline` (see `schema:path-follow`),
  with the defaults; nil when it rides none."
  [timeline shape-id]
  (when-let [path-follow (dm/get-in timeline [:tracks shape-id :path-follow])]
    (merge path-follow-defaults path-follow)))

(defn path-progress-rest
  "How far along its path `shape-id` of `timeline` is without keyframes
  of its progress (see `schema:path-follow`)."
  [timeline shape-id]
  (dm/get-in timeline [:tracks shape-id :path-follow :progress] 0))

(defn- unplaced-links
  "`track` without its links on x and y (see `schema:link`), which set a
  place, as a layer riding a path takes its own from the path."
  [track]
  (links-without track #{:x :y}))

(defn set-path-follow
  "`timeline` with `shape-id` riding the outline of the shape `:path` of
  `path-follow` (see `schema:path-follow`), following no leader then, nor
  with links on x and y (see `unplaced-links`); or riding none for nil,
  without the keyframes of its progress. The defaults are left out."
  [timeline shape-id path-follow]
  (if (some? (:path path-follow))
    (let [path-follow (select-keys path-follow [:path :orient :turn :progress])
          stored      (into {} (remove (fn [[k v]] (or (nil? v) (= v (get path-follow-defaults k ::none)))))
                            path-follow)]
      (-> (ensure-track timeline shape-id)
          (assoc-in [:tracks shape-id :path-follow] stored)
          (update-in [:tracks shape-id] #(-> % (dissoc :follow) (unplaced-links)))))
    (if-let [track (get-track timeline shape-id)]
      (store-track timeline shape-id (unridden track))
      timeline)))

(def ^:private wiggle-defaults
  {:octaves 1 :start 0 :fade 0})

(defn wiggles-of
  "The wiggles of the properties of `shape-id` in `timeline` (see
  `schema:wiggle`), with the defaults, in their order."
  [timeline shape-id]
  (mapv #(merge wiggle-defaults %) (dm/get-in timeline [:tracks shape-id :wiggles])))

(defn wiggle-of
  "The wiggle of `property` of `shape-id` (see `wiggles-of`), or nil."
  [timeline shape-id property]
  (d/seek #(= property (:property %)) (wiggles-of timeline shape-id)))

(defn wiggle-slots
  "The rows the wiggle of `property` shakes: x and y for `:position`, both
  scales for `:scale`, the property itself else."
  [property]
  (case property
    :position [:x :y]
    :scale    [:scale-x :scale-y]
    [property]))

(defn wiggled-slots
  "The (unindexed) rows the wiggles of `track` shake (see
  `wiggle-slots`), as a set of properties."
  [track]
  (into #{} (mapcat (comp wiggle-slots :property)) (:wiggles track)))

(defn limited-wiggle?
  "Whether `wiggle` shakes a span of the timeline, not all of it (see
  `schema:wiggle`): it starts after 0 or ends."
  [{:keys [start end]}]
  (boolean (or (pos? (or start 0)) (some? end))))

(defn wiggle-unit-kind
  "What the amount of a wiggle of `property` measures: `:angle`
  (degrees), `:share` (a scale or the opacity, a fraction) or `:length`
  (pixels and the like)."
  [property]
  (case property
    (:rotation :rotate-x :rotate-y) :angle
    (:scale :scale-x :scale-y :opacity) :share
    :length))

(defn free-wiggle-properties
  "The `wiggle-properties` a new wiggle of `shape-id` in `timeline` can
  shake, in their order: none of their rows shakes yet (see
  `wiggled-slots`), so x is not free beside a wiggle of the position.
  Without the wiggle of `except` when given (the one that changes its
  property)."
  [timeline shape-id & {:keys [except]}]
  (let [track (cond-> (get-track timeline shape-id)
                (some? except)
                (update :wiggles (partial filterv #(not= except (:property %)))))
        taken (wiggled-slots track)]
    (filterv #(not-any? taken (wiggle-slots %)) wiggle-properties)))

(defn duplicate-wiggle-target
  "The property a duplicate of the wiggle of `property` of `shape-id`
  shakes (see `free-wiggle-properties`): the first free one in the same
  unit (see `wiggle-unit-kind`), else the first free one, else nil."
  [timeline shape-id property]
  (let [free (free-wiggle-properties timeline shape-id)
        kind (wiggle-unit-kind property)]
    (or (d/seek #(= kind (wiggle-unit-kind %)) free)
        (first free))))

(declare random-seed)

(defn new-wiggle-seed
  "A seed for a new wiggle (see `schema:wiggle`), or to shake one another
  way."
  []
  (random-seed))

(defn reseed-wiggles
  "`track` with each of its wiggles (see `schema:wiggle`) shaking another
  way, a new seed each: for a copy of its layer, which shakes its own
  way."
  [track]
  (d/update-when track :wiggles (partial mapv #(assoc % :seed (random-seed)))))

(defn stored-wiggle
  "`wiggle` as a timeline stores it (see `schema:wiggle`): its own keys,
  the octaves and times whole, the defaults and absent values left out;
  its seed as given (see `set-wiggle`)."
  [wiggle]
  (->> (-> (select-keys wiggle [:property :frequency :amplitude :seed :octaves :start :end :fade])
           (d/update-when :octaves mth/round)
           (d/update-when :start mth/round)
           (d/update-when :end mth/round)
           (d/update-when :fade mth/round))
       (remove (fn [[k v]] (or (nil? v) (= v (get wiggle-defaults k ::none)))))
       (into {})))

(defn set-wiggle
  "`timeline` with `property` of `shape-id` shaking as `wiggle` says (see
  `schema:wiggle`), in place of the wiggle it had, or of the one of
  `replaced` (another property it shakes now instead), and of every
  other wiggle that shakes one of its rows (see `wiggle-slots`: the
  position shakes x and y), so that no row shakes twice: in the place of
  the first of them, else last. A wiggle set or pasted wins over those
  it meets; an old pair heals on the next edit of one of them. Stored as
  `stored-wiggle` gives it, with a new seed without one."
  [timeline shape-id {:keys [property] :as wiggle} & {:keys [replaced]}]
  (let [stored  (stored-wiggle (cond-> wiggle
                                 (nil? (:seed wiggle)) (assoc :seed (random-seed))))
        rows    (set (wiggle-slots property))
        own?    #(= (or replaced property) (:property %))
        clash?  #(boolean (some rows (wiggle-slots (:property %))))
        wiggles (dm/get-in timeline [:tracks shape-id :wiggles] [])
        at      (or (d/index-of-pred wiggles own?) (d/index-of-pred wiggles clash?))
        wiggles (into []
                      (keep-indexed (fn [i w]
                                      (cond
                                        (= i at)                   stored
                                        (or (own? w) (clash? w))   nil
                                        :else                      w)))
                      wiggles)]
    (-> (ensure-track timeline shape-id)
        (assoc-in [:tracks shape-id :wiggles] (if (some? at) wiggles (conj wiggles stored))))))

(defn remove-wiggle
  "`timeline` without the wiggle of `property` of `shape-id` (see
  `set-wiggle`)."
  [timeline shape-id property]
  (if-let [track (get-track timeline shape-id)]
    (let [wiggles (filterv #(not= property (:property %)) (:wiggles track))]
      (store-track timeline shape-id (if (seq wiggles) (assoc track :wiggles wiggles) (dissoc track :wiggles))))
    timeline))

(defn drop-guides
  "`timeline` without the tracks of its helper layers (see `guide?`), for
  the exports that leave them out, once what reaches them plays by
  keyframes (see `ctaf/bake-follows`)."
  [timeline]
  (update timeline :tracks #(into {} (remove (fn [[_ track]] (:guide track))) %)))

(defn guide?
  "Whether `shape-id` is a helper layer of `timeline` the exports leave
  out, as a goal ring (see `schema:ik`)."
  [timeline shape-id]
  (true? (dm/get-in timeline [:tracks shape-id :guide])))

(defn set-guide
  "`timeline` with `shape-id` a helper layer the exports leave out, or
  not (see `guide?`)."
  [timeline shape-id guide?]
  (if guide?
    (-> (ensure-track timeline shape-id)
        (assoc-in [:tracks shape-id :guide] true))
    (if-let [track (get-track timeline shape-id)]
      (store-track timeline shape-id (dissoc track :guide))
      timeline)))

(defn add-keyframe
  "Add a keyframe to the track of `shape-id`, creating the track if
  needed. If a keyframe for the same property/time already exists it is
  replaced (so re-recording a value at the same instant updates it). A
  locked property takes none."
  [timeline shape-id keyframe]
  (if (locked-keyframe? timeline shape-id keyframe)
    timeline
    (let [keyframe (make-keyframe keyframe)
          track    (or (get-track timeline shape-id) {:shape-id shape-id :keyframes []})
          kept     (->> (:keyframes track)
                        (remove #(and (= (:time %) (:time keyframe))
                                      (same-slot? % (:property keyframe) (:index keyframe)))))
          track    (assoc track :keyframes (sort-keyframes (conj (vec kept) keyframe)))]
      (assoc-in timeline [:tracks shape-id] track))))

(defn add-keyframes
  "Add `keyframes` to the track of `shape-id` as `add-keyframe` adds each
  in turn (a later one at the time and slot of another replaces it), but
  sorted once: for the many keyframes of an import."
  [timeline shape-id keyframes]
  (let [added (into []
                    (comp (remove #(locked-keyframe? timeline shape-id %))
                          (map make-keyframe))
                    keyframes)]
    (if (empty? added)
      timeline
      (let [track (or (get-track timeline shape-id) {:shape-id shape-id :keyframes []})
            ;; the last keyframe of each time and slot
            kept  (reduce (fn [acc keyframe]
                            (assoc acc [(:time keyframe) (keyframe-slot keyframe)] keyframe))
                          {}
                          (concat (:keyframes track) added))]
        (assoc-in timeline [:tracks shape-id]
                  (assoc track :keyframes (sort-keyframes (vals kept))))))))

(defn update-keyframe
  "Apply `f` to a keyframe, unless its property is locked."
  [timeline shape-id keyframe-id f]
  (d/update-in-when timeline [:tracks shape-id :keyframes]
                    (fn [keyframes]
                      (sort-keyframes
                       (mapv #(if (and (= (:id %) keyframe-id)
                                       (not (locked-keyframe? timeline shape-id %)))
                                (f %)
                                %)
                             keyframes)))))

(defn remove-keyframe
  "Remove a keyframe, unless its property is locked. If it leaves the
  track empty (no animations nor origin either), drop the track too."
  [timeline shape-id keyframe-id]
  (let [track    (get-track timeline shape-id)
        keyframe (d/seek #(= (:id %) keyframe-id) (:keyframes track))]
    (if (or (nil? keyframe) (locked-keyframe? timeline shape-id keyframe))
      timeline
      (store-track timeline shape-id
                   (update track :keyframes (partial filterv #(not= (:id %) keyframe-id)))))))

(defn- find-keyframe
  [timeline {:keys [shape-id keyframe-id]}]
  (d/seek #(= keyframe-id (:id %))
          (dm/get-in timeline [:tracks shape-id :keyframes])))

(defn- drop-landed-on
  "`keyframes` without the ones a keyframe of `moved-ids` landed on: the
  same property (and index) at the same time."
  [keyframes moved-ids]
  (let [slot-time (juxt :property :index :time)
        landed    (into #{}
                        (comp (filter #(contains? moved-ids (:id %)))
                              (map slot-time))
                        keyframes)]
    (filterv #(or (contains? moved-ids (:id %))
                  (not (contains? landed (slot-time %))))
             keyframes)))

(defn shift-keyframes
  "`timeline` with the keyframes of `keyframes` (`{:shape-id
  :keyframe-id}` each) moved `dt` ms along, all of them as far. Locked
  ones stay where they are. One that lands on another keyframe of its
  property takes its place, as a keyframe added there does (see
  `add-keyframe`). The duration stays: they can go before the start or
  past the end, where they do not play, as in Figma."
  [timeline keyframes dt]
  (let [moving (filterv (fn [{:keys [shape-id] :as ref}]
                          (when-let [keyframe (find-keyframe timeline ref)]
                            (not (locked-keyframe? timeline shape-id keyframe))))
                        keyframes)
        dt     (if (seq moving) dt 0)]
    (if (zero? dt)
      timeline
      (let [moved-ids (into #{} (map :keyframe-id) moving)
            shifted   (reduce (fn [timeline {:keys [shape-id keyframe-id]}]
                                (update-keyframe timeline shape-id keyframe-id #(update % :time + dt)))
                              timeline
                              moving)]
        (reduce (fn [timeline shape-id]
                  (update-in timeline [:tracks shape-id :keyframes] drop-landed-on moved-ids))
                shifted
                (into #{} (map :shape-id) moving))))))

(defn shift-position-rows
  "`timeline` with every X keyframe of `shape-id` moved `dx` and every Y
  keyframe `dy`, so that its path goes along with a change of the layer
  itself. Locked and hidden rows stay as they are, as an edit leaves
  them."
  [timeline shape-id dx dy]
  (let [track (dm/get-in timeline [:tracks shape-id])
        muted (into (get track :hidden #{}) (get track :locked))
        delta {:x dx :y dy}
        shift (fn [{:keys [property] :as keyframe}]
                (let [d (get delta property)]
                  (if (and (some? d) (not (zero? d))
                           (nil? (:index keyframe))
                           (not (contains? muted property))
                           (number? (:value keyframe)))
                    (update keyframe :value + d)
                    keyframe)))]
    (if (and (zero? dx) (zero? dy))
      timeline
      (d/update-in-when timeline [:tracks shape-id :keyframes] #(mapv shift %)))))

(defn property-keyframes
  "The (time-sorted) keyframes of `property` in the track of `shape-id`.
  When `index` is given, only that slot (fill, stroke or shadow)."
  ([timeline shape-id property]
   (property-keyframes timeline shape-id property nil))
  ([timeline shape-id property index]
   (filterv #(same-slot? % property index)
            (dm/get-in timeline [:tracks shape-id :keyframes]))))

(defn animated-property?
  "Whether `property` (and `index`) of `shape-id` changes over `timeline`:
  it has keyframes, or a wiggle shakes it (see `wiggled-slots`)."
  [timeline shape-id property index]
  (boolean
   (or (seq (property-keyframes timeline shape-id property index))
       (and (nil? index)
            (contains? (wiggled-slots (get-track timeline shape-id)) property)))))

(defn split-timing
  "The timing (`:easing`, `:interpolation`) for a keyframe of `property`
  (and optional `index`) of `shape-id` added at `time`: the one of the
  segment it splits, so a linear or hold segment stays the same with the
  value shown there. Before the first keyframe it eases."
  [timeline shape-id property index time]
  (let [previous (->> (property-keyframes timeline shape-id property index)
                      (filter #(< (:time %) time))
                      (last))]
    (if (some? previous)
      (select-keys previous [:easing :interpolation])
      {:easing :ease})))

(defn set-outline-at
  "`timeline` with the outline keyframe of the path `shape` at `time`
  holding `value` (see `ctao/outline-value`): the one there changed, or a
  new one with the timing of the segment it splits; a new row made for
  the box of the path. Unchanged when the row does not take it (see
  `ctao/row-takes?`)."
  [timeline shape time value]
  (let [shape-id  (:id shape)
        keyframes (dm/get-in timeline [:tracks shape-id :keyframes])
        here?     #(and (= :content (:property %)) (= time (:time %)))
        existing  (d/seek here? keyframes)]
    (if-not (ctao/row-takes? keyframes here? value)
      timeline
      (-> (if (some? existing)
            (update-in timeline [:tracks shape-id :keyframes]
                       (partial mapv #(cond-> % (= (:id existing) (:id %)) (assoc :value value))))
            (add-keyframe timeline shape-id
                          (merge {:time time :property :content :value value}
                                 (split-timing timeline shape-id :content nil time))))
          (ctao/ensure-outline-box shape)))))

(defn set-outline-fixed
  "`timeline` with the outline keyframe of `shape-id` at `time` holding
  its first point and way round by hand (`fixed?`, see `:fixed-start`
  of `schema:keyframe`) or matched automatically again."
  [timeline shape-id time fixed?]
  (update-in timeline [:tracks shape-id :keyframes]
             (fn [keyframes]
               (some->> keyframes
                        (mapv #(if (and (= :content (:property %)) (= time (:time %)))
                                 (if fixed? (assoc % :fixed-start true) (dissoc % :fixed-start))
                                 %))))))

(defn looping?
  "Whether the keyframes of `property` (and optional `index`) of
  `shape-id` repeat over the timeline."
  ([timeline shape-id property]
   (looping? timeline shape-id property nil))
  ([timeline shape-id property index]
   (slot-flag? timeline shape-id :loops property index)))

(defn toggle-loop
  "Make the keyframes of `property` (and optional `index`) of `shape-id`
  repeat over the timeline, or stop them, unless they are locked."
  ([timeline shape-id property]
   (toggle-loop timeline shape-id property nil))
  ([timeline shape-id property index]
   (if (slot-flag? timeline shape-id :locked property index)
     timeline
     (toggle-slot-flag timeline shape-id :loops property index))))

(defn remove-property
  "Remove every keyframe of `property` (and optional `index`) from the
  track of `shape-id`, unless they are locked. If it leaves the track
  empty (no animations nor origin either), drop the track too."
  ([timeline shape-id property]
   (remove-property timeline shape-id property nil))
  ([timeline shape-id property index]
   (let [track (get-track timeline shape-id)]
     (if (or (nil? track) (slot-flag? timeline shape-id :locked property index))
       timeline
       (store-track timeline shape-id
                    (update track :keyframes
                            (partial filterv #(not (same-slot? % property index)))))))))

(defn remove-track
  "Remove the keyframes and animations of `shape-id` but the locked ones,
  and the whole track when none is locked."
  [timeline shape-id]
  (let [track      (get-track timeline shape-id)
        locked     (get track :locked #{})
        keyframes  (filterv #(contains? locked (slot-key (:property %) (:index %)))
                            (:keyframes track))
        animations (filterv :locked (:animations track))]
    (if (and (empty? keyframes) (empty? animations))
      (update timeline :tracks dissoc shape-id)
      (store-track timeline shape-id
                   (cond-> (assoc track :keyframes keyframes)
                     (empty? animations) (dissoc :animations)
                     (seq animations)    (assoc :animations animations))))))

(defn animation-end
  [{:keys [start duration]}]
  (+ start duration))

(defn- track-times
  "Keyframe times and animation starts and ends of `track`."
  [track]
  (concat (map :time (:keyframes track))
          (mapcat (juxt :start animation-end) (:animations track))))

(defn keyframes-range
  "`[first last]` time of the keyframes and animations of the tracks of
  `shape-ids`, or nil when they have none."
  [timeline shape-ids]
  (let [times (into [] (mapcat #(track-times (get-track timeline %))) shape-ids)]
    (when (seq times)
      [(reduce min times) (reduce max times)])))

(defn set-by-hand
  "`animation` (a preset, a style entry or a style use) with `attrs` set
  by hand: the design tokens that bound the settings whose values change
  let go of them (see `schema:animation-tokens`), the others stay bound."
  [animation attrs]
  (let [changed (into [] (keep (fn [[key value]] (when (not= value (get animation key)) key))) attrs)
        tokens  (not-empty (apply dissoc (:applied-tokens animation) changed))]
    (cond-> (dissoc (merge animation attrs) :applied-tokens)
      (some? tokens) (assoc :applied-tokens tokens))))

(defn retime-keyframes
  "Map the keyframe and animation times of the tracks of `shape-ids`
  linearly from the span `from` to the span `to` (both `[start end]`):
  moves them when both spans have the same length, stretches them
  otherwise, before the start too (see `shift-keyframes`). The design
  tokens that bound the times of an animation that change let go of them
  (see `set-by-hand`)."
  [timeline shape-ids [from-start from-end] [to-start to-end]]
  (let [span  (- from-end from-start)
        scale (if (pos? span) (/ (- to-end to-start) span) 1)
        remap #(mth/round (+ to-start (* (- % from-start) scale)))

        retime-animation
        (fn [animation]
          (let [start (remap (:start animation))]
            (set-by-hand animation {:start start
                                    :duration (max 1 (- (remap (animation-end animation)) start))})))]
    ;; Locked keyframes and animations stay where they are.
    (reduce (fn [timeline shape-id]
              (let [locked (dm/get-in timeline [:tracks shape-id :locked] #{})]
                (-> timeline
                    (d/update-in-when [:tracks shape-id :keyframes]
                                      (fn [keyframes]
                                        (sort-keyframes
                                         (mapv #(cond-> %
                                                  (not (contains? locked (slot-key (:property %) (:index %))))
                                                  (update :time remap))
                                               keyframes))))
                    (d/update-in-when [:tracks shape-id :animations]
                                      (partial mapv #(cond-> % (not (:locked %)) retime-animation))))))
            timeline
            shape-ids)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; PRESET ANIMATIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def default-animation-duration 400)

(def overshoot-easing
  "Overshoots, then settles: things pop into place."
  {:type :bezier :curve [0.34 1.56 0.64 1.0]})

(def animation-defaults
  "The settings of a new animation of each type."
  {:fade   {:amount 0}
   :move   {:offset-x 0 :offset-y 40}
   :scale  {:amount 0.5}
   :rotate {:amount -90}
   :blur   {:amount 8}
   :flip-x {:amount 90}
   :flip-y {:amount 90}})

(def builtin-styles
  "The built-in composite presets and the animations each one adds, which
  the UI calls presets (\"slide-up\", \"pop\"...): templates that add plain
  animations, not the animation styles of a library (see
  `app.common.types.animation-style`). The text presets play the
  characters, words or lines of a text one after the other (`:split`)."
  {:slide-up      [{:type :fade} {:type :move :offset-x 0 :offset-y 40}]
   :slide-down    [{:type :fade} {:type :move :offset-x 0 :offset-y -40}]
   :slide-left    [{:type :fade} {:type :move :offset-x 40 :offset-y 0}]
   :slide-right   [{:type :fade} {:type :move :offset-x -40 :offset-y 0}]
   :pop           [{:type :fade} {:type :scale :amount 0.5 :easing overshoot-easing}]
   :zoom          [{:type :fade} {:type :scale :amount 1.5}]
   :spin          [{:type :fade} {:type :scale :amount 0.5} {:type :rotate :amount -180}]
   :typewriter    [{:type :fade :duration 1000 :easing :linear :split :char :spread 1}]
   :rise-words    [{:type :fade :duration 800 :split :word}
                   {:type :move :duration 800 :offset-x 0 :offset-y 24 :split :word}]
   :cascade-lines [{:type :fade :duration 900 :split :line}
                   {:type :move :duration 900 :offset-x 0 :offset-y 40 :split :line}]
   :pop-letters   [{:type :fade :duration 800 :split :char :spread 0.7}
                   {:type :scale :duration 800 :amount 0.3 :easing overshoot-easing
                    :split :char :spread 0.7}]
   :flip-letters  [{:type :fade :duration 900 :split :char :spread 0.6}
                   {:type :flip-x :duration 900 :split :char :spread 0.6}]})

(def text-styles
  "The built-in presets that play the units of a text (see
  `builtin-styles`), which go on texts only."
  (into #{} (keep (fn [[preset animations]] (when (some :split animations) preset))) builtin-styles))

(defn animation-properties
  "The properties an animation of `type` takes over."
  [type]
  (case type
    :fade   [:opacity]
    :move   [:x :y]
    :scale  [:scale-x :scale-y]
    :rotate [:rotation]
    :blur   [:blur]
    :flip-x [:rotate-x]
    :flip-y [:rotate-y]
    []))

(defn style-use?
  "Whether `animation` is a use of an animation style (see
  `schema:style-instance`), not a preset."
  [animation]
  (= :style (:type animation)))

(defn keys-entry?
  "Whether the style entry `entry` is a keyframe entry (see
  `schema:keys-entry`), not a preset."
  [entry]
  (= :keys (:type entry)))

(defn style-length
  "How long the `entries` of an animation style play: to the end of the
  last one."
  [entries]
  (reduce max 0 (map animation-end entries)))

(declare make-style-entry)

(defn- random-seed
  []
  (inc (rand-int 2147483646)))

(defn- split-settings
  "The split keys of the preset `params` (see `schema:preset-animation`),
  valid: none without a known `:split`, the spread kept within 0..1, and
  by default half spread and in reading order. A random order without a
  seed gets one, kept from then on, so that its copies, a style made of
  it and the uses of that style play its units in the same order."
  [{:keys [split spread order seed]}]
  (when (contains? tu/split-kinds split)
    (let [order (if (contains? tu/orders order) order :forward)
          seed  (when (int? seed) seed)]
      (cond-> {:split split
               :spread (mth/clamp (if (number? spread) spread tu/default-spread) 0 1)
               :order order}
        (some? seed)                         (assoc :seed seed)
        (and (nil? seed) (= :random order))  (assoc :seed (random-seed))))))

(defn animation-token-types
  "The types of the design tokens that can set the setting `key` of a
  preset animation or a style entry of the preset type `type`, in the
  order a picker offers them; empty for a setting no token sets."
  [type key]
  (case key
    (:start :duration) [:duration]
    :easing [:cubic-bezier :spring]
    :amount (case type
              :fade [:opacity]
              :scale [:number]
              (:rotate :flip-x :flip-y) [:rotation :number]
              :blur [:dimensions :number]
              [])
    (:offset-x :offset-y) (if (= :move type) [:dimensions :number] [])
    []))

(defn- entry-tokens
  "The token names of `tokens` that set a setting of an entry of the
  preset type `type`, or nil."
  [type tokens]
  (when (map? tokens)
    (not-empty
     (into {}
           (filter (fn [[key token-name]]
                     (and (string? token-name)
                          (seq (animation-token-types type key)))))
           tokens))))

(defn make-animation
  "A valid animation from `params`: a preset, missing settings taking the
  defaults of its type, with the design tokens of `:applied-tokens` that
  set a setting of its type, or a use of an animation style (`:type :style`),
  which keeps its ref, name and entries (see `make-style-entry`) and lasts
  as long as its style unless it says otherwise."
  [{:keys [id type direction start duration hidden locked] :as params}]
  (cond-> (if (= :style type)
            (let [entries (mapv make-style-entry (:entries params))]
              {:id (or id (uuid/next))
               :type :style
               :style-ref-id (:style-ref-id params)
               :style-ref-file (:style-ref-file params)
               :name (or (:name params) "")
               :start (int (or start 0))
               :duration (max 1 (int (or duration (style-length entries))))
               :entries entries})
            (let [tokens (entry-tokens type (:applied-tokens params))]
              (cond-> (merge (get animation-defaults type)
                             (d/without-nils (select-keys params [:easing :amount :offset-x :offset-y]))
                             (split-settings params)
                             {:id (or id (uuid/next))
                              :type type
                              :direction (or direction :in)
                              :start (int (or start 0))
                              :duration (max 1 (int (or duration default-animation-duration)))})
                (some? tokens) (assoc :applied-tokens tokens))))
    (true? hidden) (assoc :hidden true)
    (true? locked) (assoc :locked true)))

(declare keyframe-value-fits?)

(defn- make-keys-entry
  "A valid keyframe entry from `params` (see `schema:keys-entry`): its
  keyframes by time, one at each whole ms (the last one given), those
  within 0..`:duration` (as long as they last by default) whose value is
  of the kind of its property, each with the easing and the design token
  it has (see `make-keyframe`); an index for the properties of fills,
  strokes and shadows (0 by default)."
  [{:keys [id property index start duration keyframes]}]
  (let [keyframes (->> keyframes
                       (filter #(and (mth/finite? (:time %))
                                     (keyframe-value-fits? {:property property :value (:value %)})))
                       (reduce #(assoc %1 (int (mth/round (:time %2))) %2) (sorted-map)))
        duration  (max 1 (int (or duration (reduce max 0 (keys keyframes)))))]
    (cond-> {:id (or id (uuid/next))
             :type :keys
             :property property
             :start (max 0 (int (or start 0)))
             :duration duration
             :keyframes (into []
                              (keep (fn [[time keyframe]]
                                      (when (<= 0 time duration)
                                        (-> (make-keyframe (assoc keyframe :time time :property property))
                                            (dissoc :id :property :index)))))
                              keyframes)}
      (indexed-property? property)
      (assoc :index (if (int? index) (max 0 index) 0)))))

(defn make-style-entry
  "A valid entry of an animation style from `params` in style time: a
  preset animation (see `make-animation`, which keeps its design tokens)
  without the flags of a row, or a keyframe entry (`:type :keys`, see
  `make-keys-entry`). Its `:id` is kept (a new one only when it has
  none), so the entries a use plays keep the same ids (see
  `expand-style`)."
  [params]
  (if (= :keys (:type params))
    (make-keys-entry params)
    (-> (make-animation (dissoc params :hidden :locked))
        (dissoc :hidden :locked)
        ;; style time starts at the start of the style
        (update :start max 0))))

(defn- spring-setting
  "The spring easing of the resolved spring token `value`
  (`{:stiffness :damping :mass}`), or nil when it does not fit."
  [value]
  (when (map? value)
    (let [{:keys [stiffness damping mass]} value]
      (when (and (mth/finite? stiffness) (pos? stiffness)
                 (mth/finite? damping) (>= damping 0)
                 (mth/finite? mass) (pos? mass))
        {:type :spring :stiffness stiffness :damping damping :mass mass}))))

(defn token-setting
  "The value a design token resolved to `value` gives the setting `key` of
  a preset animation or a style entry: whole ms for its start and
  duration, an easing for its easing (a bezier from the four numbers of a
  cubic bezier, its times kept within 0..1, or a spring from a spring
  token), the number itself for an amount or an offset; nil when the
  value does not fit."
  [key value]
  (case key
    (:start :duration)
    (when (mth/finite? value)
      (mth/round value))

    :easing
    (if (map? value)
      (spring-setting value)
      (when (and (sequential? value)
                 (= 4 (count value))
                 (every? mth/finite? value))
        (let [[x1 y1 x2 y2] value]
          {:type :bezier
           :curve [(mth/clamp x1 0 1) y1 (mth/clamp x2 0 1) y2]})))

    (:amount :offset-x :offset-y)
    (when (mth/finite? value)
      value)

    nil))

(defn resolve-keyframe-tokens
  "`keyframe` (of a track or of a keyframe entry) with the easing its
  design token sets taken from `values` (see `resolve-animation-tokens`):
  a held keyframe bound to a curve or a spring eases."
  [keyframe values]
  (let [easing (some->> (dm/get-in keyframe [:applied-tokens :easing])
                        (get values)
                        (token-setting :easing))]
    (if (or (nil? easing)
            (and (= easing (:easing keyframe)) (nil? (:interpolation keyframe))))
      keyframe
      (-> keyframe
          (assoc :easing easing)
          (dissoc :interpolation)))))

(defn resolve-animation-tokens
  "The preset animation or style entry `entry` with the settings its
  design tokens set (its `:applied-tokens`, those of the keyframes of a
  keyframe entry) taken from `values`, the resolved values of tokens by
  name. A token missing from `values`, or one whose value does not fit
  (see `token-setting`), leaves its setting as it is."
  [entry values]
  (if (keys-entry? entry)
    (update entry :keyframes (partial mapv #(resolve-keyframe-tokens % values)))
    (let [settings (reduce-kv (fn [settings key token-name]
                                (if-some [value (token-setting key (get values token-name))]
                                  (assoc settings key value)
                                  settings))
                              {}
                              (:applied-tokens entry))]
      (if (empty? settings)
        entry
        (make-animation (merge entry settings))))))

(defn rename-animation-tokens
  "The preset animation, style entry or keyframe `entry` with each token
  name of its `:applied-tokens` (those of the keyframes of a keyframe
  entry) given by `rename`, a function of the old name (returning it
  when it stays)."
  [entry rename]
  (cond-> entry
    (contains? entry :applied-tokens)
    (update :applied-tokens d/update-vals rename)

    (keys-entry? entry)
    (update :keyframes (partial mapv #(rename-animation-tokens % rename)))))

(defn resolve-timeline-tokens
  "`timeline` with the settings its design tokens set taken from `values`,
  the resolved values of tokens by name: those of its presets and of the
  easings of its keyframes. The uses of styles are left alone: they take
  the values of their style by sync. Nothing to change, `timeline` as it
  is."
  [timeline values]
  (update timeline :tracks
          d/update-vals
          (fn [track]
            (cond-> (update track :keyframes (partial mapv #(resolve-keyframe-tokens % values)))
              (contains? track :animations)
              (update :animations (partial mapv #(if (style-use? %) % (resolve-animation-tokens % values))))))))

(defn rename-timeline-tokens
  "`timeline` with each token name its presets and keyframes bind given by
  `rename` (see `rename-animation-tokens`); the uses of styles take the
  names of their style by sync."
  [timeline rename]
  (update timeline :tracks
          d/update-vals
          (fn [track]
            (cond-> (update track :keyframes (partial mapv #(rename-animation-tokens % rename)))
              (contains? track :animations)
              (update :animations (partial mapv #(if (style-use? %) % (rename-animation-tokens % rename))))))))

(defn expand-style
  "The preset animations and keyframe entries the style use `use` plays,
  in timeline time: its entries from its `:start`, scaled to its
  `:duration`, the keyframes of a keyframe entry too. Each keeps the `:id`
  of its entry, so expanding a use twice gives the same presets."
  [{:keys [start duration entries]}]
  (let [length (style-length entries)
        k      (if (pos? length) (/ duration length) 1)]
    (mapv (fn [entry]
            (let [duration (max 1 (mth/round (* (:duration entry) k)))]
              (cond-> (assoc entry
                             :start (+ start (mth/round (* (:start entry) k)))
                             :duration duration)
                (keys-entry? entry)
                (update :keyframes (partial mapv (fn [keyframe]
                                                   (update keyframe :time #(min duration (mth/round (* % k))))))))))
          entries)))

(defn- expand-uses
  "`animations` with each style use replaced, in place, by its presets."
  [animations]
  (into [] (mapcat #(if (style-use? %) (expand-style %) [%])) animations))

(defn track-animations
  "The preset animations `track` plays, in order: the hidden ones left out
  and each style use replaced, in place, by the presets and keyframe
  entries it stands for (see `expand-style`). Everything that plays
  animations reads them through it, so nothing after it knows that
  styles exist."
  [track]
  (expand-uses (remove :hidden (:animations track))))

(def ^:private split-keys
  [:split :spread :order :seed])

(defn- play-whole
  "`animation` playing as an animation of its whole layer, unless it
  splits by a kind of units of `keep` (a set): a preset without its split
  keys, a style use without those of its entries."
  [animation keep]
  (let [whole #(cond-> % (not (contains? keep (:split %))) (as-> a (apply dissoc a split-keys)))]
    (if (style-use? animation)
      (update animation :entries (partial mapv whole))
      (whole animation))))

(defn with-split-kind
  "`animations`, the presets of a track or the entries of a style, with
  the one `animation-id` played by `kind` of units (nil for the whole
  layer), and, a text playing one kind (see `unit-split-kind`), the
  others that split by `kind` too, each remade with `make`
  (`make-animation` or `make-style-entry`). Locked ones and style uses
  stay as they are."
  [animations animation-id kind make]
  (mapv (fn [{:keys [id split locked] :as animation}]
          (cond
            (or locked (style-use? animation))  animation
            (= id animation-id)                 (make (assoc animation :split kind))
            (and (some? kind) (some? split))    (make (assoc animation :split kind))
            :else                               animation))
        animations))

(defn flatten-splits
  "`timeline` with its split animations playing as animations of their
  whole layers, the presets and the entries of the style uses alike, but
  those that split by a kind of units of `keep` (none by default): as an
  export plays the units it cannot play one by one (lines in the code of
  a page, whose browser breaks them, see `unit-timelines`)."
  ([timeline]
   (flatten-splits timeline #{}))
  ([timeline keep]
   (flatten-splits timeline keep (constantly true)))
  ([timeline keep keep?]
   ;; `keep?` of a shape id: whether its split animations may keep theirs
   (update timeline :tracks
           (fn [tracks]
             (reduce-kv (fn [tracks id track]
                          (let [keep (if (keep? id) keep #{})]
                            (assoc tracks id (d/update-when track :animations (partial mapv #(play-whole % keep))))))
                        tracks
                        tracks)))))

(defn get-animation
  [timeline shape-id animation-id]
  (d/seek #(= (:id %) animation-id)
          (dm/get-in timeline [:tracks shape-id :animations])))

(defn add-animation
  "Add `animation` (see `make-animation`) after the others of the track of
  `shape-id`, creating the track if needed. They keep that order, so
  moving one in time does not move its row. The duration grows to fit
  it."
  [timeline shape-id animation]
  (let [animation (make-animation animation)]
    (-> (ensure-track timeline shape-id)
        (update-in [:tracks shape-id :animations] (fnil conj []) animation)
        (update :duration max (animation-end animation)))))

(defn update-animation
  "Apply `f` to the animation `animation-id` of `shape-id`, keeping it
  valid, unless it is locked. The duration stays: the animation can go
  past the end, where it does not play (see `shift-keyframes`)."
  [timeline shape-id animation-id f]
  (d/update-in-when timeline [:tracks shape-id :animations]
                    (partial mapv #(if (and (= (:id %) animation-id)
                                            (not (:locked %)))
                                     (make-animation (f %))
                                     %))))

(defn move-animation
  "`timeline` with the animation at `from` of the list of `shape-id` (see
  `add-animation`) moved to the gap `to`: 0 before the first, the count
  of the list after the last, as a drag in the list puts it. The order is
  the order of the rows; playback goes by the starts, the order deciding
  only between two that start together (see `resolve-animations`). A
  locked one stays where it is; the others may still move past it, which
  changes only which of two that start together plays on top."
  [timeline shape-id from to]
  (d/update-in-when
   timeline [:tracks shape-id :animations]
   (fn [animations]
     (let [animations (vec animations)
           n          (count animations)]
       (if (and (< -1 from n) (<= 0 to n) (not= to from) (not= to (inc from))
                (not (:locked (nth animations from))))
         (let [item (nth animations from)
               left (into (subvec animations 0 from) (subvec animations (inc from)))
               at   (if (> to from) (dec to) to)]
           (-> (subvec left 0 at) (conj item) (into (subvec left at))))
         animations)))))

(defn removable-animation?
  "Whether the animation `animation-id` of `shape-id` is there to remove:
  it exists and is not locked (see `remove-animation`)."
  [timeline shape-id animation-id]
  (let [animation (get-animation timeline shape-id animation-id)]
    (and (some? animation) (not (:locked animation)))))

(defn remove-animation
  "Remove an animation, unless it is locked (see `removable-animation?`).
  If it leaves the track empty, drop the track too."
  [timeline shape-id animation-id]
  (let [track (get-track timeline shape-id)]
    (if-not (removable-animation? timeline shape-id animation-id)
      timeline
      (let [animations (filterv #(not= (:id %) animation-id) (:animations track))]
        (store-track timeline shape-id
                     (if (empty? animations)
                       (dissoc track :animations)
                       (assoc track :animations animations)))))))

(defn snap-times
  "The times a drag on `timeline` snaps to: its start and end, its
  markers, its keyframes and the starts and ends of its preset
  animations, but for the keyframes of `keyframe-ids`, the animations of
  `animation-ids` and the markers of `marker-ids`, the ones being
  dragged, and for its end with `end?` false, when the end is what is
  dragged. The starts and ends of the audio clips too, but for the clips
  of `clip-ids`."
  [timeline & {:keys [keyframe-ids animation-ids marker-ids clip-ids end?] :or {end? true}}]
  (let [tracks (vals (:tracks timeline))]
    (into (cond-> (sorted-set 0) end? (conj (:duration timeline)))
          (concat
           (ctau/clip-times timeline :clip-ids clip-ids)
           (for [marker (:markers timeline)
                 :when (not (contains? marker-ids (:id marker)))]
             (:time marker))
           (for [track    tracks
                 keyframe (:keyframes track)
                 :when (not (contains? keyframe-ids (:id keyframe)))]
             (:time keyframe))
           (for [track     tracks
                 animation (:animations track)
                 :when (not (contains? animation-ids (:id animation)))
                 time      [(:start animation) (animation-end animation)]]
             time)))))

(defn snap-time
  "The one of `times` nearest to `time`, within `threshold` of it, or nil."
  [times time threshold]
  (reduce (fn [best t]
            (let [distance (mth/abs (- t time))]
              (if (and (<= distance threshold)
                       (or (nil? best) (< distance (mth/abs (- best time)))))
                t
                best)))
          nil
          times))

(defn add-marker
  "`timeline` with a new marker at `time`, named `name` (`Marker N` when
  not given). Markers name moments of an animation: drags snap to them,
  the playhead jumps between them, and a Lottie player plays the stretch
  from one to the next by its name. The duration grows to hold it."
  [timeline {:keys [id time name]}]
  (let [time (max 0 (int time))
        name (or name (str "Marker " (inc (count (:markers timeline)))))]
    (-> timeline
        (update :markers (fn [markers]
                           (->> {:id (or id (uuid/next)) :time time :name name}
                                (conj (vec markers))
                                (sort-by :time)
                                (vec))))
        (update :duration max time))))

(defn update-marker
  "`timeline` with `f` applied to its marker `marker-id`, kept at or past
  the start and in time order. The duration grows to hold it."
  [timeline marker-id f]
  (let [markers (mapv (fn [marker]
                        (if (= marker-id (:id marker))
                          (update (f marker) :time #(max 0 (int %)))
                          marker))
                      (:markers timeline))]
    (cond-> timeline
      (seq markers)
      (-> (assoc :markers (vec (sort-by :time markers)))
          (update :duration max (reduce max (map :time markers)))))))

(defn remove-marker
  [timeline marker-id]
  (let [markers (filterv #(not= marker-id (:id %)) (:markers timeline))]
    (if (empty? markers)
      (dissoc timeline :markers)
      (assoc timeline :markers markers))))

(defn marker-after
  "The first marker of `timeline` past `time`, or nil."
  [timeline time]
  (d/seek #(> (:time %) time) (:markers timeline)))

(defn marker-before
  "The last marker of `timeline` before `time`, or nil."
  [timeline time]
  (d/seek #(< (:time %) time) (rseq (vec (:markers timeline)))))

(defn target-marker
  "The marker of `timeline` a prototype plays to from `time` (see
  `app.common.types.shape.interactions/schema:play-to-marker-interaction`):
  `marker-id`, else the one after or before `time` (`marker-step` `:next`
  or `:previous`); nil when there is none."
  [timeline time {:keys [marker-id marker-step]}]
  (cond
    (some? marker-id)         (d/seek #(= marker-id (:id %)) (:markers timeline))
    (= :next marker-step)     (marker-after timeline time)
    (= :previous marker-step) (marker-before timeline time)))

(defn toggle-animation-flag
  "Set or clear `flag` of an animation: `:hidden` (left out of playback
  and exports) or `:locked` (kept from edits)."
  [timeline shape-id animation-id flag]
  (d/update-in-when timeline [:tracks shape-id :animations]
                    (partial mapv #(cond
                                     (not= (:id %) animation-id) %
                                     (get % flag)                (dissoc % flag)
                                     :else                       (assoc % flag true)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; INTERPOLATION ENGINE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Cubic-bezier presets matching the CSS easing keywords, so a preset
;; and a custom curve are evaluated by the same solver.
(def preset-curves
  {:linear      [0.0 0.0 1.0 1.0]
   :ease        [0.25 0.1 0.25 1.0]
   :ease-in     [0.42 0.0 1.0 1.0]
   :ease-out    [0.0 0.0 0.58 1.0]
   :ease-in-out [0.42 0.0 0.58 1.0]})

(defn- cubic-bezier-component
  [t p1 p2]
  (let [mt (- 1.0 t)]
    (+ (* 3 mt mt t p1)
       (* 3 mt t t p2)
       (* t t t))))

(defn cubic-bezier
  "Evaluate a cubic-bezier easing `[x1 y1 x2 y2]` at progress `t`
  (0..1), returning the eased progress. Solves x(s)=t with the
  bisection method (no derivatives needed, robust for any monotonic
  curve) and returns y(s)."
  [[x1 y1 x2 y2] t]
  (cond
    (<= t 0.0) 0.0
    (>= t 1.0) 1.0
    :else
    (loop [lo 0.0 hi 1.0 i 0]
      (let [s  (/ (+ lo hi) 2.0)
            x  (cubic-bezier-component s x1 x2)]
        (if (or (> i 24) (< (mth/abs (- x t)) 0.0005))
          (cubic-bezier-component s y1 y2)
          (if (< x t)
            (recur s hi (inc i))
            (recur lo s (inc i))))))))

(defn- exp
  [x]
  #?(:clj (Math/exp x) :cljs (js/Math.exp x)))

(defn- ln
  [x]
  #?(:clj (Math/log x) :cljs (js/Math.log x)))

(defn- spring-motion
  "Natural frequency (rad/s) and damping ratio of `spring`."
  [{:keys [stiffness damping mass]}]
  (let [k (max 0.01 (double stiffness))
        m (max 0.01 (double mass))
        c (max 0.0 (double damping))]
    [(mth/sqrt (/ k m)) (/ c (* 2.0 (mth/sqrt (* k m))))]))

(defn- spring-displacement
  "Displacement at `t` seconds of a spring let go at 1 with no velocity,
  settling at 0."
  [spring t]
  (let [[w0 zeta] (spring-motion spring)]
    (cond
      (< zeta 0.999)
      (let [wd (* w0 (mth/sqrt (- 1.0 (* zeta zeta))))]
        (* (exp (- (* zeta w0 t)))
           (+ (mth/cos (* wd t))
              (* (/ (* zeta w0) wd) (mth/sin (* wd t))))))

      (<= zeta 1.001)
      (* (exp (- (* w0 t))) (+ 1.0 (* w0 t)))

      :else
      (let [s  (mth/sqrt (- (* zeta zeta) 1.0))
            r1 (* (- w0) (- zeta s))
            r2 (* (- w0) (+ zeta s))]
        (/ (- (* r2 (exp (* r1 t))) (* r1 (exp (* r2 t))))
           (- r2 r1))))))

(def ^:private spring-rest
  "The share of its travel within which a spring counts as settled."
  0.001)

(defn- settle-time
  "Seconds `spring` takes to settle: a bouncing one once the envelope of
  its swings stays within `spring-rest`, the others once their slower
  motion does."
  [spring]
  (let [[w0 zeta] (spring-motion spring)
        zeta      (max zeta 0.01)]
    (cond
      (< zeta 0.999)
      (/ (ln (/ 1.0 (* spring-rest (mth/sqrt (- 1.0 (* zeta zeta))))))
         (* zeta w0))

      ;; e^-u (1 + u) = 0.001
      (<= zeta 1.001)
      (/ 9.2335 w0)

      :else
      (let [s  (mth/sqrt (- (* zeta zeta) 1.0))
            r1 (* (- w0) (- zeta s))
            r2 (* (- w0) (+ zeta s))]
        (/ (ln (* spring-rest (/ (- r2 r1) r2))) r1)))))

(defn spring-progress
  "Eased progress of `spring` at the linear progress `t` (0..1): its motion
  stretched so it settles at the end."
  [spring t]
  (cond
    (<= t 0.0) 0.0
    (>= t 1.0) 1.0
    :else      (- 1.0 (spring-displacement spring (* t (settle-time spring))))))

(defn spring-free-progress
  "Progress of `spring` played as it is, not stretched, `seconds` after it
  starts: as a physics engine plays it."
  [spring seconds]
  (- 1.0 (spring-displacement spring seconds)))

(defn spring-over
  "The spring that, played as it is, moves in `duration-ms` as `spring`
  stretched over a segment that long does (see `spring-progress`): its
  stiffness times (T/L)² and its damping times T/L, T being its settle
  time and L the segment, in seconds; its mass as it is."
  [spring duration-ms]
  (let [scale (/ (settle-time spring) (/ (max 1 duration-ms) 1000.0))]
    (assoc spring
           :stiffness (* (double (:stiffness spring)) scale scale)
           :damping (* (double (:damping spring)) scale))))

;; Stretched to the segment, a spring only keeps the shape its damping
;; ratio gives, so like Figma it is edited as one value: the bounce, 1
;; minus the damping ratio (0 settles without overshooting, towards 1 it
;; bounces more; below 0 it creeps in).

(def max-spring-bounce 0.97)

(defn spring-bounce
  [spring]
  (- 1.0 (second (spring-motion spring))))

(defn spring-with-bounce
  "`spring` with the damping that gives it `bounce`."
  [{:keys [stiffness mass] :as spring} bounce]
  (let [bounce (mth/clamp bounce -1.0 max-spring-bounce)]
    (assoc spring :damping
           (mth/precision (* 2.0 (- 1.0 bounce)
                             (mth/sqrt (* (max 0.01 (double stiffness))
                                          (max 0.01 (double mass)))))
                          3))))

(defn- peak-position
  "When, in 0..1 of its segment, a spring of damping ratio `zeta` (< 1)
  first overshoots: half a swing over the time it takes to settle."
  [zeta]
  (let [s (mth/sqrt (- 1.0 (* zeta zeta)))]
    (/ (* mth/PI zeta)
       (* s (ln (/ 1.0 (* spring-rest s)))))))

(defn spring-peak
  "`[t progress]` of the first overshoot of `spring`, or nil when it does
  not overshoot within its segment."
  [spring]
  (let [[_ zeta] (spring-motion spring)]
    (when (< zeta 0.999)
      (let [t (peak-position zeta)]
        (when (<= t 1.0)
          [t (+ 1.0 (exp (- (/ (* mth/PI zeta) (mth/sqrt (- 1.0 (* zeta zeta)))))))])))))

(defn bounce-for-peak
  "The bounce of the spring that first overshoots at `t` (0..1) of its
  segment: the more it bounces, the sooner. From the end on, no bounce."
  [t]
  (let [least (- 1.0 max-spring-bounce)]
    (cond
      (<= t (peak-position least)) max-spring-bounce
      (>= t 1.0)                   0.0
      :else
      (loop [lo least hi 0.999 i 0]
        (let [mid (/ (+ lo hi) 2.0)]
          (cond
            (> i 40)                  (- 1.0 mid)
            (< (peak-position mid) t) (recur mid hi (inc i))
            :else                     (recur lo mid (inc i))))))))

(defn- spring-cycles
  "How many times `spring` swings before it settles."
  [spring]
  (let [[w0 zeta] (spring-motion spring)]
    (if (>= zeta 0.999)
      0
      (/ (* w0 (mth/sqrt (- 1.0 (* zeta zeta))) (settle-time spring))
         (* 2.0 mth/PI)))))

(defn spring-samples
  "Points to follow `spring` smoothly (16 per swing), at least `least`."
  [spring least]
  (-> (mth/ceil (* 16 (spring-cycles spring)))
      (int)
      (max least)
      (min 2000)))

(defn easing-progress
  "Eased progress of `easing` (a preset keyword, a bezier or a spring) at
  the linear progress `t` (0..1). Linear is exact (no solver error)."
  [easing t]
  (cond
    (or (nil? easing) (= easing :linear)) t
    (keyword? easing)                     (cubic-bezier (preset-curves easing (preset-curves :linear)) t)
    (= :spring (:type easing))            (spring-progress easing t)
    (= :bezier (:type easing))            (cubic-bezier (:curve easing) t)
    :else                                 t))

(def bezier-presets
  "The named curves the easing editor offers."
  [{:id :linear :easing :linear}
   {:id :ease :easing :ease}
   {:id :ease-in :easing :ease-in}
   {:id :ease-out :easing :ease-out}
   {:id :ease-in-out :easing :ease-in-out}
   {:id :ease-in-back :easing {:type :bezier :curve [0.36 0.0 0.66 -0.56]}}
   {:id :ease-out-back :easing {:type :bezier :curve [0.34 1.56 0.64 1.0]}}
   {:id :ease-in-out-back :easing {:type :bezier :curve [0.68 -0.6 0.32 1.6]}}])

(def spring-presets
  "The named springs the easing editor offers (Figma's values)."
  [{:id :gentle :easing {:type :spring :stiffness 100 :damping 15 :mass 1}}
   {:id :quick :easing {:type :spring :stiffness 300 :damping 20 :mass 1}}
   {:id :bouncy :easing {:type :spring :stiffness 600 :damping 15 :mass 1}}
   {:id :slow :easing {:type :spring :stiffness 80 :damping 20 :mass 1}}])

(defn easing-curve
  "The `[x1 y1 x2 y2]` control points of a preset keyword or a bezier, or
  nil for a spring."
  [easing]
  (cond
    (keyword? easing)          (preset-curves easing (preset-curves :linear))
    (= :bezier (:type easing)) (:curve easing)
    (nil? easing)              (preset-curves :linear)
    :else                      nil))

(defn- segment-progress
  "Eased progress in [0,1] for the segment that STARTS at `from-keyframe`,
  given the linear progress `t` in [0,1]."
  [from-keyframe t]
  (easing-progress (:easing from-keyframe) t))

(defn- lerp-value
  [from to t]
  (cond
    ;; outlines of one structure (see `match-outlines`), else the first
    (path/content? from)
    (or (when (path/content? to) (path/lerp from to t)) from)

    (ctap/gradient-value? from)
    (if (ctap/gradient-value? to) (ctap/lerp-gradient from to t) from)

    (or (string? from) (string? to))
    (ctap/lerp-color from to t)

    :else
    (ctap/lerp from to t)))

(defn- bezier-value
  "The cubic bezier through `p0`, `p1`, `p2` and `p3` at `t`."
  [p0 p1 p2 p3 t]
  (let [u (- 1 t)]
    (+ (* u u u p0)
       (* 3 u u t p1)
       (* 3 u t t p2)
       (* t t t p3))))

(defn curved?
  "Whether the segment from the keyframe `from` to `to` follows a motion
  path (see `schema:keyframe`): never an outline."
  [from to]
  (and (not= :step (:interpolation from :linear))
       (not= :content (:property from))
       (or (some? (:path-out from)) (some? (:path-in to)))))

(defn- segment-value
  [from to t]
  (if (curved? from to)
    (let [v0 (:value from)
          v1 (:value to)]
      (bezier-value v0 (+ v0 (:path-out from 0)) (+ v1 (:path-in to 0)) v1 t))
    (lerp-value (:value from) (:value to) t)))

(defn property-value-at
  "Compute the value of a single property from its (time-sorted)
  keyframes at `time`, or nil when there are no keyframes for it."
  [keyframes time]
  (when (seq keyframes)
    (let [first-kf (first keyframes)
          last-kf  (last keyframes)]
      (cond
        (<= time (:time first-kf)) (:value first-kf)
        (>= time (:time last-kf))  (:value last-kf)
        :else
        ;; two keyframes, the most common (every preset): the span between
        (let [[from to] (if (== 2 (count keyframes))
                          [first-kf last-kf]
                          (->> (partition 2 1 keyframes)
                               (some (fn [[a b]]
                                       (when (and (<= (:time a) time) (< time (:time b)))
                                         [a b])))))]
          ;; `:step` interpolation holds the source value (exact, keeps type)
          (if (= :step (:interpolation from :linear))
            (:value from)
            (let [span (- (:time to) (:time from))
                  t    (if (zero? span) 0.0 (/ (double (- time (:time from))) span))]
              (segment-value from to (segment-progress from t)))))))))

(defn- loop-time
  "Fold `time` into the span between the first and the last of the
  (time-sorted) `keyframes` of a looping property, so the span repeats."
  [keyframes time]
  (let [start (:time (first keyframes))
        span  (- (:time (last keyframes)) start)]
    (if (and (pos? span) (> time start))
      (+ start (mod (- time start) span))
      time)))

(defn- store-value
  "Put `v` on `m` at `property`, nested under `index` when the property
  is a fill, stroke or shadow slot."
  [m property index v]
  (if (some? index)
    (assoc-in m [property index] v)
    (assoc m property v)))

(defn- matched-row
  "`keyframes`, the time-sorted keyframes of the row of outlines
  `row-key` (`[shape-id index]`), with their outlines matched to one
  structure (see `ctao/matched-outlines`)."
  [row-key keyframes]
  (let [values  (mapv :value keyframes)
        matched (ctao/matched-outlines row-key values (mapv #(true? (:fixed-start %)) keyframes))]
    (if (= values matched)
      keyframes
      (mapv #(assoc %1 :value %2) keyframes matched))))

(defn match-outlines
  "`timeline` with the outlines of each of its rows of `:content`
  keyframes matched to one structure (see `ctao/matched-outlines`), so that each
  one morphs into the next and every keyframe the exports make of them
  (see `expand-springs`, `cut-timeline`) keeps it."
  [timeline]
  (if (some #(some (fn [kf] (= :content (:property kf))) (:keyframes %)) (vals (:tracks timeline)))
    (update timeline :tracks
            (fn [tracks]
              (reduce-kv
               (fn [tracks shape-id {:keys [keyframes] :as track}]
                 (if (some #(= :content (:property %)) keyframes)
                   (let [{rows true others false} (group-by #(= :content (:property %)) keyframes)
                         rows (->> (group-by :index rows)
                                   (mapcat (fn [[index kfs]] (matched-row [shape-id index] (sort-keyframes kfs)))))]
                     (assoc tracks shape-id (assoc track :keyframes (sort-keyframes (concat others rows)))))
                   tracks))
               tracks
               tracks)))
    timeline))

(defn- slot-rows*
  [shape-id keyframes]
  (reduce-kv (fn [rows [property index] keyframes]
               (conj rows [property index
                           (cond-> (sort-keyframes keyframes)
                             (= :content property) (->> (matched-row [shape-id index]))
                             (ctap/gradient-property? property) (ctap/evened-gradient-row))]))
             []
             (group-by keyframe-slot keyframes)))

;; The rows `slot-rows` made of the keyframes of a track, by those
;; keyframes, gone with them: every frame of the playback reads the same
;; keyframes, which only an edit changes.
#?(:cljs
   (defonce ^:private slot-rows-cache
     (js/WeakMap.)))

(defn- slot-rows
  "The `keyframes` of the track of `shape-id` by slot, `[property index
  keyframes]` each: sorted by time, the outlines of a path matched to
  morph into each other (see `matched-row`) and the gradients evened
  (see `ctap/evened-gradient-row`). In the browser the same as last
  time while `keyframes` are."
  [shape-id keyframes]
  #?(:cljs
     (if (seq keyframes)
       (or (.get slot-rows-cache keyframes)
           (let [rows (slot-rows* shape-id keyframes)]
             (.set slot-rows-cache keyframes rows)
             rows))
       [])
     :clj
     (slot-rows* shape-id keyframes)))

(defn values-at
  "Return `{shape-id {property value}}` with the interpolated value of
  every animated property of every track of `timeline` at `time` (ms).
  Indexed properties (fill, stroke, shadow) nest as `{index value}`. The
  outlines of a path morph into each other (see `match-outlines`), and
  the gradients of a fill have as many stops all along (see
  `ctap/evened-gradient-row`)."
  [timeline time]
  (reduce-kv
   (fn [acc shape-id track]
     (let [loops  (get track :loops #{})
           values (reduce (fn [m [property index keyframes]]
                            (let [time (if (contains? loops (slot-key property index))
                                         (loop-time keyframes time)
                                         time)
                                  v    (property-value-at keyframes time)]
                              (cond-> m (some? v) (store-value property index v))))
                          {}
                          (slot-rows shape-id (:keyframes track)))]
       (cond-> acc (seq values) (assoc shape-id values))))
   {}
   (:tracks timeline)))

(def ^:private max-loop-repeats 1000)

(defn- expand-property-loop
  "Unroll the (time-sorted) `keyframes` of a looping property into
  explicit repetitions up to `duration`, closed by a keyframe at
  `duration` with the value `values-at` gives there."
  [keyframes duration]
  (let [start (:time (first keyframes))
        span  (- (:time (last keyframes)) start)]
    (if (or (not (pos? span)) (>= (+ start span) duration))
      keyframes
      (let [repeats (for [i (range 1 (inc max-loop-repeats))
                          :while (< (+ start (* i span)) duration)
                          [j keyframe] (map-indexed vector keyframes)]
                      ;; Each repetition restarts 1ms after the previous
                      ;; one ends, so both end values are kept.
                      (-> keyframe
                          (assoc :id (uuid/next))
                          (update :time + (* i span) (if (zero? j) 1 0))))
            kept    (filterv #(<= (:time %) duration)
                             (into (vec keyframes) repeats))]
        (cond-> kept
          (< (:time (peek kept)) duration)
          (conj (make-keyframe
                 {:time duration
                  :property (:property (first keyframes))
                  :index (:index (first keyframes))
                  :value (property-value-at keyframes (loop-time keyframes duration))})))))))

(defn expand-loops
  "Return `timeline` with its looping properties unrolled into explicit
  keyframes, for the exports that only read keyframes."
  [timeline]
  (let [duration (:duration timeline)]
    (update timeline :tracks d/update-vals
            (fn [{:keys [loops keyframes] :as track}]
              (if (empty? loops)
                track
                (-> track
                    (dissoc :loops)
                    (assoc :keyframes
                           (->> (group-by keyframe-slot keyframes)
                                (mapcat (fn [[[property index] keyframes]]
                                          (cond-> (sort-keyframes keyframes)
                                            (contains? loops (slot-key property index))
                                            (expand-property-loop duration))))
                                (sort-keyframes)))))))))

(declare cut-keyframes)

(defn loop-track
  "`track` repeating every `period` ms from the start: the keyframes of
  each property up to `period`, closed at 0 and at `period` by the values
  they hold there, looping (see `expand-loops`). So the animation of a
  component copy that loops on its own clock plays in the timeline of
  the board it is in (see `app.common.logic.timelines/with-instance-tracks`)."
  [track period]
  (let [by-slot (group-by keyframe-slot (:keyframes track))]
    (assoc track
           :keyframes
           (->> by-slot
                (mapcat (fn [[[property index] keyframes]]
                          (let [keyframes (sort-keyframes keyframes)
                                at        #(make-keyframe {:time %
                                                           :property property
                                                           :index index
                                                           :value (property-value-at keyframes %)})
                                ;; what is before the start or past the
                                ;; period does not repeat
                                kept      (cut-keyframes keyframes 0 period)
                                kept      (if (zero? (:time (first kept) -1)) kept (into [(at 0)] kept))]
                            (cond-> kept
                              (< (:time (peek kept)) period) (conj (at period))))))
                (sort-keyframes))
           :loops
           (into #{} (map (fn [[property index]] (slot-key property index))) (keys by-slot)))))

(defn retime-track
  "`track` played from `start` ms on at `speed` times its pace: its
  keyframes moved and spread out, so the animation of a component copy
  keeps its clock in the timeline of its board (see `copy-clock`)."
  [track start speed]
  (if (and (zero? start) (= 1 speed))
    track
    (update track :keyframes
            (fn [keyframes]
              (mapv #(update % :time (fn [time] (mth/round (+ start (/ time (double speed))))))
                    keyframes)))))

(def ^:private path-steps
  "Straight steps a curved segment of a motion path is drawn with."
  24)

(defn- expand-property-path
  "Replace each curved segment (see `curved?`) of the (time-sorted)
  `keyframes` of one property by straight steps along the curve, eased as
  the segment was."
  [keyframes]
  (into []
        (comp
         (mapcat (fn [[from to]]
                   (if (and (some? to) (curved? from to))
                     (let [span  (- (:time to) (:time from))
                           steps (for [i (range 1 path-steps)
                                       :let [time (+ (:time from) (mth/round (* span (/ i path-steps))))]]
                                   (make-keyframe
                                    {:time time
                                     :property (:property from)
                                     :index (:index from)
                                     :value (property-value-at [from to] time)}))]
                       (cons (dissoc from :easing)
                             ;; A short segment rounds some steps to the
                             ;; same time; keep one of each.
                             (->> steps
                                  (filter #(< (:time from) (:time %) (:time to)))
                                  (partition-by :time)
                                  (map first))))
                     [from])))
         (map #(dissoc % :path-in :path-out)))
        (partition-all 2 1 keyframes)))

(defn expand-paths
  "Return `timeline` with its motion paths unrolled into straight steps,
  for the exports that only draw straight lines between keyframes."
  [timeline]
  (update timeline :tracks d/update-vals
          (fn [{:keys [keyframes] :as track}]
            (if (some #(or (:path-in %) (:path-out %)) keyframes)
              (assoc track :keyframes
                     (->> (group-by keyframe-slot keyframes)
                          (mapcat (fn [[_ keyframes]]
                                    (expand-property-path (sort-keyframes keyframes))))
                          (sort-keyframes)))
              track))))

(defn- expand-property-springs
  "Replace each spring segment of the (time-sorted) `keyframes` of one
  property by linear steps along the spring."
  [keyframes]
  (into []
        (mapcat (fn [[from to]]
                  (if (and (some? to)
                           (= :spring (:type (:easing from)))
                           (not= :step (:interpolation from)))
                    (let [span    (- (:time to) (:time from))
                          samples (spring-samples (:easing from) 16)
                          steps   (for [i (range 1 samples)
                                        :let [t (/ i samples)]]
                                    (make-keyframe
                                     {:time (+ (:time from) (mth/round (* t span)))
                                      :property (:property from)
                                      :index (:index from)
                                      :value (lerp-value (:value from) (:value to)
                                                         (spring-progress (:easing from) t))}))]
                      (cons (dissoc from :easing)
                            ;; A short segment rounds some steps to the
                            ;; same time; keep one of each.
                            (->> steps
                                 (filter #(< (:time from) (:time %) (:time to)))
                                 (partition-by :time)
                                 (map first))))
                    [from])))
        (partition-all 2 1 keyframes)))

(defn expand-springs
  "Return `timeline` with its spring easings unrolled into linear
  keyframes, for the exports that only know bezier easings."
  [timeline]
  (update timeline :tracks d/update-vals
          (fn [{:keys [keyframes] :as track}]
            (if (some #(= :spring (:type (:easing %))) keyframes)
              (assoc track :keyframes
                     (->> (group-by keyframe-slot keyframes)
                          (mapcat (fn [[_ keyframes]]
                                    (expand-property-springs (sort-keyframes keyframes))))
                          (sort-keyframes)))
              track))))

(defn- bezier-param
  "Where along the cubic bezier easing `[x1 y1 x2 y2]` its time is `t`
  (0..1): the parameter of the curve there (see `cubic-bezier`)."
  [[x1 _ x2 _] t]
  (loop [lo 0.0 hi 1.0 i 0]
    (let [s (/ (+ lo hi) 2.0)
          x (cubic-bezier-component s x1 x2)]
      (if (or (> i 40) (< (mth/abs (- x t)) 1e-7))
        s
        (if (< x t)
          (recur s hi (inc i))
          (recur lo s (inc i)))))))

(defn- split-easing
  "The easings of the two parts of a segment eased by `easing` cut at its
  linear progress `u` (0..1), each stretched over a segment of its own:
  `[before after]`, the halves of its bezier (de Casteljau), nil for a
  part that is linear or eases nothing. A spring has no bezier: its
  segments are cut in steps (see `split-keyframes-at`)."
  [easing u]
  (when-let [[x1 y1 x2 y2 :as curve] (when-not (or (nil? easing) (= :linear easing))
                                       (easing-curve easing))]
    (let [s     (bezier-param curve u)
          lp    (fn [a b] (+ a (* s (- b a))))
          ax    (lp 0 x1) ay (lp 0 y1)
          bx    (lp x1 x2) by (lp y1 y2)
          cx    (lp x2 1) cy (lp y2 1)
          dx    (lp ax bx) dy (lp ay by)
          ex    (lp bx cx) ey (lp by cy)
          qx    (lp dx ex) qy (lp dy ey)
          ;; the control points of a part from (x0, y0) to (x3, y3), as
          ;; an easing from 0 to 1 in time and progress
          part  (fn [x0 y0 x3 y3 [px1 py1 px2 py2]]
                  (let [w (- x3 x0)
                        h (- y3 y0)]
                    (when (and (> w 1e-9) (> (mth/abs h) 1e-9))
                      {:type :bezier
                       :curve [(mth/clamp (/ (- px1 x0) w) 0 1) (/ (- py1 y0) h)
                               (mth/clamp (/ (- px2 x0) w) 0 1) (/ (- py2 y0) h)]})))]
      [(part 0 0 qx qy [ax ay dx dy])
       (part qx qy 1 1 [ex ey cx cy])])))

(defn- split-segment
  "The segment of the keyframes `from` and `to` of one property cut at
  `time`, strictly between them, as `[from' at to']`: a keyframe `at`
  there with the value it has then, and each part eased and curved as
  that part of the segment was (see `split-easing` and `curved?`). A
  spring is cut in steps first (see `split-keyframes-at`)."
  [from to time]
  (let [u      (/ (double (- time (:time from))) (- (:time to) (:time from)))
        at     (make-keyframe {:time time
                               :property (:property from)
                               :index (:index from)
                               :value (property-value-at [from to] time)})
        from   (dissoc from :applied-tokens)]
    (if (= :step (:interpolation from :linear))
      [from (assoc at :interpolation :step) to]
      (let [[before after] (split-easing (:easing from) u)
            from' (cond-> (dissoc from :easing) (some? before) (assoc :easing before))
            at    (cond-> at
                    (some? after) (assoc :easing after)
                    (some? (:interpolation from)) (assoc :interpolation (:interpolation from)))]
        (if (curved? from to)
          ;; the motion path is a bezier of the values over the eased
          ;; progress: its halves at the progress there
          (let [p   (segment-progress from u)
                lp  (fn [a b] (+ a (* p (- b a))))
                v0  (:value from)
                v3  (:value to)
                v1  (+ v0 (:path-out from 0))
                v2  (+ v3 (:path-in to 0))
                a   (lp v0 v1) b (lp v1 v2) c (lp v2 v3)
                d   (lp a b) e (lp b c)
                q   (lp d e)]
            [(assoc from' :path-out (- a v0))
             (assoc at :value q :path-in (- d q) :path-out (- e q))
             (assoc to :path-in (- c v3))])
          [from' at to])))))

(defn- split-keyframes-at
  "The (time-sorted) `keyframes` of one property with a keyframe at `time`
  where a segment crosses it (see `split-segment`); a spring segment is
  first unrolled into its steps (see `expand-property-springs`)."
  [keyframes time]
  (let [[before after] (split-with #(< (:time %) time) keyframes)
        from           (last before)
        to             (first after)]
    (cond
      (or (nil? from) (nil? to) (= time (:time to)))
      keyframes

      (and (= :spring (:type (:easing from))) (not= :step (:interpolation from)))
      (recur (into (vec (butlast before)) (concat (expand-property-springs [from to]) (rest after)))
             time)

      :else
      (into (vec (butlast before)) (concat (split-segment from to time) (rest after))))))

(defn cut-keyframes
  "The (time-sorted) `keyframes` of one property as they play from `start`
  to `end`: those in between and, where a segment crosses either, a
  keyframe there that ends or starts the part of it inside, eased and
  curved as that part (see `split-segment`). One that holds a single
  value all along keeps a keyframe of it at `start`."
  [keyframes start end]
  (if (every? #(<= start (:time %) end) keyframes)
    keyframes
    (let [kept (->> (-> keyframes
                        (split-keyframes-at start)
                        (split-keyframes-at end))
                    (filterv #(<= start (:time %) end)))]
      (if (seq kept)
        kept
        [(make-keyframe {:time start
                         :property (:property (first keyframes))
                         :index (:index (first keyframes))
                         :value (property-value-at keyframes start)})]))))

(defn cut-timeline
  "`timeline` with the keyframes of each property cut to what plays, from
  its start to its end (see `cut-keyframes`): what lies before the start
  or past the end does not play, but sets where the animation is at
  either. For the exports that write the keyframes as they are; run it
  after `expand-loops`, whose loops repeat what is cut."
  [timeline]
  (let [duration (:duration timeline 0)]
    (update timeline :tracks d/update-vals
            (fn [{:keys [keyframes] :as track}]
              (if (every? #(<= 0 (:time %) duration) keyframes)
                track
                (assoc track :keyframes
                       (->> (group-by keyframe-slot keyframes)
                            (mapcat (fn [[_ keyframes]]
                                      (cut-keyframes (sort-keyframes keyframes) 0 duration)))
                            (sort-keyframes))))))))

(defn- reverse-easing
  "The easing that plays `easing` backwards: its bezier turned around
  the centre. Linear stays nil; springs are unrolled before (see
  `expand-springs`)."
  [easing]
  (when-not (or (nil? easing) (= easing :linear))
    (when-let [[x1 y1 x2 y2] (easing-curve easing)]
      {:type :bezier :curve [(- 1 x2) (- 1 y2) (- 1 x1) (- 1 y1)]})))

(defn- mirror-property-keyframes
  "The (time-sorted) `keyframes` of one property up to `duration`,
  followed by their mirror image up to twice `duration`. A mirrored
  segment takes the reversed easing of the one it mirrors; a mirrored
  step jumps 1ms after the keyframe it leaves."
  [keyframes duration]
  (let [end       (* 2 duration)
        cut       (filterv #(<= (:time %) duration) keyframes)
        keyframes (cond-> cut
                    ;; Keyframes past the end are cut at the end.
                    (and (< (count cut) (count keyframes))
                         (not= duration (:time (peek cut))))
                    (conj (make-keyframe
                           {:time duration
                            :property (:property (first keyframes))
                            :index (:index (first keyframes))
                            :value (property-value-at keyframes duration)})))
        forward   (filterv #(< (:time %) duration) keyframes)
        backward  (mapcat
                   ;; Played backwards, the segment `from` → `to` goes
                   ;; from the mirror of `to` to the mirror of `from`.
                   (fn [[to from]]
                     (let [time (- end (:time to))
                           base (-> (dissoc to :easing :interpolation)
                                    (assoc :id (uuid/next) :time time))]
                       (cond
                         (nil? from)
                         [base]

                         (= :step (:interpolation from))
                         (cond-> [(assoc base :interpolation :step)]
                           (< (inc time) (- end (:time from)))
                           (conj (assoc base
                                        :id (uuid/next)
                                        :time (inc time)
                                        :value (:value from)
                                        :interpolation :step)))

                         :else
                         (let [easing (reverse-easing (:easing from))]
                           [(cond-> base
                              (some? easing) (assoc :easing easing)
                              (some? (:interpolation from)) (assoc :interpolation (:interpolation from)))]))))
                   (partition-all 2 1 (rseq keyframes)))]
    (into forward backward)))

(defn expand-ping-pong
  "Return a ping-pong `timeline` as a loop of twice its duration: its
  keyframes followed by their mirror image, for the exports that can
  only loop. Run it after `expand-loops`. Other timelines are returned
  unchanged."
  [timeline]
  (if (not= :ping-pong (playback-mode timeline))
    timeline
    (let [duration (:duration timeline)]
      (-> timeline
          (assoc :duration (* 2 duration) :playback :loop)
          (update :tracks d/update-vals
                  (fn [track]
                    (update track :keyframes
                            (fn [keyframes]
                              (->> (group-by keyframe-slot keyframes)
                                   (mapcat (fn [[_ keyframes]]
                                             (mirror-property-keyframes (sort-keyframes keyframes) duration)))
                                   (sort-keyframes))))))))))

(defn has? [values & props]
  (some #(contains? values %) props))

(defn value-of
  "The interpolated value of `property` in `values`, nested under
  `index` when the property is a fill, stroke or shadow slot."
  ([values property]
   (value-of values property nil))
  ([values property index]
   (if (some? index)
     (get-in values [property index])
     (get values property))))

(defn as-vec
  [items]
  (if (vector? items) items (vec items)))

(def appearance-attrs
  "The attributes of a shape the animation changes with `:change-property`
  modifiers (see `shape->modifiers`): how it looks, and the poses of the
  units of a text (`:text-units`, see `text-unit-entries`), and the
  outline of a path (`:content`, where it rests). Its geometry takes the
  transform path."
  (into #{:opacity :r1 :r2 :r3 :r4 :fills :strokes :shadow :blur :background-blur
          :trim-start :trim-end :trim-offset :text-units :content
          ;; the tilt, drawn and not kept in the geometry (see `app.common.geom.tilt`)
          :rotate-x :rotate-y :tilt-pivot :translate-z
          :perspective :perspective-x :perspective-y :light}
        ;; and the camera of a board
        gtl/camera-attrs))

(defn appearance-changes
  "`{attr value}` of the `appearance-attrs` that `modifiers` change, or nil.
  Other structure changes, like those of the layout during an edit, are
  left out."
  [modifiers]
  (not-empty
   (reduce (fn [changes {:keys [type property value]}]
             (cond-> changes
               (and (= :change-property type) (contains? appearance-attrs property))
               (assoc property value)))
           {}
           (:structure-parent modifiers))))

(defn with-appearance
  "`shape` with the appearance `changes` (see `appearance-changes`), its
  box fitting the outline when one is its (see `path/update-geometry`),
  so that its filters and paints cover it."
  [shape changes]
  (cond-> (merge shape changes)
    (and (contains? changes :content) (= :path (:type shape)))
    (path/update-geometry)))

(defn apply-appearance-modifiers
  "Apply the appearance half of `modifiers` to `objects`, so SVG can paint
  the animated fills, strokes, shadows, blurs, trims and outlines (see
  `with-appearance`). Geometry stays on the transform path."
  [objects modifiers]
  (reduce-kv
   (fn [objects id {:keys [modifiers]}]
     (if-let [changes (appearance-changes modifiers)]
       (d/update-when objects id with-appearance changes)
       objects))
   objects
   modifiers))

(defn solid-color-fill?
  "A fill that is a flat colour (not a gradient or an image)."
  [fill]
  (and (some? (:fill-color fill))
       (nil? (:fill-color-gradient fill))
       (nil? (:fill-image fill))))

(defn gradient-fill?
  "A fill that is a gradient, which its `:fill-gradient` keyframes play."
  [fill]
  (some? (:fill-color-gradient fill)))

(defn solid-color-stroke?
  "A stroke that is a flat colour (not a gradient or an image)."
  [stroke]
  (and (some? (:stroke-color stroke))
       (nil? (:stroke-color-gradient stroke))
       (nil? (:stroke-image stroke))))

(defn gradient-stroke?
  "A stroke that is a gradient, which its `:stroke-gradient` keyframes
  play."
  [stroke]
  (some? (:stroke-color-gradient stroke)))

(defn- auto-stroke-slot?
  "Whether auto-keyframe records the slot `[property index]` of `shape`
  as edited: of a stroke with sides, its width when they end alike, else
  its sides, never both, as a width plays on every side without keyframes
  of its own (see `ctap/sided`)."
  [shape [property index]]
  (let [stroke (get (as-vec (:strokes shape)) index)]
    (if (and (ctap/sided-shape? shape)
             (ctap/sided-stroke? stroke)
             (or (= :stroke-width property) (some #{property} ctap/stroke-side-properties)))
      (if (ctap/stroke-sides-even? stroke)
        (= :stroke-width property)
        (not= :stroke-width property))
      true)))

(defn appearance-slots
  "The fill, stroke, shadow and blur slots of `shape` that can take
  keyframes: a flat fill its colour and opacity, a gradient one its
  gradient (`:fill-gradient`) and opacity, an image its opacity, and so
  a stroke (a gradient one `:stroke-gradient`) with its width; the dash
  pattern of a dashed stroke takes them in any paint, and the widths of
  the sides of a stroke with sides (see `ctap/sided-stroke?`) of a
  rectangle or a board."
  [shape]
  (let [fills   (as-vec (:fills shape))
        strokes (as-vec (:strokes shape))
        shadows (as-vec (:shadow shape))]
    (vec
     (concat
      (keep-indexed
       (fn [index fill]
         (cond
           (solid-color-fill? fill)
           {:group :fill :index index
            :properties [:fill-color :fill-opacity]}

           (gradient-fill? fill)
           {:group :fill :index index
            :properties [:fill-gradient :fill-opacity]}

           (some? (:fill-image fill))
           {:group :fill :index index
            :properties [:fill-opacity]}))
       fills)
      (keep-indexed
       (fn [index stroke]
         (let [properties (cond-> []
                            (solid-color-stroke? stroke)
                            (into [:stroke-color :stroke-opacity :stroke-width])

                            (gradient-stroke? stroke)
                            (into [:stroke-gradient :stroke-opacity :stroke-width])

                            (some? (:stroke-image stroke))
                            (into [:stroke-opacity :stroke-width])

                            (and (ctap/sided-shape? shape) (ctap/sided-stroke? stroke))
                            (into ctap/stroke-side-properties)

                            (ctap/dashed-stroke? stroke)
                            (into [:stroke-dash :stroke-gap :stroke-dash-offset]))]
           (when (seq properties)
             {:group :stroke :index index
              :properties properties})))
       strokes)
      (map-indexed
       (fn [index _]
         {:group :shadow :index index
          :properties [:shadow-offset-x :shadow-offset-y :shadow-blur
                       :shadow-spread :shadow-color :shadow-opacity]})
       shadows)
      (when (:blur shape)
        [{:group :blur :index nil :properties [:blur]}])
      (when (:background-blur shape)
        [{:group :background-blur :index nil :properties [:background-blur]}])))))

(defn- patch-indexed
  "Replace fields of each item in `items` from the `{index value}` maps
  in `by-field`. `solid?` skips the items it is false for (a colour
  patches flat paints only); nil patches every item (an opacity takes
  any paint)."
  [items by-field solid?]
  (if (empty? by-field)
    items
    (let [items (as-vec items)]
      (reduce-kv
       (fn [items field values]
         (reduce-kv
          (fn [items index value]
            (if-let [item (get items index)]
              (if (or (nil? solid?) (solid? item))
                (assoc items index (assoc item field value))
                items)
              items))
          items
          values))
       items
       by-field))))

(defn paint-fills
  "The fills `shape` paints in, which an animation of its fills plays on: a
  text has none of its own, it paints its glyphs in those of its spans, the
  ones of the first (which its design tab shows), or the default ones of a
  text when its spans have none, played on all of them (render-wasm paints
  its spans with them, see
  `app.render-wasm.api/set-shape-text-fills-override`)."
  [shape]
  (if (= :text (:type shape))
    (or (some :fills (txt/node-seq txt/is-text-node? (:content shape)))
        txt/default-text-fills)
    (:fills shape)))

(defn apply-fills
  [fills values]
  (-> fills
      (patch-indexed
       (cond-> {}
         (contains? values :fill-color) (assoc :fill-color (:fill-color values)))
       solid-color-fill?)
      ;; the opacity of any paint: a colour, a gradient or an image
      (patch-indexed
       (cond-> {}
         (contains? values :fill-opacity) (assoc :fill-opacity (:fill-opacity values)))
       nil)
      (patch-indexed
       (cond-> {}
         (contains? values :fill-gradient) (assoc :fill-color-gradient (:fill-gradient values)))
       gradient-fill?)))

(defn apply-strokes
  "`strokes` as `values` (see `values-at`) play them: their colour (flat
  ones), opacity (any paint), gradient (gradient ones), width and dash
  pattern (dashed ones), and the widths of their sides (see
  `ctap/sided`): a side plays its own keyframes, a stroke with sides
  takes the width that plays on every other side."
  [strokes values]
  (let [strokes (-> strokes
                    (patch-indexed
                     (cond-> {}
                       (contains? values :stroke-color) (assoc :stroke-color (:stroke-color values)))
                     solid-color-stroke?)
                    (patch-indexed
                     (cond-> {}
                       (contains? values :stroke-opacity) (assoc :stroke-opacity (:stroke-opacity values)))
                     nil)
                    (patch-indexed
                     (cond-> {}
                       (contains? values :stroke-gradient) (assoc :stroke-color-gradient (:stroke-gradient values)))
                     gradient-stroke?)
                    (patch-indexed
                     (cond-> {}
                       (contains? values :stroke-width) (assoc :stroke-width (:stroke-width values)))
                     nil)
                    (patch-indexed
                     (select-keys values [:stroke-dash :stroke-gap :stroke-dash-offset])
                     ctap/dashed-stroke?))
        sides   (select-keys values ctap/stroke-side-properties)
        widths  (:stroke-width values)]
    (if (and (empty? sides) (empty? widths))
      strokes
      (into []
            (map-indexed
             (fn [index stroke]
               (let [played (into {}
                                  (keep (fn [[side by-index]]
                                          (when (contains? by-index index)
                                            [side (get by-index index)])))
                                  sides)
                     width  (get widths index)]
                 (if (or (seq played) (and (some? width) (ctap/sided-stroke? stroke)))
                   (ctap/sided stroke played width)
                   stroke))))
            (as-vec strokes)))))

(defn- apply-shadow-color
  [shadow index colors opacities]
  (cond-> shadow
    (contains? colors index)
    (assoc-in [:color :color] (get colors index))
    (contains? opacities index)
    (assoc-in [:color :opacity] (get opacities index))))

(defn apply-shadows
  [shadows values]
  (let [shadows (as-vec shadows)
        fields  (select-keys values [:shadow-offset-x :shadow-offset-y
                                     :shadow-blur :shadow-spread
                                     :shadow-color :shadow-opacity])]
    (if (empty? fields)
      shadows
      (let [ox (:shadow-offset-x values)
            oy (:shadow-offset-y values)
            bl (:shadow-blur values)
            sp (:shadow-spread values)
            cl (:shadow-color values)
            op (:shadow-opacity values)
            idxs (into #{} (mapcat keys) [ox oy bl sp cl op])]
        (reduce
         (fn [shadows index]
           (if-let [shadow (get shadows index)]
             (assoc shadows index
                    (-> shadow
                        (cond-> (contains? ox index) (assoc :offset-x (get ox index)))
                        (cond-> (contains? oy index) (assoc :offset-y (get oy index)))
                        (cond-> (contains? bl index) (assoc :blur (get bl index)))
                        (cond-> (contains? sp index) (assoc :spread (get sp index)))
                        (apply-shadow-color index cl op)))
             shadows))
         shadows
         idxs)))))

(defn apply-blur
  "`blur` (a layer blur, or nil) with the radius `value`: a layer without a
  blur gets one while it is blurred, as a blur animation blurs any layer."
  [blur value]
  (cond
    (nil? value)  blur
    (some? blur)  (assoc blur :value value)
    (pos? value)  {:id uuid/zero :type :layer-blur :value value :hidden false}
    :else         nil))

(defn position-origin
  "Keyframe positions (`:x`/`:y`) are relative to the board of the
  timeline, so moving the board keeps its animation; the positions of the
  board itself are relative to the canvas."
  [timeline objects shape-id]
  (let [board-id (:board-id timeline)
        selrect  (when (not= shape-id board-id)
                   (dm/get-in objects [board-id :selrect]))]
    (gpt/point (or (:x selrect) 0) (or (:y selrect) 0))))

(defn axis-scale
  "Scale for one axis. An absolute `:width` or `:height` is the target
  size over the current size; a scale keyframe multiplies that."
  [base values size-key scale-key]
  (let [size  (get values size-key)
        scale (get values scale-key 1)
        from-size (if (and (some? size) (pos? base))
                    (/ (double size) (double base))
                    1.0)]
    (* from-size scale)))

(declare ^:private shape-modifiers*)

;; The modifiers `shape->modifiers` gave a shape last and what it gave
;; them of, by the shape, gone with it: an animation holds most of its
;; layers still most of the time, and every frame of the playback reads
;; the same shapes.
#?(:cljs
   (defonce ^:private modifiers-cache
     (js/WeakMap.)))

(defn shape->modifiers
  "Build a single modifiers record for `shape` from the interpolated
  `values` (positions relative to `origin`), turning and scaling around
  its normalized `pivot` (see `track-origin`; when nil, the point it
  tilts about at rest, else its middle).
  Position/scale/rotation become geometry modifiers; opacity becomes a
  `:change-property` structure modifier so it rides the same modifier
  pipeline in every renderer (SVG via `transform-shape`, WASM via
  `set-shape-opacity`) and in export. The outline of a path, a keyframe
  of the row of `track` (see `ctao/outline->content`), is its content where
  it rests, which the transform moves, turns and scales then. In the
  browser the same as last time while the shape and what it is given are."
  ([shape values origin pivot]
   (shape->modifiers shape values origin pivot nil))
  ([shape values origin pivot track]
   #?(:cljs
      (let [cached (when (some? shape) (.get modifiers-cache shape))]
        (if (and (some? cached)
                 (identical? track (aget cached 3))
                 (= values (aget cached 0))
                 (= origin (aget cached 1))
                 (= pivot (aget cached 2)))
          (aget cached 4)
          (let [modifiers (shape-modifiers* shape values origin pivot track)]
            (when (some? shape)
              (.set modifiers-cache shape #js [values origin pivot track modifiers]))
            modifiers)))
      :clj
      (shape-modifiers* shape values origin pivot track))))

(defn- shape-modifiers*
  [shape values origin pivot track]
  (let [selrect (:selrect shape)
        base-x  (:x selrect)
        base-y  (:y selrect)
        base-r  (or (:rotation shape) 0)
        target-x (if (contains? values :x) (+ (:x origin) (:x values)) base-x)
        target-y (if (contains? values :y) (+ (:y origin) (:y values)) base-y)
        base-w   (or (:width selrect) 0)
        base-h   (or (:height selrect) 0)
        sx       (axis-scale base-w values :width :scale-x)
        sy       (axis-scale base-h values :height :scale-y)
        target-r (get values :rotation base-r)
        fraction (or pivot (track-origin nil shape))
        box      (box-point shape fraction)
        pivot    (origin-point shape fraction)
        turned?  (and (some? (:transform shape)) (not (gmt/unit? (:transform shape))))
        ;; a scale scales what the shape holds, its strokes, shadows and
        ;; text too, as the scale tool does and the exports play it; a
        ;; width or height resizes it, its layers kept by their
        ;; constraints
        scale    (let [x (mth/abs (get values :scale-x 1))
                       y (mth/abs (get values :scale-y 1))]
                   (if (mth/close? x y) x (mth/sqrt (* x y))))]
    ;; The shape scales and turns around its pivot where it is, then
    ;; moves, like the CSS and Lottie exports: moving first would make it
    ;; turn around the place it left. A turned one scales along its own
    ;; sides, as its width and height change in the design tab.
    (cond-> (ctm/empty)
      (and (has? values :scale-x :scale-y :width :height) turned?)
      (ctm/resize (gpt/point sx sy)
                  (gmt/transform-point-center box (gpt/point (+ base-x (/ base-w 2)) (+ base-y (/ base-h 2)))
                                              (:transform shape))
                  (:transform shape)
                  (:transform-inverse shape))

      (and (has? values :scale-x :scale-y :width :height) (not turned?))
      (ctm/resize (gpt/point sx sy) box)

      (and (has? values :scale-x :scale-y) (not (mth/close? scale 1)))
      (ctm/scale-content scale)

      (has? values :rotation)
      (ctm/rotation pivot (- target-r base-r))

      (has? values :x :y)
      (ctm/move (gpt/point (- target-x base-x) (- target-y base-y)))

      (has? values :opacity)
      (ctm/change-property :opacity (get values :opacity))

      ;; The tilt turns around the pivot too, placed where the layer rests
      ;; (see `gtl/lift`), so its values at rest show it as it rests.
      (has? values :rotate-x :rotate-y)
      (-> (ctm/change-property :rotate-x (get values :rotate-x (or (:rotate-x shape) 0)))
          (ctm/change-property :rotate-y (get values :rotate-y (or (:rotate-y shape) 0)))
          (ctm/change-property :tilt-pivot
                               {:x (:x fraction)
                                :y (:y fraction)
                                :rest-x (or (:rotate-x shape) 0)
                                :rest-y (or (:rotate-y shape) 0)}))

      (has? values :translate-z)
      (ctm/change-property :translate-z (:translate-z values))

      ;; the camera of a board, all of it when a part plays
      (and (some #(contains? values %) camera-properties) (= :frame (:type shape)))
      (as-> $ (reduce (fn [modifiers property]
                        (ctm/change-property modifiers property
                                             (get values property (camera-rest shape property))))
                      $
                      camera-properties))

      ;; the light of a board, all of it when a part plays
      (= :frame (:type shape))
      (as-> $ (if-let [light (played-light shape values)]
                (ctm/change-property $ :light light)
                $))

      ;; its depth cues, each as it plays (render-wasm takes them as the
      ;; scene of the board)
      (and (= :frame (:type shape)) (some #(contains? values %) depth-cue-properties))
      (as-> $ (reduce (fn [modifiers property]
                        (cond-> modifiers
                          (contains? values property)
                          (ctm/change-property property (depth-cue-value property (get values property)))))
                      $
                      depth-cue-properties))

      (contains? values :r1)
      (ctm/change-property :r1 (:r1 values))

      (contains? values :r2)
      (ctm/change-property :r2 (:r2 values))

      (contains? values :r3)
      (ctm/change-property :r3 (:r3 values))

      (contains? values :r4)
      (ctm/change-property :r4 (:r4 values))

      (has? values :fill-color :fill-opacity :fill-gradient)
      (ctm/change-property :fills (apply-fills (paint-fills shape) values))

      (has? values :stroke-color :stroke-opacity :stroke-width :stroke-gradient
            :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
            :stroke-dash :stroke-gap :stroke-dash-offset)
      (ctm/change-property :strokes (apply-strokes (:strokes shape) values))

      (has? values :shadow-offset-x :shadow-offset-y :shadow-blur
            :shadow-spread :shadow-color :shadow-opacity)
      (ctm/change-property :shadow (apply-shadows (:shadow shape) values))

      (has? values :blur)
      (ctm/change-property :blur (apply-blur (:blur shape) (:blur values)))

      (has? values :background-blur)
      (ctm/change-property :background-blur
                           (apply-blur (:background-blur shape) (:background-blur values)))

      ;; A trim shows as a whole, so all three go when one is animated.
      (has? values :trim-start :trim-end :trim-offset)
      (as-> $ (reduce-kv (fn [modifiers property rest]
                           (ctm/change-property modifiers property (get values property rest)))
                         $
                         trim-properties))

      (and (contains? values :content) (= :path (:type shape)))
      (ctm/change-property :content (ctao/outline->content shape track (:content values)))

      (and (= :text (:type shape)) (some #(contains? values %) ctat/text-style-properties))
      (ctm/change-property :content (ctat/apply-text-style shape values))

      ;; render-wasm lays the board out again (`parse-geometry-modifiers`
      ;; gives a shape changed this way a reflow)
      (some #(contains? values %) (keys ctal/layout-paths))
      (as-> m (reduce-kv ctm/change-property m (ctal/apply-layout shape values))))))

(defn rest-value
  "The value of `property` that `shape` has without keyframes, positions
  relative to `origin`."
  [shape property origin]
  (case property
    :x        (- (dm/get-in shape [:selrect :x] 0) (:x origin))
    :y        (- (dm/get-in shape [:selrect :y] 0) (:y origin))
    :opacity  (or (:opacity shape) 1)
    :rotation (or (:rotation shape) 0)
    :rotate-x (or (:rotate-x shape) 0)
    :rotate-y (or (:rotate-y shape) 0)
    :translate-z (or (:translate-z shape) 0)
    :scale-x  1
    :scale-y  1
    :blur     (or (dm/get-in shape [:blur :value]) 0)
    (:perspective :perspective-x :perspective-y
                  :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll)
    (when (= :frame (:type shape)) (camera-rest shape property))
    (:light-angle :light-height :light-ambient)
    (when (= :frame (:type shape)) (light-rest shape property))
    (:depth-focus :depth-fade :depth-blur)
    (when (= :frame (:type shape)) (depth-cue-rest shape property))
    nil))

(defn- effect-value
  "`base` with the effect of `animation` on `property` fully applied."
  [{:keys [type amount offset-x offset-y]} property base]
  (case type
    :fade   (* base (or amount 0))
    :move   (+ base (or (if (= property :x) offset-x offset-y) 0))
    :scale  (* base (or amount 1))
    :rotate (+ base (or amount 0))
    :blur   (+ base (or amount 0))
    (:flip-x :flip-y) (+ base (or amount 0))
    base))

(defn- animation-keyframes
  "The two keyframes of `animation` for `property`: from the effect to the
  value `base-at` gives, or the other way round for an `:out` animation.
  Entrances ease out and exits ease in, unless an easing is set."
  [{:keys [start direction easing] :as animation} property base-at]
  (let [end  (animation-end animation)
        out? (= direction :out)
        from (cond->> (base-at start) (not out?) (effect-value animation property))
        to   (cond->> (base-at end) out? (effect-value animation property))]
    [(make-keyframe {:time start
                     :property property
                     :value from
                     :easing (or easing (if out? :ease-in :ease-out))})
     (make-keyframe {:time end :property property :value to})]))

(defn- resolve-property
  "The keyframes of `property` once `animations` (sorted by start) take
  over their spans: keyframes inside a span give way to the two of the
  animation, the later animation winning where two overlap."
  [keyframes animations property base-at]
  (sort-keyframes
   (reduce (fn [keyframes animation]
             (let [start (:start animation)
                   end   (animation-end animation)]
               (into (filterv #(not (<= start (:time %) end)) keyframes)
                     (animation-keyframes animation property base-at))))
           keyframes
           animations)))

(defn unit-split-kind
  "The kind of units (`:char`, `:word` or `:line`) that the split
  animations among `animations` (presets, see `track-animations`) play one
  by one on `shape`, or nil when they play as animations of the whole
  layer: on a layer that is no text, and on a text with more units than
  `tu/live-unit-cap`. A text plays one kind, that of its first split
  animation; the split animations of another kind play whole."
  [shape animations]
  (when (= :text (:type shape))
    (when-let [kind (some :split animations)]
      (when (<= (tu/unit-count shape kind) tu/live-unit-cap)
        kind))))

(declare rest-pose keys-entry-keyframes)

(defn row-with-entries
  "The keyframes a row (a property and index) of a layer resting at `pose`
  plays, in the time of its track: `own`, its own keyframes (by time, a
  loop unrolled), and those of the keyframe entries `entries` of that row
  (see `keys-entry-keyframes`), the later entry winning where two
  overlap. The own keyframes win in their span, from the first to the
  last of them, so an edit on the layer shows at once; the entries play
  outside it."
  [own entries pose]
  (let [own     (vec own)
        from    (:time (first own))
        to      (:time (peek own))
        inside? #(and (some? from) (<= from (:time %) to))
        played  (reduce (fn [keyframes {:keys [start] :as entry}]
                          (let [end (animation-end entry)]
                            (into (filterv #(not (<= start (:time %) end)) keyframes)
                                  (keys-entry-keyframes entry pose))))
                        []
                        (sort-by :start entries))]
    (sort-keyframes (into own (remove inside?) played))))

(defn take-over-keys
  "`track` with the keyframe entries `entries` (in its time, as its style
  uses play them, see `expand-style`) played in their rows by a layer
  resting at `pose` (see `row-with-entries`: they play in their spans but
  where the row's own keyframes are). A looping row is unrolled over
  `duration` first, and loops no more."
  [track entries pose duration]
  (let [slots   (into #{} (map keyframe-slot) entries)
        loops   (get track :loops #{})
        by-slot (group-by keyframe-slot (:keyframes track))

        take-over
        (fn [[property index :as slot]]
          (let [own (sort-keyframes (get by-slot slot))
                own (cond-> own
                      (and (seq own) (contains? loops (slot-key property index)))
                      (expand-property-loop duration))]
            (row-with-entries own (filter #(= slot (keyframe-slot %)) entries) pose)))]
    (-> (reduce (fn [track [property index]]
                  (update-slot-flag track :loops disj (slot-key property index)))
                track
                slots)
        (assoc :keyframes
               (sort-keyframes
                (into (filterv #(not (contains? slots (keyframe-slot %))) (:keyframes track))
                      (mapcat take-over)
                      slots))))))

(defn- resolve-track
  "`track` of `shape-id` as it plays: the keyframe entries of its style
  uses playing in their rows (see `take-over-keys`), then
  its presets turned into the keyframes they stand for, over those, but
  the split animations that play the units of a text one by one (see
  `unit-split-kind`), which stay its `:animations` (see
  `text-unit-entries`)."
  [timeline objects shape-id track]
  (let [shape      (get objects shape-id)
        animations (track-animations track)
        kind       (unit-split-kind shape animations)
        by-units?  #(and (some? kind) (= kind (:split %)))
        splits     (filterv by-units? animations)
        animations (remove by-units? animations)
        entries    (filterv keys-entry? animations)
        animations (remove keys-entry? animations)
        track      (cond-> track
                     (and (seq entries) (some? shape))
                     (take-over-keys entries (rest-pose timeline objects shape-id) (:duration timeline)))
        keyframes  (:keyframes track)]
    (cond-> (if (or (empty? animations) (nil? shape))
              (dissoc track :animations)
              (let [origin     (position-origin timeline objects shape-id)
                    loops      (get track :loops #{})
                    animations (sort-by :start animations)
                    properties (into #{} (mapcat (comp animation-properties :type)) animations)
                    by-slot    (group-by keyframe-slot keyframes)

                    resolve
                    (fn [property]
                      ;; A looping property is unrolled first, its repeats being
                      ;; plain keyframes the animation can take over.
                      (let [own     (sort-keyframes (get by-slot [property nil]))
                            own     (cond-> own
                                      (and (seq own) (contains? loops property))
                                      (expand-property-loop (:duration timeline)))
                            base-at #(or (property-value-at own %)
                                         (rest-value shape property origin))
                            covers  (filter #(some #{property} (animation-properties (:type %))) animations)]
                        (resolve-property own covers property base-at)))]
                (-> (reduce #(update-slot-flag %1 :loops disj %2) track properties)
                    (dissoc :animations)
                    (assoc :keyframes
                           (sort-keyframes
                            (into (filterv #(not (contains? properties (:property %))) keyframes)
                                  (mapcat resolve)
                                  properties))))))
      (seq splits)
      (assoc :animations splits))))

(defn visible-track
  "`track` without its hidden keyframes and animations."
  [{:keys [hidden animations] :as track}]
  (cond-> (dissoc track :hidden)
    (seq hidden)
    (update :keyframes (partial filterv #(not (contains? hidden (slot-key (:property %) (:index %))))))

    (some :hidden animations)
    (update :animations (partial filterv (complement :hidden)))))

(defn link-rest
  "The value of `property` that `shape-id` of `objects` rests at in
  `timeline`, as its keyframes count it (see `rest-value`); its size for
  `:width` and `:height`."
  [timeline objects shape-id property]
  (let [shape (get objects shape-id)]
    (case property
      :width  (dm/get-in shape [:selrect :width] 0)
      :height (dm/get-in shape [:selrect :height] 0)
      (or (rest-value shape property (position-origin timeline objects shape-id)) 0))))

(defn- thinned
  "The fewest of `samples` (`[time value]`, by time) that linear
  keyframes through them pass within `tol` of all the others: the first
  and the last, and recursively the one missed most."
  [samples tol]
  (let [v     (vec samples)
        inner (fn inner [i j]
                (let [[ti vi] (nth v i)
                      [tj vj] (nth v j)
                      [k dev] (reduce (fn [[_ most :as acc] k]
                                        (let [[tk vk] (nth v k)
                                              f       (if (= ti tj) 0 (/ (- tk ti) (- tj ti)))
                                              miss    (mth/abs (- vk (+ vi (* f (- vj vi)))))]
                                          (if (> miss most) [k miss] acc)))
                                      [nil 0]
                                      (range (inc i) j))]
                  (if (and (some? k) (> dev tol))
                    (concat (inner i k) [k] (inner k j))
                    [])))]
    (if (<= (count v) 2)
      v
      (mapv v (concat [0] (inner 0 (dec (count v))) [(dec (count v))])))))

(def ^:private ranged-link-step
  "How often, ms, a link with a range takes the value of its source (see
  `ranged-row`)."
  (/ 1000 60))

(defn- ranged
  "The value `value` of the source of a link with a range (see
  `schema:link`) gives it: from the start of its `output` to its end as
  it goes through its `input`, along `easing`, within them when `clamp`
  (outside them on a straight line, else)."
  [{:keys [input output clamp easing]} value]
  (let [[a b] input
        [c d] output
        t     (if (mth/almost-zero? (- b a))
                (if (>= value a) 1 0)
                (/ (- value a) (- b a)))
        t     (if clamp (mth/clamp t 0 1) t)
        e     (if (<= 0 t 1) (easing-progress easing t) t)]
    (+ c (* (- d c) e))))

(defn- ranged-row
  "The keyframes of a link with a range (see `ranged`): the values of the
  source `row` (sorted, looping when `loops?`) mapped a `ranged-link-step`
  apart through `duration` and at its keyframes, thinned to linear ones
  within a five hundredth of the output, delayed."
  [row loops? duration {:keys [property output delay] :as link}]
  (let [value  (fn [t] (property-value-at row (if loops? (loop-time row t) t)))
        times  (-> (into (sorted-set duration)
                         (comp (map #(mth/round (* % ranged-link-step))) (take-while #(< % duration)))
                         (range))
                   (into (comp (map :time) (filter #(<= 0 % duration))) row)
                   vec)
        [c d]  output
        tol    (max 1e-3 (* 0.002 (mth/abs (- d c))))]
    (mapv (fn [[t v]]
            (make-keyframe {:time (+ t delay) :property property :value v :easing :linear}))
          (thinned (mapv (fn [t] [t (ranged link (value t))]) times) tol))))

(declare linked-row*)

(defn- linked-row
  "The keyframes `link` (with the defaults, see `links-of`) gives the
  property of `shape-id`: those of the source row as it plays in `tracks`,
  each value mapped (see `schema:link`) and its time delayed; one
  keyframe of where it rests and the offset for a source row with none,
  none when that is where it rests. A link with a range samples the
  source row (see `ranged-row`)."
  [timeline objects tracks shape-id {:keys [property source source-property] :as link}]
  (if (ranged-link? link)
    (let [row (sort-keyframes
               (filterv #(and (= source-property (:property %)) (nil? (:index %)))
                        (dm/get-in tracks [source :keyframes])))]
      (if (seq row)
        (ranged-row row
                    (contains? (dm/get-in tracks [source :loops] #{}) source-property)
                    (max 1 (or (:duration timeline) 0))
                    link)
        (let [value (ranged link (link-rest timeline objects source source-property))]
          (when-not (mth/almost-zero? (- value (link-rest timeline objects shape-id property)))
            [{:id (uuid/next) :property property :time 0 :value value}]))))
    (linked-row* timeline objects tracks shape-id link)))

(defn- linked-row*
  [timeline objects tracks shape-id {:keys [property source source-property factor offset delay]}]
  (let [source-rest (link-rest timeline objects source source-property)
        own-rest    (link-rest timeline objects shape-id property)
        mapped      #(+ own-rest (* factor (- % source-rest)) offset)
        row         (filterv #(and (= source-property (:property %)) (nil? (:index %)))
                             (dm/get-in tracks [source :keyframes]))]
    (if (seq row)
      (mapv (fn [keyframe]
              ;; the handles of a motion path are offsets from the
              ;; value, which the map scales by the factor
              (-> keyframe
                  (dissoc :index :applied-tokens)
                  (d/update-when :path-in * factor)
                  (d/update-when :path-out * factor)
                  (assoc :property property
                         :value (mapped (:value keyframe))
                         :time (+ (:time keyframe) delay))))
            row)
      (when-not (mth/almost-zero? offset)
        [{:id (uuid/next) :property property :time 0 :value (mapped source-rest)}]))))

(defn- link-order
  "The links of `timeline` as `[shape-id link]` (with the defaults, see
  `links-of`), those whose source rows are linked themselves after them,
  but those linked in a cycle (through the rows of their sources), which
  link nothing."
  [timeline]
  (let [links  (into [] (mapcat (fn [id] (map #(vector id %) (links-of timeline id))))
                     (keys (:tracks timeline)))
        linked (into #{} (map (fn [[id link]] [id (:property link)])) links)
        after  (fn [[_ link]] [(:source link) (:source-property link)])]
    (loop [order [] done #{} left links]
      (let [ready (filter #(let [source (after %)]
                             (or (not (contains? linked source)) (contains? done source)))
                          left)]
        (if (empty? ready)
          order
          (recur (into order ready)
                 (into done (map (fn [[id link]] [id (:property link)])) ready)
                 (remove (set ready) left)))))))

(defn- played-links
  "The links of `timeline` that play (see `link-order`), as `[shape-id
  link]`, in the order they play: but those to a layer gone from
  `objects` and those linked in a cycle, which link nothing."
  [timeline objects]
  (filter (fn [[_ link]] (contains? objects (:source link))) (link-order timeline)))

(defn played-link-slots
  "`#{[shape-id property]}` of the properties of `timeline` a link plays
  (see `played-links`): their own keyframes do not play."
  [timeline objects]
  (into #{} (map (fn [[id link]] [id (:property link)])) (played-links timeline objects)))

(defn- play-links
  "`timeline` (with its tracks as they play) with each linked property
  playing its source (see `schema:link`, `linked-row`): in place of its
  own keyframes, looping where its source loops; the links that play (see
  `played-links`)."
  [timeline objects]
  (if-not (some (comp seq :links) (vals (:tracks timeline)))
    timeline
    (assoc timeline :tracks
           (reduce
            (fn [tracks [id link]]
              (let [property (:property link)
                    row      (linked-row timeline objects tracks id link)
                    ;; a range samples the source through the duration
                    loops?   (and (not (ranged-link? link))
                                  (contains? (dm/get-in tracks [(:source link) :loops] #{})
                                             (:source-property link)))]
                (update tracks id
                        (fn [track]
                          (-> track
                              (update :keyframes
                                      #(sort-keyframes
                                        (into (filterv (fn [k] (not= property (:property k))) %)
                                              row)))
                              (update :loops (fnil (if loops? conj disj) #{}) property))))))
            (:tracks timeline)
            (played-links timeline objects)))))

(defn- wiggle-step
  "How often, ms, a wiggle takes a value (see `wiggled-row`): ten times
  each of its fastest shakes (those of its last octave), 30 to 120 times a
  second."
  [{:keys [frequency octaves]}]
  (let [fastest (* frequency (mth/pow 2 (dec octaves)))]
    (mth/clamp (/ 1000 (* 10 fastest)) (/ 1000 120) (/ 1000 30))))

(defn- wiggle-span
  "`[start end]`, ms, that `wiggle` shakes of a timeline `duration` ms
  long; nil when none of it."
  [{:keys [start end]} duration]
  (let [s (mth/clamp start 0 duration)
        e (mth/clamp (or end duration) 0 duration)]
    (when (< s e) [s e])))

(defn- wiggle-noise
  "The shake of `wiggle` at `time` ms of a timeline `duration` ms long, in
  [-1, 1], as the noise of `seed` goes: repeating over the duration when
  `periodic?`, in a whole number of shakes then."
  [{:keys [frequency octaves]} seed time duration periodic?]
  (if periodic?
    (let [cycles (max 1 (mth/round (* frequency (/ duration 1000))))]
      (noise/fractal seed (* cycles (/ time duration)) octaves cycles))
    (noise/fractal seed (* frequency (/ time 1000)) octaves)))

(defn- wiggle-envelope
  "How much of its shake a wiggle over `[s e]` plays at `time`: none at
  either end and outside, all once `ramp` ms in and until `ramp` ms
  before the end."
  [s e ramp time]
  (if (or (<= time s) (>= time e))
    0
    (min 1 (/ (- time s) ramp) (/ (- e time) ramp))))

(defn- wiggled-value
  "`value` of `property` kept to what the property can be."
  [property value]
  (case property
    :opacity (mth/clamp value 0 1)
    (:blur :width :height) (max 0 value)
    value))

(defn- wiggled-row
  "The keyframes of `property` shaken by `wiggle` (with the defaults, see
  `wiggles-of`) as the noise of `seed` goes, over its own (time-sorted,
  unrolled) keyframes `row`, or over `at-rest` without any: those keyframes
  before and after the span of the wiggle; between them, from the
  keyframe before its start to the one after its end, a value every
  `wiggle-step` and at its keyframes, the row's value and the shake,
  thinned to linear keyframes within a hundredth of the amplitude (60
  times a second within a thousandth around the span). The
  keyframes that open and close it keep the curves on their other side.
  Over the whole of a looping timeline without a fade it shakes the same
  at the end as at the start, so the loop does not jump. Nil when it
  shakes nothing of the timeline, `duration` ms long."
  [row at-rest property wiggle seed duration loop?]
  (when-let [[s e] (some->> (wiggle-span wiggle duration)
                            (mapv #(mth/round %)))]
    (let [{:keys [amplitude fade]} wiggle
          step      (wiggle-step wiggle)
          periodic? (and loop? (zero? s) (= e duration) (zero? fade))
          times     (map :time row)
          lo        (if periodic? 0 (or (some->> times (filter #(<= % s)) seq (reduce max)) s))
          hi        (if periodic? duration (or (some->> times (filter #(>= % e)) seq (reduce min)) e))
          ramp      (max fade step)
          base      (if (seq row) #(property-value-at row %) (constantly at-rest))
          shake     (fn [t] (if periodic? 1 (wiggle-envelope s e ramp t)))
          value     (fn [t]
                      (wiggled-value property
                                     (+ (base t) (* (shake t) amplitude (wiggle-noise wiggle seed t duration periodic?)))))
          ;; around the span, the row as it was, finer: 60 times a second
          ;; and a thousandth of a unit
          part      (fn [from to step tol]
                      (-> (into (sorted-set from to)
                                (comp (map #(mth/round (+ from (* % step)))) (take-while #(< % to)))
                                (range))
                          (into (filter #(< from % to)) times)
                          (->> (mapv (fn [t] [t (value t)])))
                          (thinned tol)))
          samples   (cond-> []
                      (< lo s) (into (butlast (part lo s ranged-link-step 1e-3)))
                      :always  (into (part s e step (max 1e-4 (* 0.01 amplitude))))
                      (< e hi) (into (rest (part e hi ranged-link-step 1e-3))))
          own-at    (fn [t] (when-not periodic? (d/seek #(= t (:time %)) row)))
          sampled   (mapv (fn [[t v]]
                            (let [own (own-at t)]
                              (cond
                                ;; the curve coming into the span stays, the
                                ;; shake goes on linear
                                (and (some? own) (= t lo) (not= lo hi))
                                (-> own
                                    (assoc :easing :linear)
                                    (dissoc :path-out :interpolation :applied-tokens))

                                ;; and the one going out of it
                                (and (some? own) (= t hi))
                                (dissoc own :path-in)

                                :else
                                (make-keyframe {:time t :property property :value v :easing :linear}))))
                          samples)]
      (-> (if periodic? [] (filterv #(< (:time %) lo) row))
          (into sampled)
          (into (if periodic? [] (filterv #(> (:time %) hi) row)))))))

(defn- play-path-follows
  "`timeline` (with its tracks as they play) without the position
  keyframes and the links on x and y of the layers that ride a path of
  `objects` (see `schema:path-follow`): the path places them (see
  `app.common.types.animation-follow/timeline->modif-tree`), their
  wiggles shake them around it; and without the keyframes of a progress
  along a path where there is none to ride."
  [timeline objects]
  (let [progress? #(= :path-progress (:property %))
        position? #(and (contains? #{:x :y} (:property %)) (nil? (:index %)))]
    (if-not (some #(or (some? (:path-follow %)) (some progress? (:keyframes %))) (vals (:tracks timeline)))
      timeline
      (update timeline :tracks
              (fn [tracks]
                (reduce-kv (fn [tracks id track]
                             (cond
                               (contains? objects (dm/get-in track [:path-follow :path]))
                               (assoc tracks id (-> track
                                                    (update :keyframes (partial filterv (complement position?)))
                                                    (d/update-when :loops disj :x :y)
                                                    (unplaced-links)))

                               (some progress? (:keyframes track))
                               (assoc tracks id (update track :keyframes (partial filterv (complement progress?))))

                               :else
                               tracks))
                           tracks
                           tracks))))))

(defn- play-wiggles
  "`timeline` (with its tracks as they play) with each wiggled row shaken
  (see `schema:wiggle`, `wiggled-row`): on top of what it plays, its own
  keyframes, a preset or a link, or of where it rests; a looping row
  unrolled through the duration first, and looping no more. The two rows
  of a position shake each their own way, those of a scale together. The
  wiggles go from the tracks once played, so that the timeline resolved
  again plays them once."
  [timeline objects]
  (if-not (some (comp seq :wiggles) (vals (:tracks timeline)))
    timeline
    (let [duration (max 1 (or (:duration timeline) 0))
          loop?    (= :loop (playback-mode timeline))

          shake-slot
          (fn [id wiggle track [k property]]
            (let [own?  #(and (= property (:property %)) (nil? (:index %)))
                  row   (sort-keyframes (filterv own? (:keyframes track)))
                  row   (cond-> row
                          (and (seq row) (contains? (get track :loops #{}) property))
                          (expand-property-loop duration))
                  seed  (+ (:seed wiggle) (if (= :position (:property wiggle)) k 0))
                  shook (wiggled-row row (link-rest timeline objects id property) property wiggle seed duration loop?)]
              (if (some? shook)
                (-> track
                    (assoc :keyframes (sort-keyframes (into (filterv (complement own?) (:keyframes track)) shook)))
                    (update :loops (fnil disj #{}) property))
                track)))]
      (assoc timeline :tracks
             (reduce-kv
              (fn [tracks id track]
                (if (and (seq (:wiggles track)) (contains? objects id))
                  (assoc tracks id
                         ;; played into its keyframes, so that resolving it
                         ;; again (the exports do) shakes it no more
                         (dissoc (reduce (fn [track wiggle]
                                           (reduce (partial shake-slot id wiggle)
                                                   track
                                                   (map-indexed vector (wiggle-slots (:property wiggle)))))
                                         track
                                         (map #(merge wiggle-defaults %) (:wiggles track)))
                                 :wiggles))
                  tracks))
              (:tracks timeline)
              (:tracks timeline))))))

(def ^:private cast-shadow-step
  "How often, ms, the shadows a turning light casts take a value (see
  `play-cast-shadows`)."
  (/ 1000 30))

(def ^:private cast-shadow-tolerance
  "How far, px, the keyframes of a cast shadow may miss it."
  0.1)

(defn- cast-shadow-rows
  "The offset rows of the shadow `index` of a layer, `shadow` as it rests,
  as the light whose angle is `angle` (a function of a time) casts it at
  `times`: linear keyframes, thinned."
  [shadow index angle times]
  (let [poses (mapv (fn [t] [t (gtl/cast-shadow {:angle (angle t)} shadow)]) times)
        row   (fn [property key]
                (for [[t v] (thinned (mapv (fn [[t pose]] [t (get pose key)]) poses) cast-shadow-tolerance)]
                  (make-keyframe {:time t :property property :index index :value v :easing :linear})))]
    (concat (row :shadow-offset-x :offset-x) (row :shadow-offset-y :offset-y))))

(def ^:private group-trim-step
  "How often, ms, the layers of a group whose trim draws them in turn take
  a value (see `play-group-trims`)."
  (/ 1000 60))

(defn- trim-layers
  "The layers of the group `id` of `objects` its trim draws, as deep as
  they go, the topmost first: those with strokes, but the hidden ones."
  [objects id]
  (into []
        (mapcat (fn [child-id]
                  (let [child (get objects child-id)]
                    (cond
                      (or (nil? child) (:hidden child))  []
                      (= :group (:type child))           (trim-layers objects child-id)
                      (d/not-empty? (:strokes child))    [child-id]
                      :else                              []))))
        (reverse (:shapes (get objects id)))))

(defn- turn-share
  "The trim `[start end offset]` of a layer whose outline is the part from
  `a` to `b` (shares of their joined length) of the layers a trim `s` `e`
  `o` of their group draws in turn: its share of the part the trim draws
  of them as one outline, as a single layer's trim draws it (from `(s +
  o) mod 1`, as long as `e − s`, going on from the start past the end),
  always as from its offset, as long as its end: `[0 length from]`, so
  that its values go on smoothly from one time to the next. A layer
  holding both ends of that part draws them as one part of its own that
  goes on past its end. A layer it does not reach: `[0 0 nil]`."
  [a b s e o]
  (let [s   (mth/clamp s 0 1)
        e   (mth/clamp e 0 1)
        len (- e s)]
    (if (<= len 0)
      [0 0 nil]
      (let [from  (mod (+ s o) 1)
            to    (+ from len)
            local #(/ (- % a) (- b a))
            piece (fn [lo hi]
                    (let [lo (max lo a) hi (min hi b)]
                      (when (< lo hi) [(local lo) (local hi)])))
            tail  (piece from (min to 1))
            head  (when (> to 1) (piece 0 (- to 1)))]
        (cond
          (and tail head) [0 (+ (second head) (- 1 (first tail))) (first tail)]
          (some? tail)    [0 (- (second tail) (first tail)) (first tail)]
          (some? head)    [0 (- (second head) (first head)) (first head)]
          :else           [0 0 nil])))))

(defn- unwrapped-offsets
  "`offsets` (shares, nil where a layer draws nothing) as a row that goes
  on smoothly: a nil takes the offset next to it, and each one the turn
  (a whole number more or less) nearest the one before, which draws the
  same (see `turn-share`)."
  [offsets]
  (let [first-set (or (d/seek some? offsets) 0)]
    (first
     (reduce (fn [[out prev] o]
               (let [o (if (some? o) (+ o (mth/round (- prev o))) prev)]
                 [(conj out o) o]))
             [[] first-set]
             offsets))))

(defn- in-turn-rows
  "The trim rows of the layers `ids` of `objects` that the trim `rows` (by
  property, sorted, looping where `loops` says) of their group draws one
  after another through `duration`, as if their outlines made one (see
  `turn-share`): each takes its share of the length of them all, sampled
  `group-trim-step` apart, thinned."
  [objects ids rows loops duration]
  (let [lengths (mapv #(max 1e-6 (gtl/outline-length (get objects %))) ids)
        total   (reduce + lengths)
        starts  (vec (reductions + 0 lengths))
        value   (fn [property t]
                  (if-let [row (get rows property)]
                    (property-value-at row (if (contains? loops property) (loop-time row t) t))
                    (get trim-properties property)))
        times   (-> (into (sorted-set duration)
                          (comp (map #(mth/round (* % group-trim-step))) (take-while #(< % duration)))
                          (range))
                    (into (comp (mapcat val) (map :time) (filter #(<= 0 % duration))) rows)
                    vec)
        samples (mapv (fn [t] [t (value :trim-start t) (value :trim-end t) (value :trim-offset t)]) times)]
    (into {}
          (map-indexed
           (fn [i id]
             (let [a         (/ (nth starts i) total)
                   b         (/ (+ (nth starts i) (nth lengths i)) total)
                   shares    (mapv (fn [[t s e o]] [t (turn-share a b s e o)]) samples)
                   offsets   (unwrapped-offsets (mapv (comp #(nth % 2) second) shares))
                   unwrapped (mapv (fn [[t share] o] [t (assoc share 2 o)]) shares offsets)
                   row       (fn [property k]
                               (for [[t v] (thinned (mapv (fn [[t share]] [t (nth share k)]) unwrapped) 0.002)]
                                 (make-keyframe {:time t :property property :value v :easing :linear})))]
               [id (concat (row :trim-start 0) (row :trim-end 1) (row :trim-offset 2))])))
          ids)))

(defn- depth
  "How many layers `id` of `objects` is in."
  [objects id]
  (loop [id id n 0]
    (let [parent (dm/get-in objects [id :parent-id])]
      (if (or (nil? parent) (= parent id) (= parent uuid/zero))
        n
        (recur parent (inc n))))))

(defn- play-group-trims
  "`timeline` (with its tracks as they play) with the trim of each group
  drawing the layers in it (see `trim-layers`): in place of their own
  trims, its rows all at once (`:together`, see `trim-mode-of`), or
  one after another along their lengths (`:in-turn`, sampled). In a
  group in a trimmed group the nearest one's trim draws them. A group
  draws nothing itself: its own trim rows go to `:group-trims` of its
  track, which no renderer reads (see `shown-values`)."
  [timeline objects]
  (let [groups (->> (:tracks timeline)
                    (keep (fn [[id track]]
                            (when (and (= :group (dm/get-in objects [id :type]))
                                       (some trim-keyframe? (:keyframes track)))
                              id)))
                    ;; the outer ones first: an inner one draws its layers
                    (sort-by #(depth objects %)))]
    (if (empty? groups)
      timeline
      (reduce
       (fn [timeline group-id]
         (let [track    (get-in timeline [:tracks group-id])
               trim?    trim-keyframe?
               rows     (into {} (map (fn [[p kfs]] [p (sort-keyframes kfs)]))
                              (group-by :property (filter trim? (:keyframes track))))
               loops    (into #{} (filter trim-properties) (:loops track #{}))
               ids      (trim-layers objects group-id)
               mode     (or (:trim-mode track) :together)
               own-rows (if (= :in-turn mode)
                          (in-turn-rows objects ids rows loops (max 1 (or (:duration timeline) 0)))
                          (zipmap ids (repeat (into [] (comp (mapcat val) (map #(assoc % :id (uuid/next)))) rows))))
               timeline (update-in timeline [:tracks group-id]
                                   (fn [track]
                                     (-> track
                                         (assoc :group-trims {:keyframes (filterv trim? (:keyframes track))
                                                              :loops loops})
                                         (update :keyframes #(filterv (complement trim?) %))
                                         (d/update-when :loops #(into #{} (remove trim-properties) %)))))]
           (reduce (fn [timeline id]
                     (update-in timeline [:tracks id]
                                (fn [track]
                                  (-> (or track {:shape-id id :keyframes []})
                                      (update :keyframes #(sort-keyframes (into (filterv (complement trim?) %) (get own-rows id))))
                                      ;; all at once, they loop as the group does
                                      (update :loops (fn [l]
                                                       (let [l (into #{} (remove trim-properties) (or l #{}))]
                                                         (if (= :in-turn mode) l (into l loops)))))))))
                   timeline
                   ids)))
       timeline
       groups))))

(defn shown-values
  "`{id {property value}}` of the layers `ids` at `time` as the Design
  tab, the dock and the plugin API show them: as `resolved` (see
  `resolve-animations`) plays them, but the trim of a group, which plays
  on the layers in it (see `play-group-trims`): its own rows."
  [resolved ids time]
  (let [values (values-at (update resolved :tracks select-keys ids) time)]
    (reduce (fn [values id]
              (if-let [own (dm/get-in resolved [:tracks id :group-trims])]
                (update values id merge
                        (get (values-at (assoc resolved :tracks {id (assoc own :shape-id id)}) time) id))
                values))
            values
            ids)))

(defn- play-cast-shadows
  "`timeline` (with its tracks as they play) with the shadows of the
  layers of each board whose light casts them (`:shadows` of its
  `:light`, see `gtl/cast-shadow`) turning with the light as its angle
  plays: in place of their own offset rows, a value each
  `cast-shadow-step`. The shadows as they rest are cast by the light at
  rest (the Design tab and the plugin API turn them)."
  [timeline objects]
  (let [boards (keep (fn [[id track]]
                       (let [board (get objects id)
                             row   (filterv #(= :light-angle (:property %)) (:keyframes track))]
                         (when (and (= :frame (:type board)) (true? (dm/get-in board [:light :shadows])) (seq row))
                           [id (sort-keyframes row) (contains? (:loops track #{}) :light-angle)])))
                     (:tracks timeline))]
    (if (empty? boards)
      timeline
      (let [duration (max 1 (or (:duration timeline) 0))
            ;; whole ms, as keyframes take them
            times    (-> (into [] (comp (map #(mth/round (* % cast-shadow-step))) (take-while #(< % duration)))
                               (range))
                         (conj duration))]
        (reduce
         (fn [timeline [board-id row loops?]]
           (let [angle (fn [t] (property-value-at row (if loops? (loop-time row t) t)))]
             (reduce
              (fn [timeline layer]
                (let [cast (into []
                                 (comp (map-indexed vector)
                                       (remove (fn [[_ shadow]] (:hidden shadow)))
                                       (map (fn [[index shadow]] [index (cast-shadow-rows shadow index angle times)])))
                                 (:shadow layer))
                      cast-at (into #{} (map first) cast)]
                  (if (empty? cast)
                    timeline
                    (update-in timeline [:tracks (:id layer)]
                               (fn [track]
                                 (-> (or track {:shape-id (:id layer) :keyframes []})
                                     (update :keyframes
                                             (fn [keyframes]
                                               (sort-keyframes
                                                (into (filterv #(not (and (contains? #{:shadow-offset-x :shadow-offset-y} (:property %))
                                                                          (contains? cast-at (:index %))))
                                                               keyframes)
                                                      (mapcat second cast)))))))))))
              timeline
              (filter #(and (= board-id (:frame-id %)) (not= board-id (:id %)) (seq (:shadow %)))
                      (vals objects)))))
         timeline
         boards)))))

(defn- resolve-animations*
  [timeline objects]
  (match-outlines
   (play-cast-shadows
    (play-group-trims
     (play-wiggles
      (play-links
       (play-path-follows
        (if (some #(or (seq (:animations %)) (seq (:hidden %))) (vals (:tracks timeline)))
          (update timeline :tracks
                  (fn [tracks]
                    (reduce-kv (fn [tracks shape-id track]
                                 (let [track (resolve-track timeline objects shape-id (visible-track track))]
                                   ;; Nothing left to play once all of it is hidden;
                                   ;; a track that follows, reaches, rides or holds
                                   ;; the pivot others turn around plays still.
                                   (if (and (empty? (:keyframes track)) (empty? (:animations track))
                                            (nil? (:follow track)) (nil? (:ik track)) (nil? (:origin track))
                                            (empty? (:links track)) (empty? (:wiggles track))
                                            (nil? (:path-follow track)))
                                     (dissoc tracks shape-id)
                                     (assoc tracks shape-id track))))
                               tracks
                               tracks)))
          timeline)
        objects)
       objects)
      objects)
     objects)
    objects)))

;; The timelines `resolve-animations` gave, `[objects resolved]` by
;; timeline, gone with a timeline no longer read: every frame of the
;; playback and every sample of an export reads the same timeline over the
;; same objects, and links, cast shadows and group trims sample whole rows.
#?(:cljs
   (defonce ^:private resolved-cache
     (js/WeakMap.)))

(defn resolve-animations
  "Return `timeline` as it plays: its hidden rows left out and its preset
  animations turned into the keyframes they stand for, but the split
  animations that play the units of a text one by one, which stay the
  `:animations` of its track (see `text-unit-entries`), and the outlines
  of a path matched to morph into each other (see `match-outlines`); its
  links played (see `play-links`), the trims of groups passed to what
  they hold (see `play-group-trims`) and the shadows a turning light
  casts (see `play-cast-shadows`).
  Everything that reads keyframes uses it: the preview, the playback and
  the exports. In the browser the same as last time while `timeline` and
  `objects` are."
  [timeline objects]
  #?(:cljs
     (if (map? timeline)
       (let [[objs resolved] (.get resolved-cache timeline)]
         (if (and (some? resolved) (identical? objs objects))
           resolved
           (let [resolved (resolve-animations* timeline objects)]
             (.set resolved-cache timeline [objects resolved])
             resolved)))
       (resolve-animations* timeline objects))
     :clj
     (resolve-animations* timeline objects)))

(def ^:private unit-rest
  "The values of a unit of a text at rest, where the text lays it out,
  which the effects of its split animations start from: `:rotate-x` and
  `:rotate-y` turn it in 3D about its middle, as a layer tilts (see
  `app.common.geom.tilt`)."
  {:x 0 :y 0 :rotation 0 :scale-x 1 :scale-y 1 :opacity 1 :blur 0 :rotate-x 0 :rotate-y 0})

(defn- resolve-unit
  "`{property keyframes}` of a unit of a text playing `animations`, the
  ones its split animations give it (see `tu/unit-animations`), from its
  rest values, the later one taking over where two overlap, as on a layer
  (see `resolve-property`)."
  [animations]
  (let [animations (sort-by :start animations)]
    (into {}
          (map (fn [property]
                 (let [covers (filter #(some #{property} (animation-properties (:type %))) animations)]
                   [property (resolve-property [] covers property (constantly (get unit-rest property)))])))
          (into #{} (mapcat (comp animation-properties :type)) animations))))

(defn- unit-entry
  "The entry of a unit, `base` (its kind and place, see `unit-plans`),
  with `keyframes` (see `resolve-unit`) at `time`, or nil when it is at
  rest then."
  [base keyframes time]
  (let [value    (fn [property]
                   (if-let [keyframes (get keyframes property)]
                     (property-value-at keyframes time)
                     (get unit-rest property)))
        x        (value :x)
        y        (value :y)
        rotation (value :rotation)
        scale-x  (value :scale-x)
        scale-y  (value :scale-y)
        opacity  (value :opacity)
        blur     (value :blur)
        rotate-x (value :rotate-x)
        rotate-y (value :rotate-y)]
    (when-not (and (== x 0) (== y 0) (== rotation 0) (== scale-x 1) (== scale-y 1) (== opacity 1)
                   (== blur 0) (== rotate-x 0) (== rotate-y 0))
      (assoc base :dx x :dy y :rotation rotation :scale-x scale-x :scale-y scale-y :opacity opacity
             :blur blur :rotate-x rotate-x :rotate-y rotate-y))))

(defrecord UnitPlan [base keyframes from to before after])

(defn- unit-plan
  "How the unit `base` plays the unit animations `animations` (see
  `tu/unit-animations`): its keyframes (see `resolve-unit`), from when to
  when they change it, and the entries it holds before and after, so a
  frame only works out the units on their way (see `text-unit-entries`)."
  [base animations]
  (let [keyframes (resolve-unit animations)
        times     (into [] (comp (mapcat val) (map :time)) keyframes)]
    (if (empty? times)
      (UnitPlan. base keyframes 0 0 nil nil)
      (let [from (reduce min times)
            to   (reduce max times)]
        (UnitPlan. base keyframes from to (unit-entry base keyframes from) (unit-entry base keyframes to))))))

(defonce ^:private unit-plans-cache
  (atom {}))

(def ^:private unit-plans-cache-size
  "The most texts whose unit plans are kept (see `unit-plans`)."
  256)

(defn- unit-plans
  "The plans (see `unit-plan`) of the units of `kind` of the text
  `shape-id` playing its split `animations`, in unit order: `units`, as
  `tu/units` gives them, for characters and words, `n` lines for lines.
  Kept, one entry per text, until its animations or its units change."
  [shape-id kind units n animations]
  (let [entry (get @unit-plans-cache shape-id)]
    (if (and (= kind (:kind entry))
             (= n (:n entry))
             (= units (:units entry))
             (= animations (:animations entry)))
      (:plans entry)
      (let [by-animation (mapv #(tu/unit-animations % n) animations)
            bases        (if (= :line kind)
                           (mapv (fn [index] {:kind :line :index index :line-count n}) (range n))
                           (mapv (fn [[paragraph start end]]
                                   {:kind kind :paragraph paragraph :start start :end end})
                                 units))
            plans        (mapv (fn [index base]
                                 (unit-plan base (map #(nth % index) by-animation)))
                               (range n)
                               bases)]
        (swap! unit-plans-cache
               (fn [cache]
                 (-> (if (or (contains? cache shape-id) (< (count cache) unit-plans-cache-size))
                       cache
                       {})
                     (assoc shape-id {:kind kind :n n :units units :animations animations :plans plans}))))
        plans))))

(defn text-unit-entries
  "`{shape-id entries}` for every text of `timeline` with split
  animations that play its units one by one (see `unit-split-kind`): the
  units off their rest pose at `time`, as render-wasm poses them (see
  `app.common.render-wasm.serializers.text-units`), `[]` when none is.
  Several split animations of a unit play together, as on a layer. A
  track with a `:split-clock`, the settings of a timeline, plays them at
  the time of that clock (see `playback-time`): the one of the component
  copy it comes from."
  [timeline objects time]
  (reduce-kv
   (fn [result shape-id track]
     (let [shape      (get objects shape-id)
           animations (track-animations track)
           kind       (unit-split-kind shape animations)]
       (if (nil? kind)
         result
         (let [n     (tu/unit-count shape kind)
               units (when (not= :line kind) (tu/units shape kind))
               plans (unit-plans shape-id kind units n (filterv #(= kind (:split %)) animations))
               time  (if-let [clock (:split-clock track)] (playback-time clock time) time)]
           (assoc result shape-id
                  (into []
                        (keep (fn [plan]
                                (cond
                                  (<= time (:from plan)) (:before plan)
                                  (>= time (:to plan))   (:after plan)
                                  :else                  (unit-entry (:base plan) (:keyframes plan) time))))
                        plans))))))
   {}
   (:tracks timeline)))

(defn unit-timelines
  "The units of the texts of `timeline` (as it plays, see
  `resolve-animations`, its copies' tracks too, see
  `app.common.logic.timelines/with-instance-tracks`) whose split
  animations play them one by one (see `unit-split-kind`), as timelines
  of the settings of `timeline`: `{text-id {:kind :n :ids :bases
  :timeline}}`, `:ids` the ids of the tracks of the units in their
  timeline (`[text-id k]`, which no shape has), in unit order, `:bases`
  where they are in the text (see `unit-plans`). Their keyframes are in
  the time of `timeline`, of `:x :y` offsets in px from where a unit
  rests, `:rotation` degrees, `:scale-x :scale-y` and `:opacity` factors
  and `:blur` px; the units of a track with a `:split-clock` (a copy)
  play on that clock, unrolled over `timeline` as its keyframes are, and
  loops are unrolled (see `expand-loops`). What the code and the markup
  exports play the units by (see `timeline->css`)."
  [timeline objects]
  (let [settings (select-keys timeline [:duration :playback :loop])]
    (reduce-kv
     (fn [result text-id track]
       (let [shape      (get objects text-id)
             animations (track-animations track)
             kind       (unit-split-kind shape animations)]
         (if (nil? kind)
           result
           (let [n      (tu/unit-count shape kind)
                 units  (when (not= :line kind) (tu/units shape kind))
                 plans  (unit-plans text-id kind units n (filterv #(= kind (:split %)) animations))
                 ids    (mapv #(vector text-id %) (range n))
                 tracks (zipmap ids
                                (map (fn [id plan]
                                       {:shape-id id
                                        :keyframes (sort-keyframes (into [] (mapcat val) (:keyframes plan)))})
                                     ids
                                     plans))
                 clock  (:split-clock track)
                 units  (assoc timeline :tracks tracks)
                 ;; on the clock of a copy, unrolled as its keyframes are
                 units  (if (nil? clock)
                          units
                          (let [own    (cond-> (merge units clock)
                                         (= :ping-pong (playback-mode (merge units clock)))
                                         (-> expand-springs expand-ping-pong))
                                period (:duration own)]
                            (merge (cond-> own
                                     (= :loop (playback-mode own))
                                     (update :tracks d/update-vals #(loop-track % period)))
                                   settings)))]
             (assoc result text-id {:kind kind
                                    :n n
                                    :ids ids
                                    :bases (mapv :base plans)
                                    :timeline (expand-loops units)})))))
     {}
     (:tracks timeline))))

(defn unit-shape
  "A shape for the unit `id` of a text of `timeline` (see
  `unit-timelines`) to play as a layer in the code and markup exports
  (see `frame-values`): at rest where the positions of its keyframes
  count from, so they are the offsets of the unit, unturned and of no
  size."
  [timeline objects id]
  (let [origin (position-origin timeline objects id)]
    {:id id
     :type :rect
     :selrect {:x (:x origin) :y (:y origin) :width 0 :height 0}
     :rotation 0}))

(defn split-animations?
  "Whether `timeline` plays a text of `objects` by its units (see
  `unit-split-kind`), from a preset or from an entry of a style use: what
  the markup exports play whole (see `flatten-splits`)."
  [timeline objects]
  (boolean
   (some (fn [[shape-id track]]
           (unit-split-kind (get objects shape-id) (track-animations track)))
         (:tracks timeline))))

(defn inside?
  "Whether the layer `id` of `objects` is in the layer `other`, through
  groups and boards."
  [objects id other]
  (loop [at (dm/get-in objects [id :parent-id]), depth 0]
    (cond
      (or (nil? at) (> depth 64)) false
      (= at other)                true
      (= at uuid/zero)            false
      :else                       (recur (dm/get-in objects [at :parent-id]) (inc depth)))))

(defn nested-layers?
  "Whether one of the layers `a` and `b` of `objects` is in the other:
  they move together already, and a follow between them would move one
  twice."
  [objects a b]
  (or (inside? objects a b) (inside? objects b a)))

(defn timeline->opacity
  "Compute `{shape-id opacity}` for every shape that animates opacity at
  `time` (opacity is applied as a transient style override, not a
  modifier)."
  [timeline time]
  (reduce-kv
   (fn [acc shape-id values]
     (if (contains? values :opacity)
       (assoc acc shape-id (:opacity values))
       acc))
   {}
   (values-at timeline time)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; RETARGETING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The animation of a layer goes onto another one where that one is:
;; keyframe positions, rotations and sizes are absolute, so they are
;; counted again from where the other layer rests.

(def schema:pose
  "Where a layer rests in the board of its timeline (see `rest-pose`)."
  [:map {:title "AnimationPose"}
   [:x ::sm/safe-number]
   [:y ::sm/safe-number]
   [:width ::sm/safe-number]
   [:height ::sm/safe-number]
   [:rotation ::sm/safe-number]
   [:rotate-x {:optional true} ::sm/safe-number]
   [:rotate-y {:optional true} ::sm/safe-number]
   [:translate-z {:optional true} ::sm/safe-number]])

(defn rest-pose
  "Where `shape-id` of `objects` rests in the board of `timeline`, as its
  keyframes count it: its position in the board (a board on the canvas,
  see `position-origin`), its size, its rotation and its tilt."
  [timeline objects shape-id]
  (let [shape   (get objects shape-id)
        origin  (position-origin timeline objects shape-id)
        selrect (:selrect shape)]
    {:x        (- (or (:x selrect) 0) (:x origin))
     :y        (- (or (:y selrect) 0) (:y origin))
     :width    (or (:width selrect) 0)
     :height   (or (:height selrect) 0)
     :rotation (or (:rotation shape) 0)
     :rotate-x (or (:rotate-x shape) 0)
     :rotate-y (or (:rotate-y shape) 0)
     :translate-z (or (:translate-z shape) 0)}))

(defn fits-keyframe?
  "Whether `shape` can show `keyframe`: it has the fill (of a text, that
  of its glyphs, see `paint-fills`), stroke or shadow slot the keyframe
  animates (in a flat colour for the colour and opacity of fills and
  strokes), and the radius, blur or strokes (for a trim) it animates.
  Position, size, rotation, scale and opacity fit any shape."
  [shape {:keys [property index]}]
  (case property
    :fill-color
    (boolean (solid-color-fill? (get (as-vec (paint-fills shape)) index)))

    ;; the opacity of any paint
    :fill-opacity
    (some? (get (as-vec (paint-fills shape)) index))

    :fill-gradient
    (gradient-fill? (get (as-vec (paint-fills shape)) index))

    :stroke-gradient
    (gradient-stroke? (get (as-vec (:strokes shape)) index))

    :stroke-color
    (boolean (solid-color-stroke? (get (as-vec (:strokes shape)) index)))

    :stroke-opacity
    (some? (get (as-vec (:strokes shape)) index))

    :stroke-width
    (some? (get (as-vec (:strokes shape)) index))

    (:stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left)
    (and (ctap/sided-shape? shape) (some? (get (as-vec (:strokes shape)) index)))

    (:stroke-dash :stroke-gap :stroke-dash-offset)
    (ctap/dashed-stroke? (get (as-vec (:strokes shape)) index))

    (:shadow-offset-x :shadow-offset-y :shadow-blur :shadow-spread :shadow-color :shadow-opacity)
    (some? (get (as-vec (:shadow shape)) index))

    (:r1 :r2 :r3 :r4)
    (ctsr/has-radius? shape)

    :blur
    (some? (:blur shape))

    :background-blur
    (some? (:background-blur shape))

    (:trim-start :trim-end :trim-offset)
    ;; a group trims the layers in it (see `play-group-trims`)
    (or (d/not-empty? (:strokes shape)) (= :group (:type shape)))

    (:perspective :perspective-x :perspective-y
                  :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll)
    (= :frame (:type shape))

    (:light-angle :light-height :light-ambient)
    (and (= :frame (:type shape)) (some? (:light shape)))

    (:depth-focus :depth-fade :depth-blur)
    (boolean (depth-cued? shape))

    (:font-size :letter-spacing :line-height :font-weight)
    (= :text (:type shape))

    (:layout-row-gap :layout-column-gap :layout-padding-top :layout-padding-right :layout-padding-bottom :layout-padding-left)
    (some? (:layout shape))

    :content
    (= :path (:type shape))

    true))

(def ^:private valid-gradient?
  (sm/lazy-validator clr/schema:gradient))

(defn keyframe-value-fits?
  "Whether the value of `keyframe` is of the kind its property takes: a
  hex colour for a colour, an outline (see `ctao/outline-fits?`) for the
  outline of a path, a gradient for a gradient fill or stroke, a finite
  number for the others."
  [{:keys [property value]}]
  (cond
    (color-property? property)    (clr/hex-color-string? value)
    (= :content property)         (ctao/outline-fits? value)
    (ctap/gradient-property? property) (valid-gradient? value)
    :else                         (mth/finite? value)))

(defn- relative-value
  "`value` of `property`, of a layer resting at `from`, for a layer
  resting at `to`: positions, rotation and tilt moved as far as `to` rests
  from `from`, sizes scaled as much as it is bigger (as the copies of a
  component take the animation of their main). Scales are factors
  already, and the other properties look the same on any layer."
  [property value from to]
  (let [ratio (fn [k]
                (let [base (get from k)]
                  (if (and (number? base) (pos? base)) (/ (double (get to k)) base) 1)))]
    (case property
      :x        (+ value (- (:x to) (:x from)))
      :y        (+ value (- (:y to) (:y from)))
      :rotation (+ value (- (:rotation to) (:rotation from)))
      :rotate-x (+ value (- (:rotate-x to 0) (:rotate-x from 0)))
      :rotate-y (+ value (- (:rotate-y to 0) (:rotate-y from 0)))
      :translate-z (+ value (- (:translate-z to 0) (:translate-z from 0)))
      :width    (* value (ratio :width))
      :height   (* value (ratio :height))
      value)))

(def ^:private neutral-pose
  "The pose the values of keyframe entries are counted from (see
  `schema:keys-entry`): positions, rotation and tilt from 0, sizes as
  factors of 1."
  {:x 0 :y 0 :rotation 0 :rotate-x 0 :rotate-y 0 :translate-z 0 :width 1 :height 1})

(defn keyframes->keys-entry
  "A keyframe entry (see `schema:keys-entry`) of `keyframes`, those of one
  row (property and index) of a layer resting at `pose` (see `rest-pose`):
  from the first one, as long as they last, their values relative to the
  layer (see `relative-value`), so that it plays on any layer from where
  that one rests, as a pasted animation does."
  [keyframes pose]
  (let [keyframes (sort-keyframes keyframes)
        {:keys [property index]} (first keyframes)
        start     (:time (first keyframes))]
    ;; made in the time of the entry, then put where the first one is,
    ;; before the start of the timeline too
    (-> (make-style-entry
         {:type :keys
          :property property
          :index index
          :start 0
          :duration (- (:time (peek keyframes)) start)
          :keyframes (mapv (fn [keyframe]
                             (-> keyframe
                                 (update :time - start)
                                 (update :value #(relative-value property % pose neutral-pose))))
                           keyframes)})
        (assoc :start start))))

(defn keys-entry-keyframes
  "The keyframes the keyframe entry `entry` (in the time of a track, see
  `expand-style`) gives a layer resting at `pose` (see `rest-pose`): from
  its start, their values the layer's own (see `relative-value`)."
  [{:keys [property index start keyframes]} pose]
  (mapv (fn [keyframe]
          (make-keyframe (assoc keyframe
                                :time (+ start (:time keyframe))
                                :property property
                                :index index
                                :value (relative-value property (:value keyframe) neutral-pose pose))))
        keyframes))

(defn retarget-track
  "`track`, of a layer resting at `from` (see `rest-pose`), for the shape
  `target` resting at `to`: its positions and rotation counted from where
  `target` rests and its sizes scaled to it (see `relative-value`), or
  its values as they are with `exact?`; its outlines (see `ctao/outline->content`)
  scale to the box of `target`, or keep their size with `exact?`. The
  keyframes `target` cannot
  show (see `fits-keyframe?`) are left out, and so are the split presets
  (see `schema:preset-animation`) when it is no text; a style use goes
  whole, with all its entries. The track gets new keyframe and animation
  ids and keeps the loops of the rows left and its pivot; nothing in it
  is hidden or locked. `{:track :skipped}`, `:skipped` being the number
  of keyframes and presets left out."
  [track from target to & {:keys [exact?]}]
  (let [keyframes  (:keyframes track)
        fits       (filterv #(fits-keyframe? target %) keyframes)
        animations (:animations track)
        kept       (if (= :text (:type target))
                     animations
                     (filterv #(or (style-use? %) (nil? (:split %))) animations))

        retarget
        (fn [{:keys [property] :as keyframe}]
          (make-keyframe
           (cond-> (dissoc keyframe :id)
             (not exact?) (update :value #(relative-value property % from to)))))

        outlines? (some #(= :content (:property %)) fits)

        track
        (-> track
            (assoc :shape-id (:id target))
            (assoc :keyframes (sort-keyframes (mapv retarget fits)))
            (dissoc :hidden :locked :animations)
            (cond-> (not outlines?) (dissoc :outline-box))
            ;; with their size: made for the box of the target as they
            ;; are; else scaled with it
            (cond-> (and outlines? exact?)
              (assoc :outline-box (ctao/outline-box target)))
            (cond-> (seq kept)
              (assoc :animations (mapv #(make-animation (dissoc % :id :hidden :locked)) kept)))
            (prune-slot-flags))]
    {:track track
     :skipped (+ (- (count keyframes) (count fits))
                 (- (count animations) (count kept)))}))

(def ^:private pivot-properties
  "The properties that scale, resize, turn or tilt a layer around its
  pivot (the `:origin` of its track)."
  #{:rotation :rotate-x :rotate-y :scale-x :scale-y :width :height})

(defn- pivot-motion?
  "Whether `track` scales, resizes or turns its layer: what its pivot is
  the centre of. A style use does when one of its entries does, a preset
  or a keyframe entry."
  [{:keys [keyframes animations]}]
  (boolean (or (some #(contains? pivot-properties (:property %)) keyframes)
               (some #(if (keys-entry? %)
                        (contains? pivot-properties (:property %))
                        (contains? #{:scale :rotate :flip-x :flip-y} (:type %)))
                     (expand-uses animations)))))

(defn- merge-animation
  "Add `animation` (see `make-animation`) to the track of `shape-id`, in
  place of the one it has of the same type and direction (for a style
  use, of the same style) starting at the same time, as a keyframe takes
  the place of the one of its row at the same time (see `add-keyframe`);
  that one keeps its row. A locked one stays, and `animation` is left
  out."
  [timeline shape-id animation]
  (let [{:keys [type direction start style-ref-id] :as animation} (make-animation animation)

        animations (dm/get-in timeline [:tracks shape-id :animations])
        index      (d/index-of-pred animations #(and (= type (:type %))
                                                     (= direction (:direction %))
                                                     (= start (:start %))
                                                     (= style-ref-id (:style-ref-id %))))]
    (cond
      (nil? index)
      (add-animation timeline shape-id animation)

      (:locked (nth animations index))
      timeline

      :else
      (-> timeline
          (assoc-in [:tracks shape-id :animations index] animation)
          (update :duration max (animation-end animation))))))

(defn- paste-track*
  "Paste `track` (see `retarget-track`) onto `shape-id` of `timeline`.
  `:replace` first removes the unlocked keyframes of the rows `track` has
  keyframes of and, when it has presets or style uses, the unlocked
  presets and uses of `shape-id`; `:merge` removes nothing. Either way a
  keyframe takes the place of the one of its row at the same time, a
  wiggle those that shake one of its rows (see `set-wiggle`), and a
  preset the one of the same type and direction starting at the same
  time (a use, the one of the same style; see `merge-animation`), so
  pasting twice at the same time leaves no doubles. Locked rows and
  presets stay, and take nothing. The rows of `track` loop as they did.
  Its pivot goes on when it scales, resizes or turns and `shape-id` does
  not anymore; otherwise `shape-id` keeps its own, so its own motion
  plays as before. The duration grows to fit it, the ends of its
  wiggles too. `{:timeline :pivot-kept?}`."
  [timeline shape-id track mode]
  (let [slots   (into #{} (map keyframe-slot) (:keyframes track))

        cleared
        (if (= mode :replace)
          (let [timeline (reduce (fn [timeline [property index]]
                                   (remove-property timeline shape-id property index))
                                 timeline
                                 slots)]
            (if (seq (:animations track))
              (reduce #(remove-animation %1 shape-id (:id %2))
                      timeline
                      (dm/get-in timeline [:tracks shape-id :animations]))
              timeline))
          timeline)

        own         (get-track cleared shape-id)
        locked      (get own :locked #{})
        pivot?      (pivot-motion? track)
        pivot-kept? (and pivot? (pivot-motion? own))
        end         (reduce max 0 (concat (track-times track) (keep :end (:wiggles track))))

        ;; outlines go into the box of the row they join (see
        ;; `ctao/outline->content`), a new row taking theirs
        box         (:outline-box own)
        keyframes   (cond-> (:keyframes track)
                      (and (some? box) (some? (:outline-box track)))
                      (ctao/rescale-outlines (:outline-box track) box))

        pasted
        (as-> cleared $
          (reduce #(add-keyframe %1 shape-id %2) $ keyframes)
          (cond-> $
            (and (nil? (dm/get-in $ [:tracks shape-id :outline-box])) (some? (:outline-box track)))
            (assoc-in [:tracks shape-id :outline-box] (:outline-box track)))
          (reduce #(merge-animation %1 shape-id %2) $ (:animations track))
          ;; its wiggles, each in place of those that shake one of its rows
          (reduce #(set-wiggle %1 shape-id %2) $ (:wiggles track))
          (reduce #(d/update-in-when %1 [:tracks shape-id] update-slot-flag :loops conj %2)
                  $
                  (remove locked (:loops track)))
          (cond-> $
            (and pivot? (not pivot-kept?))
            (set-track-origin shape-id
                              (dm/get-in track [:origin :x] 0.5)
                              (dm/get-in track [:origin :y] 0.5)))
          (update $ :duration max end))]
    {:timeline pasted
     :pivot-kept? pivot-kept?}))

(defn paste-track
  "Paste `track` (see `retarget-track`) onto `shape-id` of `timeline` as
  `paste-track*` does, `{:timeline :pivot-kept? :outlines-left-out}`: a
  merge whose outlines would take the row of `shape-id` past what it
  holds (see `ctao/outline-row-fits?`) leaves the outlines of `track`
  out, which `:outlines-left-out` counts, and pastes the rest."
  [timeline shape-id track mode]
  (let [pasted (paste-track* timeline shape-id track mode)]
    (if (ctao/outline-row-fits? (dm/get-in pasted [:timeline :tracks shape-id :keyframes]))
      (assoc pasted :outlines-left-out 0)
      (let [outline? #(= :content (:property %))]
        (-> (paste-track* timeline shape-id
                          (-> track
                              (update :keyframes #(filterv (complement outline?) %))
                              (dissoc :outline-box))
                          mode)
            (assoc :outlines-left-out (count (filter outline? (:keyframes track)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EDITS ON THE CANVAS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private edit-properties
  "Properties an edit of a shape records as keyframes. Scale stays a
  timeline value; width and height follow a resize."
  (into [:x :y :width :height :rotation :rotate-x :rotate-y :translate-z :opacity :r1 :r2 :r3 :r4
         :perspective :perspective-x :perspective-y]
        gtl/camera-attrs))

(def ^:private edit-absolute-properties
  "Properties an edit records as they end up, not as a change of the
  value shown."
  (into #{:opacity :width :height :r1 :r2 :r3 :r4 :perspective :perspective-x :perspective-y}
        gtl/camera-attrs))

(defn angle-delta
  "The turn from `from` to `to` degrees the short way round: a shape
  keeps its rotation within 0-360, so 350 to 10 is a turn of 20."
  [from to]
  (let [delta (mod (- to from) 360)]
    (if (> delta 180) (- delta 360) delta)))

(defn- close-value?
  [property old new]
  (cond
    (or (nil? old) (nil? new)) true
    (or (color-property? property) (ctap/gradient-property? property)) (= old new)
    :else (mth/close? old new)))

(defn- appearance-slot-values
  "The current fill, stroke, shadow and blur values of `shape`, the type
  style of a text (see `ctat/text-style-rest`) and the spacing of an auto
  layout and of a layer in one (see `ctal/layout-paths`), as `{[property
  index] value}` (index is nil for blur, the type style and the layout)."
  [shape]
  (let [put (fn [m property index value]
              (cond-> m (some? value) (assoc [property index] value)))]
    (as-> {} $
      (reduce-kv
       (fn [m index fill]
         (cond
           (solid-color-fill? fill)
           (-> m
               (put :fill-color index (:fill-color fill))
               (put :fill-opacity index (or (:fill-opacity fill) 1)))

           (gradient-fill? fill)
           (-> m
               (put :fill-gradient index (:fill-color-gradient fill))
               (put :fill-opacity index (or (:fill-opacity fill) 1)))

           (some? (:fill-image fill))
           (put m :fill-opacity index (or (:fill-opacity fill) 1))

           :else m))
       $
       (as-vec (:fills shape)))
      (reduce-kv
       (fn [m index stroke]
         (let [[dash gap] (ctap/stroke-dash stroke)
               sides?     (and (ctap/sided-shape? shape) (ctap/sided-stroke? stroke))
               ;; a colour, a gradient or an image
               painted?   (or (solid-color-stroke? stroke) (gradient-stroke? stroke)
                              (some? (:stroke-image stroke)))]
           (cond-> m
             (solid-color-stroke? stroke)
             (put :stroke-color index (:stroke-color stroke))

             painted?
             (put :stroke-opacity index (or (:stroke-opacity stroke) 1))

             (gradient-stroke? stroke)
             (put :stroke-gradient index (:stroke-color-gradient stroke))

             ;; the width of a stroke with sides too, which the Design tab
             ;; sets with all of them (auto-keyframe records one or the
             ;; others, see `auto-stroke-slot?`)
             painted?
             (put :stroke-width index (or (:stroke-width stroke) 0))

             sides?
             (as-> m (reduce #(put %1 %2 index (ctap/stroke-side-width stroke %2)) m ctap/stroke-side-properties))

             (ctap/dashed-stroke? stroke)
             (-> (put :stroke-dash index dash)
                 (put :stroke-gap index gap)
                 (put :stroke-dash-offset index (or (:stroke-dash-offset stroke) 0))))))
       $
       (as-vec (:strokes shape)))
      (reduce-kv
       (fn [m index shadow]
         (-> m
             (put :shadow-offset-x index (or (:offset-x shadow) 0))
             (put :shadow-offset-y index (or (:offset-y shadow) 0))
             (put :shadow-blur index (or (:blur shadow) 0))
             (put :shadow-spread index (or (:spread shadow) 0))
             (put :shadow-color index (get-in shadow [:color :color]))
             (put :shadow-opacity index (or (get-in shadow [:color :opacity]) 1))))
       $
       (as-vec (:shadow shape)))
      (cond-> $
        (:blur shape)
        (put :blur nil (or (get-in shape [:blur :value]) 0))
        (:background-blur shape)
        (put :background-blur nil (or (get-in shape [:background-blur :value]) 0))
        (= :text (:type shape))
        (as-> m (reduce (fn [m property] (put m property nil (ctat/text-style-rest shape property)))
                        m
                        ctat/text-style-properties))

        ;; the spacing of an auto layout and of the layers in it; a least
        ;; or most size only once the layer has one
        (some? (:layout shape))
        (as-> m (reduce #(put %1 %2 nil (ctal/layout-rest shape %2)) m ctal/layout-container-properties))

        :always
        (as-> m (reduce #(put %1 %2 nil (or (get-in shape (get ctal/layout-paths %2))
                                            (when (contains? #{:layout-margin-top :layout-margin-right
                                                               :layout-margin-bottom :layout-margin-left} %2)
                                              0)))
                        m
                        ctal/layout-item-properties))))))

(defn- edit-value
  "The value of `property` of the shape `shape-id` of `objects`, with
  positions relative to the board of the timeline, so moving the board
  itself records nothing for its layers."
  [objects board-id shape-id property]
  (let [shape    (get objects shape-id)
        relative (fn [axis]
                   (let [own   (dm/get-in shape [:selrect axis])
                         board (if (= shape-id board-id) 0 (dm/get-in objects [board-id :selrect axis]))]
                     (when (and (some? own) (some? board))
                       (- own board))))]
    (case property
      :x        (relative :x)
      :y        (relative :y)
      :width    (dm/get-in shape [:selrect :width])
      :height   (dm/get-in shape [:selrect :height])
      :rotation (or (:rotation shape) 0)
      :rotate-x (or (:rotate-x shape) 0)
      :rotate-y (or (:rotate-y shape) 0)
      :translate-z (or (:translate-z shape) 0)
      :opacity  (or (:opacity shape) 1)
      :r1       (or (:r1 shape) 0)
      :r2       (or (:r2 shape) 0)
      :r3       (or (:r3 shape) 0)
      :r4       (or (:r4 shape) 0)
      (:perspective :perspective-x :perspective-y
                    :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll)
      (when (= :frame (:type shape)) (camera-rest shape property)))))

(defn position-change
  "How far an edit moved the shape `shape-id` in the board of `timeline`,
  as its X and Y keyframes count (relative to the board, see
  `edit-value`): `[dx dy]`, nil when it is not in both `before` and
  `after`, the objects before and after the edit."
  [timeline before after shape-id]
  (let [board-id (:board-id timeline)
        value    #(edit-value %1 board-id shape-id %2)
        [x0 y0 x1 y1] [(value before :x) (value before :y) (value after :x) (value after :y)]]
    (when (and (some? x0) (some? y0) (some? x1) (some? y1))
      [(- x1 x0) (- y1 y0)])))

(defn- keyframe-easing-at
  "The easing of the keyframe of the slot of `property` and `index` of
  `shape-id` at `time`, for a keyframe that takes its place."
  [timeline shape-id property index time]
  (or (:easing (d/seek #(and (same-slot? % property index) (= (:time %) time))
                       (dm/get-in timeline [:tracks shape-id :keyframes])))
      :ease))

(defn edit-keyframes
  "The keyframes an edit of the shapes of `timeline` sets at `time`, as
  motion mode records an edit on the canvas: one for each animated
  property it changes, `{:shape-id :property :value :easing}` (with the
  `:index` of a slot of a paint layer). `before` and `after` are the
  objects before and after the edit. The value is the one shown at `time`
  plus the change (for opacity, sizes, radii and the appearance, the new
  value), shown as `shown-timeline` has it: `timeline` itself, or one
  with changes not kept yet over it, so that an edit builds on them.
  Hidden and locked rows set nothing: the edit stays on the shape."
  ([timeline before after time]
   (edit-keyframes timeline timeline before after time))
  ([timeline shown-timeline before after time]
   (let [board-id (:board-id timeline)
         shown    (values-at (resolve-animations shown-timeline before) time)

         property-keyframe
         (fn [shape-id property]
           (let [old (edit-value before board-id shape-id property)
                 new (edit-value after board-id shape-id property)]
             (when-not (or (nil? old) (nil? new) (mth/close? old new))
               {:shape-id shape-id
                :property property
                :value    (cond
                            (contains? edit-absolute-properties property)
                            new

                            (= property :rotation)
                            (+ (get-in shown [shape-id property]) (angle-delta old new))

                            :else
                            (+ (get-in shown [shape-id property]) (- new old)))
                :easing   (keyframe-easing-at timeline shape-id property nil time)})))

         slot-keyframe
         (fn [shape-id property index old new]
           (when-not (close-value? property old new)
             (cond-> {:shape-id shape-id
                      :property property
                      :value    new
                      :easing   (keyframe-easing-at timeline shape-id property index time)}
               (some? index) (assoc :index index))))]

     (into []
           (mapcat
            (fn [[shape-id track]]
              (let [muted    (into (get track :hidden #{}) (get track :locked))
                    recorded (remove #(contains? muted (slot-key (:property %) (:index %)))
                                     (:keyframes track))
                    animated (into #{} (map :property) recorded)
                    slots    (into #{} (map (juxt :property :index)) recorded)
                    old      (appearance-slot-values (get before shape-id))
                    new      (appearance-slot-values (get after shape-id))]
                (concat
                 (->> edit-properties
                      (filter animated)
                      (keep #(property-keyframe shape-id %)))
                 (->> (keys new)
                      (filter slots)
                      (keep (fn [[property index]]
                              (slot-keyframe shape-id property index
                                             (get old [property index])
                                             (get new [property index])))))))))
           (:tracks timeline)))))

(defn add-edit-keyframes
  "`timeline` with `keyframes` of an edit (see `edit-keyframes`) added at
  `time`, each in place of the one of its slot there."
  [timeline keyframes time]
  (reduce (fn [timeline {:keys [shape-id] :as keyframe}]
            (add-keyframe timeline shape-id (-> keyframe
                                                (dissoc :shape-id)
                                                (assoc :time time))))
          timeline
          keyframes))

(defn split-edit
  "The keyframes of an edit (see `edit-keyframes`) by where they go when
  an edit only changes the keyframes there: `:update`, those whose slot
  has a keyframe at `time` in `timeline`, and `:pending`, the others."
  [timeline keyframes time]
  (let [keyed? (fn [{:keys [shape-id property index]}]
                 (some #(and (same-slot? % property index) (= (:time %) time))
                       (dm/get-in timeline [:tracks shape-id :keyframes])))]
    {:update  (filterv keyed? keyframes)
     :pending (filterv (complement keyed?) keyframes)}))

(defn record-edit
  "`timeline` with an edit of its shapes recorded at `time`, as motion
  mode does for an edit on the canvas: every animated property the edit
  changes gets a keyframe there (see `edit-keyframes`). `before` and
  `after` are the objects before and after the edit. Hidden and locked
  rows record nothing: the edit stays on the shape."
  [timeline before after time]
  (add-edit-keyframes timeline (edit-keyframes timeline before after time) time))

;; EDITS THAT CARRY THE ANIMATION OF OTHER LAYERS
;;
;; A group has no transform of its own: moving, turning or resizing it
;; changes the layers in it where they rest, and changing a layer changes
;; the box of the groups it is in. Motion mode keeps what each of them
;; plays (see `edit-roles`): the layers an edit carries along keep their
;; animation where they rest (see `carry-track`), and the groups whose
;; box changes with what they hold keep theirs where it plays (see
;; `keep-track`), so neither drifts at the other times.

(defn- moved-box?
  "Whether the box of `id` is not the same in `before` and `after`."
  [before after id]
  (let [a (get before id)
        b (get after id)]
    (and (some? a) (some? b) (not= (:points a) (:points b)))))

(defn- in-board?
  "Whether the shape `id` of `objects` lies in the board `board-id`."
  [objects board-id id]
  (loop [id (dm/get-in objects [id :parent-id])]
    (cond
      (or (nil? id) (= id uuid/zero)) false
      (= id board-id) true
      :else (recur (dm/get-in objects [id :parent-id])))))

(defn- edited-ancestor
  "The nearest of `edited` the shape `id` of `objects` lies in, within the
  board `board-id`."
  [objects board-id edited id]
  (loop [id (dm/get-in objects [id :parent-id])]
    (when (and (some? id) (not= id board-id) (not= id uuid/zero))
      (if (contains? edited id)
        id
        (recur (dm/get-in objects [id :parent-id]))))))

(defn edit-roles
  "What an edit of `edited` (the ids of the selected layers it changed)
  does to the other layers it changes (`changed`, ids) in the board
  `board-id`, from `before` to `after` (objects), as motion mode keeps
  their animation: `{:carried {id edited-id} :kept #{id}}`.
  - `:carried`, those whose box it changes below one of `edited`, the
    nearest one: it carries them along (see `carry-track`);
  - `:kept`, the groups and bools whose box it changes that it neither
    edits nor carries: their box changed with what they hold (see
    `keep-track`).
  The board itself carries nothing: positions count from it."
  [before after board-id edited changed]
  (let [edited (disj (set edited) board-id)]
    (reduce (fn [roles id]
              (if (or (contains? edited id)
                      (not (moved-box? before after id))
                      (not (in-board? after board-id id)))
                roles
                (if-let [by (edited-ancestor after board-id edited id)]
                  (assoc-in roles [:carried id] by)
                  (cond-> roles
                    (contains? #{:group :bool} (dm/get-in after [id :type]))
                    (update :kept conj id)))))
            {:carried {} :kept #{}}
            (set changed))))

(defn- holders
  "The groups (and other layers) within the board `board-id` of `objects`
  that hold one of `ids`."
  [objects board-id ids]
  (into #{}
        (mapcat (fn [id]
                  (->> (iterate #(dm/get-in objects [% :parent-id]) (dm/get-in objects [id :parent-id]))
                       (take-while #(and (some? %) (not= % board-id) (not= % uuid/zero))))))
        ids))

(defn design-roles
  "What an edit outside motion mode does to the layers it changes
  (`changed`, ids) in the board `board-id`, from `before` to `after`
  (objects), so that their whole animation goes along (motion mode
  records the selected ones at the playhead instead, see `edit-roles`):
  `{:carried {id by} :kept #{id}}`.
  - `:carried`, those whose box it changes: one below one of `edited`
    (the ids of the selected layers it changed), by the nearest one; one
    of `edited`, and one it moves without editing it (by its constraints
    or a layout), by itself (see `carried-change`);
  - `:kept`, the groups and bools whose box changes with what they hold:
    those holding one of `edited`, or whose layers, or those of a group
    they hold, are others than before (see `keep-track`).
  The board itself carries nothing: positions count from it."
  [before after board-id edited changed]
  (let [edited    (disj (set edited) board-id)
        regrouped (into #{}
                        (filter #(not= (set (dm/get-in before [% :shapes]))
                                       (set (dm/get-in after [% :shapes]))))
                        changed)
        inner     (into regrouped (holders after board-id (into edited regrouped)))
        kept?     (fn [id]
                    (and (not (contains? edited id))
                         (contains? #{:group :bool} (dm/get-in after [id :type]))
                         (contains? inner id)))]
    (reduce (fn [roles id]
              (let [by (edited-ancestor after board-id edited id)]
                (cond
                  (or (not (moved-box? before after id))
                      (not (in-board? after board-id id)))
                  roles

                  (some? by) (assoc-in roles [:carried id] by)
                  (kept? id) (update roles :kept conj id)
                  :else      (assoc-in roles [:carried id] id))))
            {:carried {} :kept #{}}
            (set changed))))

(defn change-matrix
  "The affine map that takes the box of the shape `before` to that of
  `after`, from three corners of their `:points`; nil when the box of
  `before` has no area."
  [before after]
  (let [[p0 p1 _ p3] (:points before)
        [q0 q1 _ q3] (:points after)]
    (when (and (some? p0) (some? p1) (some? p3) (some? q0) (some? q1) (some? q3))
      (let [ux  (- (:x p1) (:x p0)) uy  (- (:y p1) (:y p0))
            vx  (- (:x p3) (:x p0)) vy  (- (:y p3) (:y p0))
            ux' (- (:x q1) (:x q0)) uy' (- (:y q1) (:y q0))
            vx' (- (:x q3) (:x q0)) vy' (- (:y q3) (:y q0))
            det (- (* ux vy) (* vx uy))]
        (when (> (mth/abs det) 1e-9)
          (let [a (/ (- (* ux' vy) (* vx' uy)) det)
                c (/ (- (* vx' ux) (* ux' vx)) det)
                b (/ (- (* uy' vy) (* vy' uy)) det)
                d (/ (- (* vy' ux) (* uy' vx)) det)]
            (gmt/matrix a b c d
                        (- (:x q0) (+ (* a (:x p0)) (* c (:y p0))))
                        (- (:y q0) (+ (* b (:x p0)) (* d (:y p0)))))))))))

(defn- size-ratio
  "The width (`:width`) or height of `after` over that of `before`, 1
  without one."
  [before after attr]
  (let [old (dm/get-in before [:selrect attr])
        new (dm/get-in after [:selrect attr])]
    (if (and (number? old) (number? new) (> (mth/abs old) 1e-6))
      (/ new old)
      1)))

(defn- turn-part
  "The turn (or mirror) of the linear part of `m`, without its scale or
  skew: the orthogonal factor of its polar decomposition."
  [{:keys [a b c d]}]
  (if (neg? (- (* a d) (* b c)))
    (let [t (mth/atan2 (+ b c) (- a d))]
      (gmt/matrix (mth/cos t) (mth/sin t) (mth/sin t) (- (mth/cos t)) 0 0))
    (let [t (mth/atan2 (- b c) (+ a d))]
      (gmt/matrix (mth/cos t) (mth/sin t) (- (mth/sin t)) (mth/cos t) 0 0))))

(defn- carried-change
  "How an edit changes where the layer `id` it carries along rests (see
  `edit-roles`), in the board `board-id`, from `before` to `after`
  (objects): its position there (`:x0` `:y0` to `:x1` `:y1`), the linear
  part of the change of its box (`:a` `:b` `:c` `:d`, see
  `change-matrix`; of the box of `by`, the layer that carries it, when
  its own has no area), its turn (`:r0` to `:r1`, mirrored with `:flip?`)
  and its size (`:rw` `:rh`). A layer that carries itself (`by` is `id`,
  see `design-roles`) keeps the size of its path: only the turn of its
  box turns it (see `turn-part`)."
  [board-id before after id by]
  (let [old   (get before id)
        new   (get after id)
        m     (cond-> (or (change-matrix old new)
                          (change-matrix (get before by) (get after by))
                          (gmt/matrix))
                (= id by) (turn-part))
        value #(edit-value %1 board-id id %2)]
    {:x0 (value before :x) :y0 (value before :y)
     :x1 (value after :x)  :y1 (value after :y)
     :a (:a m) :b (:b m) :c (:c m) :d (:d m)
     :r0 (or (:rotation old) 0) :r1 (or (:rotation new) 0)
     :flip? (neg? (- (* (:a m) (:d m)) (* (:b m) (:c m))))
     :rw (size-ratio old new :width)
     :rh (size-ratio old new :height)}))

(defn- kept-change
  "How an edit changes where the group `id` it keeps rests (see
  `edit-roles`), in the board `board-id`, from `before` to `after`
  (objects): the move of its box (`:dx` `:dy`) and its size (`:rw`
  `:rh`)."
  [board-id before after id]
  (let [value #(edit-value %1 board-id id %2)]
    {:kept? true
     :dx (- (or (value after :x) 0) (or (value before :x) 0))
     :dy (- (or (value after :y) 0) (or (value before :y) 0))
     :rw (size-ratio (get before id) (get after id) :width)
     :rh (size-ratio (get before id) (get after id) :height)}))

(defn edit-changes
  "`{id change}`: how an edit changes where the layers it carries and the
  groups it keeps rest (`roles`, see `edit-roles`), those `timeline`
  animates, so that their animation goes along (see `carry-values`)."
  [timeline before after {:keys [carried kept]}]
  (let [board-id (:board-id timeline)
        tracked? #(contains? (:tracks timeline) %)]
    (merge
     (into {}
           (keep (fn [[id by]]
                   (when (tracked? id)
                     [id (carried-change board-id before after id by)])))
           carried)
     (into {}
           (keep (fn [id]
                   (when (tracked? id)
                     [id (kept-change board-id before after id)])))
           kept))))

(defn- turned-value
  "The rotation `r` of a layer once `change` (see `carried-change`)
  turns it along: by its turn, or mirrored as it flips."
  [{:keys [r0 r1 flip?]} r]
  (if flip?
    (- (+ r1 r0) r)
    (+ r (angle-delta r0 r1))))

(defn- carried-position
  "The X and Y (`[x y]`) of a layer at a time once `change` (see
  `carried-change`) carries it along: its move from where it rests,
  changed as its box."
  [{:keys [x0 y0 x1 y1 a b c d]} x y]
  (let [mx (- x x0)
        my (- y y0)]
    [(+ x1 (* a mx) (* c my))
     (+ y1 (* b mx) (* d my))]))

(defn carry-values
  "`values` (`{property value}`, a layer at one time with positions
  relative to the board, both X and Y when one is there) as `change` (see
  `edit-changes`) takes them, so the layer shows there as it did, its
  rest changed: a layer carried, moved, turned and sized along; a group
  kept, moved and sized with its box."
  [{:keys [kept? dx dy rw rh x0 y0] :as change} values]
  (let [has? #(number? (get values %))]
    (cond-> values
      (has? :width)  (update :width * rw)
      (has? :height) (update :height * rh)

      (and kept? (has? :x)) (update :x + dx)
      (and kept? (has? :y)) (update :y + dy)

      (and (not kept?) (has? :rotation))
      (update :rotation #(turned-value change %))

      (and (not kept?) (or (has? :x) (has? :y)))
      (as-> values
            (let [[x y] (carried-position change (get values :x x0) (get values :y y0))]
              (cond-> values
                (has? :x) (assoc :x x)
                (has? :y) (assoc :y y)))))))

(defn- position-row
  "The keyframes of the row of `property` (`:x` or `:y`) in `keyframes`."
  [keyframes property]
  (filterv #(and (= property (:property %)) (nil? (:index %)) (number? (:value %))) keyframes))

(defn- completed-positions
  "`timeline` with the X or Y keyframes of `shape-id` the change of its
  box (`change`, see `carried-change`) needs: when the change turns X
  into Y (or Y into X) and only one of them is animated, the other one
  gets keyframes at the same times, with the same timing, at the value
  it rests at, so the move turns with it."
  [timeline shape-id {:keys [b c x0 y0]} muted]
  (let [keyframes (dm/get-in timeline [:tracks shape-id :keyframes])
        xs        (position-row keyframes :x)
        ys        (position-row keyframes :y)
        copy      (fn [row property value]
                    (mapv (fn [keyframe]
                            (-> (select-keys keyframe [:time :easing :interpolation :applied-tokens])
                                (assoc :property property :value value)))
                          row))]
    (cond
      (or (contains? muted :x) (contains? muted :y))
      timeline

      (and (> (mth/abs b) 1e-6) (seq xs) (empty? ys))
      (add-keyframes timeline shape-id (copy xs :y y0))

      (and (> (mth/abs c) 1e-6) (seq ys) (empty? xs))
      (add-keyframes timeline shape-id (copy ys :x x0))

      :else
      timeline)))

(defn- carried-keyframes
  "The keyframes of a layer carried along by `change` (see
  `carried-change`): its X and Y moved as its box (exactly at each
  keyframe, the other axis as it plays there), with their motion path
  handles; its rotation turned and its width and height sized along.
  The rows of `muted` stay."
  [keyframes change muted]
  (let [xs      (position-row keyframes :x)
        ys      (position-row keyframes :y)
        {:keys [x0 y0 a b c d rw rh]} change
        at      (fn [row time rest]
                  (or (property-value-at row time) rest))
        same    (fn [row time] (d/seek #(= time (:time %)) row))
        handles (fn [keyframe other key]
                  (let [own   (get keyframe key)
                        other (get other key)]
                    (when (or (some? own) (some? other))
                      [(or own 0) (or other 0)])))
        move    (fn [{:keys [property time value] :as keyframe}]
                  (let [x?    (= :x property)
                        other (same (if x? ys xs) time)
                        x     (if x? value (at xs time x0))
                        y     (if x? (at ys time y0) value)
                        [x' y'] (carried-position change x y)
                        turn  (fn [[own other]]
                                (if x?
                                  (+ (* a own) (* c other))
                                  (+ (* b other) (* d own))))]
                    (cond-> (assoc keyframe :value (if x? x' y'))
                      (some? (handles keyframe other :path-out))
                      (assoc :path-out (turn (handles keyframe other :path-out)))
                      (some? (handles keyframe other :path-in))
                      (assoc :path-in (turn (handles keyframe other :path-in))))))]
    (mapv (fn [{:keys [property index value] :as keyframe}]
            (cond
              (or (some? index) (not (number? value)) (contains? muted property))
              keyframe

              (contains? #{:x :y} property) (move keyframe)
              (= :rotation property)        (assoc keyframe :value (turned-value change value))
              (= :width property)           (assoc keyframe :value (* value rw))
              (= :height property)          (assoc keyframe :value (* value rh))
              :else                         keyframe))
          keyframes)))

(defn carry-track
  "`timeline` with the animation of the layer `shape-id`, which an edit
  carries along (see `edit-roles`), changed as `change` (see
  `edit-changes`) changes where it rests, so it plays the same way
  there: its X and Y keyframes moved as its box (an axis it does not
  animate gets keyframes when the change turns the other one into it,
  see `completed-positions`), its rotations turned and its sizes scaled.
  Scales, opacity, the appearance and its outlines (relative to its box)
  stay, and so do locked and hidden rows."
  [timeline shape-id change]
  (if-let [track (get-track timeline shape-id)]
    (let [muted    (into (get track :hidden #{}) (get track :locked))
          timeline (completed-positions timeline shape-id change muted)]
      (d/update-in-when timeline [:tracks shape-id :keyframes] carried-keyframes change muted))
    timeline))

(defn- origin-at
  "The normalized origin of the box of `shape` whose point as it lies
  (see `origin-point`) is `point`; nil when the box has no area."
  [shape point]
  (let [{:keys [x y width height]} (:selrect shape)]
    (when (and (number? width) (number? height) (> width 1e-6) (> height 1e-6))
      (let [rotation (or (:rotation shape) 0)
            local    (if (mth/almost-zero? (mod rotation 360))
                       point
                       (gpt/rotate point (box-point shape default-transform-origin) (- rotation)))]
        {:x (/ (- (:x local) x) width)
         :y (/ (- (:y local) y) height)}))))

(defn keep-track
  "`timeline` with the animation of the group (or bool) `shape-id`, whose
  box an edit of what it holds changes (see `edit-roles`), changed with
  its box (`change`, see `edit-changes`) so that it plays the same way:
  its X and Y keyframes moved as its box, its width and height scaled as
  it, and, when it turns or scales, its pivot at the same point (`before`
  and `after` its shape), at an edge of the box when the point is past
  it. Locked and hidden rows stay."
  [timeline shape-id {:keys [dx dy rw rh]} before after]
  (if-let [track (get-track timeline shape-id)]
    (let [muted    (into (get track :hidden #{}) (get track :locked))
          size     (fn [{:keys [property index value] :as keyframe}]
                     (cond
                       (or (some? index) (not (number? value)) (contains? muted property)) keyframe
                       (= :width property)  (assoc keyframe :value (* value rw))
                       (= :height property) (assoc keyframe :value (* value rh))
                       :else keyframe))
          pivoted? (or (pivot-motion? track) (seq (:wiggles track)))
          origin   (when pivoted?
                     (origin-at after (origin-point before (track-origin track before))))]
      (cond-> (-> (shift-position-rows timeline shape-id dx dy)
                  (d/update-in-when [:tracks shape-id :keyframes] #(mapv size %)))
        (some? origin)
        (set-track-origin shape-id (:x origin) (:y origin) after)))
    timeline))

(defn carry-edit
  "`timeline` with the animation of the layers an edit carries along and
  of the groups it keeps (`roles`, see `edit-roles`) changed with where
  they rest, from `before` to `after` (objects), so that each plays the
  same way: the layers carried keep their animation where they rest (see
  `carry-track`), the groups kept theirs where it plays (see
  `keep-track`)."
  [timeline before after roles]
  (reduce-kv (fn [timeline id change]
               (if (:kept? change)
                 (keep-track timeline id change (get before id) (get after id))
                 (carry-track timeline id change)))
             timeline
             (edit-changes timeline before after roles)))

(defn- same-paint-layers?
  "Whether `a` and `b` have as many fills, strokes and shadows, so an
  index names the same one in both."
  [a b]
  (every? #(= (count (get a %)) (count (get b %))) [:fills :strokes :shadow]))

(defn record-value
  "`timeline` with a change of `property` (and `index`, a slot of a paint
  layer) of `shape-id` from `old` to `new` recorded at `time`, as
  auto-keyframe records a property not animated yet: a keyframe with
  `new` there and, past the start, one with `old` at 0, so the change
  plays."
  [timeline shape-id property index old new time]
  (let [keyframe (cond-> {:property property}
                   (some? index) (assoc :index index))]
    (cond-> (add-keyframe timeline shape-id (assoc keyframe :time time :value new))
      (pos? time)
      (add-keyframe shape-id (assoc keyframe :time 0 :value old)))))

(defn record-unanimated
  "`timeline` with an edit of the shapes `shape-ids` recorded at `time`
  in the properties it changes that are not animated yet, as motion mode
  does with auto-keyframe on (`record-edit` takes the animated ones).
  Each gets a keyframe with its new value there and, past the start, one
  with the value before at 0, so the change plays. `before` and `after`
  are the objects before and after the edit. A shape whose text changes
  records nothing (but its type style, its words as they were), nor does
  a path reshaped (moved, turned or resized it records as any layer, see
  `ctao/outline-change`) or a boolean whose outline changes, nor fills,
  strokes and shadows added or removed. Properties in `skip` record
  nothing."
  ([timeline before after shape-ids time]
   (record-unanimated timeline before after shape-ids time nil))
  ([timeline before after shape-ids time {:keys [skip]}]
   (let [board-id (:board-id timeline)

         record
         (fn [timeline shape-id property index old new]
           (record-value timeline shape-id property index old new time))]

     (reduce
      (fn [timeline shape-id]
        (let [old-shape (get before shape-id)
              new-shape (get after shape-id)
              animated  (into #{}
                              (map (juxt :property :index))
                              (dm/get-in timeline [:tracks shape-id :keyframes]))]
          (if (or (nil? old-shape) (nil? new-shape)
                  (cond
                    (and (= :path (:type old-shape)) (= :path (:type new-shape)))
                    (and (not= (:content old-shape) (:content new-shape))
                         (= :reshape (ctao/outline-change old-shape new-shape)))

                    ;; its words as they were, its type style records
                    (and (= :text (:type old-shape)) (= :text (:type new-shape)))
                    (not= (txt/content->text (:content old-shape))
                          (txt/content->text (:content new-shape)))

                    :else
                    (not= (:content old-shape) (:content new-shape))))
            timeline
            (let [timeline
                  (reduce (fn [timeline property]
                            (let [old (edit-value before board-id shape-id property)
                                  new (edit-value after board-id shape-id property)]
                              (cond
                                (or (contains? skip property)
                                    (contains? animated [property nil])
                                    (close-value? property old new))
                                timeline

                                ;; it turns the short way, as it does on the canvas
                                (= property :rotation)
                                (record timeline shape-id property nil old (+ old (angle-delta old new)))

                                :else
                                (record timeline shape-id property nil old new))))
                          timeline
                          edit-properties)
                  old (appearance-slot-values old-shape)
                  new (appearance-slot-values new-shape)]
              (if (same-paint-layers? old-shape new-shape)
                (reduce (fn [timeline [property index :as slot]]
                          (if (or (contains? animated slot)
                                  (close-value? property (get old slot) (get new slot))
                                  (not (auto-stroke-slot? new-shape slot)))
                            timeline
                            (record timeline shape-id property index (get old slot) (get new slot))))
                        timeline
                        (keys new))
                timeline)))))
      timeline
      shape-ids))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MAINTENANCE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn remove-shapes
  "Drop the tracks targeting any of `shape-ids`, the follows of the
  layers that follow them, the goals of those that reach them, the paths
  of those that ride them, and the
  clocks of the component copies among them (used when shapes are
  deleted). Returns the updated timeline."
  [timeline shape-ids]
  (let [removed  (set shape-ids)
        timeline (update timeline :tracks #(apply dissoc % shape-ids))
        timeline (reduce-kv (fn [timeline id track]
                              (as-> timeline timeline
                                (cond-> timeline
                                  (contains? removed (dm/get-in track [:follow :leader]))     (set-follow id nil)
                                  (contains? removed (dm/get-in track [:ik :goal]))           (set-ik id nil)
                                  (contains? removed (dm/get-in track [:path-follow :path])) (set-path-follow id nil))
                                (reduce #(remove-link %1 id (:property %2))
                                        timeline
                                        (filter #(contains? removed (:source %)) (:links track)))))
                            timeline
                            (:tracks timeline))]
    (if (contains? timeline :copies)
      (let [copies (apply dissoc (:copies timeline) shape-ids)]
        (if (empty? copies) (dissoc timeline :copies) (assoc timeline :copies copies)))
      timeline)))
