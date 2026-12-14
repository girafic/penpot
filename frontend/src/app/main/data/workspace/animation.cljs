;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.workspace.animation
  "Events for the keyframe based timeline animation feature (Penpot
  Motion). Persistent edits go through the timeline changes (see
  `commit-timeline`) so they are undoable & synced; playhead / playback
  state is transient and lives under `:workspace-animation`."
  (:require
   [app.common.animation.css :as acss]
   [app.common.animation.lottie :as alottie]
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.exceptions :as ex]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.path-names :as cpn]
   [app.common.transit :as t]
   [app.common.types.animation :as cta]
   [app.common.types.animation-follow :as ctaf]
   [app.common.types.animation-layout :as ctal]
   [app.common.types.animation-outline :as ctao]
   [app.common.types.animation-paint :as ctap]
   [app.common.types.animation-style :as ctas]
   [app.common.types.animation-text-style :as ctat]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path.morph :as morph]
   [app.common.types.shape :as cts]
   [app.common.types.shape-tree :as ctst]
   [app.common.types.shape.layout :as ctl]
   [app.common.uuid :as uuid]
   [app.main.constants :as mconst]
   [app.main.data.changes :as dch]
   [app.main.data.helpers :as dsh]
   [app.main.data.notifications :as ntf]
   [app.main.data.persistence.lock :as plk]
   [app.main.data.workspace.animation-mode :as dwam]
   [app.main.data.workspace.edition :as dwe]
   [app.main.data.workspace.layout :as layout]
   [app.main.data.workspace.modifiers :as dwm]
   [app.main.data.workspace.selection :as dws]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.data.workspace.undo :as dwu]
   [app.main.data.workspace.viewport :as dwv]
   [app.main.data.workspace.viewport-wasm :as dwvw]
   [app.main.data.workspace.zoom :as dwz]
   [app.main.features :as features]
   [app.main.repo :as rp]
   [app.main.snap :as snap]
   [app.main.streams :as ms]
   [app.main.worker :as mw]
   [app.util.audio :as audio]
   [app.util.clipboard :as clipboard]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [app.util.mouse :as mse]
   [app.util.storage :as storage]
   [app.util.timers :as ts]
   [app.util.webapi :as wapi]
   [beicon.v2.core :as rx]
   [clojure.string :as str]
   [potok.v2.core :as ptk]))

(def ^:private max-frame-gap
  "The most playback moves on in one frame, in ms: back in a hidden tab,
  it goes on where it was instead of jumping."
  500)

(defn frame-step
  "How far playback moves on in a frame `dt` ms after the one before, with
  `carry` ms left over by the frames before: `[step carry]`, the step in
  whole ms. Playback so keeps to the time that passes, however long the
  frames take, and the steps add up to it. With `clamp?` (the default) a
  step is at most `max-frame-gap`; without it, as while it keeps time
  with the sound it plays, the picture catches up with the sound."
  ([carry dt]
   (frame-step carry dt true))
  ([carry dt clamp?]
   (let [dt    (cond-> (max 0 dt) clamp? (min max-frame-gap))
         total (+ carry dt)
         step  (mth/floor total)]
     [step (- total step)])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STATE HELPERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- get-timelines
  [state]
  (get (dsh/lookup-page state) :timelines))

(dm/export dwam/motion-mode?)
(dm/export dwam/active-board-id)
(dm/export dwam/timeline-maximized?)
(dm/export dwam/canvas-in-window?)

(defn current-timeline
  "The timeline of the active board (timelines are keyed by board-id)."
  [state]
  (get (get-timelines state) (active-board-id state)))

(defn copy-timelines
  "The timelines playing the animations of the component copies in the
  board `board-id` of `objects`, by `[:copy id board]` (see
  `cltl/instance-timelines`); `files` holds the files of the components,
  by id."
  [objects timelines files board-id]
  (cltl/copy-timelines objects timelines files board-id))

(defn- with-style-preview
  "`timelines` with the uses of the style being edited synced with it, as
  the canvas shows them before the style is committed (see
  `preview-animation-style`)."
  [state timelines]
  (if-let [style (dm/get-in state [:workspace-animation :style-preview])]
    (let [objects (dsh/lookup-page-objects state)]
      (d/update-vals timelines #(ctas/sync-timeline % objects (:current-file-id state) {(:id style) style} (:id style))))
    timelines))

(declare pending with-shown-changes)

(defn- shown-timelines
  "The timelines the canvas shows at the playhead: only the one of the
  active board plays, with the ones of the component copies in it, which
  play the animation of their mains (see `cltl/instance-timelines`); the
  other boards stay as they are. A style being edited shows on its uses
  (see `preview-animation-style`)."
  [state]
  (let [board-id  (active-board-id state)
        timelines (with-style-preview state (get-timelines state))
        objects   (dsh/lookup-page-objects state)]
    (if (some? board-id)
      (cond-> (merge (select-keys timelines [board-id])
                     (copy-timelines objects timelines
                                     (dsh/lookup-libraries state) board-id))
        ;; with the changes pending at the playhead (see `pending`) and
        ;; those of a drag going on (see `gesture`)
        (contains? timelines board-id)
        (update board-id with-shown-changes state objects))
      {})))

(defn animated-board-ids
  "Ids of the boards of `page` that play an animation: their own, or the
  one of component copies in them (see `cltl/animated-board?`); `files`
  holds the files of the components, by id."
  [page files]
  (into #{}
        (filter #(cltl/animated-board? page files %))
        (ctst/get-root-frames-ids (:objects page))))

(defn board-timeline
  "The timeline of `board` or, while the board has none, a new empty one
  named after it (see `cltl/board-timeline`)."
  [timelines board]
  (cltl/board-timeline timelines board))

(defn- current-or-new-timeline
  "The timeline of the active board, a new one when it has none yet (see
  `board-timeline`)."
  [state]
  (let [objects (dsh/lookup-page-objects state)]
    (board-timeline (get-timelines state) (get objects (active-board-id state)))))

(defn- playback-timeline
  "The timeline playback of the active board keeps time with: its own
  or, while that has no tracks, the one of the animations of the
  component copies in the board (see `cltl/with-copies-clock`), with the
  sound of their mains (see `cltl/with-instance-clips`)."
  [state]
  (when-let [tl (current-or-new-timeline state)]
    (let [copies (dissoc (shown-timelines state) (:board-id tl))]
      (-> tl
          (cltl/with-copies-clock (vals copies) (contains? (get-timelines state) (:board-id tl)))
          (cltl/with-instance-clips copies)))))

(defn board-export-timeline
  "The timeline the exports of the board `board-id` of `page` read: its
  own, with the animations of the component copies in it and the sound
  of their mains (see `cltl/with-instance-tracks` and
  `cltl/with-instance-clips`) and, while it has no tracks, keeping time
  with them. With `bake`, for the exports that read keyframes (SVG,
  Lottie, CSS), the layers of the board that follow others play
  keyframes (see `ctaf/bake-follows`), but those Lottie can make children
  of their leaders with `bake` `:lottie` (see
  `alottie/parent-candidates`), and its helper layers nothing (see
  `cta/drop-guides`); the others play their follows
  (those of copies always play keyframes, see
  `cltl/with-instance-tracks`). Nil when the board has no timeline and
  no animated copies.
  `files` holds the files of the components, by id. With `text-split`
  `:whole`, every split animation plays as an animation of its whole
  text, as the markup exports (CSS, SVG and Lottie) play them (see
  `cta/flatten-splits`)."
  [page files board-id & {:keys [text-split bake]}]
  (let [objects   (:objects page)
        timelines (:timelines page)
        stored?   (contains? timelines board-id)
        copies    (copy-timelines objects timelines files board-id)]
    (when-let [own (when (or stored? (seq copies))
                     (board-timeline timelines (get objects board-id)))]
      (-> (cond-> own
            (= :whole text-split) cta/flatten-splits
            bake                  (ctaf/bake-follows objects :keep? (if (= :lottie bake)
                                                                      (alottie/parent-candidates own objects)
                                                                      (constantly false)))
            bake                  (cta/drop-guides))
          (cltl/with-copies copies objects stored? :text-split text-split)
          ;; and those of the copies
          (cond-> bake (cta/drop-guides))))))

(defn boards-export-timelines
  "The timelines the exports of the boards `board-ids` of `page` read, by
  board id, of those that have one (see `board-export-timeline`): their
  own, or the animations of the component copies in them. The Design tab
  and inspect read them so. `files` holds the files of the components,
  by id."
  [page files board-ids]
  (into {}
        (keep (fn [id]
                (when-let [timeline (board-export-timeline page files id)]
                  [id timeline])))
        board-ids))

(defn export-timeline
  "The timeline the exports of the active board read (see
  `board-export-timeline`, which takes `opts`)."
  [state & {:as opts}]
  (board-export-timeline (dsh/lookup-page state)
                         (dsh/lookup-libraries state)
                         (active-board-id state)
                         opts))

(defn board-playhead
  "The playhead of the board `board-id`: each board keeps its own (see
  `switch-playhead`)."
  [state board-id]
  (let [anim (:workspace-animation state)]
    (if (= board-id (:board-id anim))
      (get anim :playhead 0)
      (get-in anim [:playheads board-id] 0))))

(defn playhead
  [state]
  (dm/get-in state [:workspace-animation :playhead] 0))

(defn playing-back?
  "Whether the playhead shows the way back of ping-pong, where playback
  goes on back (see `cta/advance-playback`)."
  [state]
  (neg? (dm/get-in state [:workspace-animation :direction] 1)))

(defn- back-boards
  "The active board while the playhead shows its way back (see
  `playing-back?`), for `cltl/animation-tree`."
  [state]
  (when (playing-back? state)
    #{(active-board-id state)}))

(defn shown-playhead
  "The playhead the panels show values at: while playing, the one
  playback started from, so they do not render again each frame."
  [state]
  (let [anim (:workspace-animation state)]
    (if (:playing? anim)
      (get anim :play-start 0)
      (get anim :playhead 0))))

(defn dock-state
  "The animation state `anim` as the timeline dock shows it: while it
  plays, at the playhead playback started from, and without what changes
  each frame, so the dock does not render again each frame."
  [anim]
  (cond-> (dissoc anim :preview :direction)
    (:playing? anim) (assoc :playhead (get anim :play-start 0))))

(def time-units
  "The units the timeline shows times in, in the order its unit button
  goes through them (see `toggle-time-unit`)."
  [:ms :s :frames])

(defn time-unit
  "How the timeline shows times, `:ms`, `:s` or `:frames` (see
  `frame-rate`), as the user last chose; `anim` is the
  `:workspace-animation` state."
  [anim]
  (or (:time-unit anim) (get storage/user ::time-unit :ms)))

(def default-frame-rate
  "Frames per second of a timeline whose export sets none, as the export
  panel offers it."
  30)

(defn frame-rate
  "Frames per second the timeline `timeline` counts frames in: the frame
  rate it is exported with (see `cta/schema:export`), so that a frame of
  the timeline is a frame of the video."
  [timeline]
  (or (dm/get-in timeline [:export :fps]) default-frame-rate))

(defn time->frames
  "`time` (ms) in frames at `fps`, to a tenth of a frame."
  [time fps]
  (mth/precision (/ (* time fps) 1000) 1))

(defn frames->time
  "The time (ms) of the frame `frames` at `fps`."
  [frames fps]
  (mth/round (/ (* frames 1000) fps)))

(defn frame-time
  "`time` (ms) on the nearest whole frame at `fps`."
  [time fps]
  (frames->time (mth/round (/ (* time fps) 1000)) fps))

(defn time->field
  "`time` (ms) as a field shows it in the time `unit` of the timeline,
  in frames at `fps` (see `time-units`)."
  [time unit fps]
  (case unit
    :s      (/ time 1000)
    :frames (time->frames time fps)
    time))

(defn field->time
  "The time (ms) a field in `unit` holds as `value`."
  [value unit fps]
  (case unit
    :s      (mth/round (* value 1000))
    :frames (frames->time value fps)
    value))

(defn format-seconds
  "`time` (ms) in seconds, to the millisecond: `1.25`."
  [time]
  (dm/str (mth/precision (/ time 1000) 3)))

(defn format-time
  "`time` (ms) in the time `unit` of the timeline (see `time-unit`):
  `1250 ms`, `1.25 s` or, at `fps` frames per second, `37.5 f`."
  ([time unit]
   (format-time time unit default-frame-rate))
  ([time unit fps]
   (case unit
     :s      (dm/str (format-seconds time) " s")
     :frames (dm/str (time->frames time fps) " f")
     (dm/str time " ms"))))

(defn toggle-time-unit
  "Show the times of the timeline in the next unit of `time-units`:
  milliseconds, seconds, frames and milliseconds again. The choice is
  kept for the next time."
  []
  (ptk/reify ::toggle-time-unit
    ptk/UpdateEvent
    (update [_ state]
      (let [unit (time-unit (:workspace-animation state))
            next (or (second (drop-while #(not= unit %) time-units)) (first time-units))]
        (assoc-in state [:workspace-animation :time-unit] next)))

    ptk/EffectEvent
    (effect [_ state _]
      (swap! storage/user assoc ::time-unit (dm/get-in state [:workspace-animation :time-unit])))))

(defn full-quality?
  "Whether the animation plays in full quality (effects, antialiasing)
  rather than fast, as the user last chose; `anim` is the
  `:workspace-animation` state. At rest it always shows in full quality."
  [anim]
  (let [value (:full-quality? anim)]
    (if (some? value) value (get storage/user ::full-quality false))))

(defn audio-muted?
  "Whether playback in the workspace plays no sound, as last chosen."
  [anim]
  (let [value (:audio-muted? anim)]
    (if (some? value) value (get storage/user ::audio-muted false))))

(defn- follow-audio!
  "Keep the sound of the timeline playing with the picture (see
  `audio/follow!`): silent while paused or muted, and while sound records
  with the clips kept quiet (`:quiet?` of the recording, see
  `app.main.data.workspace.audio-recording`)."
  [state]
  (let [anim (:workspace-animation state)]
    (audio/follow! (playback-timeline state)
                   (playhead state)
                   (get anim :direction 1)
                   (and (:playing? anim)
                        (not (audio-muted? anim))
                        (not (true? (dm/get-in anim [:audio-recording :quiet?])))))))

(defn toggle-audio-muted
  "Play the sound of the audio clips in the workspace, or not. The choice
  is kept for the next time."
  []
  (ptk/reify ::toggle-audio-muted
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :audio-muted?]
                (not (audio-muted? (:workspace-animation state)))))

    ptk/EffectEvent
    (effect [_ state _]
      (swap! storage/user assoc ::audio-muted (dm/get-in state [:workspace-animation :audio-muted?]))
      (follow-audio! state))))

(defn toggle-full-quality
  "Play the animation in full quality instead of fast, or back (see
  `full-quality?`). The choice is kept for the next time."
  []
  (ptk/reify ::toggle-full-quality
    ptk/UpdateEvent
    (update [_ state]
      (let [value (not (full-quality? (:workspace-animation state)))]
        (assoc-in state [:workspace-animation :full-quality?] value)))

    ptk/EffectEvent
    (effect [_ state _]
      (swap! storage/user assoc ::full-quality (dm/get-in state [:workspace-animation :full-quality?])))))

(defn row-height
  "How tall the rows of the timeline are, in px, as the user last made
  them; nil while they are as tall as they start (see
  `timeline.lanes/row-height`)."
  [anim]
  (or (:row-height anim) (get storage/user ::row-height)))

(defn set-row-height
  "Make the rows of the timeline, and the bars in them, `height` px tall.
  The choice is kept for the next time."
  [height]
  (ptk/reify ::set-row-height
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :row-height] height))

    ptk/EffectEvent
    (effect [_ _ _]
      (swap! storage/user assoc ::row-height height))))

(declare apply-preview)

(def keying-modes
  "How an edit in motion mode keys the properties it changes that are
  animated already (see `keying`)."
  #{:always :rec-only})

(defn keying
  "How an edit in motion mode keys the properties it changes that are
  animated already, as the user last chose: `:always`, as After Effects
  (an edit keys them at the playhead, recording or not), or `:rec-only`,
  as Blender (while not recording, an edit changes the keyframes at the
  playhead only; its other changes show at the playhead, not kept, until
  it moves, see `pending`). Recording, both key all an edit changes."
  [state]
  (let [mode (or (dm/get-in state [:workspace-animation :keying])
                 (get storage/user ::keying))]
    (if (contains? keying-modes mode) mode :always)))

(defn keys-pending?
  "Whether an edit in `state` leaves the changes of animated properties
  between keyframes pending (see `pending`) rather than keying them: as
  Blender keys (see `keying`), while not recording."
  [state]
  (and (= :rec-only (keying state))
       (not (dm/get-in state [:workspace-animation :auto-keyframe?] false))))

(defn set-keying
  "Key edits as `mode` says (see `keying`), kept for the next time. The
  changes pending go (see `pending`)."
  [mode]
  (ptk/reify ::set-keying
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (assoc-in [:workspace-animation :keying] mode)
          (update :workspace-animation dissoc :pending)))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (apply-preview)))

    ptk/EffectEvent
    (effect [_ _ _]
      (swap! storage/user assoc ::keying mode))))

(defn pending
  "The changes of animated properties that edits left at the playhead and
  no keyframe keeps yet (see `keying`): `{:board-id :time :slots
  {[shape-id property index] value}}`, nil without any. They count while
  the active board and the playhead are where they were left; moving the
  playhead, playing, undo, redo or another board drop them."
  [state]
  (let [pending (dm/get-in state [:workspace-animation :pending])]
    (when (and (some? pending)
               (seq (:slots pending))
               (motion-mode? state)
               (= (:board-id pending) (active-board-id state))
               (= (:time pending) (playhead state)))
      pending)))

(defn with-pending
  "`timeline` with the changes `pending` holds (see `pending`) as
  keyframes at their time, each with the timing of the segment it splits:
  what shows the layers at the playhead shows them so. `objects` holds
  the paths whose outlines are pending."
  [timeline pending objects]
  (if (or (nil? timeline) (empty? (:slots pending)))
    timeline
    (let [time (:time pending)]
      (reduce-kv
       (fn [tl [shape-id property index] value]
         (if (= :content property)
           (if-let [shape (get objects shape-id)]
             (cta/set-outline-at tl shape time value)
             tl)
           (cta/add-keyframe tl shape-id
                             (cond-> (merge {:time time :property property :value value}
                                            (cta/split-timing tl shape-id property index time))
                               (some? index) (assoc :index index)))))
       timeline
       (:slots pending)))))

(defn with-pending-at
  "`timelines` (by board id) as the canvas shows them at `playhead`: the
  one of the board of the changes `waiting` (see `pending`) with them,
  when they wait at that time (see `with-pending`; `objects` holds the
  paths whose outlines wait). The selection of the canvas is drawn on
  them, where the canvas draws the layers (see `shown-timelines`)."
  [timelines waiting playhead objects]
  (let [board-id (:board-id waiting)]
    (if (and (seq (:slots waiting))
             (= playhead (:time waiting))
             (contains? timelines board-id))
      (update timelines board-id with-pending waiting objects)
      timelines)))

(defn gesture
  "The values a drag on the canvas shows at the playhead while it goes on
  (see `show-gesture`), before it is let go: `{:board-id :time :slots
  {[shape-id property index] value}}` as `pending` has them, nil without
  any. They count while the active board and the playhead are where the
  drag started."
  [state]
  (let [gesture (dm/get-in state [:workspace-animation :gesture])]
    (when (and (some? gesture)
               (seq (:slots gesture))
               (motion-mode? state)
               (= (:board-id gesture) (active-board-id state))
               (= (:time gesture) (playhead state)))
      gesture)))

(defn- with-shown-changes
  "`timeline` with the changes pending at the playhead (see `pending`) and
  then those of a drag going on (see `gesture`), as keyframes there."
  [timeline state objects]
  (let [pending (pending state)
        gesture (gesture state)]
    (cond-> timeline
      (some? pending) (with-pending pending objects)
      (some? gesture) (with-pending gesture objects))))

(defn posed-timeline
  "The timeline of the active board as the layers show at the playhead:
  with the changes pending there (see `pending`) and those of a drag
  going on (see `gesture`)."
  [state]
  (let [timeline (current-timeline state)]
    (if (or (some? (pending state)) (some? (gesture state)))
      (with-shown-changes timeline state (dsh/lookup-page-objects state))
      timeline)))

(defn show-gesture
  "Show the layers at the playhead with the values `slots` (`{[shape-id
  property index] value}`) of a drag going on, over the animation and the
  changes pending (see `gesture`), not kept nor pending: the end of the
  drag keeps them in its way, or drops them (see `drop-gesture`)."
  [slots]
  (ptk/reify ::show-gesture
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :gesture]
                {:board-id (active-board-id state)
                 :time     (playhead state)
                 :slots    slots}))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (apply-preview)))))

(defn drop-gesture
  "Drop the values of a drag (see `show-gesture`): the layers show the
  animation at the playhead again."
  []
  (ptk/reify ::drop-gesture
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation dissoc :gesture))

    ptk/WatchEvent
    (watch [_ state _]
      (if (some? (dm/get-in state [:workspace-animation :preview]))
        (rx/of (apply-preview))
        (rx/empty)))))

(defn- add-pending
  "`state` with the keyframes of an edit (see `cta/edit-keyframes`)
  pending at the playhead of the active board, over those pending there."
  [state keyframes]
  (let [slots (reduce (fn [slots {:keys [shape-id property index value]}]
                        (assoc slots [shape-id property index] value))
                      (or (:slots (pending state)) {})
                      keyframes)]
    (assoc-in state [:workspace-animation :pending]
              {:board-id (active-board-id state)
               :time     (playhead state)
               :slots    slots})))

(defn- pend
  "Leave the keyframes of an edit (see `cta/edit-keyframes`) pending at
  the playhead (see `pending`)."
  [keyframes]
  (ptk/reify ::pend
    ptk/UpdateEvent
    (update [_ state]
      (add-pending state keyframes))))

(defn- drop-pending
  "`state` without the changes pending (see `pending`), all of them or
  those of the slots `slots` (`[shape-id property index]`)."
  ([state]
   (update state :workspace-animation dissoc :pending))
  ([state slots]
   (let [left (apply dissoc (dm/get-in state [:workspace-animation :pending :slots]) slots)]
     (if (empty? left)
       (drop-pending state)
       (assoc-in state [:workspace-animation :pending :slots] left)))))

(defn- clear-pending
  []
  (ptk/reify ::clear-pending
    ptk/UpdateEvent
    (update [_ state]
      (drop-pending state))))

(defn- forget-pending-slots
  "Drop the changes pending in the slots `slots` (`[shape-id property
  index]`, see `pending`), which keyframes keep now."
  [slots]
  (ptk/reify ::forget-pending-slots
    ptk/UpdateEvent
    (update [_ state]
      (drop-pending state slots))))

(defn forget-pending
  "Drop the changes pending at the playhead (see `pending`): the layers
  show the animation there again."
  []
  (ptk/reify ::forget-pending
    ptk/WatchEvent
    (watch [_ state _]
      (if (some? (dm/get-in state [:workspace-animation :pending]))
        (rx/concat
         (rx/of (clear-pending))
         (if (some? (dm/get-in state [:workspace-animation :preview]))
           (rx/of (apply-preview))
           (rx/empty)))
        (rx/empty)))))

(defn- item-at
  [items index]
  (get (if (vector? items) items (vec items)) index))

(defn- shape-property-value
  "Capture the current value of an animatable property of `shape` so it
  can be stored as a keyframe; positions relative to `origin` (see
  `cta/position-origin`). Scale defaults to 1 (authored by editing the
  keyframe value)."
  ([shape property origin]
   (shape-property-value shape property origin nil))
  ([shape property origin index]
   (case property
     :x        (- (-> shape :selrect :x) (:x origin))
     :y        (- (-> shape :selrect :y) (:y origin))
     :rotation (or (:rotation shape) 0)
     :rotate-x (or (:rotate-x shape) 0)
     :rotate-y (or (:rotate-y shape) 0)
     :translate-z (or (:translate-z shape) 0)
     (:perspective :perspective-x :perspective-y
                   :camera-x :camera-y :camera-z :camera-pan :camera-tilt :camera-roll)
     (when (cfh/frame-shape? shape) (cta/camera-rest shape property))
     (:light-angle :light-height :light-ambient)
     (when (cfh/frame-shape? shape) (cta/light-rest shape property))
     (:depth-focus :depth-fade :depth-blur)
     (when (cfh/frame-shape? shape) (cta/depth-cue-rest shape property))
     :opacity  (or (:opacity shape) 1)
     :width    (or (-> shape :selrect :width) 0)
     :height   (or (-> shape :selrect :height) 0)
     :scale-x  1
     :scale-y  1
     :r1       (or (:r1 shape) 0)
     :r2       (or (:r2 shape) 0)
     :r3       (or (:r3 shape) 0)
     :r4       (or (:r4 shape) 0)
     :fill-color     (:fill-color (item-at (:fills shape) index))
     :fill-opacity   (or (:fill-opacity (item-at (:fills shape) index)) 1)
     :fill-gradient  (:fill-color-gradient (item-at (:fills shape) index))
     :stroke-color   (:stroke-color (item-at (:strokes shape) index))
     :stroke-opacity (or (:stroke-opacity (item-at (:strokes shape) index)) 1)
     :stroke-width   (or (:stroke-width (item-at (:strokes shape) index)) 0)
     :stroke-gradient (:stroke-color-gradient (item-at (:strokes shape) index))
     ;; a side of a stroke: its own width, or the stroke's
     (:stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left)
     (ctap/stroke-side-width (item-at (:strokes shape) index) property)
     ;; the dash pattern as a dashed stroke draws it (see `ctap/stroke-dash`)
     :stroke-dash    (first (ctap/stroke-dash (item-at (:strokes shape) index)))
     :stroke-gap     (second (ctap/stroke-dash (item-at (:strokes shape) index)))
     :stroke-dash-offset (or (:stroke-dash-offset (item-at (:strokes shape) index)) 0)
     :shadow-offset-x (or (:offset-x (item-at (:shadow shape) index)) 0)
     :shadow-offset-y (or (:offset-y (item-at (:shadow shape) index)) 0)
     :shadow-blur     (or (:blur (item-at (:shadow shape) index)) 0)
     :shadow-spread   (or (:spread (item-at (:shadow shape) index)) 0)
     :shadow-color    (get-in (item-at (:shadow shape) index) [:color :color])
     :shadow-opacity  (or (get-in (item-at (:shadow shape) index) [:color :opacity]) 1)
     :blur            (or (get-in shape [:blur :value]) 0)
     :background-blur (or (get-in shape [:background-blur :value]) 0)
     ;; the type style of a text, of its first span
     (:font-size :letter-spacing :line-height :font-weight)
     (when (cfh/text-shape? shape) (ctat/text-style-rest shape property))
     ;; the spacing of an auto layout, and of a layer in one
     (:layout-row-gap :layout-column-gap :layout-padding-top :layout-padding-right :layout-padding-bottom :layout-padding-left)
     (when (some? (:layout shape)) (ctal/layout-rest shape property))
     (:layout-margin-top :layout-margin-right :layout-margin-bottom :layout-margin-left :layout-min-width :layout-max-width :layout-min-height :layout-max-height)
     (ctal/layout-rest shape property)
     ;; for a row made for the path as it is (see `ctao/outline-value`)
     :content         (when (= :path (:type shape)) (ctao/outline-of shape))
     (get cta/trim-properties property))))

(def transform-properties
  [:x :y :width :height :scale-x :scale-y :rotation :rotate-x :rotate-y :translate-z])

(def camera-properties
  "The camera of a board (see `cta/camera-properties`), in the order of
  the rows of the dock."
  (into [:perspective :perspective-x :perspective-y] gtl/camera-attrs))

(def light-properties
  "The light of a board (see `cta/light-properties`), in the order of the
  rows of the dock."
  [:light-angle :light-height :light-ambient])

(def appearance-properties
  [:fill-color :fill-opacity :fill-gradient
   :stroke-color :stroke-opacity :stroke-width :stroke-gradient
   :stroke-width-top :stroke-width-right :stroke-width-bottom :stroke-width-left
   :stroke-dash :stroke-gap :stroke-dash-offset
   :shadow-offset-x :shadow-offset-y :shadow-blur
   :shadow-spread :shadow-color :shadow-opacity
   :blur :background-blur
   :trim-start :trim-end :trim-offset])

(def animatable-properties
  (into transform-properties (concat [:path-progress] camera-properties light-properties cta/depth-cue-properties
                                     [:opacity :r1 :r2 :r3 :r4]
                                     appearance-properties ctat/text-style-properties
                                     ctal/layout-container-properties ctal/layout-item-properties [:content])))

(defn- store-value
  [m property index v]
  (if (some? index)
    (assoc-in m [property index] v)
    (assoc m property v)))

(defn shape-values-at
  "The value each animatable property of `shape` shows at `time`:
  interpolated from its keyframes when animated, otherwise its own; for
  a path, its outline too (see `ctao/outline-value`). Indexed properties
  nest as `{index value}`."
  [timeline objects shape time]
  (let [origin   (cta/position-origin timeline objects (:id shape))
        animated (-> (cta/resolve-animations timeline objects)
                     (cta/values-at time)
                     (get (:id shape)))
        values   (into {}
                       (map (fn [property]
                              [property (get animated property
                                             (shape-property-value shape property origin))]))
                       (into transform-properties
                             (concat [:opacity :r1 :r2 :r3 :r4 :blur :background-blur]
                                     (keys cta/trim-properties))))
        values   (cond-> values
                   (cfh/frame-shape? shape)
                   (into (map (fn [property]
                                [property (get animated property (cta/camera-rest shape property))]))
                         camera-properties)

                   (and (cfh/frame-shape? shape) (some? (:light shape)))
                   (into (map (fn [property]
                                [property (get animated property (cta/light-rest shape property))]))
                         light-properties)

                   (cta/depth-cued? shape)
                   (into (map (fn [property]
                                [property (get animated property (cta/depth-cue-rest shape property))]))
                         cta/depth-cue-properties)

                   (cfh/text-shape? shape)
                   (into (map (fn [property]
                                [property (get animated property (ctat/text-style-rest shape property))]))
                         ctat/text-style-properties)

                   (some? (:layout shape))
                   (into (map (fn [property]
                                [property (get animated property (ctal/layout-rest shape property))]))
                         ctal/layout-container-properties)

                   ;; a layer in an auto layout
                   (some? (:layout (get objects (:parent-id shape))))
                   (into (map (fn [property]
                                [property (get animated property (ctal/layout-rest shape property))]))
                         ctal/layout-item-properties)

                   (= :path (:type shape))
                   (assoc :content (or (:content animated)
                                       (ctao/outline-value shape (cta/get-track timeline (:id shape)))))

                   ;; how far along the path it rides
                   (some? (cta/path-follow-of timeline (:id shape)))
                   (assoc :path-progress (get animated :path-progress
                                              (cta/path-progress-rest timeline (:id shape)))))]
    (reduce
     (fn [values {:keys [index properties]}]
       (reduce (fn [values property]
                 (store-value values property index
                              (or (cta/value-of animated property index)
                                  (shape-property-value shape property origin index))))
               values
               properties))
     values
     (cta/appearance-slots shape))))

(defn shape-at
  "`shape` as the animation shows it at `time`: moved, scaled and rotated,
  with its animated opacity, fills, strokes, shadows and blur. A scale
  leaves its strokes, corners and text as they are, which the design
  tab edits. A group shows around the layers in it as their own
  keyframes pose them (see `cltl/shown-group`), and turns where its own
  ones put it (see `cltl/turning-shape`)."
  [timeline objects shape time]
  (or (when (cfh/group-shape? shape)
        (cltl/shown-group timeline objects (:id shape) time))
      (let [shape-id  (:id shape)
            modifiers (-> (update timeline :tracks select-keys [shape-id])
                          (ctaf/timeline->modif-tree objects time)
                          (dm/get-in [shape-id :modifiers]))]
        (gsh/transform-shape shape (cond-> modifiers
                                     (some? modifiers)
                                     (update :structure-child
                                             (fn [ops] (filterv #(not= :scale-content (:type %)) ops))))))))

(defn shapes-at
  "`shapes` as the animation shows them at `time`, each on its own (see
  `shape-at`), as the design tab shows several layers; one with nothing
  animated as it is, a group around the layers in it."
  [timeline objects shapes time]
  (mapv (fn [shape]
          (if (or (contains? (:tracks timeline) (:id shape)) (cfh/group-shape? shape))
            (shape-at timeline objects shape time)
            shape))
        shapes))

(defn value->display
  "The value of `property` as shown to the user: scale and opacity as
  percentages (positions are already relative to the board)."
  [property value]
  (case property
    (:scale-x :scale-y :opacity :fill-opacity :stroke-opacity :shadow-opacity
              :trim-start :trim-end :trim-offset :perspective-x :perspective-y :light-ambient
              :depth-fade :path-progress)
    (* value 100)
    value))

(defn display->value
  "Inverse of `value->display`."
  [property display]
  (case property
    (:scale-x :scale-y :opacity :fill-opacity :stroke-opacity :shadow-opacity
              :trim-start :trim-end :trim-offset :perspective-x :perspective-y :light-ambient
              :depth-fade :path-progress)
    (/ display 100)
    display))

(defn keyframe-at
  "The keyframe of `property` of `shape-id` placed exactly at `time`."
  ([timeline shape-id property time]
   (keyframe-at timeline shape-id property time nil))
  ([timeline shape-id property time index]
   (d/seek #(and (cta/same-slot? % property index) (= (:time %) time))
           (dm/get-in timeline [:tracks shape-id :keyframes]))))

(defn keyframe-times
  "Sorted, distinct times of the keyframes of `properties` of `shape-id`."
  ([timeline shape-id properties]
   (keyframe-times timeline shape-id properties nil))
  ([timeline shape-id properties index]
   (let [properties (set properties)]
     (->> (dm/get-in timeline [:tracks shape-id :keyframes])
          (filter #(and (contains? properties (:property %))
                        (= (:index %) index)))
          (map :time)
          (distinct)
          (sort)))))

(declare apply-preview select-keyframe set-playhead set-keyframe-value
         store-keyframe-selection)

(defn commit-page-timeline
  "Commit `timeline` (or, when nil, delete it) as the timeline keyed by
  `board-id` on the page `page-id` of the current file, which need not
  be the current page, optionally in the `undo-group` of another change
  (so both undo together). Only what changed is sent (see
  `pcb/change-timeline`), so edits other users make meanwhile to other
  layers are kept; nothing, when nothing changed."
  ([it state page-id board-id timeline]
   (commit-page-timeline it state page-id board-id timeline nil))
  ([it state page-id board-id timeline undo-group]
   (let [changes (-> (pcb/empty-changes it)
                     (pcb/with-page (dsh/lookup-page state page-id))
                     (pcb/change-timeline board-id timeline))]
     (if (empty? (:redo-changes changes))
       (ptk/data-event ::timeline-unchanged {})
       (dch/commit-changes
        (cond-> changes
          (some? undo-group) (assoc :undo-group undo-group)))))))

(defn commit-timeline
  "Commit `timeline` as the timeline keyed by `board-id` on the current
  page (see `commit-page-timeline`)."
  ([it state board-id timeline]
   (commit-timeline it state board-id timeline nil))
  ([it state board-id timeline undo-group]
   (commit-page-timeline it state (:current-page-id state) board-id timeline undo-group)))

(defn set-copy-clock
  "Play the animation of the main of the component copy `copy-id`, in
  the active board, from another time or at another pace, as a
  precomposition: `changes` holds its `:start` (ms) and/or `:speed`
  (see `cta/copy-clock`); the other keeps what it was."
  [copy-id changes]
  (ptk/reify ::set-copy-clock
    ptk/WatchEvent
    (watch [it state _]
      (when-let [tl (current-or-new-timeline state)]
        (let [tl' (cta/set-copy-clock tl copy-id (merge (cta/copy-clock tl copy-id) changes))]
          (when (not= tl tl')
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FOLLOW
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- layer-board-timeline
  "The timeline of the board the layer `shape-id` is in, a new one when it
  has none yet (see `board-timeline`)."
  [state shape-id]
  (let [objects (dsh/lookup-page-objects state)]
    (board-timeline (get-timelines state)
                    (get objects (cfh/get-shape-id-root-frame objects shape-id)))))

(defn set-follow
  "Make the layer `shape-id` follow another layer of its board as
  `follow` says (see `cta/set-follow`), in one undo step; nil follows
  none. A leader it cannot follow (see `cltl/can-follow?`) changes
  nothing."
  [shape-id follow]
  (ptk/reify ::set-follow
    ptk/WatchEvent
    (watch [it state _]
      (let [tl      (layer-board-timeline state shape-id)
            objects (dsh/lookup-page-objects state)
            leader  (:leader follow)
            tl'     (some-> tl (cta/set-follow shape-id follow))]
        (if (and (some? tl)
                 (not= tl tl')
                 (or (nil? leader) (cltl/can-follow? objects tl shape-id leader)))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn clear-follow
  "Make the layer `shape-id` follow none (see `set-follow`)."
  [shape-id]
  (set-follow shape-id nil))

(defn update-follow
  "Change how the layer `shape-id` follows its leader: `changes` taken
  into its follow (see `cta/follow-of`), such as `:from` `:rest` to take
  all that moves the leader from where it rests."
  [shape-id changes]
  (ptk/reify ::update-follow
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [follow (some-> (layer-board-timeline state shape-id) (cta/follow-of shape-id))]
        (rx/of (set-follow shape-id (merge follow changes)))
        (rx/empty)))))

(defn set-link
  "Make `property` of the layer `shape-id` play a property of another
  layer of its board as `link` says (see `cta/set-link`), in one undo
  step. A source it cannot link (see `cltl/can-link?`) changes nothing."
  [shape-id link]
  (ptk/reify ::set-link
    ptk/WatchEvent
    (watch [it state _]
      (let [tl      (layer-board-timeline state shape-id)
            objects (dsh/lookup-page-objects state)
            tl'     (some-> tl (cta/set-link shape-id link))]
        (if (and (some? tl)
                 (not= tl tl')
                 (cltl/can-link? objects tl (:source link)))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn update-link
  "Change the link of `property` of the layer `shape-id`: `changes` taken
  into it (see `cta/link-of`), such as a `:factor`."
  [shape-id property changes]
  (ptk/reify ::update-link
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [link (some-> (layer-board-timeline state shape-id) (cta/link-of shape-id property))]
        (rx/of (set-link shape-id (merge link changes)))
        (rx/empty)))))

(defn remove-link
  "Make `property` of the layer `shape-id` play its own keyframes again
  (see `cta/remove-link`), in one undo step."
  [shape-id property]
  (ptk/reify ::remove-link
    ptk/WatchEvent
    (watch [it state _]
      (let [tl  (layer-board-timeline state shape-id)
            tl' (some-> tl (cta/remove-link shape-id property))]
        (if (and (some? tl) (not= tl tl'))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

;; PATH

(defn set-path-follow
  "Make the layer `shape-id` ride the outline of another shape of its
  board as `path-follow` says (see `cta/set-path-follow`), in one undo
  step; nil rides none. A path it cannot ride (see `cltl/can-ride-path?`)
  changes nothing."
  [shape-id path-follow]
  (ptk/reify ::set-path-follow
    ptk/WatchEvent
    (watch [it state _]
      (let [tl      (layer-board-timeline state shape-id)
            objects (dsh/lookup-page-objects state)
            path    (:path path-follow)
            tl'     (some-> tl (cta/set-path-follow shape-id path-follow))]
        (if (and (some? tl)
                 (not= tl tl')
                 (or (nil? path) (cltl/can-ride-path? objects tl shape-id path)))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn clear-path-follow
  "Make the layer `shape-id` ride no path (see `set-path-follow`)."
  [shape-id]
  (set-path-follow shape-id nil))

(defn update-path-follow
  "Change how the layer `shape-id` rides its path: `changes` taken into
  it (see `cta/path-follow-of`), such as `:orient`."
  [shape-id changes]
  (ptk/reify ::update-path-follow
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [path-follow (some-> (layer-board-timeline state shape-id) (cta/path-follow-of shape-id))]
        (rx/of (set-path-follow shape-id (merge path-follow changes)))
        (rx/empty)))))

;; WIGGLE

(def ^:private wiggle-amplitudes
  "How much a new wiggle shakes each property, in its unit (see
  `cta/schema:wiggle`)."
  {:position 10 :x 10 :y 10 :width 10 :height 10 :rotation 10
   :scale 0.1 :scale-x 0.1 :scale-y 0.1 :opacity 0.2
   :rotate-x 10 :rotate-y 10 :translate-z 20 :blur 2})

(defn wiggle-amplitude
  "How much a new wiggle of `property` shakes, in its unit (see
  `wiggle-amplitudes`)."
  [property]
  (get wiggle-amplitudes property 10))

(defn new-wiggle
  "A wiggle of `property` as it starts: twice a second, by the amount
  `wiggle-amplitude` gives, a seed of its own."
  [property]
  {:property property
   :frequency 2
   :amplitude (wiggle-amplitude property)
   :seed (cta/new-wiggle-seed)})

(defn wiggle-to
  "`wiggle` shaking `to` in place of its property, the same way (its
  settings and seed): by the amount a new wiggle of `to` starts with when
  `to` shakes in another unit (see `cta/wiggle-unit-kind`: a scale
  shakes by a share), as changing the property of a wiggle does."
  [{:keys [property] :as wiggle} to]
  (cond-> (assoc wiggle :property to)
    (not= (cta/wiggle-unit-kind to) (cta/wiggle-unit-kind property))
    (assoc :amplitude (wiggle-amplitude to))))

(defn set-wiggle
  "Make `property` of the layer `shape-id` shake as `wiggle` says (see
  `cta/set-wiggle`), in place of the wiggle of `replaced` when given, in
  one undo step."
  [shape-id wiggle & {:keys [replaced]}]
  (ptk/reify ::set-wiggle
    ptk/WatchEvent
    (watch [it state _]
      (let [tl  (layer-board-timeline state shape-id)
            tl' (some-> tl (cta/set-wiggle shape-id wiggle :replaced replaced))]
        (if (and (some? tl) (not= tl tl'))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn update-wiggle
  "Change the wiggle of `property` of the layer `shape-id`: `changes`
  taken into it (see `cta/wiggle-of`), such as an `:amplitude`, or
  another `:property` it shakes in its place; nil values back to their
  defaults."
  [shape-id property changes]
  (ptk/reify ::update-wiggle
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [wiggle (some-> (layer-board-timeline state shape-id) (cta/wiggle-of shape-id property))]
        (rx/of (set-wiggle shape-id (merge wiggle changes) :replaced property))
        (rx/empty)))))

(defn shuffle-wiggle
  "Make the wiggle of `property` of the layer `shape-id` shake another
  way: a new seed."
  [shape-id property]
  (update-wiggle shape-id property {:seed (cta/new-wiggle-seed)}))

(defn remove-wiggle
  "Make `property` of the layer `shape-id` shake no more (see
  `cta/remove-wiggle`), in one undo step."
  [shape-id property]
  (ptk/reify ::remove-wiggle
    ptk/WatchEvent
    (watch [it state _]
      (let [tl  (layer-board-timeline state shape-id)
            tl' (some-> tl (cta/remove-wiggle shape-id property))]
        (if (and (some? tl) (not= tl tl'))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn set-ik
  "Make the layer `shape-id`, the end of a chain of two follows, reach
  another layer of its board as `ik` says (see `cta/set-ik`), in one undo
  step; nil reaches none. Its elbow bends as the chain is drawn bent (see
  `ctaf/natural-bend`) unless `ik` or the goal it reached says otherwise.
  A new goal it cannot reach (see `cltl/can-reach?`) changes nothing;
  the bend and turn of a chain that cannot reach for now still change."
  [shape-id ik]
  (ptk/reify ::set-ik
    ptk/WatchEvent
    (watch [it state _]
      (let [tl      (layer-board-timeline state shape-id)
            objects (dsh/lookup-page-objects state)
            goal    (:goal ik)
            ik      (cond-> ik
                      (and (some? goal) (nil? (:bend ik)))
                      (assoc :bend (or (some-> tl (cta/ik-of shape-id) :bend)
                                       (some-> tl (ctaf/natural-bend objects shape-id))
                                       :ccw)))
            tl'     (some-> tl (cta/set-ik shape-id ik))]
        ;; only a new goal is checked: a chain broken for now keeps
        ;; what it is set to, and reaches as set once mended
        (if (and (some? tl)
                 (not= tl tl')
                 (or (nil? goal)
                     (= goal (some-> tl (cta/ik-of shape-id) :goal))
                     (cltl/can-reach? objects tl shape-id goal)))
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview))
          (rx/empty))))))

(defn clear-ik
  "Make the layer `shape-id` reach none (see `set-ik`)."
  [shape-id]
  (set-ik shape-id nil))

(defn update-ik
  "Change how the layer `shape-id` reaches its goal: `changes` taken into
  it (see `cta/ik-of`), such as `:bend` or `:turn`."
  [shape-id changes]
  (ptk/reify ::update-ik
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [ik (some-> (layer-board-timeline state shape-id) (cta/ik-of shape-id))]
        (rx/of (set-ik shape-id (merge ik changes)))
        (rx/empty)))))

(def ^:private goal-size
  "The size of the ring `add-goal` makes."
  24)

(defn add-goal
  "Give the layer `shape-id`, the end of a chain of two follows (see
  `ctaf/ik-links`), a new goal to reach: a ring on its pivot where the
  canvas shows it, a helper layer the exports leave out (see
  `cta/guide?`), selected to be moved, in one undo step. Nothing changes
  where it reaches, as its elbow bends as drawn (see `set-ik`), or as it
  was set to, with how it turns."
  [shape-id]
  (ptk/reify ::add-goal
    ptk/WatchEvent
    (watch [it state _]
      (let [page    (dsh/lookup-page state)
            objects (:objects page)
            tl      (layer-board-timeline state shape-id)
            shape   (get objects shape-id)]
        (if (and (some? tl) (some? shape) (some? (ctaf/ik-links tl objects shape-id)))
          (let [board-id (:board-id tl)
                shown    (or (get (dsh/lookup-shown-shapes state :groups? false) shape-id) shape)
                pivot    (cta/pivot-point tl shown)
                half     (/ goal-size 2)
                ring     (cts/setup-shape {:type :circle
                                           :name (dm/str (:name shape) " goal")
                                           :x (- (:x pivot) half)
                                           :y (- (:y pivot) half)
                                           :width goal-size
                                           :height goal-size
                                           :fills []
                                           :strokes [{:stroke-color "#FF3D8B"
                                                      :stroke-opacity 1
                                                      :stroke-width 2
                                                      :stroke-style :solid
                                                      :stroke-alignment :inner}]
                                           :parent-id board-id
                                           :frame-id board-id})
                ;; what it is set to stays, a new reach bends as drawn
                old      (cta/ik-of tl shape-id)
                bend     (or (:bend old) (ctaf/natural-bend tl objects shape-id) :ccw)
                tl'      (-> tl
                             (cta/set-guide (:id ring) true)
                             (cta/set-ik shape-id (assoc old :goal (:id ring) :bend bend)))
                changes  (-> (pcb/empty-changes it (:id page))
                             (pcb/with-page page)
                             (pcb/with-objects objects)
                             (pcb/add-object ring)
                             (pcb/change-timeline board-id tl'))
                undo-id  (js/Symbol)]
            (rx/of (dwu/start-undo-transaction undo-id)
                   (dch/commit-changes changes)
                   (dws/select-shapes (d/ordered-set (:id ring)))
                   (dwu/commit-undo-transaction undo-id)
                   (apply-preview)))
          (rx/empty))))))

(defn picking-leader
  "The layer whose leader, or goal (see `picking-purpose`), the next
  click on a layer picks (see `pick-leader`), if any."
  [state]
  (dm/get-in state [:workspace-animation :picking-leader]))

(defn picking-purpose
  "What the pick of the layer `picking-leader` is for: its leader
  (`:leader`, see `pick-leader`), its goal (`:goal`, see `pick-goal`),
  the path it rides (`:path`, see `pick-path`) or the source of the link
  of a property (`[:link property]`, see `pick-link-source`)."
  [state]
  (dm/get-in state [:workspace-animation :picking-purpose] :leader))

(defn- end-pick-leader
  "End the pick of a leader or goal of `shape-id` (see `pick-leader` and
  `pick-goal`), whose leader is `leader`, or goal `goal`, or none.
  `shape-id` stays selected, while it is on the page."
  [shape-id {:keys [leader goal path source property]}]
  (ptk/reify ::end-pick-leader
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation dissoc :picking-leader :picking-purpose))

    ptk/WatchEvent
    (watch [_ state _]
      (if (and (some? shape-id) (contains? (dsh/lookup-page-objects state) shape-id))
        (let [tl     (layer-board-timeline state shape-id)
              follow (some-> tl (cta/follow-of shape-id))]
          (rx/concat
           (cond
             (and (some? leader) (not= leader shape-id))
             (rx/of (set-follow shape-id (assoc follow :leader leader)))

             (and (some? goal) (not= goal shape-id))
             ;; as stored: an elbow never set bends as drawn
             (rx/of (set-ik shape-id (assoc (dm/get-in tl [:tracks shape-id :ik]) :goal goal)))

             (and (some? path) (not= path shape-id))
             (rx/of (set-path-follow shape-id (assoc (some-> tl (cta/path-follow-of shape-id)) :path path)))

             (and (some? source) (some? property))
             (rx/of (set-link shape-id (assoc (or (some-> tl (cta/link-of shape-id property))
                                                  {:property property :source-property property})
                                              :source source)))

             :else
             (rx/empty))
           (rx/of (dws/select-shape shape-id))))
        (rx/empty)))))

(defn cancel-pick-leader
  "Stop waiting for a leader to be picked (see `pick-leader`)."
  []
  (end-pick-leader nil {}))

(defn pick-leader-at
  "A click on the canvas or in the layers while a leader or goal is
  picked (see `pick-leader` and `pick-goal`): the layer `leader-id`
  clicked becomes the leader, or the goal. A click on nothing (nil), or
  on a layer it cannot follow or reach (see `cltl/can-follow?` and
  `cltl/can-reach?`), leaves the pick waiting for another: a click lands
  before the canvas knows the layer under the pointer when it comes at
  once."
  [leader-id]
  (ptk/reify ::pick-leader-at
    ptk/WatchEvent
    (watch [_ state _]
      (let [shape-id (picking-leader state)
            tl       (some->> shape-id (layer-board-timeline state))
            objects  (dsh/lookup-page-objects state)
            purpose  (picking-purpose state)
            goal?    (= :goal purpose)
            path?    (= :path purpose)
            link     (when (vector? purpose) (second purpose))]
        (if (and (some? leader-id)
                 (some? tl)
                 (cond
                   (some? link) (cltl/can-link? objects tl leader-id)
                   goal?        (cltl/can-reach? objects tl shape-id leader-id)
                   path?        (cltl/can-ride-path? objects tl shape-id leader-id)
                   :else        (cltl/can-follow? objects tl shape-id leader-id)))
          (rx/of (end-pick-leader shape-id (cond
                                             (some? link) {:source leader-id :property link}
                                             goal?        {:goal leader-id}
                                             path?        {:path leader-id}
                                             :else        {:leader leader-id})))
          (rx/empty))))))

(def ^:private pick-endings
  "What ends the pick of a leader, as nothing can be picked then: leaving
  motion mode, the page or the file."
  #{::close-timeline
    :app.main.data.workspace.pages/finalize-page
    :app.main.data.workspace/finalize-workspace})

(defn- pick
  "Make the next layer clicked on the canvas or in the layers the leader
  (`purpose` `:leader`) or the goal (`:goal`) of the layer `shape-id`,
  see `pick-leader` and `pick-goal`."
  [shape-id purpose]
  (ptk/reify ::pick-leader
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation
              #(if (= :leader purpose)
                 (-> (assoc % :picking-leader shape-id) (dissoc :picking-purpose))
                 (assoc % :picking-leader shape-id :picking-purpose purpose))))

    ptk/WatchEvent
    (watch [_ _ stream]
      (let [of-type (fn [types] (rx/filter #(contains? types (ptk/type %)) stream))]
        (->> (rx/merge
              ;; a selection made otherwise moves on
              (->> (of-type #{::dws/select-shape ::dws/select-shapes})
                   (rx/map #(cancel-pick-leader)))
              ;; Esc deselects
              (->> (of-type #{::dws/deselect-all})
                   (rx/map #(end-pick-leader shape-id {})))
              (->> (of-type pick-endings)
                   (rx/map #(cancel-pick-leader))))
             (rx/take 1)
             (rx/take-until (of-type #{::pick-leader ::end-pick-leader})))))))

(defn pick-leader
  "Make the next layer clicked on the canvas or in the layers (see
  `pick-leader-at`, they wait for a click then) the leader of the layer
  `shape-id` (see `set-follow`), which stays selected. Esc cancels,
  `shape-id` still selected; so does picking again (the picker of the
  Follow section). A selection made otherwise (a right-click, select
  all, a duplicate, Tab, a drag in the layers) and leaving motion mode,
  the page or the file end it with no leader."
  [shape-id]
  (pick shape-id :leader))

(defn pick-goal
  "Make the next layer clicked on the canvas or in the layers the goal
  the layer `shape-id` reaches (see `set-ik`), as `pick-leader` does for
  a leader."
  [shape-id]
  (pick shape-id :goal))

(defn pick-path
  "Make the next shape clicked on the canvas or in the layers the path
  the layer `shape-id` rides (see `set-path-follow`), as `pick-leader`
  does for a leader."
  [shape-id]
  (pick shape-id :path))

(defn pick-link-source
  "Make the next layer clicked on the canvas or in the layers the source
  `property` of the layer `shape-id` plays (see `set-link`), as
  `pick-leader` does for a leader."
  [shape-id property]
  (pick shape-id [:link property]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TIMELINE CRUD
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn delete-timeline
  [board-id]
  (ptk/reify ::delete-timeline
    ptk/WatchEvent
    (watch [it state _]
      (rx/of (commit-timeline it state board-id nil)
             (dwm/clear-local-transform)))))

(defn- update-current-timeline
  "Apply `f` to the current timeline (a new one when the active board has
  none yet) and commit the result."
  [f]
  (ptk/reify ::update-current-timeline
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-or-new-timeline state)]
        (let [tl' (f tl)]
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview)))
        (rx/empty)))))

(defn set-duration
  "Make the timeline of the active board `duration` ms long, whole (a
  field that scrubs gives fractions), at least 1 ms."
  [duration]
  (update-current-timeline #(assoc % :duration (max 1 (mth/round duration)))))

(defn set-export
  "Keep with the timeline of the board `board-id` how it is exported as
  an animation (see `cta/schema:export`), which the export panel offers
  again."
  [board-id export]
  (ptk/reify ::set-export
    ptk/WatchEvent
    (watch [it state _]
      ;; A board that only has animated copies gets a timeline for it,
      ;; as long as they play (see `cltl/with-copies-clock`).
      (let [objects   (dsh/lookup-page-objects state)
            timelines (get-timelines state)
            stored?   (contains? timelines board-id)]
        (if-let [tl (board-timeline timelines (get objects board-id))]
          (let [copies (vals (copy-timelines objects timelines (dsh/lookup-libraries state) board-id))
                tl     (cond-> tl
                         (not stored?) (cltl/with-copies-clock copies false))]
            (rx/of (commit-timeline it state board-id (update tl :export merge export))))
          (rx/empty))))))

(defn rename-timeline
  [name]
  (update-current-timeline #(assoc % :name name)))

(defn toggle-autoplay
  "Play the timeline when the prototype shows its board, or keep the board
  at rest there until it is played (see `cta/autoplay?`)."
  []
  (update-current-timeline #(cta/with-autoplay % (not (cta/autoplay? %)))))

(defn set-playback-mode
  "Set what playback does at the end of the timeline, one of
  `cta/playback-modes`."
  [mode]
  (update-current-timeline #(-> % (assoc :playback mode) (dissoc :loop))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; KEYFRAME CRUD
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- row-values
  "`shape-values-at`, with the rows of `properties` (and optional `index`)
  of `shape` played even while hidden, so a keyframe added to one of them
  keeps its animation."
  [tl objects shape properties index time]
  (let [shape-id (:id shape)
        tl       (reduce (fn [tl property]
                           (cond-> tl
                             (cta/slot-flag? tl shape-id :hidden property index)
                             (cta/toggle-slot-flag shape-id :hidden property index)))
                         tl
                         properties)]
    (shape-values-at tl objects shape time)))

(defn- inserted-keyframe
  "A keyframe of `property` (and optional `index`) of `shape-id` at `time`
  that leaves the animation as it is: the value `values` (see
  `row-values`) gives there, with the timing of the segment it splits
  (see `cta/split-timing`)."
  [tl values shape-id property index time]
  (cond-> (merge {:time time
                  :property property
                  :value (cta/value-of values property index)}
                 (cta/split-timing tl shape-id property index time))
    (some? index) (assoc :index index)))

(defn- outline-too-large
  "The warning that an outline is past what a keyframe or its row holds
  (see `ctao/row-takes?`)."
  []
  (ntf/warn (tr "workspace.animation.outline-too-large"
                ctao/max-outline-segments ctao/max-outline-row-segments)))

(defn- outline-takes?
  "Whether the row of outlines of `shape-id` in `tl` takes `value` at
  `time`, in place of the one there (see `ctao/row-takes?`)."
  [tl shape-id time value]
  (ctao/row-takes? (:keyframes (cta/get-track tl shape-id))
                   #(and (= :content (:property %)) (= time (:time %)))
                   value))

(defn- keyable-in?
  "Whether the timeline `tl` keys the layer `shape-id` of `objects`: the
  board itself or a layer in it, one with a track there, or one out of
  every board (see `dwam/selection-board-id`)."
  [tl objects shape-id]
  (let [board-id (:board-id tl)]
    ;; the cheap answers first: a diamond asks for each selected layer
    (or (contains? (:tracks tl) shape-id)
        (= shape-id board-id)
        (= board-id (dm/get-in objects [shape-id :frame-id]))
        (let [root (cfh/get-shape-id-root-frame objects shape-id)]
          (or (nil? root) (= root board-id))))))

(defn keyframe-state
  "How the keyframes of `properties` (optional `index`) of the layers
  `shape-ids` of `objects` stand at `time` in `timeline`, as their
  diamond shows them: `:ids`, the layers it keys, those in the board of
  the timeline (see `keyable-in?`) that have one of the properties (see
  `cta/fits-keyframe?`) and in which not all of them are locked;
  `:keyed`, whether `:all`, `:some` or `:none` of them have a keyframe
  at `time` of one of the properties not locked in it; `:animated?`,
  whether one of them animates them while not all are keyed; `:locked?`,
  whether all of those that have them are locked in them, which then
  count for `:keyed` and `:animated?`; `:pending?`, whether one of them
  has a change of them pending at `time` that no keyframe keeps yet (in
  `pending`, see `dwa/pending`)."
  [timeline objects shape-ids properties index time & {:keys [pending]}]
  (let [fitting  (filterv (fn [id]
                            (let [shape (get objects id)]
                              (and (some? shape)
                                   (or (nil? timeline) (keyable-in? timeline objects id))
                                   (some #(cta/fits-keyframe? shape {:property % :index index})
                                         properties))))
                          shape-ids)
        ;; the properties of a layer not locked in it, all when none is
        open     (fn [id]
                   (or (seq (remove #(cta/slot-flag? timeline id :locked % index) properties))
                       properties))
        locked?  (fn [id] (every? #(cta/slot-flag? timeline id :locked % index) properties))
        ids      (filterv (complement locked?) fitting)
        counted  (if (seq ids) ids fitting)
        keyed?   (fn [id] (some #(keyframe-at timeline id % time index) (open id)))
        n        (count (filter keyed? counted))
        keyed    (cond
                   (and (seq counted) (= n (count counted))) :all
                   (pos? n)                                  :some
                   :else                                     :none)]
    {:ids ids
     :keyed keyed
     :animated? (boolean (and (some? timeline)
                              (not= :all keyed)
                              (some (fn [id] (some #(cta/animated-property? timeline id % index) properties))
                                    counted)))
     :locked? (boolean (and (seq fitting) (empty? ids)))
     :pending? (boolean (and (some? pending)
                             (= time (:time pending))
                             (some (fn [id]
                                     (some #(contains? (:slots pending) [id % index]) properties))
                                   ids)))}))

(defn toggle-keyframes
  "Toggle the keyframes of `properties` of the layers `shape-ids` (or of
  the one `shape-ids` names) at the playhead, as their diamond does (see
  `keyframe-state`): when each layer it keys has one there, remove them;
  otherwise add them to the layers that have none, with the value each
  property shows there, so the animation is unchanged, or the change
  pending there, which they keep then (see `pending`). One undo step.
  Locked properties keep their keyframes, those a layer does not have
  (see `cta/fits-keyframe?`) get none, and an outline its row has no room
  for (see `ctao/row-takes?`) stays out, with a warning."
  ([shape-ids properties]
   (toggle-keyframes shape-ids properties nil))
  ([shape-ids properties index]
   (ptk/reify ::toggle-keyframes
     ptk/WatchEvent
     (watch [it state _]
       (let [shape-ids (if (uuid? shape-ids) [shape-ids] (vec shape-ids))
             objects   (dsh/lookup-page-objects state)
             existing  (current-timeline state)
             tl        (or existing
                           (when (some #(get objects %) shape-ids)
                             (current-or-new-timeline state)))
             time      (playhead state)
             {:keys [ids keyed]}
             (when (some? tl)
               (keyframe-state tl objects shape-ids properties index time))
             ;; the values shown there, with the changes pending there,
             ;; which the keyframes added keep (see `pending`)
             waiting   (pending state)
             posed     (cond-> tl (some? waiting) (with-pending waiting objects))]
         (if (seq ids)
           (let [open     #(remove (fn [property] (cta/slot-flag? tl % :locked property index)) properties)
                 ;; each layer: its keyframes there, removed when all
                 ;; have one, or the ones it gets when it has none
                 step
                 (fn [[tl refused?] shape-id]
                   (let [shape      (get objects shape-id)
                         properties (open shape-id)
                         placed     (keep #(keyframe-at tl shape-id % time index) properties)]
                     (cond
                       (= :all keyed)
                       [(reduce #(cta/remove-keyframe %1 shape-id (:id %2)) tl placed) refused?]

                       (seq placed)
                       [tl refused?]

                       :else
                       (let [values  (row-values posed objects shape properties index time)
                             ;; the properties the shape has, with a value:
                             ;; the menus of a group show those of its layers
                             fitting (filterv #(and (cta/fits-keyframe? shape {:property % :index index})
                                                    (some? (cta/value-of values % index)))
                                              properties)
                             ;; an outline its row has no room for stays out
                             takes?  #(or (not= :content %)
                                          (outline-takes? tl shape-id time (cta/value-of values :content index)))
                             adding  (filterv takes? fitting)]
                         [(-> (reduce (fn [tl property]
                                        (cta/add-keyframe tl shape-id
                                                          (inserted-keyframe tl values shape-id property index time)))
                                      tl
                                      adding)
                              (ctao/ensure-outline-box shape))
                          (or refused? (< (count adding) (count fitting)))]))))
                 [tl' refused?] (reduce step [tl false] ids)
                 changed? (not= tl tl')
                 events   (cond-> []
                            (and changed? (some? waiting))
                            (conj (forget-pending-slots (for [id ids property properties]
                                                          [id property index])))

                            changed?
                            (conj (commit-timeline it state (:board-id tl') tl')
                                  (apply-preview))

                            (and (nil? existing) changed?)
                            (conj (layout/toggle-layout-flag :animation-timeline :force? true))

                            refused?
                            (conj (outline-too-large)))]
             (apply rx/of events))
           (rx/empty)))))))

(defn add-keyframe-at
  "Add a keyframe of `property` (and optional `index`) of `shape-id` at
  `time` that leaves the animation as it is (see `inserted-keyframe`),
  select it and move the playhead to it, so its value can be changed
  right away. A locked property takes none, nor an outline its row has
  no room for (see `ctao/row-takes?`)."
  [shape-id property index time]
  (ptk/reify ::add-keyframe-at
    ptk/WatchEvent
    (watch [it state _]
      (let [tl      (current-timeline state)
            objects (dsh/lookup-page-objects state)
            shape   (get objects shape-id)
            time    (int time)]
        (if (and (some? tl)
                 (some? shape)
                 (not (cta/slot-flag? tl shape-id :locked property index)))
          (let [id     (uuid/next)
                values (row-values tl objects shape [property] index time)]
            (if (and (= :content property)
                     (not (outline-takes? tl shape-id time (cta/value-of values :content index))))
              (rx/of (outline-too-large))
              (let [tl' (-> (cta/add-keyframe tl shape-id
                                              (-> (inserted-keyframe tl values shape-id property index time)
                                                  (assoc :id id)))
                            (ctao/ensure-outline-box shape))]
                (rx/of (commit-timeline it state (:board-id tl') tl')
                       (select-keyframe shape-id id)
                       (set-playhead time)))))
          (rx/empty))))))

(defn set-value-at-playhead
  "Set `property` of `shape-id` to `value` at the playhead: the value of
  the keyframe there, or a new keyframe. For the properties a shape has
  none of its own of (see `cta/trim-properties`), which can not be
  recorded from an edit of the shape."
  [shape-id property value]
  (ptk/reify ::set-value-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (let [tl   (current-or-new-timeline state)
            time (playhead state)]
        (if-let [keyframe (keyframe-at tl shape-id property time)]
          (rx/of (set-keyframe-value shape-id (:id keyframe) value))
          (rx/of (update-current-timeline
                  #(cta/add-keyframe % shape-id
                                     (merge {:time time :property property :value value}
                                            (cta/split-timing % shape-id property nil time))))))))))

(defn animated-ids
  "The layers of `ids` whose `property` `timeline` animates with
  keyframes, as a set."
  [timeline ids property]
  (into #{} (filter #(seq (cta/property-keyframes timeline % property))) ids))

(defn set-values-at-playhead
  "Set `property` of the layers `ids` to `value` at the playhead: the
  value of the keyframe each has there, or a new keyframe with the timing
  of the segment it splits, in one undo step; as Blender keys, not
  recording, a layer animating it with no keyframe there gets none, the
  value pending there instead (see `keying`). A locked keyframe keeps its
  value (see `cta/update-keyframe`). With `entries` (`[id property
  value]` each), each its own, in one commit."
  ([ids property value]
   (set-values-at-playhead (mapv #(vector % property value) ids)))
  ([entries]
   (ptk/reify ::set-values-at-playhead
     ptk/WatchEvent
     (watch [it state _]
       (if-let [tl (current-or-new-timeline state)]
         (let [time    (playhead state)
               ;; as Blender keys, not recording, a property animated
               ;; with no keyframe here waits (see `keying`)
               waits?  (keys-pending? state)
               waits   (when waits?
                         (into []
                               (comp (filter (fn [[id property _]]
                                               (and (nil? (keyframe-at tl id property time))
                                                    (cta/animated-property? tl id property nil)
                                                    (not (cta/slot-flag? tl id :locked property nil)))))
                                     (map (fn [[id property value]]
                                            {:shape-id id :property property :value value})))
                               entries))
               waiting (into #{} (map (juxt :shape-id :property)) waits)
               tl'     (reduce (fn [tl [id property value]]
                                 (if-let [keyframe (keyframe-at tl id property time)]
                                   (cta/update-keyframe tl id (:id keyframe) #(assoc % :value value))
                                   (cta/add-keyframe tl id (merge {:time time :property property :value value}
                                                                  (cta/split-timing tl id property nil time)))))
                               tl
                               (remove (fn [[id property _]] (contains? waiting [id property])) entries))]
           (rx/concat
            (if (seq waits)
              (rx/of (pend waits))
              (rx/empty))
            (cond
              (not= tl tl')
              (rx/of (commit-timeline it state (:board-id tl') tl')
                     (apply-preview))

              (seq waits)
              (rx/of (apply-preview))

              :else
              (rx/empty))))
         (rx/empty))))))

(defn- in-board?
  "Whether `id` (of `objects`) is the board `board-id` or a layer in it."
  [objects board-id id]
  (and (some? board-id)
       (or (= id board-id)
           (= board-id (cfh/get-shape-id-root-frame objects id)))))

(defn- rest-of
  "The value of `property` (a size, or a property with a value at rest,
  see `cta/rest-value`) that `shape` has without keyframes."
  [shape property]
  (case property
    :width  (dm/get-in shape [:selrect :width])
    :height (dm/get-in shape [:selrect :height])
    (cta/rest-value shape property {:x 0 :y 0})))

(defn- record-at-playhead
  "Record `entries` (`[id property value]` each), properties the layers
  do not animate yet, at the playhead as recording records an edit (see
  `cta/record-value`): a keyframe there and, past the start, one with the
  value of the layer at 0. The layers themselves stay as they are, the
  start of the animation. A rotation turns the short way, as it does on
  the canvas."
  [entries]
  (ptk/reify ::record-at-playhead
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-or-new-timeline state)]
        (let [objects (dsh/lookup-page-objects state)
              time    (playhead state)
              tl'     (reduce
                       (fn [tl [id property value]]
                         (let [shape (get objects id)
                               old   (when (some? shape) (rest-of shape property))]
                           (if (or (nil? old) (not (number? value)) (mth/close? old value))
                             tl
                             (cta/record-value tl id property nil old
                                               (if (= property :rotation)
                                                 (+ old (cta/angle-delta old value))
                                                 value)
                                               time))))
                       tl
                       entries)]
          (if (= tl tl')
            (rx/empty)
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))
        (rx/empty)))))

(defn- in-one-undo-step
  [events]
  (let [undo-id (js/Symbol)]
    (if (> (count events) 1)
      (rx/concat (rx/of (dwu/start-undo-transaction undo-id))
                 (rx/from events)
                 (rx/of (dwu/commit-undo-transaction undo-id)))
      (rx/from events))))

(defn set-at-playhead
  "Set `property` of the layers `ids` to `value` as the design tab does:
  at the playhead for those of `motion-ids` (the layers motion mode
  shows, nil outside it) whose `property` the timeline animates (see
  `set-values-at-playhead`), with the events `(others ids)` gives for the
  others; one undo step. With `:rec-keys?`, while recording, those of the
  board of the timeline that do not animate it yet get keyframes too (see
  `record-at-playhead`) and stay as they are."
  ([ids motion-ids property value others]
   (set-at-playhead ids motion-ids property value others nil))
  ([ids motion-ids property value others {:keys [rec-keys?]}]
   (ptk/reify ::set-at-playhead
     ptk/WatchEvent
     (watch [_ state _]
       (let [shown    (set motion-ids)
             animated (animated-ids (current-timeline state) (filter shown ids) property)
             recorded (if (and rec-keys?
                               (seq shown)
                               (dm/get-in state [:workspace-animation :auto-keyframe?] false))
                        (let [objects  (dsh/lookup-page-objects state)
                              board-id (active-board-id state)]
                          (into #{}
                                (filter #(and (contains? shown %)
                                              (not (contains? animated %))
                                              (in-board? objects board-id %)))
                                ids))
                        #{})
             still    (into [] (remove #(or (contains? animated %) (contains? recorded %))) ids)]
         (in-one-undo-step
          (cond-> []
            (seq animated) (conj (set-values-at-playhead (vec animated) property value))
            (seq recorded) (conj (record-at-playhead (mapv #(vector % property value) recorded)))
            (seq still)    (into (others still)))))))))

(defn- motion-layer?
  "Whether the layer `id` of `objects` changes as motion mode changes the
  layers it shows (see `set-size-at-playhead`): one of `shown` in the
  board `board-id` of the timeline that its auto layout does not place."
  [objects shown board-id id]
  (let [shape (get objects id)]
    (and (some? shape)
         (contains? shown id)
         (in-board? objects board-id id)
         (not (and (ctl/any-layout-immediate-child? objects shape)
                   (not (ctl/position-absolute? shape)))))))

(defn- change-keeping-path
  "Change the layers `ids` with the modifiers `get-modifier` gives each
  (a fn of the shape) for their whole animation: their X and Y keyframes
  move along (see `::keep-path`)."
  [ids get-modifier]
  (ptk/reify ::change-keeping-path
    ptk/WatchEvent
    (watch [_ state _]
      (let [objects    (dsh/lookup-page-objects state)
            modif-tree (dwm/build-modif-tree ids objects get-modifier)
            options    {:ignore-snap-pixel true :undo-transation? false :tags #{::keep-path}}]
        (if (features/active-feature? state "render-wasm/v1")
          (rx/of (dwm/apply-wasm-modifiers modif-tree options))
          (rx/of (dwm/apply-modifiers (assoc options :modifiers modif-tree))))))))

(defn- values-at-playhead
  "The values the layers have at the playhead with the changes pending
  there (see `pending`), not those of a drag going on (see `gesture`):
  what a change there builds on, by id, or nil without a timeline."
  [state]
  (when-let [timeline (current-timeline state)]
    (let [objects  (dsh/lookup-page-objects state)
          waiting  (pending state)
          timeline (cond-> timeline (some? waiting) (with-pending waiting objects))]
      (-> (cta/resolve-animations timeline objects)
          (cta/values-at (playhead state))))))

(defn- resize-events
  "The events resizing the layers of `ratios` (id → `[rx ry]`, the width
  and height they show at the playhead over what they show now), all
  layers motion mode changes (see `motion-layer?`), each side on its
  way:
  - a size the timeline animates takes the value at the playhead times
    the ratio (see `set-values-at-playhead`), and any while recording a
    keyframe (see `record-at-playhead`): the layer itself stays as it is,
    so it grows about its pivot there and every other pose stays;
  - a size it does not animate changes the layer itself by the ratio,
    grown about its pivot (see `cta/pivot-point`), its path kept
    (`::keep-path`, see `record-canvas-edit`).
  With `coalesce?` a single change of the layers themselves goes through
  the burst of the size fields (see `dwt/update-dimensions-coalesced`)."
  [state ratios coalesce?]
  (let [objects (dsh/lookup-page-objects state)
        tl      (current-timeline state)
        values  (values-at-playhead state)
        rec?    (dm/get-in state [:workspace-animation :auto-keyframe?] false)

        {:keys [animated recorded still]}
        (reduce
         (fn [acc [id ratio]]
           (let [shape (get objects id)]
             (reduce
              (fn [acc [attr r]]
                (if (or (nil? shape) (not (number? r)) (mth/close? r 1))
                  acc
                  (let [rest (rest-of shape attr)]
                    (cond
                      (seq (cta/property-keyframes tl id attr))
                      (update acc :animated conj [id attr (* (get-in values [id attr] rest) r)])

                      rec?
                      (update acc :recorded conj [id attr (* rest r)])

                      :else
                      (update acc :still conj [id attr (* rest r) (cta/pivot-point tl shape)])))))
              acc
              [[:width (first ratio)] [:height (second ratio)]])))
         {:animated [] :recorded [] :still []}
         ratios)

        ;; the layers themselves, those of a side and a size together
        groups  (group-by (fn [[_ attr value _]] [attr value]) still)
        options (fn [entries]
                  {:tags #{::keep-path}
                   :ignore-lock? true
                   :origins (into {} (map (fn [[id _ _ point]] [id point])) entries)})]
    (cond-> []
      (seq animated) (conj (set-values-at-playhead animated))
      (seq recorded) (conj (record-at-playhead recorded))

      (and coalesce? (= 1 (count groups)))
      (into (map (fn [[[attr value] entries]]
                   (dwt/update-dimensions-coalesced (mapv first entries) attr value (options entries))))
            groups)

      (not (and coalesce? (= 1 (count groups))))
      (into (map (fn [[[attr value] entries]]
                   (dwt/update-dimensions (mapv first entries) attr value (options entries))))
            groups))))

(defn resize-at-playhead
  "Resize the layers of `ratios` (id → `[rx ry]`, the width and height
  they show at the playhead over what they show now) as motion mode does
  (see `resize-events`), as a drag of the handles on the canvas does. One
  undo step."
  [ratios]
  (ptk/reify ::resize-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (in-one-undo-step (resize-events state ratios false)))))

(defn set-size-at-playhead
  "Set `attr` (`:width` or `:height`) of the layers `ids` to `value` as
  the size fields of the design tab do. Outside motion mode (`motion-ids`
  nil) the layers change (see `dwt/update-dimensions-coalesced`). In
  motion mode, a layer of `motion-ids` motion mode changes (see
  `motion-layer?`) takes it as the size it shows at the playhead, its
  scale there too: the ratio of the two resizes it (see
  `resize-events`), its other side by the same ratio when its proportion
  is locked. A layer its auto layout places, or of another board,
  changes as outside motion mode. One undo step."
  [ids motion-ids attr value]
  (ptk/reify ::set-size-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (let [shown    (set motion-ids)
            board-id (active-board-id state)
            value    (if (string? value) (d/parse-double value) value)]
        (cond
          (not (number? value))
          (rx/empty)

          (or (empty? shown) (nil? board-id))
          (rx/of (dwt/update-dimensions-coalesced ids attr value))

          :else
          (let [objects (dsh/lookup-page-objects state)
                posed   (posed-timeline state)
                time    (playhead state)
                motion? #(motion-layer? objects shown board-id %)
                plain   (into [] (remove motion?) ids)
                ratios  (into {}
                              (keep (fn [id]
                                      (let [shape (get objects id)
                                            size  (dm/get-in (if (some? posed) (shape-at posed objects shape time) shape)
                                                             [:selrect attr])]
                                        (when (and (number? size) (not (mth/almost-zero? size)))
                                          (let [r     (/ value size)
                                                other (if (true? (:proportion-lock shape)) r 1)]
                                            [id (if (= attr :width) [r other] [other r])])))))
                              (filter motion? ids))]
            (in-one-undo-step
             (cond-> []
               (seq plain)  (conj (if (seq ratios)
                                    (dwt/update-dimensions plain attr value)
                                    (dwt/update-dimensions-coalesced plain attr value)))
               (seq ratios) (into (resize-events state ratios (empty? plain)))))))))))

(defn- turn-still
  "The events turning the layers of `deltas` (id → degrees) themselves,
  each about its pivot (see `cta/pivot-point`), their paths kept
  (`::keep-path`, see `record-canvas-edit`)."
  [state deltas]
  (if (empty? deltas)
    []
    (let [objects (dsh/lookup-page-objects state)
          tl      (current-timeline state)
          pivots  (into {} (keep (fn [[id _]]
                                   (when-let [shape (get objects id)]
                                     [id (cta/pivot-point tl shape)])))
                        deltas)]
      [(change-keeping-path (vec (keys pivots))
                            (fn [shape]
                              (ctm/rotation-modifiers shape (get pivots (:id shape)) (get deltas (:id shape)))))])))

(defn turn-at-playhead
  "Turn the layers of `deltas` (id → degrees), layers motion mode
  changes (see `motion-layer?`), as a turn on the canvas does: a rotation
  the timeline animates takes the value at the playhead plus the turn
  (see `set-values-at-playhead`), and any while recording a keyframe (see
  `record-at-playhead`), the layer itself staying as it is: it turns
  about its pivot there; a layer that does not animate it turns itself
  about its pivot, its path kept (see `turn-still`). One undo step."
  [deltas]
  (ptk/reify ::turn-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (let [objects (dsh/lookup-page-objects state)
            tl      (current-timeline state)
            values  (values-at-playhead state)
            rec?    (dm/get-in state [:workspace-animation :auto-keyframe?] false)
            deltas  (into {} (remove (fn [[_ delta]] (or (not (number? delta)) (mth/almost-zero? delta)))) deltas)
            {:keys [animated recorded still]}
            (group-by (fn [[id _]]
                        (cond
                          (seq (cta/property-keyframes tl id :rotation)) :animated
                          rec?                                          :recorded
                          :else                                         :still))
                      deltas)
            rest    #(rest-of (get objects %) :rotation)]
        (in-one-undo-step
         (cond-> []
           (seq animated)
           (conj (set-values-at-playhead
                  (mapv (fn [[id delta]] [id :rotation (+ (get-in values [id :rotation] (rest id)) delta)]) animated)))

           (seq recorded)
           (conj (record-at-playhead
                  (mapv (fn [[id delta]] [id :rotation (+ (rest id) delta)]) recorded)))

           :always
           (into (turn-still state (into {} still)))))))))

(defn set-rotation-at-playhead
  "Set the rotation of the layers `ids` to `value` as the rotation field
  of the design tab does. In motion mode, for the layers of `motion-ids`
  motion mode changes (see `motion-layer?`): one whose rotation the
  timeline animates takes the value at the playhead as it is (see
  `set-values-at-playhead`), any while recording gets keyframes (see
  `record-at-playhead`), each staying as it is; one that does not
  animate it turns itself to it about its pivot, its path kept (see
  `turn-still`). The others turn as outside motion mode, with the events
  `(others ids)` gives. One undo step."
  [ids motion-ids value others]
  (ptk/reify ::set-rotation-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (let [value    (if (string? value) (d/parse-double value) value)
            shown    (set motion-ids)
            board-id (active-board-id state)]
        (if (or (not (number? value)) (empty? shown) (nil? board-id))
          (if (number? value) (rx/from (others ids)) (rx/empty))
          (let [objects  (dsh/lookup-page-objects state)
                tl       (current-timeline state)
                posed    (posed-timeline state)
                time     (playhead state)
                rec?     (dm/get-in state [:workspace-animation :auto-keyframe?] false)
                motion?  #(motion-layer? objects shown board-id %)
                plain    (into [] (remove motion?) ids)
                animated (into [] (filter #(and (motion? %) (seq (cta/property-keyframes tl % :rotation)))) ids)
                recorded (if rec? (into [] (filter #(and (motion? %) (not (some #{%} animated)))) ids) [])
                still    (into [] (filter #(and (motion? %) (not rec?) (not (some #{%} animated)))) ids)
                shown-r  (fn [id]
                           (let [shape (get objects id)]
                             (or (:rotation (if (some? posed) (shape-at posed objects shape time) shape)) 0)))]
            (in-one-undo-step
             (cond-> []
               (seq animated) (conj (set-values-at-playhead animated :rotation value))
               (seq recorded) (conj (record-at-playhead (mapv #(vector % :rotation value) recorded)))
               (seq still)    (into (turn-still state (into {} (map (fn [id] [id (cta/angle-delta (shown-r id) value)])) still)))
               (seq plain)    (into (others plain))))))))))

(defn handle-layer
  "The layer the handles of the selection `ids` resize and turn as motion
  mode changes it (see `start-handle-resize` and `start-handle-turn`):
  in motion mode, while the canvas shows the animation, a single layer
  motion mode changes (see `motion-layer?`), not blocked; nil else, the
  handles working as outside motion mode."
  [state ids]
  (when (and (= 1 (count ids))
             (motion-mode? state)
             (some? (dsh/lookup-animation-preview state))
             (not (contains? (:workspace-layout state) :scale-text)))
    (let [id       (first ids)
          objects  (dsh/lookup-page-objects state)
          board-id (active-board-id state)]
      (when (and (motion-layer? objects #{id} board-id id)
                 (not (:blocked (get objects id))))
        id))))

(defn- shown-value
  "The value of `property` the layer `id` shows at the playhead (see
  `values-at-playhead`), as it is at rest when not animated."
  [values objects id property]
  (get-in values [id property] (rest-of (get objects id) property)))

(defn- size-slots
  "The values of a resize of the layer `id` by `[rx ry]` at the playhead,
  as a drag shows them (see `show-gesture`): each side it changes, what
  it shows times the ratio."
  [values objects id [rx ry]]
  (into {}
        (keep (fn [[attr r]]
                (when-not (mth/close? r 1)
                  [[id attr nil] (* (shown-value values objects id attr) r)])))
        [[:width rx] [:height ry]]))

(defn start-handle-resize
  "Resize the layer `id` from the handle `handler` of `shape`, where the
  canvas shows it at the playhead, until the pointer lets go, as motion
  mode resizes (see `resize-at-playhead`): about its pivot, the handle
  following the pointer (see `cta/handle-scale`), with Shift or its own
  lock in proportion. The drag shows its values at the playhead (see
  `show-gesture`) and keeps them once let go (or stopped with Escape),
  in one undo step; a failed save drops them."
  [handler id shape]
  (ptk/reify ::start-handle-resize
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-local :transform] :resize))

    ptk/WatchEvent
    (watch [_ state stream]
      (let [initial    @ms/mouse-position
            cancelled? (volatile! false)
            stopper    (plk/gesture-stopper stream cancelled?)
            zoom       (dm/get-in state [:workspace-local :zoom] 1)
            page-id    (:current-page-id state)
            layout     (:workspace-layout state)
            focus      (:workspace-focus-selected state)
            objects    (dsh/lookup-page-objects state)
            base       (get objects id)
            origin     (cta/track-origin (cta/get-track (current-timeline state) id) base)
            ;; a group boxed around its animated layers scales about
            ;; where its own animation puts its pivot
            turning    (cltl/turning-shape shape)
            pivot      (when-not (identical? turning shape) (cta/origin-point turning origin))
            values     (values-at-playhead state)
            turned?    (not (mth/almost-zero? (mod (or (:rotation shape) 0) 360)))
            ratio      (volatile! nil)

            ratios
            (->> ms/mouse-position
                 (rx/filter some?)
                 (rx/with-latest-from ms/mouse-position-shift)
                 ;; the point snaps as a resize does, the layer not turned
                 (rx/switch-map
                  (fn [[point shift?]]
                    (if turned?
                      (rx/of [point shift?])
                      (->> (snap/closest-snap-point page-id [base] objects layout zoom focus point)
                           (rx/map (fn [snapped] [snapped shift?]))))))
                 (rx/map (fn [[point shift?]]
                           (let [lock? (or (boolean shift?) (true? (:proportion-lock base)))
                                 scale (cta/handle-scale shape origin handler point lock? :pivot pivot)]
                             [(:x scale) (:y scale)])))
                 (rx/tap #(vreset! ratio %))
                 (rx/share))]
        (rx/concat
         ;; it starts once the pointer moves a little, as a resize does
         (->> ms/mouse-position
              (rx/filter some?)
              (rx/map #(gpt/length (gpt/to-vec initial %)))
              (rx/filter #(> % (/ 10 zoom)))
              (rx/take 1)
              (rx/take-until stopper)
              (rx/mapcat (fn [_]
                           (->> ratios
                                (rx/sample mconst/resize-sample-time)
                                (rx/map #(show-gesture (size-slots values objects id %)))
                                (rx/take-until stopper)))))
         (rx/defer
          #(cond
             @cancelled?
             (rx/of (drop-gesture) (dwt/cancel-transform))

             (some? @ratio)
             (rx/of (resize-at-playhead {id @ratio}) (drop-gesture) (dwt/finish-transform))

             :else
             (rx/of (drop-gesture) (dwt/finish-transform)))))))))

(defn- turn-angle
  "The angle of a turn on the canvas from the start: the angle round
  `pivot` from `initial` to `point`, snapped to 45 degrees with `mod?`
  and 15 with `shift?` as a turn snaps, the short way (-180 to 180)."
  [pivot initial point mod? shift?]
  (let [angle (- (gpt/angle point pivot) (gpt/angle initial pivot))
        angle (mod angle 360)
        angle (if mod? (* (mth/floor (/ angle 45)) 45) angle)
        angle (if shift? (* (mth/floor (/ angle 15)) 15) angle)]
    (cta/angle-delta 0 angle)))

(defn start-handle-turn
  "Turn the layer `id`, `shape` where the canvas shows it at the
  playhead, from its rotation handles until the pointer lets go, as
  motion mode turns (see `turn-at-playhead`): about its pivot where it
  shows, snapped to 15 degrees with Shift and 45 with Mod. The drag
  shows its values at the playhead (see `show-gesture`) and keeps them
  once let go (or stopped with Escape), in one undo step; a failed save
  drops them."
  [id shape]
  (ptk/reify ::start-handle-turn
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-local :transform] :rotate))

    ptk/WatchEvent
    (watch [_ state stream]
      (let [initial    @ms/mouse-position
            cancelled? (volatile! false)
            stopper    (plk/gesture-stopper stream cancelled?)
            objects    (dsh/lookup-page-objects state)
            origin     (cta/track-origin (cta/get-track (current-timeline state) id) (get objects id))
            pivot      (cta/origin-point (cltl/turning-shape shape) origin)
            values     (values-at-playhead state)
            from       (shown-value values objects id :rotation)
            turn       (volatile! nil)]
        (if (nil? initial)
          (rx/of (dwt/finish-transform))
          (rx/concat
           (->> ms/mouse-position
                (rx/filter some?)
                (rx/with-latest-from ms/mouse-position-mod ms/mouse-position-shift)
                (rx/map (fn [[point mod? shift?]] (turn-angle pivot initial point mod? shift?)))
                (rx/tap #(vreset! turn %))
                (rx/sample mconst/rotation-sample-time)
                (rx/map #(show-gesture {[id :rotation nil] (+ from %)}))
                (rx/take-until stopper))
           (rx/defer
            #(cond
               @cancelled?
               (rx/of (drop-gesture) (dwt/cancel-transform))

               (and (some? @turn) (not (mth/almost-zero? @turn)))
               (rx/of (turn-at-playhead {id @turn}) (drop-gesture) (dwt/finish-transform))

               :else
               (rx/of (drop-gesture) (dwt/finish-transform))))))))))

(defn tilt-layers
  "Tilt the layers `ids` to `[rx ry]` (degrees, see
  `app.common.geom.tilt`), as a drag of the 3D tool or of the handles on
  the canvas does: a layer of `motion-ids` (those motion mode shows, nil
  outside it) whose axis the timeline animates takes the value at the
  playhead (see `set-values-at-playhead`); flat is no tilt at all. A
  hidden 3D shows again (see `gtl/hide-tilt`)."
  [ids motion-ids [rx ry]]
  (ptk/reify ::tilt-layers
    ptk/WatchEvent
    (watch [_ state _]
      (let [timeline (current-timeline state)
            shown    (filterv (set motion-ids) ids)
            on-x     (animated-ids timeline shown :rotate-x)
            on-y     (animated-ids timeline shown :rotate-y)
            tilt     (fn [shape animated attr value]
                       (if (contains? animated (:id shape))
                         shape
                         (gtl/set-tilt-value shape attr value)))]
        (rx/from
         (cond-> [(dwsh/update-shapes ids #(-> (gtl/show-tilt %)
                                               (tilt on-x :rotate-x rx)
                                               (tilt on-y :rotate-y ry)))]
           (seq on-x) (conj (set-values-at-playhead (vec on-x) :rotate-x rx))
           (seq on-y) (conj (set-values-at-playhead (vec on-y) :rotate-y ry))))))))

(defn set-layer-values
  "Set `attr` (`:rotate-x`, `:rotate-y` or `:translate-z`) of the layers
  of `values` (id → value), as a drag of the 3D gizmo on the canvas does
  (see `app.main.ui.workspace.viewport.gizmo`): in motion mode
  (`motion?`) a layer whose value the timeline animates takes it at the
  playhead; none is no value at all. A hidden 3D shows again (see
  `gtl/hide-tilt`)."
  [values motion? attr]
  (ptk/reify ::set-layer-values
    ptk/WatchEvent
    (watch [_ state _]
      (let [timeline (current-timeline state)
            animated (if motion?
                       (into #{} (filter #(seq (cta/property-keyframes timeline % attr))) (keys values))
                       #{})
            ids      (into [] (remove animated) (keys values))]
        (rx/from
         (cond-> []
           (seq ids)
           (conj (dwsh/update-shapes ids #(gtl/set-tilt-value % attr (get values (:id %)))))

           (seq animated)
           (into (map #(set-value-at-playhead % attr (get values %))) animated)))))))

(defn set-tilt-origin
  "Set the point the 3D rotation of the layers `ids` turns them about at
  rest to the fractions `fx`, `fy` of their boxes (see
  `gtl/tilt-origin`), an axis given as nil as each has it: their middle is
  none. Their animations turn about it too unless they have a pivot of
  their own (see `set-track-origin`)."
  [ids fx fy]
  (ptk/reify ::set-tilt-origin
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (dwsh/update-shapes
              (vec ids)
              (fn [shape]
                (let [[ox oy] (gtl/tilt-origin shape)
                      fx      (or fx ox)
                      fy      (or fy oy)]
                  (if (and (mth/close? fx 0.5) (mth/close? fy 0.5))
                    (dissoc shape :tilt-origin)
                    (assoc shape :tilt-origin {:x fx :y fy})))))))))

(defn set-tilt-values
  "Set `attr` (`:rotate-x`, `:rotate-y` or `:translate-z`) of the layers
  `ids` to `value`, as a field of the design tab does: none at 0; a hidden
  3D shows again (see `gtl/hide-tilt`)."
  [ids attr value]
  (ptk/reify ::set-tilt-values
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (dwsh/update-shapes (vec ids) #(gtl/set-tilt-value % attr value))))))

(defn hide-tilt
  "Show the layers `ids` flat and keep their tilt and depth to come back
  (`hide?`), or bring them back (see `gtl/hide-tilt`): one undo step."
  [ids hide?]
  (ptk/reify ::hide-tilt
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (dwsh/update-shapes (vec ids) (if hide? gtl/hide-tilt gtl/show-tilt))))))

(defn unflatten-spaces
  "Take away from the groups and boards `ids` set to be 3D spaces what
  flattens them and can go (see `gtl/unflatten`): one undo step."
  [ids]
  (ptk/reify ::unflatten-spaces
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (dwsh/update-shapes (vec ids) gtl/unflatten)))))

(defn move-vanishing-point
  "Move the vanishing point of the board `board-id` to the fractions `[fx
  fy]` of its box (see `app.common.geom.tilt/vanishing-point`): a part of
  it the timeline animates takes the value at the playhead in motion mode
  (`motion?`)."
  [board-id motion? [fx fy]]
  (ptk/reify ::move-vanishing-point
    ptk/WatchEvent
    (watch [_ state _]
      (let [timeline  (current-timeline state)
            animated? (fn [attr]
                        (and motion? (seq (cta/property-keyframes timeline board-id attr))))
            fx        (mth/precision (mth/clamp fx -10 10) 4)
            fy        (mth/precision (mth/clamp fy -10 10) 4)]
        (rx/from
         (cond-> [(dwsh/update-shapes [board-id]
                                      #(cond-> %
                                         (not (animated? :perspective-x)) (assoc :perspective-x fx)
                                         (not (animated? :perspective-y)) (assoc :perspective-y fy)))]
           (animated? :perspective-x) (conj (set-value-at-playhead board-id :perspective-x fx))
           (animated? :perspective-y) (conj (set-value-at-playhead board-id :perspective-y fy))))))))

(defn- cast?
  "Whether `shadow` falls from `light` already (see `gtl/cast-shadow`),
  within the hundredth of a px it rounds its offset to: casting it again
  may round it the other way."
  [light shadow]
  (let [cast (gtl/cast-shadow light shadow)]
    (and (mth/close? (or (:offset-x shadow) 0) (:offset-x cast) 0.011)
         (mth/close? (or (:offset-y shadow) 0) (:offset-y cast) 0.011))))

(defn- uncast-ids
  "The ids of the layers of `objects` among `ids` (and in them) whose
  shadows the light of their board casts (`:shadows` of its `:light`)
  and do not fall from it (see `gtl/cast-shadow`): the layers whose
  nearest board it is."
  [objects ids]
  (into #{}
        (comp (mapcat #(cons % (cfh/get-children-ids objects %)))
              (keep (fn [id]
                      (let [shape (get objects id)
                            light (dm/get-in objects [(:frame-id shape) :light])]
                        (when (and (true? (:shadows light))
                                   (not= id (:frame-id shape))
                                   (not-every? #(cast? light %) (:shadow shape)))
                          id)))))
        ids))

(defn cast-shadows-of
  "Turn the shadows of the layers `ids` (and those in them) whose light
  casts them away from it, in the undo step `undo-group` (see
  `watch-cast-shadows`)."
  [ids undo-group]
  (ptk/reify ::cast-shadows-of
    ptk/WatchEvent
    (watch [_ state _]
      (let [objects (dsh/lookup-page-objects state)
            uncast  (uncast-ids objects ids)]
        (if (empty? uncast)
          (rx/empty)
          (rx/of (dwsh/update-shapes (vec uncast)
                                     (fn [shape]
                                       (let [light (dm/get-in objects [(:frame-id shape) :light])]
                                         (update shape :shadow (fn [shadows] (mapv #(gtl/cast-shadow light %) shadows)))))
                                     {:undo-group undo-group})))))))

(defn- changed-ids
  "The ids of the shapes `changes` add, change or move."
  [changes]
  (into #{}
        (mapcat (fn [{:keys [type id shapes]}]
                  (case type
                    (:add-obj :mod-obj) [id]
                    :mov-objects        shapes
                    nil)))
        changes))

(defn watch-cast-shadows
  "Watch the edits of the page for layers whose shadows the light of their
  board casts and that do not fall from it: a shadow added or changed, a
  layer pasted or moved into such a board, the light of a board turned or
  set to cast them. They are turned away from the light as it rests, each
  as long as it is, in the undo step of the edit; as the light turns, they
  play turning with it (see `cta/resolve-animations`). Undo and redo are
  left alone."
  []
  (ptk/reify ::watch-cast-shadows
    ptk/WatchEvent
    (watch [_ _ stream]
      (let [stopper (->> stream
                         (rx/map ptk/type)
                         (rx/filter #(or (= :app.main.data.workspace.pages/finalize-page %)
                                         (= ::watch-cast-shadows %))))]
        (->> stream
             (rx/filter dch/commit?)
             (rx/map deref)
             (rx/filter #(and (= :local (:source %)) (:save-undo? %)))
             (rx/map (fn [{:keys [redo-changes undo-group]}]
                       (let [ids (changed-ids redo-changes)]
                         (when (seq ids)
                           (cast-shadows-of ids undo-group)))))
             (rx/filter some?)
             (rx/take-until stopper))))))

(defn retime-keyframes
  "Commit `base` (the timeline as it was when a drag started) with the
  keyframes of `shape-ids` retimed from the span `from` to `to`."
  [base shape-ids from to]
  (ptk/reify ::retime-keyframes
    ptk/WatchEvent
    (watch [it state _]
      (let [tl' (cta/retime-keyframes base shape-ids from to)]
        (rx/of (commit-timeline it state (:board-id tl') tl')
               (apply-preview))))))

(defn shift-keyframes-from
  "Commit `base` (the timeline as it was when a drag started) with the
  keyframes of `keyframes` moved `dt` ms along (see `cta/shift-keyframes`)."
  [base keyframes dt]
  (ptk/reify ::shift-keyframes-from
    ptk/WatchEvent
    (watch [it state _]
      (let [tl' (cta/shift-keyframes base keyframes dt)]
        (rx/of (commit-timeline it state (:board-id tl') tl')
               (apply-preview))))))

(defn shift-selected-keyframes
  "Move the selected keyframes `dt` ms along, as the arrow keys do. The
  playhead goes along when it is on one of them, so the value field keeps
  showing that keyframe."
  [dt]
  (ptk/reify ::shift-selected-keyframes
    ptk/WatchEvent
    (watch [it state _]
      (let [tl       (current-timeline state)
            selected (dm/get-in state [:workspace-animation :selected-kfs])]
        (if (and (some? tl) (seq selected))
          (let [tl'     (cta/shift-keyframes tl selected dt)
                time-of (fn [tl {:keys [shape-id keyframe-id]}]
                          (:time (d/seek #(= keyframe-id (:id %))
                                         (dm/get-in tl [:tracks shape-id :keyframes]))))
                ;; how far they went (a locked one stays)
                moved   (or (some #(let [from (time-of tl %) to (time-of tl' %)]
                                     (when (not= from to) (- to from)))
                                  selected)
                            0)
                on?     (some #(= (playhead state) (time-of tl %)) selected)]
            (rx/concat
             (rx/of (commit-timeline it state (:board-id tl') tl'))
             (if (and on? (not (zero? moved)))
               (rx/of (set-playhead (+ (playhead state) moved)))
               (rx/of (apply-preview)))))
          (rx/empty))))))

(defn set-trim-mode
  "Make the trim of the group `shape-id` draw the layers in it `mode`:
  `:together` or `:in-turn` (see `cta/trim-mode-of`)."
  [shape-id mode]
  (ptk/reify ::set-trim-mode
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (let [tl' (cta/set-trim-mode tl shape-id mode)]
          (if (= tl tl')
            (rx/empty)
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))
        (rx/empty)))))

(defn- move-keeping-path
  "Move the layer `shape-id` by `delta` for its whole animation: its X
  and Y keyframes move along (see `::keep-path`)."
  [shape-id delta]
  (change-keeping-path [shape-id] (constantly (ctm/move-modifiers delta))))

(defn set-track-origin
  "Set the scale/rotation pivot of `shape-id` (normalized 0–1): a board
  with no animation yet gets its timeline. The one it has without one
  (see `cta/track-origin`) is stored as none. Where the layer is turned
  or scaled at the playhead, as it shows there (see `posed-timeline`),
  another pivot would make it jump: it moves back by as much for its
  whole animation, its path too (see `cltl/pivot-shift` and
  `move-keeping-path`), so it stays where it is there, whatever the
  keying; at rest it then lies elsewhere. One undo step. Outside motion
  mode, where the canvas shows the layers at rest, only the pivot
  changes."
  [shape-id ox oy]
  (ptk/reify ::set-track-origin
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-or-new-timeline state)]
        (let [objects (dsh/lookup-page-objects state)
              shape   (get objects shape-id)
              tl'     (cta/set-track-origin tl shape-id ox oy shape)
              ;; in motion mode, where the canvas shows the layers posed
              shift   (when (and (some? shape) (dwam/motion-mode? state))
                        (cltl/pivot-shift (or (posed-timeline state) tl) objects shape-id
                                          (cta/track-origin (cta/get-track tl' shape-id) shape)
                                          (playhead state)))
              undo-id (js/Symbol)]
          (if (and (some? shift) (>= (gpt/length shift) 0.01))
            (rx/of (dwu/start-undo-transaction undo-id)
                   (commit-timeline it state (:board-id tl') tl')
                   (move-keeping-path shape-id (gpt/negate shift))
                   (dwu/commit-undo-transaction undo-id)
                   (apply-preview))
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))
        (rx/empty)))))

(defn set-keyframe-value
  [shape-id keyframe-id value]
  (ptk/reify ::set-keyframe-value
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (let [tl' (cta/update-keyframe tl shape-id keyframe-id
                                       #(assoc % :value value))]
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview)))
        (rx/empty)))))

(defn set-keyframe-values
  "Give each keyframe of `values` (`{{:shape-id :keyframe-id} value}`)
  its value, as one undo step; a locked one keeps its own (see
  `cta/update-keyframe`)."
  [values]
  (ptk/reify ::set-keyframe-values
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (let [tl' (reduce-kv (fn [tl {:keys [shape-id keyframe-id]} value]
                               (cta/update-keyframe tl shape-id keyframe-id #(assoc % :value value)))
                             tl
                             values)]
          (if (= tl tl')
            (rx/empty)
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))
        (rx/empty)))))

(defn- with-easing
  "`keyframe` with the easing of the segment that starts at it set by
  hand, no token sets it: `:hold` keeps its value until the next keyframe
  instead."
  [keyframe easing]
  (if (= easing :hold)
    (-> keyframe
        (assoc :interpolation :step)
        (dissoc :applied-tokens))
    (-> keyframe
        (assoc :easing easing)
        (dissoc :interpolation :applied-tokens))))

(defn- update-keyframes
  "Commit the timeline with `f` applied to the keyframes `refs`
  (`{:shape-id :keyframe-id}`), as one undo step; a locked one stays as
  it is (see `cta/update-keyframe`)."
  [it state refs f]
  (if-let [tl (current-timeline state)]
    (let [tl' (reduce (fn [tl {:keys [shape-id keyframe-id]}]
                        (cta/update-keyframe tl shape-id keyframe-id f))
                      tl
                      refs)]
      (if (= tl tl')
        (rx/empty)
        (rx/of (commit-timeline it state (:board-id tl') tl')
               (apply-preview))))
    (rx/empty)))

(defn set-keyframes-easing
  "Set the easing of the segments that start at the keyframes `refs`
  (`{:shape-id :keyframe-id}`), as the easing popup does for the selected
  ones (see `with-easing`): one undo step."
  [refs easing]
  (ptk/reify ::set-keyframes-easing
    ptk/WatchEvent
    (watch [it state _]
      (update-keyframes it state refs #(with-easing % easing)))))

(defn set-keyframe-easing
  "Set the easing of the segment that starts at a keyframe. `:hold` keeps
  its value until the next keyframe instead."
  [shape-id keyframe-id easing]
  (set-keyframes-easing #{{:shape-id shape-id :keyframe-id keyframe-id}} easing))

(defn easing-clipboard
  "The easing copied (see `copy-easing`), nil before one is."
  [state]
  (dm/get-in state [:workspace-animation :easing-clipboard]))

(defn copy-easing
  "Keep the easing of the keyframe `keyframe-id` of `shape-id` to paste on
  others (see `paste-easing`): its curve or spring, a hold, and the easing
  token it binds. It stays for the session, from board to board."
  [shape-id keyframe-id]
  (ptk/reify ::copy-easing
    ptk/UpdateEvent
    (update [_ state]
      (if-let [keyframe (d/seek #(= keyframe-id (:id %))
                                (dm/get-in (current-timeline state) [:tracks shape-id :keyframes]))]
        (assoc-in state [:workspace-animation :easing-clipboard]
                  (select-keys keyframe [:easing :interpolation :applied-tokens]))
        state))))

(defn paste-easing
  "Give the keyframes `refs` (`{:shape-id :keyframe-id}`) the easing
  copied (see `copy-easing`), as one undo step; a locked one keeps its
  own (see `cta/update-keyframe`)."
  [refs]
  (ptk/reify ::paste-easing
    ptk/WatchEvent
    (watch [it state _]
      (let [easing (easing-clipboard state)
            tl     (current-timeline state)]
        (if (and (some? easing) (some? tl))
          (let [tl' (reduce (fn [tl {:keys [shape-id keyframe-id]}]
                              (cta/update-keyframe tl shape-id keyframe-id
                                                   #(merge (dissoc % :easing :interpolation :applied-tokens)
                                                           easing)))
                            tl
                            refs)]
            (if (= tl tl')
              (rx/empty)
              (rx/of (commit-timeline it state (:board-id tl') tl')
                     (apply-preview))))
          (rx/empty))))))

(defn bind-keyframes-easing
  "Bind the easing of the keyframes `refs` (`{:shape-id :keyframe-id}`)
  to the design token `token-name` (a cubic bezier or a spring token),
  their `easing` the one the token gives now (see `cta/token-setting`);
  token changes set it from then on (see `cta/resolve-timeline-tokens`).
  One undo step."
  [refs token-name easing]
  (ptk/reify ::bind-keyframes-easing
    ptk/WatchEvent
    (watch [it state _]
      (update-keyframes it state refs
                        (fn [keyframe]
                          (cond-> (-> keyframe
                                      (assoc :applied-tokens {:easing token-name})
                                      (dissoc :interpolation))
                            (some? easing) (assoc :easing easing)))))))

(defn bind-keyframe-easing
  "Bind the easing of the keyframe `keyframe-id` of `shape-id` to the
  design token `token-name` (see `bind-keyframes-easing`)."
  [shape-id keyframe-id token-name easing]
  (bind-keyframes-easing #{{:shape-id shape-id :keyframe-id keyframe-id}} token-name easing))

(defn delete-keyframe
  [shape-id keyframe-id]
  (ptk/reify ::delete-keyframe
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (let [tl' (cta/remove-keyframe tl shape-id keyframe-id)]
          (rx/of (commit-timeline it state (:board-id tl') tl')
                 (apply-preview)))
        (rx/empty)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MOTION PATHS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private path-samples
  "Points a motion path is drawn with between two keyframes."
  24)

(defn motion-path
  "The motion path of `shape-id`, the way its center moves, in canvas
  coordinates: `:points` along it, and `:keyframes` where both its `:x`
  and `:y` have a keyframe, with their `:point`, their handles (`:out`
  towards the next one, `:in` from the previous one, `[dx dy]`) and
  whether there is a `:next` and a `:prev` one. Nil when its position
  does not move."
  [timeline objects shape-id]
  (let [xs    (cta/property-keyframes timeline shape-id :x)
        ys    (cta/property-keyframes timeline shape-id :y)
        times (into (sorted-set) (map :time) (concat xs ys))]
    (when-let [shape (and (> (count times) 1) (get objects shape-id))]
      (let [origin   (cta/position-origin timeline objects shape-id)
            selrect  (:selrect shape)
            cx       (+ (:x origin) (/ (:width selrect 0) 2))
            cy       (+ (:y origin) (/ (:height selrect 0) 2))
            base-x   (- (:x selrect 0) (:x origin))
            base-y   (- (:y selrect 0) (:y origin))
            resolved (-> (cta/resolve-animations timeline objects)
                         (update :tracks select-keys [shape-id]))
            point    (fn [time]
                       (let [values (get (cta/values-at resolved time) shape-id)]
                         [(+ cx (get values :x base-x))
                          (+ cy (get values :y base-y))]))
            start    (first times)
            end      (last times)
            span     (- end start)
            points   (into []
                           (map #(point (+ start (* span (/ % (* path-samples (dec (count times))))))))
                           (range (inc (* path-samples (dec (count times))))))
            pairs    (into []
                           (keep (fn [time]
                                   (let [x (d/seek #(= time (:time %)) xs)
                                         y (d/seek #(= time (:time %)) ys)]
                                     (when (and x y) [time x y]))))
                           times)
            at       (fn [[_ x y]]
                       [(+ cx (:value x)) (+ cy (:value y))])]
        {:points points
         :keyframes
         (into []
               (map-indexed
                (fn [i [time x y :as pair]]
                  {:time time
                   :point (at pair)
                   :out [(:path-out x 0) (:path-out y 0)]
                   :in [(:path-in x 0) (:path-in y 0)]
                   :prev (some-> (get pairs (dec i)) at)
                   :next (some-> (get pairs (inc i)) at)}))
               pairs)}))))

(defn edited-motion-path
  "The motion path of `shape-id` (see `motion-path`) as it will be once
  `edit`, a modif-tree of `objects` in progress (a drag), is recorded in
  `timeline` at `time` (see `cta/record-edit`): as the canvas shows the
  shapes meanwhile (see `cltl/edit-preview`)."
  [timeline objects shape-id time edit]
  (let [after (cltl/edited-objects objects edit)]
    (motion-path (cta/record-edit timeline objects after time) after shape-id)))
(defn- set-path-keyframe
  "`keyframe` with the handle components `out` and `in` of its axis; a
  zero one is left out."
  [keyframe out in]
  (cond-> (dissoc keyframe :path-in :path-out)
    (and (some? out) (not (mth/almost-zero? out))) (assoc :path-out out)
    (and (some? in) (not (mth/almost-zero? in))) (assoc :path-in in)))

(defn set-path-handles
  "Set the handles of the motion path at the position keyframes of
  `shape-id` at `time`: `out` towards the next keyframe and `in` from the
  previous one, both `[dx dy]`; nil ones make it straight there."
  [shape-id time out in]
  (update-current-timeline
   (fn [tl]
     (reduce (fn [tl [property axis]]
               (if-let [keyframe (keyframe-at tl shape-id property time)]
                 (cta/update-keyframe tl shape-id (:id keyframe)
                                      #(set-path-keyframe % (get out axis) (get in axis)))
                 tl))
             tl
             [[:x 0] [:y 1]]))))

(defn toggle-path-smooth
  "Curve the motion path through the position keyframes of `shape-id` at
  `time` along its neighbours, or make it straight there again."
  [shape-id time]
  (ptk/reify ::toggle-path-smooth
    ptk/WatchEvent
    (watch [_ state _]
      (let [tl      (current-timeline state)
            objects (dsh/lookup-page-objects state)
            {:keys [point prev next out in]}
            (some->> (motion-path tl objects shape-id)
                     :keyframes
                     (d/seek #(= time (:time %))))]
        (cond
          (nil? point)
          (rx/empty)

          (or (not= [0 0] out) (not= [0 0] in))
          (rx/of (set-path-handles shape-id time nil nil))

          :else
          ;; Along the line from the previous keyframe to the next one,
          ;; a third of the way to each.
          (let [from    (or prev point)
                to      (or next point)
                tangent (mapv #(/ (- %2 %1) 6) from to)]
            (rx/of (set-path-handles shape-id time tangent (mapv - tangent)))))))))

(defn start-path-handle-drag
  "Drag the `side` (`:out` or `:in`) handle of the motion path at the
  position keyframes of `shape-id` at `time`. The other one turns with
  it, unless Alt is held."
  [shape-id time side]
  (ptk/reify ::start-path-handle-drag
    ptk/WatchEvent
    (watch [_ state stream]
      (let [tl       (current-timeline state)
            objects  (dsh/lookup-page-objects state)
            keyframe (some->> (motion-path tl objects shape-id)
                              :keyframes
                              (d/seek #(= time (:time %))))]
        (if (nil? keyframe)
          (rx/empty)
          (let [[px py]  (:point keyframe)
                undo-id  (js/Symbol)
                stopper  (mse/drag-stopper stream)]
            (rx/concat
             (rx/of (dwu/start-undo-transaction undo-id))
             (->> ms/mouse-position
                  (rx/filter some?)
                  (rx/with-latest-from ms/mouse-position-alt)
                  (rx/map (fn [[position alt?]]
                            (let [handle [(- (:x position) px) (- (:y position) py)]
                                  other  (mapv - handle)]
                              (if (= side :out)
                                (set-path-handles shape-id time handle (if alt? (:in keyframe) other))
                                (set-path-handles shape-id time (if alt? (:out keyframe) other) handle)))))
                  (rx/take-until stopper))
             (rx/of (dwu/commit-undo-transaction undo-id)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TRACK ACTIONS (timeline context menu)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn write-animation-clip
  "Put the animation clip `clip` (see `cltl/animation-clip`) on the system
  clipboard as a `:copied-animation` payload, where any tab or file
  pastes it. Every copy of animation writes it this way, so the last one
  is the one pasted."
  [clip]
  (ptk/reify ::write-animation-clip
    ptk/WatchEvent
    (watch [_ _ _]
      ;; written at once, within the user gesture that copies
      (->> (rx/from (clipboard/to-clipboard
                     (t/encode-str {:type :copied-animation :version 1 :clip clip}
                                   {:type :json-verbose})))
           (rx/catch (fn [cause]
                       (js/console.error "clipboard blocked:" cause)
                       (rx/empty)))
           (rx/ignore)))))

(defn copy-keyframes
  "Copy the animation of `shape-id` to the clipboard (see
  `write-animation-clip`): with `property`, the keyframes of that row
  (with `index`), hidden or not; otherwise what the layer plays, with its
  presets and pivot."
  [shape-id property index]
  (ptk/reify ::copy-keyframes
    ptk/WatchEvent
    (watch [_ state _]
      (let [file-id (:current-file-id state)
            page    (dsh/lookup-page state)
            files   (dsh/lookup-libraries state)
            clip    (if (some? property)
                      (cltl/animation-clip file-id page (:objects page) files [shape-id]
                                           :properties [[property index]]
                                           :presets? false)
                      (cltl/animation-clip file-id page (:objects page) files [shape-id]
                                           :whole-layer? true))]
        (when (seq (:layers clip))
          (rx/of (write-animation-clip clip)))))))

(defn selected-keyframes-clip
  "The animation clip (see `cltl/animation-clip`) of the keyframes
  selected in the dock, hidden or not, by layer."
  [state]
  (let [selected  (dm/get-in state [:workspace-animation :selected-kfs])
        shape-ids (into [] (comp (map :shape-id) (distinct) (take cltl/max-clip-layers)) selected)
        page      (dsh/lookup-page state)]
    (cltl/animation-clip (:current-file-id state) page (:objects page)
                         (dsh/lookup-libraries state) shape-ids
                         :keyframe-ids (map :keyframe-id selected)
                         :presets? false)))

(defn payload-clip
  "The animation clip of the clipboard text `text` when it holds a valid
  `:copied-animation` payload (see `write-animation-clip`), or nil."
  [text]
  ;; a cheap look first: the clipboard may hold large shape payloads
  (when (and (string? text) (str/includes? text "~:copied-animation"))
    (let [payload (ex/ignoring (t/decode-str text))]
      (when (and (map? payload)
                 (= :copied-animation (:type payload))
                 (int? (:version payload))
                 (cltl/animation-clip-valid? (:clip payload)))
        (:clip payload)))))

(defn clip-targets
  "What the dock pastes the animation clip `clip` onto, the pairs
  `[{:layer :target-id}]` of `cltl/paste-animation`: with one layer, onto
  each layer of `ids` (see `cltl/paste-targets`) of `objects`; otherwise,
  or without `ids`, back onto the layers it was copied from, when it was
  copied on the page `page-id` of the file `file-id`."
  [clip objects ids file-id page-id]
  (let [layers  (:layers clip)
        targets (cltl/paste-targets objects ids)]
    (cond
      (and (= 1 (count layers)) (seq targets))
      (mapv #(hash-map :layer (first layers) :target-id %) targets)

      (and (= file-id (:file-id clip)) (= page-id (:page-id clip)))
      (into []
            (keep #(when (contains? objects (:shape-id %))
                     {:layer % :target-id (:shape-id %)}))
            layers)

      :else
      [])))

(defn paste-result-toast
  "The toast telling what a paste of an animation clip (see
  `cltl/paste-animation`) left out or changed, or nil."
  [{:keys [skipped outlines-left-out grown]}]
  (let [outlines (or outlines-left-out 0)
        others   (- skipped outlines)
        notes    (cond-> []
                   (pos? others)   (conj (tr "workspace.animation.paste-skipped" others))
                   (pos? outlines) (conj (tr "workspace.animation.paste-outline-too-large"
                                             outlines ctao/max-outline-row-segments))
                   (seq grown)     (conj (tr "workspace.animation.paste-grown")))]
    (when (seq notes)
      (ntf/show {:content (str/join " " notes)
                 :type :toast
                 :level (if (pos? skipped) :warning :info)
                 :timeout 5000}))))

(defn- pasted-keyframes
  "The keyframes of the layers `targets` in `timelines` that are not in
  `before`, as the keyframe selection holds them."
  [before timelines targets]
  (let [ids-of (fn [timelines shape-id]
                 (when-let [[_ track] (cltl/find-track timelines shape-id)]
                   (into #{} (map :id) (:keyframes track))))]
    (into #{}
          (mapcat (fn [shape-id]
                    (let [old (ids-of before shape-id)]
                      (for [id (ids-of timelines shape-id)
                            :when (not (contains? old id))]
                        {:shape-id shape-id :keyframe-id id}))))
          targets)))

(defn- with-pasted-audio
  "`result`, of `cltl/paste-animation`, with the audio clips of `clip`
  pasted into the timeline of the board `board-id` (a new one named after
  it when it has none, see `cltl/paste-audio`), `dt` ms later: `:clips`,
  their ids."
  [result objects clip board-id dt]
  (if (and (seq (:audio clip)) (some? board-id))
    (let [timeline (or (dm/get-in result [:timelines board-id])
                       (board-timeline (:timelines result) (get objects board-id)))
          {:keys [timeline ids]} (cltl/paste-audio timeline (:audio clip) dt)]
      (-> result
          (assoc-in [:timelines board-id] timeline)
          (assoc :clips ids)))
    result))

(defn- with-own-audio
  "An observable of `clip`, an animation clip copied in another file, with
  its audio clips playing copies, in the file `file-id`, of the media
  objects they played: one clone of each, before the paste, as
  `dwcp/with-own-audio` does for boards. A clip whose clone fails keeps
  its id (the server makes a copy when it saves it, see
  `bfc/update-media-references!`)."
  [file-id clip]
  (->> (rx/from (into #{} (map :audio-id) (:audio clip)))
       (rx/merge-map (fn [id]
                       (->> (rp/cmd! :clone-file-media-object {:file-id file-id :is-local true :id id})
                            (rx/map (fn [fmo] [id (:id fmo)]))
                            (rx/catch (fn [_] (rx/empty))))))
       (rx/reduce conj {})
       (rx/map (fn [index]
                 (-> clip
                     (assoc ::own-audio? true)
                     (update :audio (partial mapv #(update % :audio-id (fn [id] (get index id id))))))))))

(defn- paste-clip*
  "Paste the animation clip `clip` onto the layers `ids` (see
  `clip-targets`), added to what they play, and its audio clips into the
  active board (see `cltl/paste-audio`), with the earliest of them (see
  `cltl/paste-start`) at the playhead, and select what was pasted."
  [clip ids]
  (ptk/reify ::paste-clip
    ptk/WatchEvent
    (watch [it state _]
      (cond
        (-> state :workspace-global :read-only?)
        (rx/empty)

        (not (features/active-feature? state "animation/v1"))
        (rx/of (ntf/warn (tr "workspace.animation.paste-needs-motion")))

        ;; the audio of another file is cloned into this one first
        (and (seq (:audio clip))
             (not= (:current-file-id state) (:file-id clip))
             (not (::own-audio? clip)))
        (->> (with-own-audio (:current-file-id state) clip)
             (rx/map #(paste-clip* % ids)))

        :else
        (let [file-id (:current-file-id state)
              page    (dsh/lookup-page state)
              objects (:objects page)
              time    (playhead state)
              start   (cltl/paste-start clip)
              pairs   (clip-targets clip objects ids file-id (:id page))
              ;; the layers keep their distance to the audio clips
              result  (-> (cltl/paste-animation file-id (:id page) (:timelines page) objects clip pairs
                                                {:mode :merge
                                                 :time (+ time (- (cltl/paste-start (dissoc clip :audio)) start))})
                          (with-pasted-audio objects clip (active-board-id state) (- time start)))]
          (cond
            (= :too-large (:error result))
            (rx/of (ntf/warn (tr "workspace.animation.paste-too-large")))

            (and (empty? (:targets result)) (empty? (:clips result)))
            (rx/of (ntf/warn (tr "workspace.animation.paste-no-target")))

            :else
            (let [pasted  (pasted-keyframes (:timelines page) (:timelines result) (:targets result))
                  clips   (:clips result)
                  toast   (paste-result-toast result)
                  changes (cltl/commit-timelines (pcb/empty-changes it) page (:timelines result))]
              (rx/from (cond-> [(dch/commit-changes changes)
                                #(cond-> (store-keyframe-selection % pasted)
                                   (seq clips)
                                   (update :workspace-animation
                                           (fn [anim]
                                             (-> (dissoc anim :selected-anims)
                                                 (assoc :selected-clips (set clips)
                                                        :selected-clip (first clips))))))]
                         (motion-mode? state) (conj (apply-preview))
                         (some? toast)        (conj toast))))))))))

(defn paste-clip-at-playhead
  "Paste the animation clip `clip`, from Cmd/Ctrl+V in the dock, at the
  playhead: with one layer, onto the selected layers of the active board;
  otherwise back onto the layers it was copied from (see
  `clip-targets`)."
  [clip]
  (ptk/reify ::paste-clip-at-playhead
    ptk/WatchEvent
    (watch [_ state _]
      (let [objects   (dsh/lookup-page-objects state)
            board-id  (active-board-id state)
            in-board? #(or (= % board-id) (= board-id (cfh/get-shape-id-root-frame objects %)))]
        (rx/of (paste-clip* clip (filter in-board? (dsh/lookup-selected state))))))))

(defn paste-clip
  "Paste the animation clip `clip` at the playhead onto `shape-id`, from
  the menu of its row, when it holds one layer; otherwise back onto the
  layers it was copied from (see `clip-targets`)."
  [clip shape-id]
  (paste-clip* clip [shape-id]))

(defn paste-clipboard-onto
  "Paste the animation on the clipboard onto `shape-id` (see
  `paste-clip`)."
  [shape-id]
  (ptk/reify ::paste-clipboard-onto
    ptk/WatchEvent
    (watch [_ _ _]
      (->> (rx/from (clipboard/read-text))
           (rx/map (fn [text]
                     (if-let [clip (payload-clip text)]
                       (paste-clip clip shape-id)
                       (ntf/warn (tr "workspace.animation.paste-invalid")))))
           (rx/catch (fn [cause]
                       (rx/of (ntf/warn (or (clipboard/error-message cause)
                                            (tr "workspace.animation.paste-invalid"))))))))))

(defn toggle-track-loop
  ([shape-id property]
   (toggle-track-loop shape-id property nil))
  ([shape-id property index]
   (update-current-timeline #(cta/toggle-loop % shape-id property index))))

(defn- commit-flag
  "Commit `tl'`, with a flag of one of its rows toggled. Showing or hiding
  a row drops the preview first: its shape may not be animated anymore."
  [it state tl' flag]
  (apply rx/of
         (cond-> [(commit-timeline it state (:board-id tl') tl')]
           (= flag :hidden) (conj (dwm/clear-local-transform))
           :always          (conj (apply-preview)))))

(defn toggle-track-flag
  "Hide or show (`:hidden`), lock or unlock (`:locked`) the keyframes of
  `property` (and optional `index`) of `shape-id`. Hidden keyframes are
  left out of playback and exports; locked ones are kept from edits."
  ([shape-id flag property]
   (toggle-track-flag shape-id flag property nil))
  ([shape-id flag property index]
   (ptk/reify ::toggle-track-flag
     ptk/WatchEvent
     (watch [it state _]
       (if-let [tl (current-timeline state)]
         (commit-flag it state (cta/toggle-slot-flag tl shape-id flag property index) flag)
         (rx/empty))))))

(declare delete-tracks)

(defn delete-track
  "Delete the keyframes of `property` (and `index`) of `shape-id`, as
  `delete-tracks` does for one row, or its whole track when `property`
  is nil."
  ([shape-id property]
   (delete-track shape-id property nil))
  ([shape-id property index]
   (if (some? property)
     (delete-tracks #{[shape-id property index]})
     (ptk/reify ::delete-track
       ptk/WatchEvent
       (watch [it state _]
         (if-let [tl (current-timeline state)]
           (let [tl' (cta/remove-track tl shape-id)]
             ;; Drop the preview first: the shape may not be animated anymore.
             (rx/of (commit-timeline it state (:board-id tl') tl')
                    (dwm/clear-local-transform)
                    (apply-preview)))
           (rx/empty)))))))

(defn delete-tracks
  "Delete the keyframes of the rows `slots` (`[shape-id property index]`),
  as one undo step, as the menu of a row does for the rows with selected
  keyframes; a locked row keeps its own. Lets go of the keyframe
  selection."
  [slots]
  (ptk/reify ::delete-tracks
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation dissoc :selected-kfs :selected-kf))

    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        ;; `cta/remove-property` keeps a locked row
        (let [tl' (reduce (fn [tl [shape-id property index]]
                            (cta/remove-property tl shape-id property index))
                          tl
                          slots)]
          (if (= tl tl')
            (rx/empty)
            ;; Drop the preview first: the shapes may not be animated anymore.
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (dwm/clear-local-transform)
                   (apply-preview))))
        (rx/empty)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MARKERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn add-marker
  "Add a marker named `name` at `time`, or at the playhead (see
  `cta/add-marker`)."
  ([name]
   (add-marker name nil))
  ([name time]
   (ptk/reify ::add-marker
     ptk/WatchEvent
     (watch [it state _]
       (if-let [tl (current-or-new-timeline state)]
         (let [tl' (cta/add-marker tl {:time (or time (playhead state)) :name name})]
           (rx/of (commit-timeline it state (:board-id tl') tl')))
         (rx/empty))))))

(defn move-marker-from
  "Commit `base` (the timeline as it was when a drag started) with the
  marker `marker-id` at `time`."
  [base marker-id time]
  (ptk/reify ::move-marker-from
    ptk/WatchEvent
    (watch [it state _]
      (let [tl' (cta/update-marker base marker-id #(assoc % :time time))]
        (rx/of (commit-timeline it state (:board-id tl') tl'))))))

(defn rename-marker
  [marker-id name]
  (update-current-timeline #(cta/update-marker % marker-id (fn [marker] (assoc marker :name name)))))

(defn remove-marker
  [marker-id]
  (update-current-timeline #(cta/remove-marker % marker-id)))

(defn jump-to-marker
  "Move the playhead to the next marker (`direction` 1) or to the one
  before (-1)."
  [direction]
  (ptk/reify ::jump-to-marker
    ptk/WatchEvent
    (watch [_ state _]
      (let [tl     (current-timeline state)
            time   (playhead state)
            marker (when (some? tl)
                     (if (pos? direction)
                       (cta/marker-after tl time)
                       (cta/marker-before tl time)))]
        (if (some? marker)
          (rx/of (set-playhead (:time marker)))
          (rx/empty))))))

(defn- playhead-frame
  "The frame the playhead at `time` is on, at `fps`; between two (a time
  on no whole frame), the one before it to go on (`n` positive) and the
  one after it to go back, so a step never skips a frame. A frame that is
  no whole number of ms lies within a tenth of a frame of its time."
  [time fps n]
  (let [frame (/ (* time fps) 1000)
        whole (mth/round frame)]
    (cond
      (< (mth/abs (- frame whole)) 0.1) whole
      (pos? n)                          (mth/floor frame)
      :else                             (mth/ceil frame))))

(defn step-frames
  "Move the playhead `n` frames on (back for a negative `n`) at the frame
  rate of the timeline (see `frame-rate`), from the frame it is on (see
  `playhead-frame`), never before the start nor past the end: of the
  clock the dock shows (see `playback-timeline`), the one of the
  component copies in a board that has no animation of its own. Playing,
  it plays on from there."
  [n]
  (ptk/reify ::step-frames
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [tl (playback-timeline state)]
        (let [fps   (frame-rate tl)
              frame (+ (playhead-frame (playhead state) fps n) n)]
          (rx/of (set-playhead (mth/clamp (frames->time frame fps) 0 (:duration tl)))))
        (rx/empty)))))

(defn layers-keyframe-times
  "The times of the keyframes of `timeline`, sorted and each once: of the
  layers `shape-ids` that have keyframes, or of all its layers when none
  of them has any (`keyframe-times` gives those of a property)."
  [timeline shape-ids]
  (let [times-of (fn [tracks]
                   (into (sorted-set)
                         (comp (mapcat :keyframes) (map :time))
                         tracks))
        tracks   (:tracks timeline)
        picked   (times-of (keep #(get tracks %) shape-ids))]
    (if (seq picked)
      picked
      (times-of (vals tracks)))))

(defn jump-to-keyframe
  "Move the playhead to the next keyframe (`direction` 1) or to the one
  before (-1), of the layers selected on the canvas or, when none of them
  has keyframes, of all the layers of the timeline (see
  `layers-keyframe-times`)."
  [direction]
  (ptk/reify ::jump-to-keyframe
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [tl (current-timeline state)]
        (let [time   (playhead state)
              times  (layers-keyframe-times tl (dsh/lookup-selected state))
              target (if (pos? direction)
                       (d/seek #(> % time) times)
                       (last (filter #(< % time) times)))]
          (if (and (some? target) (not (neg? target)))
            (rx/of (set-playhead target))
            (rx/empty)))
        (rx/empty)))))

(defn go-to-start
  "Move the playhead to the start of the timeline of the active board.
  Playing, it plays on from there (Rewind stops, see `stop`)."
  []
  (ptk/reify ::go-to-start
    ptk/WatchEvent
    (watch [_ state _]
      (if (some? (active-board-id state))
        (rx/of (set-playhead 0))
        (rx/empty)))))

(defn go-to-end
  "Move the playhead to the end of the clock the dock shows (see
  `playback-timeline`). Playing, it goes on as at the end."
  []
  (ptk/reify ::go-to-end
    ptk/WatchEvent
    (watch [_ state _]
      (if-let [tl (playback-timeline state)]
        (rx/of (set-playhead (:duration tl)))
        (rx/empty)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; PRESET ANIMATIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- preset-animations
  "The animations `preset` adds: an animation type, or the several of a
  built-in composite (see `cta/builtin-styles`)."
  [preset]
  (if (contains? cta/animation-types preset)
    [{:type preset}]
    (get cta/builtin-styles preset)))

(def ^:private default-stagger
  "Milliseconds between the starts of a preset added to several layers."
  100)

(defn stagger
  "The milliseconds between the starts of a preset added to several
  layers, as last set."
  [state]
  (dm/get-in state [:workspace-animation :stagger] default-stagger))

(defn set-stagger
  [ms]
  (ptk/reify ::set-stagger
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :stagger] (max 0 (int ms))))))

(defn- layer-order
  "The layers of `board-id`, top-most first as the layers panel and the
  timeline list them."
  [objects board-id]
  (letfn [(walk [id]
            (cons id (mapcat walk (reverse (dm/get-in objects [id :shapes])))))]
    (walk board-id)))

(defn- add-staggered
  "Add to the shapes of `shape-ids` that are in the active board the
  animations `animations-at` gives for a start time: from the playhead,
  one shape after the other by the `stagger` in the order of the layers,
  top-most first."
  [it state shape-ids animations-at]
  (if-let [tl (current-or-new-timeline state)]
    (let [objects  (dsh/lookup-page-objects state)
          board-id (:board-id tl)
          time     (playhead state)
          step     (stagger state)
          order    (into {} (map-indexed (fn [index id] [id index])) (layer-order objects board-id))
          targets  (->> shape-ids
                        (filter #(= board-id (cfh/get-shape-id-root-frame objects %)))
                        (sort-by order))
          tl'      (reduce (fn [tl [shape-id animation]]
                             (cta/add-animation tl shape-id animation))
                           tl
                           (for [[index shape-id] (map-indexed vector targets)
                                 animation        (animations-at (+ time (* index step)))]
                             [shape-id animation]))]
      (if (= tl tl')
        (rx/empty)
        (rx/of (commit-timeline it state board-id tl')
               (apply-preview))))
    (rx/empty)))

(defn add-animation-preset
  "Add the animations of `preset` to the shapes of `shape-ids` that are in
  the active board, starting at the playhead, one after the other by the
  `stagger` in the order of the layers, top-most first. A text preset
  (see `cta/text-styles`) goes to the texts among them only."
  [shape-ids preset]
  (ptk/reify ::add-animation-preset
    ptk/WatchEvent
    (watch [it state _]
      (let [objects   (dsh/lookup-page-objects state)
            shape-ids (cond->> shape-ids
                        (contains? cta/text-styles preset)
                        (filter #(cfh/text-shape? (get objects %))))]
        (add-staggered it state shape-ids
                       (fn [start]
                         (map #(assoc % :start start) (preset-animations preset))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ANIMATION STYLES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn motion?
  "Whether the current file animates (the `animation/v1` feature)."
  [state]
  (features/active-feature? state "animation/v1"))

(defn shape-timeline
  "The timeline of the board of the shape `shape-id`, nil when it has none."
  [state shape-id]
  (let [objects (dsh/lookup-page-objects state)]
    (get (get-timelines state) (cfh/get-shape-id-root-frame objects shape-id))))

(defn save-animation-style
  "Save the presets, style uses and rows of keyframes of the shape
  `shape-id` that are neither locked nor hidden (nor looping, for rows)
  as a new animation style of the current file, named `name` (slashes put
  it in groups), and put one use of it in their place, so the shape
  follows the style (see `ctas/replace-with-use`): one undo step. Refused,
  with a message, when they hold more entries or keyframes than a style
  does."
  [shape-id name]
  (ptk/reify ::save-animation-style
    ptk/WatchEvent
    (watch [it state _]
      (let [tl     (when (motion? state) (shape-timeline state shape-id))
            track  (cta/get-track tl shape-id)
            result (when (some? track)
                     (ctas/animations->entries track (cta/rest-pose tl (dsh/lookup-page-objects state) shape-id)))]
        (cond
          (nil? track)
          (rx/empty)

          (= :too-many-entries (:error result))
          (rx/of (ntf/warn (tr "workspace.animation.style-too-many-entries"
                               cta/max-style-entries (:count result))))

          (= :too-many-keyframes (:error result))
          (rx/of (ntf/warn (tr "workspace.animation.style-too-many-keyframes"
                               cta/max-style-keyframes (:count result))))

          (some? (:error result))
          (rx/empty)

          :else
          (let [[path name] (cpn/split-group-name name)
                file-id (:current-file-id state)
                style   (ctas/make-animation-style {:name name :path path :entries (:entries result)})
                use     (ctas/make-use style file-id (:start result))
                tl'     (update-in tl [:tracks shape-id] ctas/replace-with-use use)
                changes (-> (pcb/empty-changes it)
                            (pcb/add-animation-style style)
                            (pcb/with-page (dsh/lookup-page state))
                            (pcb/change-timeline (:board-id tl) tl'))]
            (rx/of (dch/commit-changes changes)
                   (apply-preview))))))))

(defn apply-animation-style
  "Add a use of the animation style `style-id` of the file `library-id`
  (the current one, or a linked library) to the shapes of `shape-ids` that
  are in the active board, from the playhead, one after the other by the
  `stagger` in the order of the layers, top-most first."
  [shape-ids library-id style-id]
  (ptk/reify ::apply-animation-style
    ptk/WatchEvent
    (watch [it state _]
      (let [style (dm/get-in (dsh/lookup-libraries state) [library-id :data :animation-styles style-id])]
        (if (and (motion? state) (some? style))
          (add-staggered it state shape-ids #(vector (ctas/make-use style library-id %)))
          (rx/empty))))))

(defn detach-animation-style
  "Turn the style use `use-id` of the shape `shape-id` into the presets it
  plays, in its place, and its keyframe entries into keyframes of the
  shape (see `ctas/detach-track-use`), unless it is locked."
  [shape-id use-id]
  (ptk/reify ::detach-animation-style
    ptk/WatchEvent
    (watch [it state _]
      (let [tl  (when (motion? state) (shape-timeline state shape-id))
            use (cta/get-animation tl shape-id use-id)]
        (if (and (cta/style-use? use) (not (:locked use)))
          (let [objects (dsh/lookup-page-objects state)
                tl'     (update-in tl [:tracks shape-id] ctas/detach-track-use use-id tl objects)]
            (rx/of (commit-timeline it state (:board-id tl) tl')
                   (apply-preview)))
          (rx/empty))))))

(defn preview-animation-style
  "Show `style`, a style of the current file being edited, on its uses
  without committing it: the canvas plays them synced with it (see
  `ctas/sync-timeline`) until it is committed (see
  `app.main.data.workspace.libraries/update-animation-style`) or the
  preview ends (see `end-animation-style-preview`)."
  [style]
  (ptk/reify ::preview-animation-style
    ptk/UpdateEvent
    (update [_ state]
      (cond-> state
        (motion? state)
        (assoc-in [:workspace-animation :style-preview] style)))

    ptk/WatchEvent
    (watch [_ state _]
      (if (motion? state)
        (rx/of (apply-preview))
        (rx/empty)))))

(defn end-animation-style-preview
  "Stop showing a style being edited on its uses, with nothing committed
  (see `preview-animation-style`)."
  []
  (ptk/reify ::end-animation-style-preview
    ptk/UpdateEvent
    (update [_ state]
      (d/update-when state :workspace-animation dissoc :style-preview))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (apply-preview)))))

(defn update-animation
  "Merge `attrs` into the animation `animation-id` of `shape-id`. A nil
  setting goes back to the default of the animation type."
  [shape-id animation-id attrs]
  (update-current-timeline
   #(cta/update-animation % shape-id animation-id (fn [animation] (merge animation attrs)))))

(defn set-animation-split
  "Play the animation `animation-id` of the text `shape-id` by `kind` of
  units (`:char`, `:word` or `:line`; nil for the whole layer), and the
  other split presets of the layer by it too, a text playing one kind
  (see `cta/with-split-kind`): one change to undo."
  [shape-id animation-id kind]
  (update-current-timeline
   #(d/update-in-when % [:tracks shape-id :animations]
                      cta/with-split-kind animation-id kind cta/make-animation)))

(defn retime-animation
  "Commit `base` (the timeline as it was when a drag started) with the
  animation `animation-id` of `shape-id` over `start` and `duration`, set
  by hand: the tokens that bound them let go (see `cta/set-by-hand`)."
  [base shape-id animation-id start duration]
  (ptk/reify ::retime-animation
    ptk/WatchEvent
    (watch [it state _]
      (let [tl' (cta/update-animation base shape-id animation-id
                                      #(cta/set-by-hand % {:start start :duration duration}))]
        (rx/of (commit-timeline it state (:board-id tl') tl')
               (apply-preview))))))

(defn toggle-animation-flag
  "Hide or show (`:hidden`), lock or unlock (`:locked`) the animation
  `animation-id` of `shape-id`, see `toggle-track-flag`."
  [shape-id animation-id flag]
  (ptk/reify ::toggle-animation-flag
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (commit-flag it state (cta/toggle-animation-flag tl shape-id animation-id flag) flag)
        (rx/empty)))))

(declare remove-animations)

(defn remove-animation
  "Remove the preset animation `animation-id` of `shape-id`, as
  `remove-animations` does for one."
  [shape-id animation-id]
  (remove-animations #{{:shape-id shape-id :animation-id animation-id}}))

(defn move-animation
  "Move the animation at `from` of the list of `shape-id` to the gap `to`,
  as a drag in the Animations list does (see `cta/move-animation`)."
  [shape-id from to]
  (ptk/reify ::move-animation
    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        (let [tl' (cta/move-animation tl shape-id from to)]
          (if (= tl tl')
            (rx/empty)
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (apply-preview))))
        (rx/empty)))))

(defn remove-animations
  "Remove the preset animations `refs` (`{:shape-id :animation-id}`), as
  one undo step, as the menu of a selected block does for the selected
  ones; a locked one stays. Lets go of the selected blocks."
  [refs]
  (ptk/reify ::remove-animations
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation dissoc :selected-anims))

    ptk/WatchEvent
    (watch [it state _]
      (if-let [tl (current-timeline state)]
        ;; `cta/remove-animation` keeps a locked one
        (let [tl' (reduce (fn [tl {:keys [shape-id animation-id]}]
                            (cta/remove-animation tl shape-id animation-id))
                          tl
                          refs)]
          (if (= tl tl')
            (rx/empty)
            (rx/of (commit-timeline it state (:board-id tl') tl')
                   (dwm/clear-local-transform)
                   (apply-preview))))
        (rx/empty)))))

(defn- store-keyframe-selection
  "`state` with the keyframes `selected`; selecting some lets go of the
  selected preset animations and audio clips (see `dwaa/selection-of`),
  but when they are `added?` to what is selected."
  ([state selected]
   (store-keyframe-selection state selected false))
  ([state selected added?]
   (update state :workspace-animation
           #(cond-> (assoc %
                           :selected-kfs selected
                           :selected-kf (when (= 1 (count selected)) (first selected)))
              (and (seq selected) (not added?))
              (dissoc :selected-anims :selected-clip :selected-clips)))))

(defn select-animation-block
  "Select the preset animation `animation-id` of `shape-id` in the dock,
  alone or, with `toggle?`, adding it to (or taking it out of) what is
  selected there, keyframes and clips too (see `dwaa/selection-of`)."
  [shape-id animation-id toggle?]
  (ptk/reify ::select-animation-block
    ptk/UpdateEvent
    (update [_ state]
      (let [ref {:shape-id shape-id :animation-id animation-id}]
        (update state :workspace-animation
                (fn [anim]
                  (if toggle?
                    (let [selected (or (:selected-anims anim) #{})
                          selected (if (contains? selected ref) (disj selected ref) (conj selected ref))]
                      (if (empty? selected)
                        (dissoc anim :selected-anims)
                        (assoc anim :selected-anims selected)))
                    (-> anim
                        (assoc :selected-anims #{ref})
                        (dissoc :selected-kfs :selected-kf :selected-clip :selected-clips)))))))))

(defn select-keyframe
  "Select a keyframe or, with `toggle?`, add it to (or remove it from) the
  selection; a nil `keyframe-id` clears it. `:selected-kf` holds the
  keyframe while it is the only one selected (for the easing editor)."
  ([shape-id keyframe-id]
   (select-keyframe shape-id keyframe-id false))
  ([shape-id keyframe-id toggle?]
   (ptk/reify ::select-keyframe
     ptk/UpdateEvent
     (update [_ state]
       (let [keyframe {:shape-id shape-id :keyframe-id keyframe-id}
             selected (dm/get-in state [:workspace-animation :selected-kfs] #{})
             selected (cond
                        (nil? keyframe-id)            #{}
                        (not toggle?)                 #{keyframe}
                        (contains? selected keyframe) (disj selected keyframe)
                        :else                         (conj selected keyframe))]
         (store-keyframe-selection state selected toggle?))))))

(defn select-keyframes
  "Replace the keyframe selection. An empty collection clears it."
  [keyframes]
  (ptk/reify ::select-keyframes
    ptk/UpdateEvent
    (update [_ state]
      (store-keyframe-selection state (set keyframes)))))

(defn select-slot-keyframes
  "Select the keyframes of `property` (and optional `index`) of `shape-id`,
  what a click on its row in the timeline picks; with `add?` add them to
  the selection. The keyframes of a locked property cannot be selected."
  [shape-id property index add?]
  (ptk/reify ::select-slot-keyframes
    ptk/UpdateEvent
    (update [_ state]
      (let [tl (current-timeline state)]
        (if (or (nil? tl) (cta/slot-flag? tl shape-id :locked property index))
          state
          (let [picked (into #{}
                             (map (fn [kf] {:shape-id shape-id :keyframe-id (:id kf)}))
                             (cta/property-keyframes tl shape-id property index))]
            (store-keyframe-selection
             state
             (if add?
               (into (dm/get-in state [:workspace-animation :selected-kfs] #{}) picked)
               picked)
             add?)))))))

(defn delete-selected-keyframes
  []
  (ptk/reify ::delete-selected-keyframes
    ptk/WatchEvent
    (watch [it state _]
      (let [tl       (current-timeline state)
            selected (dm/get-in state [:workspace-animation :selected-kfs])]
        (if (and (some? tl) (seq selected))
          (let [tl' (reduce (fn [tl {:keys [shape-id keyframe-id]}]
                              (cta/remove-keyframe tl shape-id keyframe-id))
                            tl
                            selected)]
            (if (= tl tl')
              (rx/of (select-keyframe nil nil))
              ;; Drop the preview first: a shape may not be animated anymore.
              (rx/of (commit-timeline it state (:board-id tl') tl')
                     (select-keyframe nil nil)
                     (dwm/clear-local-transform)
                     (apply-preview))))
          (rx/empty))))))

(declare pause)

(defn- switch-playhead
  "The animation state `anim` targeting `board-id`: each board keeps its
  playhead, so the one of the board left stays with it and the one of
  `board-id` comes back, the start the first time."
  [anim board-id]
  (let [prev (:board-id anim)]
    (if (= prev board-id)
      anim
      (-> anim
          (cond-> (some? prev)
            (assoc-in [:playheads prev] (get anim :playhead 0)))
          (assoc :board-id board-id
                 :playhead (get-in anim [:playheads board-id] 0)
                 ;; shown on the way there (see `playing-back?`)
                 :direction 1)))))

(defn set-active-board
  "Remember the board the timeline dock targets (see `active-board-id`).
  The canvas shows the animation of that board, the one edits on the
  canvas are recorded to, at the playhead the board was left at (see
  `switch-playhead`). What played stops."
  [board-id]
  (ptk/reify ::set-active-board
    ptk/UpdateEvent
    (update [_ state]
      ;; another board drops the changes pending at the playhead
      (cond-> (update state :workspace-animation switch-playhead board-id)
        (not= board-id (active-board-id state)) (drop-pending)))

    ptk/WatchEvent
    (watch [_ state _]
      (let [shown (dm/get-in state [:workspace-animation :preview :board-id])]
        (if (not= board-id shown)
          (rx/concat
           (if (dm/get-in state [:workspace-animation :playing?])
             (rx/of (pause))
             (rx/empty))
           ;; The board shown before goes back to how it is.
           (if (contains? (:workspace-layout state) :animation-timeline)
             (rx/of (dwm/clear-local-transform)
                    (apply-preview))
             (rx/empty)))
          (rx/empty))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; PLAYBACK & PREVIEW
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn texts-at-rest
  "`modif-tree`, the preview of the animation, with the text in edition
  at rest (see `cltl/units-at-rest`), and the texts the canvas last posed
  (see `dwm/set-wasm-modifiers`) that it poses no more, as one whose last
  split animation was removed, so that their poses clear."
  [modif-tree state]
  (let [edition (dm/get-in state [:workspace-local :edition])
        posed   (into #{}
                      (keep (fn [[id {:keys [property value]}]]
                              (when (and (= :text-units property) (seq value)) id)))
                      (:wasm-props state))]
    (cltl/units-at-rest modif-tree
                        (cond-> (into #{} (remove #(cltl/poses-units? modif-tree %)) posed)
                          (cltl/poses-units? modif-tree edition)
                          (conj edition)))))

(defn- previewed-timelines
  "The timelines the canvas shows at the playhead (see `shown-timelines`):
  in motion mode, or out of it while a board plays from its title (see
  `toggle-board-play`); none else, the boards showing as they are."
  [state]
  (when (or (motion-mode? state) (dm/get-in state [:workspace-animation :playing?]))
    (not-empty (shown-timelines state))))

(defn apply-preview
  "Recompute and apply the transient modifiers for the timeline of the
  active board at the playhead (editor scrubbing/playback preview), see
  `previewed-timelines`: out of motion mode, but while a board plays,
  the canvas shows the boards as they are, so an edit of a timeline
  there (through the plugin API, an export) poses nothing, which the
  dock would never settle in full quality (see
  `dwm/settle-local-transform`): the canvas would draw no blur or
  shadow until the next gesture. The modif-tree covers transforms AND opacity (as a
  change-property modifier).

  Renderer-aware: with the WASM renderer (`render-wasm/v1`) the modifiers
  are pushed to the WASM canvas via `set-wasm-modifiers` (transforms for
  every shape, the other attributes as shape properties); with the
  classic SVG renderer they go through `set-modifiers` (the transforms
  move the shape nodes, see `use-dynamic-modifiers`, and the shapes paint
  the other attributes, see `cta/appearance-changes`). When the active
  board has no timeline, any stale preview is cleared."
  []
  (ptk/reify ::apply-preview
    ptk/UpdateEvent
    (update [_ state]
      ;; What the canvas shows, for an edit on it to show over it (see
      ;; `dsh/lookup-animation-preview`).
      (if (some? (previewed-timelines state))
        (assoc-in state [:workspace-animation :preview] {:board-id (active-board-id state)
                                                         :time (playhead state)
                                                         :back? (playing-back? state)})
        (update state :workspace-animation dissoc :preview)))

    ptk/WatchEvent
    (watch [_ state _]
      (if-let [timelines (previewed-timelines state)]
        (let [objects    (dsh/lookup-page-objects state)
              modif-tree (-> (cltl/animation-tree timelines objects (playhead state) :back (back-boards state))
                             (texts-at-rest state))]
          ;; The selection frame follows the selected shapes (see the
          ;; viewport), not every shape the preview moves.
          (if ^boolean (features/active-feature? state "render-wasm/v1")
            (rx/of (dwm/set-wasm-modifiers modif-tree
                                           :skip-selrect? true
                                           :animation-preview? true
                                           :full-quality? (full-quality? (:workspace-animation state))))
            (rx/of (dwm/set-modifiers modif-tree false false {:animation-preview? true}))))
        (rx/of (dwm/clear-local-transform))))))

(defn index-preview
  "Let hovering and clicking on the canvas find the shapes where the
  animation shows them at the playhead. Only while paused: playback
  moves on too fast for it."
  []
  (ptk/reify ::index-preview
    ptk/WatchEvent
    (watch [_ state _]
      (let [page-id   (:current-page-id state)
            timelines (shown-timelines state)
            objects   (dsh/lookup-page-objects state)
            preview   (when (and (seq timelines)
                                 (not (dm/get-in state [:workspace-animation :playing?])))
                        (cltl/shown-shapes timelines objects (playhead state) :back (back-boards state)))]
        (if (some? page-id)
          (->> (mw/ask! {:cmd :index/set-preview
                         :page-id page-id
                         :objects preview})
               (rx/ignore))
          (rx/empty))))))

(defn clear-index-preview
  "Hovering and clicking on the canvas find the shapes where they are
  again, on every page (see `index-preview`)."
  []
  (ptk/reify ::clear-index-preview
    ptk/WatchEvent
    (watch [_ _ _]
      (->> (mw/ask! {:cmd :index/clear-previews})
           (rx/ignore)))))

(defn set-playhead
  [time]
  (ptk/reify ::set-playhead
    ptk/UpdateEvent
    (update [_ state]
      ;; a seek shows the way there; only playback goes back (see
      ;; `show-frame`); moved, it drops the changes pending at the
      ;; playhead (see `pending`)
      (let [time (max 0 (int time))]
        (cond-> (update state :workspace-animation assoc :playhead time :direction 1)
          (not= time (playhead state)) (-> (drop-pending)
                                           (update :workspace-animation dissoc :gesture)))))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (apply-preview)))

    ptk/EffectEvent
    (effect [_ state _]
      (follow-audio! state))))

(defn- selected-elsewhere?
  "Out of motion mode, where the title of a board plays its animation
  (see `toggle-board-play`), whether something else than that board is
  selected: playback stops then, before it gets in the way of editing."
  [state]
  (and (not (motion-mode? state))
       (let [selected (dsh/get-selected-ids state)
             board-id (dm/get-in state [:workspace-animation :board-id])]
         (and (seq selected)
              (not (and (= 1 (count selected))
                        (contains? selected board-id)))))))

(defn- show-frame
  "Move the playhead to `time`, playing on in `direction` (see
  `cta/advance-playback`)."
  [time direction]
  (ptk/reify ::show-frame
    ptk/UpdateEvent
    (update [_ state]
      ;; playing drops the changes pending at the playhead
      (-> (update state :workspace-animation assoc
                  :playhead (max 0 (int time))
                  :direction direction)
          (drop-pending)))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (apply-preview)))

    ptk/EffectEvent
    (effect [_ state _]
      (follow-audio! state))))

(defn- frame-steps
  "How far playback moves on at each animation frame (see `frame-step`),
  from the frame after the first on, by the time `clock` gives (ms, or nil
  while it has none), clamped or not (`clamp?`)."
  [clock clamp?]
  (rx/create
   (fn [subs]
     (let [frame  (volatile! nil)
           before (volatile! nil)
           carry  (volatile! 0)
           tick   (fn tick [_]
                    (let [now (clock)]
                      (when-let [then (when (some? now) @before)]
                        (let [[step left] (frame-step @carry (- now then) clamp?)]
                          (vreset! carry left)
                          (when (pos? step)
                            (rx/push! subs step))))
                      (vreset! before now)
                      (vreset! frame (ts/raf tick))))]
       (vreset! frame (ts/raf tick))
       #(ts/cancel-af! @frame)))))

(defn- sound-clock?
  "Whether playback of `timeline` keeps time with the audible clock of the
  sound it plays (see `audio/now-ms`), unclamped, so picture and sound
  cannot drift apart: while it has clips, sound is not muted and the
  context runs."
  [state timeline]
  (and (seq (:audio-clips timeline))
       (not (audio-muted? (:workspace-animation state)))
       (some? (audio/now-ms))))

(defn- playback-step
  "Play `dt` ms on from the playhead, with the timeline as it is now: a
  change made while playing (duration, playback mode, keyframes) or a
  move of the playhead shows right away. At the end of a timeline played
  once, pause, and when something else gets selected out of motion mode
  (see `selected-elsewhere?`)."
  [dt]
  (ptk/reify ::playback-step
    ptk/WatchEvent
    (watch [_ state _]
      (let [tl (playback-timeline state)]
        (if (and (some? tl) (not (selected-elsewhere? state)))
          (let [direction (dm/get-in state [:workspace-animation :direction] 1)
                {:keys [time direction ended?]}
                (cta/advance-playback tl (playhead state) direction dt)]
            (if ended?
              (rx/of (show-frame time direction) (pause))
              (rx/of (show-frame time direction))))
          (rx/of (pause)))))))

(defn- playback-ended
  "Out of motion mode, where the title of a board plays its animation
  (see `toggle-board-play`), the board shows as it is again once it
  stops, and plays from the start the next time."
  []
  (ptk/reify ::playback-ended
    ptk/UpdateEvent
    (update [_ state]
      (cond-> state
        (not (motion-mode? state))
        (update :workspace-animation #(-> % (dissoc :preview) (assoc :playhead 0 :direction 1)))))

    ptk/WatchEvent
    (watch [_ state _]
      (if (motion-mode? state)
        (rx/empty)
        (rx/of (dwm/clear-local-transform))))))

(defn play
  []
  (ptk/reify ::play
    ptk/UpdateEvent
    (update [_ state]
      ;; Where it starts from, which the timeline dock shows while it
      ;; plays (see `app.main.ui.workspace.timeline`).
      (let [tl   (playback-timeline state)
            from (playhead state)]
        (update state :workspace-animation assoc
                :playing? true
                :play-start (if (>= from (or (:duration tl) 0)) 0 from))))

    ptk/WatchEvent
    (watch [_ state stream]
      (let [tl       (playback-timeline state)
            duration (or (:duration tl) 0)
            stopper  (rx/filter (ptk/type? ::pause) stream)]
        (if (or (nil? tl) (<= duration 0))
          (rx/of (pause))
          (rx/concat
           ;; Played to the end, it starts over.
           (if (>= (playhead state) duration)
             (rx/of (show-frame 0 1))
             (rx/empty))
           ;; Each frame moves on by the time that passed since the last
           ;; one: a slow frame skips ahead instead of slowing it down.
           (let [sound? (sound-clock? state tl)]
             (->> (frame-steps (if sound? audio/now-ms #(js/performance.now)) (not sound?))
                  (rx/map playback-step)
                  (rx/take-until stopper)))
           (rx/of (playback-ended))))))

    ptk/EffectEvent
    (effect [_ state _]
      (follow-audio! state))))

(defn pause
  []
  (ptk/reify ::pause
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :playing?] false))

    ;; stop and the clearing of the preview pause too
    ptk/EffectEvent
    (effect [_ _ _]
      (audio/stop-all!))))

(defn toggle-play
  []
  (ptk/reify ::toggle-play
    ptk/WatchEvent
    (watch [_ state _]
      (if (dm/get-in state [:workspace-animation :playing?])
        (rx/of (pause))
        (rx/of (play))))))

(defn toggle-board-play
  "Play the animation of the board `board-id` on the canvas, or stop it,
  from the title of the board (see `viewport.widgets/frame-title*`). In
  motion mode it plays and pauses as in the timeline; out of it, without
  the timeline, it plays from the start until it ends, is stopped or
  something else is selected, then the board shows as it is again (see
  `playback-ended`)."
  [board-id]
  (ptk/reify ::toggle-board-play
    ptk/WatchEvent
    (watch [_ state _]
      (cond
        (dm/get-in state [:workspace-animation :playing?])
        (rx/of (pause))

        (motion-mode? state)
        (rx/of (set-active-board board-id) (play))

        :else
        (rx/of (set-active-board board-id) (set-playhead 0) (play))))))

(defn stop
  "Stop playback and rewind to the start."
  []
  (ptk/reify ::stop
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (pause) (set-playhead 0)))))

(defn clear-preview
  "Stop playback and drop the preview modifiers from the canvas."
  []
  (ptk/reify ::clear-preview
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation dissoc :preview))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (pause)
             (dwm/clear-local-transform)))))

(declare dock-timeline)

(defn close-timeline
  "Leave motion mode. The timeline dock clears the preview when it
  unmounts, and opens docked again the next time (see
  `toggle-timeline-maximized`)."
  []
  (ptk/reify ::close-timeline
    ptk/UpdateEvent
    (update [_ state]
      (drop-pending state))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (dock-timeline)
             (layout/remove-layout-flag :animation-timeline)))))

(defn toggle-motion-mode
  "Enter or leave motion mode: the timeline dock, plus the motion panel
  in place of the design panel."
  []
  (ptk/reify ::toggle-motion-mode
    ptk/WatchEvent
    (watch [_ state _]
      (if (contains? (:workspace-layout state) :animation-timeline)
        (rx/of (close-timeline))
        (rx/of (layout/toggle-layout-flag :animation-timeline :force? true)
               (layout/set-options-mode :design))))))

(defn- after-viewport-resize
  "`event` once the canvas has taken its new size (its resize observer
  tells, see `dwv/update-viewport-size`), or after a while without one."
  [stream event]
  (->> stream
       (rx/filter (ptk/type? ::dwv/update-viewport-size))
       (rx/debounce 120)
       (rx/take 1)
       (rx/timeout 1500 (rx/of nil))
       (rx/map (constantly event))))

(defn- fit-view
  "`view` with its vbox as large as the canvas `vport` shows at its zoom,
  around the same centre, as a resized canvas keeps it (see
  `dwv/update-viewport-size`): the canvas need not be as large as when
  the view was kept, as when the timeline was maximized out of motion
  mode, before its dock took its room."
  [{:keys [vbox zoom] :as view} {:keys [width height] :as vport}]
  (if (or (nil? vbox) (nil? vport) (not (pos? zoom)))
    view
    (let [width'  (/ width zoom)
          height' (/ height zoom)]
      (assoc view :vbox (-> vbox
                            (update :x + (/ (- (:width vbox) width') 2))
                            (update :y + (/ (- (:height vbox) height') 2))
                            (assoc :width width' :height height'))))))

(defn- restore-view
  "The canvas back where it was before the timeline was maximized (see
  `toggle-timeline-maximized`), on the page it was on. Maximized again
  before (the canvas still taking its size), the view stays kept for the
  next time it docks."
  []
  (ptk/reify ::restore-view
    ptk/UpdateEvent
    (update [_ state]
      (let [anim (:workspace-animation state)
            view (:restore-view anim)]
        (cond
          (timeline-maximized? anim)
          state

          (not= (:page-id view) (:current-page-id state))
          (update state :workspace-animation dissoc :restore-view)

          :else
          (-> state
              (update :workspace-animation dissoc :restore-view)
              (update :workspace-local #(merge % (fit-view (dissoc view :page-id) (:vport %))))))))

    ptk/EffectEvent
    (effect [_ state _]
      (dwvw/maybe-sync-workspace-local-viewport! state))))

(defn dock-timeline
  "Dock the maximized timeline back (see `toggle-timeline-maximized`), so
  the canvas shows what opens there, back where it was; then the event
  `then`, if any, on the canvas as it is back."
  ([] (dock-timeline nil))
  ([then]
   (ptk/reify ::dock-timeline
     ptk/UpdateEvent
     (update [_ state]
       (update state :workspace-animation dissoc :maximized?))

     ptk/WatchEvent
     (watch [_ state stream]
       (rx/concat
        (if (some? (dm/get-in state [:workspace-animation :restore-view]))
          (after-viewport-resize stream (restore-view))
          (rx/empty))
        (if (some? then) (rx/of then) (rx/empty)))))))

(defn- maximize-timeline
  "Let the timeline dock cover the whole workspace, the canvas in a small
  window over it fitted to the active board, once the window has its
  size; where the canvas was is kept to go back to (see `dock-timeline`).
  Nothing without a board on the page for the timeline to show."
  []
  (ptk/reify ::maximize-timeline
    ptk/UpdateEvent
    (update [_ state]
      (if (nil? (dsh/lookup-shape state (active-board-id state)))
        state
        (-> state
            (assoc-in [:workspace-animation :maximized?] true)
            (update-in [:workspace-animation :restore-view]
                       #(or % (-> (select-keys (:workspace-local state) [:vbox :zoom :zoom-inverse])
                                  (assoc :page-id (:current-page-id state))))))))

    ptk/WatchEvent
    (watch [_ state stream]
      (if (canvas-in-window? state)
        (after-viewport-resize stream (dwz/fit-to-shapes #{(active-board-id state)}))
        (rx/empty)))))

(defn canvas-window
  "Where the canvas window over the maximized timeline is (see
  `app.main.ui.workspace.canvas-window`), as the user last left it; nil
  where it starts."
  [anim]
  (if (contains? anim :canvas-window)
    (:canvas-window anim)
    (get storage/user ::canvas-window)))

(defn set-canvas-window
  "Put the canvas window at `frame` (nil: where it starts), the board the
  timeline shows fitted in it again with `refit`: `:now`, or
  `:after-resize`, once it has its new size. Kept for the next time."
  [frame refit]
  (ptk/reify ::set-canvas-window
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :canvas-window] frame))

    ptk/WatchEvent
    (watch [_ state stream]
      (let [board-id (active-board-id state)]
        (cond
          (or (nil? refit) (nil? board-id)) (rx/empty)
          (= refit :now) (rx/of (dwz/fit-to-shapes #{board-id}))
          :else (after-viewport-resize stream (dwz/fit-to-shapes #{board-id})))))

    ptk/EffectEvent
    (effect [_ _ _]
      (swap! storage/user assoc ::canvas-window frame))))

(defn canvas-window-hidden?
  "Whether the canvas window over the maximized timeline is hidden, as the
  user last left it."
  [anim]
  (if (contains? anim :canvas-window-hidden?)
    (true? (:canvas-window-hidden? anim))
    (true? (get storage/user ::canvas-window-hidden))))

(defn toggle-canvas-window
  "Hide the canvas window over the maximized timeline, or show it again.
  Kept for the next time."
  []
  (ptk/reify ::toggle-canvas-window
    ptk/UpdateEvent
    (update [_ state]
      (update state :workspace-animation
              #(assoc % :canvas-window-hidden? (not (canvas-window-hidden? %)))))

    ptk/EffectEvent
    (effect [_ state _]
      (swap! storage/user assoc ::canvas-window-hidden
             (canvas-window-hidden? (:workspace-animation state))))))

(defn toggle-timeline-maximized
  "Let the timeline dock cover the whole workspace, or dock it back. Out
  of motion mode, enter it with the dock maximized."
  []
  (ptk/reify ::toggle-timeline-maximized
    ptk/WatchEvent
    (watch [_ state _]
      (cond
        (not (motion-mode? state))
        (rx/of (toggle-motion-mode) (maximize-timeline))

        (timeline-maximized? (:workspace-animation state))
        (rx/of (dock-timeline))

        :else
        (rx/of (maximize-timeline))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CANVAS KEYFRAMES (motion mode)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- set-attrs
  "`{shape-id {attr value}}` of the attributes set by `:mod-obj` changes."
  [changes]
  (reduce (fn [result {:keys [type id operations]}]
            (if (= type :mod-obj)
              (reduce (fn [result {:keys [type attr val]}]
                        (cond-> result
                          (= type :set) (assoc-in [id attr] val)))
                      result
                      operations)
              result))
          {}
          changes))

(defn- with-attrs
  "`objects` with the attributes `changes` set."
  [objects changes]
  (reduce-kv (fn [objects id attrs]
               (d/update-when objects id merge attrs))
             objects
             (set-attrs changes)))

(defn auto-keyframe?
  [state]
  (dm/get-in state [:workspace-animation :auto-keyframe?] false))

(defn request-outline-edit
  "Make the next edit of the path `id` an edit of its outline at the
  playhead (see `outline-edit`), as the Edit at playhead button asks,
  its Path row animated or not; the edit takes the request when it
  starts (see `take-outline-edit-request`)."
  [id]
  (ptk/reify ::request-outline-edit
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:workspace-animation :outline-edit-id] id))))

(defn take-outline-edit-request
  "`state` without the request of an outline edit (see
  `request-outline-edit`), which an edit of a path takes as it starts."
  [state]
  (update state :workspace-animation dissoc :outline-edit-id))

(defn- outline-row-editable?
  "Whether the Path row of `id` in `tl` takes edits: neither locked nor
  hidden."
  [tl id]
  (not (or (cta/slot-flag? tl id :locked :content nil)
           (cta/slot-flag? tl id :hidden :content nil))))

(defn outline-edit
  "What an edit of the path `id` in motion mode starts from when its
  outline goes into keyframes, its Path row animated, auto-keyframe on
  or the edit asked for (see `request-outline-edit`): `{:time :content}`,
  the outline at the playhead (the keyframe's own there, else the one
  shown) placed where the path rests (see `ctao/outline->content`). Nil when the edit changes the path itself,
  as outside motion mode or when its Path row is locked or hidden (as an
  edit with auto-keyframe on leaves those, see `cta/record-edit`)."
  [state id]
  (let [objects (dsh/lookup-page-objects state)
        shape   (get objects id)
        tl      (current-timeline state)]
    (when (and (contains? (:workspace-layout state) :animation-timeline)
               (= :path (:type shape))
               (some? tl)
               (= (:board-id tl) (cfh/get-shape-id-root-frame objects id))
               (outline-row-editable? tl id))
      (let [track     (cta/get-track tl id)
            animated? (some #(= :content (:property %)) (:keyframes track))
            asked?    (= id (dm/get-in state [:workspace-animation :outline-edit-id]))]
        (when (or animated? asked? (auto-keyframe? state))
          (let [time  (playhead state)
                ;; on a keyframe its own outline, not the one matched to
                ;; the others (see `ctao/matched-outlines`)
                value (or (:value (keyframe-at tl id :content time))
                          ;; with the outline pending there (see `pending`)
                          (-> (cta/resolve-animations (posed-timeline state) objects)
                              (update :tracks select-keys [id])
                              (cta/values-at time)
                              (dm/get-in [id :content]))
                          (ctao/outline-value shape track))]
            {:time time
             :content (ctao/outline->content shape track value)}))))))

(defn set-outline-at-playhead
  "Keep `content`, an edit of the outline of the path `id` where it rests
  (see `outline-edit`), as its outline keyframe at the playhead, the path
  itself left as it is, so that every other row keeps its place; a new
  row also keeps the outline the path has at 0. One undo step. A locked
  or hidden Path row keeps what it has, and an outline its row has no
  room for (see `ctao/row-takes?`) stays out, with a warning. With
  `fixed?` its first point and way round were set by hand (see
  `cta/set-outline-fixed`); without, the keyframe keeps what it had."
  ([id content]
   (set-outline-at-playhead id content nil))
  ([id content {:keys [fixed?]}]
   (ptk/reify ::set-outline-at-playhead
     ptk/WatchEvent
     (watch [it state _]
       (let [objects (dsh/lookup-page-objects state)
             shape   (get objects id)
             tl      (current-timeline state)]
         (if (and (= :path (:type shape))
                  (some? tl)
                  (outline-row-editable? tl id))
           (let [time     (playhead state)
                 new-row? (not (some #(= :content (:property %))
                                     (:keyframes (cta/get-track tl id))))
                 ;; as Blender keys, not recording, an outline animated
                 ;; with no keyframe here waits, unless its edit was
                 ;; asked for (see `keying`, `request-outline-edit`)
                 waits?   (and (keys-pending? state)
                               (not new-row?)
                               (nil? (keyframe-at tl id :content time))
                               (not= id (dm/get-in state [:workspace-animation :outline-edit-id])))
                 at-0     (when (and new-row? (pos? time)) (ctao/outline-value shape nil))
                 tl       (cond-> tl
                            (some? at-0) (cta/set-outline-at shape 0 at-0))
                 track    (cta/get-track tl id)
                 value    (ctao/outline-value (assoc shape :content content) track)]
             ;; the outline at 0 of a new row and the edit, both or none
             (cond
               waits?
               (rx/of (pend [{:shape-id id :property :content :value value}])
                      (apply-preview))

               (and (or (nil? at-0) (some? (keyframe-at tl id :content 0)))
                    (outline-takes? tl id time value))
               (let [tl (cond-> (cta/set-outline-at tl shape time value)
                          fixed? (cta/set-outline-fixed id time true))]
                 (rx/of (commit-timeline it state (:board-id tl) tl (uuid/next))
                        (apply-preview)))

               :else
               (rx/of (outline-too-large))))
           (rx/empty)))))))

(defn outline-auto?
  "Whether the outline keyframe of `shape-id` at `time` in `tl` holds its
  first point by hand where Auto can match it again: not the first
  keyframe of its row (that one pairs with none), its Path row editable
  (see `outline-row-editable?`), and of outlines of other structures (a
  row of one structure pairs point by point, its first points as they
  are)."
  [tl shape-id time]
  (let [kfs (filterv #(= :content (:property %)) (:keyframes (cta/get-track tl shape-id)))]
    (boolean
     (and (:fixed-start (keyframe-at tl shape-id :content time))
          ;; not the first: a keyframe pairs with the one before it
          (some #(< (:time %) time) kfs)
          (outline-row-editable? tl shape-id)
          (not (every? #(morph/same-structure? (:value (first kfs)) (:value %)) (rest kfs)))))))

(defn set-outline-fixed
  "Hold the first point and the way round of the outline keyframe of the
  path `id` at the playhead as they are (`fixed?`), or match them
  automatically again (see `cta/set-outline-fixed`). One undo step. A
  locked or hidden Path row keeps what it has."
  [id fixed?]
  (ptk/reify ::set-outline-fixed
    ptk/WatchEvent
    (watch [it state _]
      (let [tl   (current-timeline state)
            time (playhead state)]
        (if (and (some? tl)
                 (some? (keyframe-at tl id :content time))
                 (outline-row-editable? tl id))
          (let [tl (cta/set-outline-fixed tl id time fixed?)]
            (rx/of (commit-timeline it state (:board-id tl) tl)
                   (apply-preview)))
          (rx/empty))))))

(defn toggle-auto-keyframe
  "Turn auto-keyframe on or off: while it is on, an edit in motion mode
  also records the properties it changes that are not animated yet (see
  `record-canvas-edit`)."
  []
  (ptk/reify ::toggle-auto-keyframe
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:workspace-animation :auto-keyframe?] not))))

(defn- auto-keyframe-ids
  "The shapes an edit records with auto-keyframe on, and those it edits
  (see `cta/edit-roles`): the selected ones it changed in the board of
  `timeline`. Not the ones it changes along with them, like the layers
  of a moved group or of a resized board, which follow the animation of
  the selected ones."
  [state timeline changes]
  (let [objects  (dsh/lookup-page-objects state)
        board-id (:board-id timeline)
        changed  (set-attrs changes)]
    (filterv #(and (contains? changed %)
                   (or (= % board-id)
                       (= board-id (cfh/get-shape-id-root-frame objects %))))
             (dsh/lookup-selected state))))

(defn- keep-path-shifts
  "`{shape-id [dx dy]}`: how far an edit moved each of `ids` in the board
  of `timeline`, as its X and Y keyframes count (see
  `cta/position-change`), for the layers it moved."
  [timeline before after ids]
  (into {}
        (keep (fn [id]
                (when-let [[dx dy :as delta] (cta/position-change timeline before after id)]
                  (when-not (and (mth/almost-zero? dx) (mth/almost-zero? dy))
                    [id delta]))))
        ids))

(defn- shift-pending
  "Move the X and Y changes pending at the playhead (see `pending`) of
  the layers of `shifts` (see `keep-path-shifts`) along with their rows."
  [shifts]
  (ptk/reify ::shift-pending
    ptk/UpdateEvent
    (update [_ state]
      (if (pending state)
        (update-in state [:workspace-animation :pending :slots]
                   (fn [slots]
                     (reduce-kv (fn [slots [shape-id property index :as slot] value]
                                  (let [[dx dy] (get shifts shape-id)
                                        delta   (case property :x dx :y dy nil)]
                                    (if (and (some? delta) (nil? index) (number? value))
                                      (assoc slots slot (+ value delta))
                                      slots)))
                                slots
                                slots)))
        state))))

(defn- carry-pending
  "Change the values pending at the playhead (see `pending`) of the
  layers an edit carries along and of the groups it keeps (`changes`, see
  `cta/edit-changes`) as their rows change (see `cta/carry-values`):
  `values`, what each shows there (`{id {property value}}`), the pending
  ones too."
  [changes values]
  (ptk/reify ::carry-pending
    ptk/UpdateEvent
    (update [_ state]
      (if (pending state)
        (update-in state [:workspace-animation :pending :slots]
                   (fn [slots]
                     (reduce-kv (fn [slots [shape-id property index :as slot] value]
                                  (if-let [change (when (and (nil? index) (number? value))
                                                    (get changes shape-id))]
                                    (let [shown (-> (get values shape-id)
                                                    (select-keys [:x :y :width :height :rotation])
                                                    (assoc property value))]
                                      (assoc slots slot (get (cta/carry-values change shown) property value)))
                                    slots))
                                slots
                                slots)))
        state))))

(defn- record-canvas-edit
  "Record the edit a commit made on the canvas as keyframes at the
  playhead (see `cta/edit-keyframes`), or pending there as Blender keys
  while not recording (see `keying`), with auto-keyframe on also in the
  properties it changes that are not animated yet (see
  `cta/record-unanimated`), which gives a board without animation its
  timeline. They join the undo group of the edit, so both undo together.
  The preview shows the shapes as the edit left them either way.

  Only the selected layers it changed record so: the layers it carries
  along (those in a group moved, turned or resized) and the groups it
  keeps (whose box changed with what they hold) keep their animation,
  their rows and their changes pending changed with where they rest
  (see `cta/edit-roles` and `cta/carry-edit`).

  A commit tagged `::keep-path` changes the layers for the whole
  animation: the X and Y keyframes of those it moved (and their changes
  pending) move as far, so their paths stay, instead of keying their X
  and Y at the playhead."
  [{:keys [redo-changes undo-changes undo-group tags]}]
  (ptk/reify ::record-canvas-edit
    ptk/WatchEvent
    (watch [it state _]
      (let [auto? (auto-keyframe? state)]
        (if-let [tl (if auto? (current-or-new-timeline state) (current-timeline state))]
          (let [objects    (dsh/lookup-page-objects state)
                before     (with-attrs objects undo-changes)
                after      (with-attrs objects redo-changes)
                time       (playhead state)
                keep-path? (contains? tags ::keep-path)
                waiting    (pending state)
                edited     (auto-keyframe-ids state tl redo-changes)
                roles      (cta/edit-roles before after (:board-id tl) edited (keys (set-attrs redo-changes)))
                others     (into (set (keys (:carried roles))) (:kept roles))
                changes    (cta/edit-changes tl before after roles)
                ;; an edit builds on the changes pending at the playhead
                shown      (if waiting
                             (with-pending tl waiting objects)
                             tl)
                edit       (cond->> (cta/edit-keyframes tl shown before after time)
                             (seq others) (filterv #(not (contains? others (:shape-id %))))
                             keep-path?   (filterv #(not (contains? #{:x :y} (:property %)))))
                shifts     (when keep-path?
                             (keep-path-shifts tl before after
                                               (into #{}
                                                     (remove others)
                                                     (concat (keys (:tracks tl))
                                                             (map first (keys (:slots waiting)))))))
                ;; as Blender keys, not recording: the keyframes there
                ;; change, the other changes wait (see `keying`)
                {kept :update waits :pending}
                (if (keys-pending? state)
                  (cta/split-edit tl edit time)
                  {:update edit})
                tl'        (cond-> (cta/add-edit-keyframes tl kept time)
                             auto? (cta/record-unanimated before after
                                                          (auto-keyframe-ids state tl redo-changes)
                                                          time
                                                          (when keep-path? {:skip #{:x :y}}))
                             (seq shifts)
                             (as-> tl' (reduce-kv (fn [tl' id [dx dy]] (cta/shift-position-rows tl' id dx dy))
                                                  tl'
                                                  shifts))

                             (seq changes)
                             (cta/carry-edit before after roles))]
            (rx/concat
             (if (seq shifts)
               (rx/of (shift-pending shifts))
               (rx/empty))
             (if (and (seq changes) (some? waiting))
               (rx/of (carry-pending changes (cta/values-at (cta/resolve-animations shown before) time)))
               (rx/empty))
             (if (seq waits)
               (rx/of (pend waits))
               (rx/empty))
             (if (= tl tl')
               (rx/of (apply-preview))
               (rx/of (commit-timeline it state (:board-id tl) tl' undo-group)
                      (apply-preview)))))
          (rx/empty))))))

(defn- restore-preview
  "Show the animation again once an edit drops its modifiers."
  []
  (ptk/reify ::restore-preview
    ptk/WatchEvent
    (watch [_ state _]
      (if (seq (shown-timelines state))
        (rx/of (apply-preview))
        (rx/empty)))))

(defn start-canvas-keyframes
  "While motion mode is on, turn the local edits on the canvas (not
  undo/redo nor other users' changes) into keyframes, see
  `record-canvas-edit`."
  []
  (ptk/reify ::start-canvas-keyframes
    ptk/WatchEvent
    (watch [_ _ stream]
      (let [stopper (rx/filter (ptk/type? ::stop-canvas-keyframes) stream)]
        (->> (rx/merge
              (->> stream
                   (rx/filter dch/commit?)
                   (rx/map deref)
                   ;; The store gets an event before the stream does, so
                   ;; the changes of the commit are applied by now.
                   ;; Recording right away shows the result in the frame
                   ;; the edit ends in, with no flash of the shape at rest.
                   ;; Any other change (a duplicate, an undo, another
                   ;; user's edit) may change what the animation shows.
                   (rx/map (fn [{:keys [source save-undo? redo-changes] :as commit}]
                             (if (and (= source :local)
                                      save-undo?
                                      (some #(= :mod-obj (:type %)) redo-changes))
                               (record-canvas-edit commit)
                               (restore-preview)))))
              ;; Undo and redo drop the changes pending at the playhead
              ;; (see `pending`), as moving it does.
              (->> stream
                   (rx/filter #(contains? #{::dwu/undo ::dwu/redo} (ptk/type %)))
                   (rx/map (fn [_] (forget-pending))))
              ;; An edit ends by dropping its modifiers, the animation
              ;; shown with them.
              (->> stream
                   (rx/filter (ptk/type? ::dwm/clear-local-transform))
                   (rx/map restore-preview))
              ;; A text in edition shows at rest (see `texts-at-rest`), and
              ;; as the animation poses it once left.
              (->> stream
                   (rx/filter #(contains? #{::dwe/start-edition-mode ::dwe/clear-edition-mode}
                                          (ptk/type %)))
                   (rx/map restore-preview)))
             (rx/take-until stopper))))))

(defn stop-canvas-keyframes
  []
  (ptk/data-event ::stop-canvas-keyframes {}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EDITS OUTSIDE MOTION MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- carry-design-edit
  "Carry the whole animation of what an edit outside motion mode changes
  along with it (see `cltl/design-edit`): each animated layer it moves,
  turns or resizes, itself, in a group or board it changes or as a
  layout or its constraints move it, plays the same way from where it
  now rests. Only an edit of the selection does (not one by a plugin,
  say). The timelines join the undo group of the edit, so both undo
  together. In motion mode, an edit records at the playhead instead (see
  `record-canvas-edit`)."
  [{:keys [redo-changes undo-changes undo-group]}]
  (ptk/reify ::carry-design-edit
    ptk/WatchEvent
    (watch [it state _]
      (let [changed   (set (keys (set-attrs redo-changes)))
            edited    (filterv #(contains? changed %) (dsh/lookup-selected state))
            animated? (fn [tl] (some #(contains? (:tracks tl) %) changed))
            timelines (filter (comp animated? val) (get-timelines state))]
        (if (or (motion-mode? state) (empty? edited) (empty? timelines))
          (rx/empty)
          (let [objects (dsh/lookup-page-objects state)
                before  (with-attrs objects undo-changes)
                after   (with-attrs objects redo-changes)]
            (->> timelines
                 (keep (fn [[board-id tl]]
                         (let [tl' (cltl/design-edit tl before after edited changed)]
                           (when (not= tl tl')
                             (commit-timeline it state board-id tl' undo-group)))))
                 (rx/from))))))))

(defn start-design-edits
  "While the workspace is open, carry the animation of what the local
  edits outside motion mode change (not undo/redo nor other users'
  changes) along with them, see `carry-design-edit`."
  []
  (ptk/reify ::start-design-edits
    ptk/WatchEvent
    (watch [_ _ stream]
      (let [stopper (rx/filter (ptk/type? ::stop-design-edits) stream)]
        (->> stream
             (rx/filter dch/commit?)
             (rx/map deref)
             ;; motion mode changes layers for their whole animation
             ;; on its own (see `record-canvas-edit`)
             (rx/filter (fn [{:keys [source save-undo? redo-changes tags]}]
                          (and (= source :local)
                               save-undo?
                               (not (contains? tags ::keep-path))
                               (some #(= :mod-obj (:type %)) redo-changes))))
             (rx/map carry-design-edit)
             (rx/take-until stopper))))))

(defn stop-design-edits
  []
  (ptk/data-event ::stop-design-edits {}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EXPORT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- safe-filename
  [name ext]
  (dm/str (-> (or name "animation")
              (str/replace #"[^a-zA-Z0-9_-]+" "-"))
          ext))

(defn export-css
  "Generate and download a CSS `@keyframes` file for the current timeline."
  []
  (ptk/reify ::export-css
    ptk/EffectEvent
    (effect [_ state _]
      (when-let [tl (export-timeline state :text-split :whole :bake true)]
        (let [objects (dsh/lookup-page-objects state)
              css     (acss/timeline->css tl objects)
              blob    (wapi/create-blob css "text/css")]
          (dom/trigger-download (safe-filename (:name tl) ".css") blob))))))

(defn export-lottie
  "Generate and download a Lottie (bodymovin JSON) file for the current
  timeline. The Lottie map contains no uuids, so it serializes cleanly."
  []
  (ptk/reify ::export-lottie
    ptk/EffectEvent
    (effect [_ state _]
      (when-let [tl (export-timeline state :text-split :whole :bake true)]
        (let [objects (dsh/lookup-page-objects state)
              data    (alottie/timeline->lottie tl objects)
              json    (js/JSON.stringify (clj->js data))
              blob    (wapi/create-blob json "application/json")]
          (dom/trigger-download (safe-filename (:name tl) ".json") blob))))))
