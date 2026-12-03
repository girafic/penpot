;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.timeline.keys
  "The keys that play animations: Space in the timeline, and a tap on it
  for an animated board on the canvas (see `viewport.widgets`); End, the
  key that goes to the end of the timeline; and where the keys of the
  timeline dock go (see `window-key?`)."
  (:require
   [app.util.dom :as dom]
   [app.util.keyboard :as kbd]
   [app.util.text.ui :as txu]))

(defn editing-text?
  "Whether a key event comes from a text field, which keeps its keys."
  [event]
  (let [target (dom/get-target event)]
    (or (contains? #{"INPUT" "TEXTAREA"} (dom/get-tag-name target))
        (some-> target .-isContentEditable)
        (txu/some-text-editor-content? target))))

(defn space?
  "Whether a key event, of the browser or of goog, is Space."
  [^js event]
  (let [native (if (fn? (.-getBrowserEvent event))
                 (.getBrowserEvent event)
                 event)]
    (or (kbd/space? event) (kbd/space? native))))

(def end?
  "Whether a key event is End (Home is `kbd/home?`)."
  (kbd/is-key? "End"))

(defn plain-space?
  "Unmodified Space, outside a text field. Key repeat does not count, so
  holding Space does not toggle on every repeat. Ctrl + Space, on macOS
  too, maximizes the timeline (see `dwa/toggle-timeline-maximized`)."
  [^js event]
  (let [native (if (fn? (.-getBrowserEvent event))
                 (.getBrowserEvent event)
                 event)]
    (and (space? event)
         (not (.-repeat native))
         (not (editing-text? event))
         (not (kbd/shift? event))
         (not (kbd/alt? event))
         (not (kbd/ctrl? event))
         (not (kbd/mod? event)))))

(def ^:private own-widgets
  "The widgets that keep their keys: menus (the dock's own context menu
  too), lists, open selects and dialogs. A closed select that kept the
  focus keeps none: the pointer decides."
  (str "[role=menu],[role=menuitem],[role=listbox],[role=option],"
       "[role=combobox][aria-expanded=true],[role=dialog]"))

(def ^:private own-keys
  "What keeps its keys from the dock: the widgets that keep their keys
  (see `own-widgets`), and what says so with `data-own-keys` (the easing
  popover of the dock)."
  (str own-widgets ",[data-own-keys]"))

(defn- target-within?
  "Whether the target of `event` is within what `selector` matches."
  [^js event selector]
  (let [^js target (dom/get-target event)]
    (boolean (and (some? target)
                  (fn? (.-closest target))
                  (.closest target selector)))))

(defn own-keys-target?
  "Whether the target of `event` keeps its keys (see `own-keys`)."
  [^js event]
  (target-within? event own-keys))

(defn window-key?
  "Whether the window listener of the timeline dock takes the key
  `event`: never with a modal open (`modal?`), the focus in the dock
  (`focus-in-dock?`, its own handler has the keys) or the target in what
  keeps its keys (see `own-keys-target?`); else with the pointer over
  the dock (`over?`), as in Blender, and Home and End wherever it is."
  [^js event {:keys [focus-in-dock? over? modal?]}]
  (and (not modal?)
       (not focus-in-dock?)
       (not (own-keys-target? event))
       (or (true? over?) (kbd/home? event) (end? event))))

(defn swallow-key?
  "Whether the window listener of the dock swallows the key `event`
  (acting on nothing): Delete or Backspace in the dock's own context
  menu, open (`menu-open?`) and focused. A menu has no use for them,
  and the workspace would delete the layers selected on the canvas
  under a menu of the timeline."
  [^js event {:keys [menu-open?]}]
  (boolean (and menu-open?
                (or (kbd/delete? event) (kbd/backspace? event))
                (target-within? event "[role=menu]"))))

(defn window-key-route
  "What the window listener of the dock does with the key `event` (see
  `swallow-key?` and `window-key?` for `opts`): `:swallow` it, give it
  to the dock (`:dock`), or nil, leave it."
  [^js event opts]
  (cond
    (swallow-key? event opts) :swallow
    (window-key? event opts)  :dock))

(defn space-to-dock?
  "Whether Space (see `plain-space?`) plays and pauses the timeline: not
  with a modal open (`modal?`), nor in a widget that keeps its keys (see
  `own-widgets`: an open select picks its option with it). The easing
  popover of the dock lets it play, to see the easing."
  [^js event {:keys [modal?]}]
  (and (plain-space? event)
       (not modal?)
       (not (target-within? event own-widgets))))

(defn note-press
  "The keys the dock took (`taken`, by `KeyboardEvent.code`, the physical
  key, the same on its release whatever Shift does) after the press
  `event`: with it when the dock took it (`took?`), else without it, so
  that a release that never came (one with Cmd held on macOS) swallows
  no later one (see `swallow-release?`)."
  [taken ^js event took?]
  ((if took? conj disj) taken (.-code event)))

(defn swallow-release?
  "Whether the release `event` is of a key the dock took (see
  `note-press`), which the page then hears nothing of: a select that kept
  the focus changes on the release of an arrow."
  [taken ^js event]
  (contains? taken (.-code event)))

(defn note-release
  "The keys the dock took (see `note-press`) after the release `event` of
  one of them."
  [taken ^js event]
  (disj taken (.-code event)))

(defn paste-to-dock?
  "Whether a paste `event` goes to the timeline dock (see `window-key?`):
  the pointer over it or the focus in it, no modal open, the target not
  in what keeps its keys."
  [^js event {:keys [focus-in-dock? over? modal?]}]
  (and (not modal?)
       (not (own-keys-target? event))
       (or (true? over?) (true? focus-in-dock?))))

(defn blur-on-leave?
  "Whether the pointer leaving the dock `dock` lets go of the focus
  `active`: it is in the dock, and not a text field, which keeps what is
  typed."
  [active dock]
  (and (true? (dom/child? active dock))
       (not (contains? #{"INPUT" "TEXTAREA"} (dom/get-tag-name active)))))
