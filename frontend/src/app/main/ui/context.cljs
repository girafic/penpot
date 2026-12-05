;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.context
  (:require
   [rumext.v2 :as mf]))

(def render-id            (mf/create-context nil))

(def current-route        (mf/create-context nil))
(def current-profile      (mf/create-context nil))
(def current-team-id      (mf/create-context nil))
(def current-project-id   (mf/create-context nil))
(def current-page-id      (mf/create-context nil))
(def current-file-id      (mf/create-context nil))
(def current-vbox         (mf/create-context nil))
(def current-svg-root-id  (mf/create-context nil))

(def active-frames        (mf/create-context nil))
(def render-thumbnails    (mf/create-context nil))

(def libraries            (mf/create-context nil))
(def design-tokens        (mf/create-context nil))
(def token-inputs         (mf/create-context nil))
(def tokens-lib           (mf/create-context nil))
(def tokens-status        (mf/create-context nil))

(def current-scroll       (mf/create-context nil))
(def current-zoom         (mf/create-context nil))

(def workspace-read-only? (mf/create-context nil))
(def is-render?           (mf/create-context false))
(def is-component?        (mf/create-context false))

(def shortcuts-ctx (mf/create-context nil))

(def sidebar
  "A context that intends to store the current sidebar position,
  useful for components that behaves distinctly if they are showed in
  right sidebar or left sidebar.

  Possible values: `:right:` and `:left`."
  (mf/create-context nil))

(def permissions          (mf/create-context nil))
(def can-edit?            (mf/create-context nil))
(def can-edit-tokens?     (mf/create-context nil))

(def active-tokens-by-type
  "Active tokens by type, used mainly for provide tokens data to the
  right sidebar menu options components."
  (mf/create-context nil))

(def motion-shape-id
  "The one shape the design rows of motion mode edit at the playhead
  where they are its own (its outline, trim, pivot). Nil outside motion
  mode, or when more than one shape is selected."
  (mf/create-context nil))

(def motion-shape-ids
  "The shapes whose design rows show a keyframe diamond, which keys them
  all (see `keyframe-diamond*`): the selected ones in motion mode, nil
  outside it."
  (mf/create-context nil))

(def motion-mode?
  "Whether the design tab shows the animations of the selected shapes,
  which it does in motion mode."
  (mf/create-context false))

(def inspect-animated-export
  "How the animated export of inspect runs (see
  `app.main.ui.inspect.exports`): nil in the view mode, which exports in a
  tab that loads the file as saved; in the workspace its own way, given
  by the workspace (it saves first, exports in place while a version is
  previewed, and shares how far it is with the Design tab): a map of
  `:progress-ref`, `:on-export`, `:on-cancel`, `:on-open-tab` and
  `:on-export-here`, the last two given how far the export is."
  (mf/create-context nil))

