(ns frontend-tests.runner
  (:require
   [app.common.logging :as l]
   [cljs.test :as t]
   [clojure.string :as str]
   [clojure.tools.cli :refer [parse-opts]]
   [frontend-tests.basic-shapes-test]
   [frontend-tests.browser-history-test]
   [frontend-tests.code-gen-style-test]
   [frontend-tests.composable-tests.comp.sync-test]
   [frontend-tests.config-test]
   [frontend-tests.copy-as-svg-test]
   [frontend-tests.data.animation-diamonds-test]
   [frontend-tests.data.animation-follow-test]
   [frontend-tests.data.animation-groups-test]
   [frontend-tests.data.animation-handles-test]
   [frontend-tests.data.animation-ik-test]
   [frontend-tests.data.animation-keying-test]
   [frontend-tests.data.animation-morph-test]
   [frontend-tests.data.animation-multi-test]
   [frontend-tests.data.animation-path-test]
   [frontend-tests.data.animation-pivot-test]
   [frontend-tests.data.animation-playback-test]
   [frontend-tests.data.animation-styles-test]
   [frontend-tests.data.animation-tilt-test]
   [frontend-tests.data.animation-wiggle-test]
   [frontend-tests.data.auth-test]
   [frontend-tests.data.changes-wasm-gesture-test]
   [frontend-tests.data.comments-batches-test]
   [frontend-tests.data.comments-filters-test]
   [frontend-tests.data.comments-moments-test]
   [frontend-tests.data.common-test]
   [frontend-tests.data.copy-svg-motion-test]
   [frontend-tests.data.dashboard-test]
   [frontend-tests.data.event-test]
   [frontend-tests.data.export-animation-job-test]
   [frontend-tests.data.export-job-workspace-test]
   [frontend-tests.data.exports-animation-formats-test]
   [frontend-tests.data.exports-animation-frames-test]
   [frontend-tests.data.exports-animation-test]
   [frontend-tests.data.exports-assets-test]
   [frontend-tests.data.exports-avif-test]
   [frontend-tests.data.exports-files-test]
   [frontend-tests.data.fix-deleted-fonts-test]
   [frontend-tests.data.fonts-test]
   [frontend-tests.data.imports-test]
   [frontend-tests.data.jobs-test]
   [frontend-tests.data.modal-test]
   [frontend-tests.data.nitrate-test]
   [frontend-tests.data.persistence-commits-test]
   [frontend-tests.data.persistence-lock-test]
   [frontend-tests.data.persistence-retry-test]
   [frontend-tests.data.persistence-rollback-test]
   [frontend-tests.data.persistence-test]
   [frontend-tests.data.pointer-map-test]
   [frontend-tests.data.profile-test]
   [frontend-tests.data.prototype-preview-test]
   [frontend-tests.data.repo-test]
   [frontend-tests.data.store-test]
   [frontend-tests.data.svg-upload-test]
   [frontend-tests.data.svg-vectors-test]
   [frontend-tests.data.team-test]
   [frontend-tests.data.touch-devices-test]
   [frontend-tests.data.uploads-test]
   [frontend-tests.data.viewer-canvas-test]
   [frontend-tests.data.viewer-devices-test]
   [frontend-tests.data.viewer-export-job-test]
   [frontend-tests.data.viewer-fold-test]
   [frontend-tests.data.viewer-playback-test]
   [frontend-tests.data.viewer-scroll-test]
   [frontend-tests.data.viewer-tablet-test]
   [frontend-tests.data.viewer-test]
   [frontend-tests.data.viewer-turn-test]
   [frontend-tests.data.workspace-audio-recording-test]
   [frontend-tests.data.workspace-audio-test]
   [frontend-tests.data.workspace-board-link-test]
   [frontend-tests.data.workspace-colors-test]
   [frontend-tests.data.workspace-comments-test]
   [frontend-tests.data.workspace-compact-test]
   [frontend-tests.data.workspace-context-menu-test]
   [frontend-tests.data.workspace-fit-content-test]
   [frontend-tests.data.workspace-focus-test]
   [frontend-tests.data.workspace-heal-undo-test]
   [frontend-tests.data.workspace-hug-parents-test]
   [frontend-tests.data.workspace-interactions-test]
   [frontend-tests.data.workspace-layout-other-page-test]
   [frontend-tests.data.workspace-libraries-link-test]
   [frontend-tests.data.workspace-libraries-load-test]
   [frontend-tests.data.workspace-libraries-sync-test]
   [frontend-tests.data.workspace-mcp-test]
   [frontend-tests.data.workspace-media-test]
   [frontend-tests.data.workspace-notifications-test]
   [frontend-tests.data.workspace-pages-test]
   [frontend-tests.data.workspace-path-edition-test]
   [frontend-tests.data.workspace-position-data-test]
   [frontend-tests.data.workspace-reflow-test]
   [frontend-tests.data.workspace-remove-layout-wasm-test]
   [frontend-tests.data.workspace-shape-layout-test]
   [frontend-tests.data.workspace-shortcuts-test]
   [frontend-tests.data.workspace-sync-text-wasm-test]
   [frontend-tests.data.workspace-texts-test]
   [frontend-tests.data.workspace-thumbnails-test]
   [frontend-tests.data.workspace-thumbnails-wasm-test]
   [frontend-tests.data.workspace-undo-test]
   [frontend-tests.data.workspace-undo-translation-test]
   [frontend-tests.data.workspace-variant-rename-test]
   [frontend-tests.data.workspace-variants-test]
   [frontend-tests.data.workspace-versions-test]
   [frontend-tests.data.workspace-wasm-text-test]
   [frontend-tests.debug-logging-test]
   [frontend-tests.errors-governor-test]
   [frontend-tests.errors-test]
   [frontend-tests.fonts-test]
   [frontend-tests.helpers-shapes-test]
   [frontend-tests.helpers.async-test]
   [frontend-tests.logic.animation-clipboard-test]
   [frontend-tests.logic.bool-move-test]
   [frontend-tests.logic.comp-remove-swap-slots-test]
   [frontend-tests.logic.comp-watcher-test]
   [frontend-tests.logic.components-and-tokens]
   [frontend-tests.logic.copy-paste-typography-test]
   [frontend-tests.logic.copying-and-duplicating-test]
   [frontend-tests.logic.drag-on-save-failure-test]
   [frontend-tests.logic.frame-guides-test]
   [frontend-tests.logic.groups-test]
   [frontend-tests.logic.ignore-tree-test]
   [frontend-tests.logic.move-shapes-to-frame-test]
   [frontend-tests.logic.multi-variant-switch-test]
   [frontend-tests.logic.nudge-selected-shapes-test]
   [frontend-tests.logic.pasting-in-containers-test]
   [frontend-tests.logic.path-actions-test]
   [frontend-tests.logic.path-clipboard-test]
   [frontend-tests.logic.path-helpers-test]
   [frontend-tests.logic.path-lifecycle-test]
   [frontend-tests.logic.path-tools-test]
   [frontend-tests.logic.scale-selected-test]
   [frontend-tests.logic.sidebar-transform-coalescing-test]
   [frontend-tests.logic.update-position-test]
   [frontend-tests.logic.wasm-modifiers-nil-id-test]
   [frontend-tests.logic.wasm-pixel-snap-test]
   [frontend-tests.main-errors-test]
   [frontend-tests.main.rasterizer-test]
   [frontend-tests.main.refs-test]
   [frontend-tests.main.worker-test]
   [frontend-tests.plugins.comments-test]
   [frontend-tests.plugins.context-shapes-test]
   [frontend-tests.plugins.creation-parent-test]
   [frontend-tests.plugins.events-test]
   [frontend-tests.plugins.file-test]
   [frontend-tests.plugins.flex-test]
   [frontend-tests.plugins.format-test]
   [frontend-tests.plugins.grid-test]
   [frontend-tests.plugins.interactions-test]
   [frontend-tests.plugins.library-test]
   [frontend-tests.plugins.local-storage-test]
   [frontend-tests.plugins.location-test]
   [frontend-tests.plugins.management-test]
   [frontend-tests.plugins.motion-test]
   [frontend-tests.plugins.offset-lines-test]
   [frontend-tests.plugins.page-active-validation-test]
   [frontend-tests.plugins.page-test]
   [frontend-tests.plugins.parser-test]
   [frontend-tests.plugins.read-only-test]
   [frontend-tests.plugins.register-test]
   [frontend-tests.plugins.runtime-unavailable-test]
   [frontend-tests.plugins.shape-bugfixes-test]
   [frontend-tests.plugins.shape-tilt-test]
   [frontend-tests.plugins.system-events-test]
   [frontend-tests.plugins.text-test]
   [frontend-tests.plugins.tokens-test]
   [frontend-tests.plugins.user-test]
   [frontend-tests.plugins.utils-test]
   [frontend-tests.plugins.value-objects-test]
   [frontend-tests.plugins.wait-for-save-test]
   [frontend-tests.render-dimensions-test]
   [frontend-tests.render-export-images-test]
   [frontend-tests.render-wasm.call-test]
   [frontend-tests.render-wasm.fonts-test]
   [frontend-tests.render-wasm.mem-tests]
   [frontend-tests.render-wasm.modifiers-test]
   [frontend-tests.render-wasm.process-objects-test]
   [frontend-tests.render-wasm.property-changes-test]
   [frontend-tests.render-wasm.readback-test]
   [frontend-tests.render-wasm.render-options-test]
   [frontend-tests.render-wasm.render-passes-test]
   [frontend-tests.render-wasm.serialization-test]
   [frontend-tests.render-wasm.set-objects-async-test]
   [frontend-tests.render-wasm.shape-proxy-test]
   [frontend-tests.render-wasm.stale-text-selrects-test]
   [frontend-tests.render-wasm.store-svg-image-test]
   [frontend-tests.render-wasm.text-editor-apply-styles-test]
   [frontend-tests.render-wasm.text-editor-caret-color-test]
   [frontend-tests.render-wasm.text-editor-content-range-test]
   [frontend-tests.render-wasm.text-editor-merge-test]
   [frontend-tests.render-wasm.text-paste-test]
   [frontend-tests.render-wasm.text-serialization-test]
   [frontend-tests.render-wasm.text-units-serializer-test]
   [frontend-tests.render-wasm.transform-start-test]
   [frontend-tests.render-wasm.unit-outlines-test]
   [frontend-tests.render-wasm.webgl-test]
   [frontend-tests.router-test]
   [frontend-tests.svg-fills-test]
   [frontend-tests.svg-filters-test]
   [frontend-tests.text-editor-paste-guard-test]
   [frontend-tests.tokens.context-menu-test]
   [frontend-tests.tokens.copy-paste-props-test]
   [frontend-tests.tokens.export-modal-test]
   [frontend-tests.tokens.import-export-test]
   [frontend-tests.tokens.logic.token-actions-test]
   [frontend-tests.tokens.logic.token-data-test]
   [frontend-tests.tokens.logic.token-dimension-application-test]
   [frontend-tests.tokens.logic.token-remapping-test]
   [frontend-tests.tokens.logic.tokens-source-test]
   [frontend-tests.tokens.logic.tokens-status-test]
   [frontend-tests.tokens.motion-tokens-test]
   [frontend-tests.tokens.referenced-token-value-test]
   [frontend-tests.tokens.shadow-form-test]
   [frontend-tests.tokens.style-dictionary-test]
   [frontend-tests.tokens.theme-create-modal-test]
   [frontend-tests.tokens.token-application-test]
   [frontend-tests.tokens.token-color-test]
   [frontend-tests.tokens.token-errors-test]
   [frontend-tests.tokens.token-format-test]
   [frontend-tests.tokens.token-group-test]
   [frontend-tests.tokens.token-parsing-test]
   [frontend-tests.tokens.token-path-test]
   [frontend-tests.tokens.token-pill-test]
   [frontend-tests.tokens.token-tree-test]
   [frontend-tests.tokens.token-warnings-test]
   [frontend-tests.tokens.tokenscript-test]
   [frontend-tests.tokens.typography-form-test]
   [frontend-tests.tokens.workspace-tokens-remap-test]
   [frontend-tests.ui.animated-export-formats-test]
   [frontend-tests.ui.audio-effects-test]
   [frontend-tests.ui.board-play-test]
   [frontend-tests.ui.canvas-comments-test]
   [frontend-tests.ui.canvas-window-test]
   [frontend-tests.ui.capture-guards-test]
   [frontend-tests.ui.check-menu-item-test]
   [frontend-tests.ui.check-updates-test]
   [frontend-tests.ui.color-selection-test]
   [frontend-tests.ui.color-token-position-test]
   [frontend-tests.ui.colorpicker-position-test]
   [frontend-tests.ui.colorpicker-token-set-order-test]
   [frontend-tests.ui.comment-input-ime-test]
   [frontend-tests.ui.comment-mentions-test]
   [frontend-tests.ui.comments-bubble-test]
   [frontend-tests.ui.comments-clustering-test]
   [frontend-tests.ui.comments-docked-test]
   [frontend-tests.ui.comments-position-modifier-test]
   [frontend-tests.ui.compact-bar-test]
   [frontend-tests.ui.component-svg-test]
   [frontend-tests.ui.context-menu-a11y-test]
   [frontend-tests.ui.context-menu-submenu-test]
   [frontend-tests.ui.dashboard-file-menu-test]
   [frontend-tests.ui.dashboard-fonts-test]
   [frontend-tests.ui.dashboard-import-linking-test]
   [frontend-tests.ui.dashboard-templates-test]
   [frontend-tests.ui.device-fold-test]
   [frontend-tests.ui.device-frame-test]
   [frontend-tests.ui.device-menu-test]
   [frontend-tests.ui.drag-scroll-test]
   [frontend-tests.ui.drawarea-test]
   [frontend-tests.ui.ds-combobox-disabled-reason-test]
   [frontend-tests.ui.ds-controls-numeric-input-test]
   [frontend-tests.ui.ds-menu-test]
   [frontend-tests.ui.dynamic-modifiers-test]
   [frontend-tests.ui.easing-menu-test]
   [frontend-tests.ui.editable-select-test]
   [frontend-tests.ui.error-boundary-test]
   [frontend-tests.ui.export-animation-test]
   [frontend-tests.ui.export-preview-test]
   [frontend-tests.ui.exports-menu-test]
   [frontend-tests.ui.file-restored-modal-test]
   [frontend-tests.ui.frame-titles-test]
   [frontend-tests.ui.gizmo-test]
   [frontend-tests.ui.gradient-handlers-test]
   [frontend-tests.ui.history-test]
   [frontend-tests.ui.inspect-animated-export-test]
   [frontend-tests.ui.inspect-color-copy-test]
   [frontend-tests.ui.inspect-exports-kind-test]
   [frontend-tests.ui.inspect-exports-test]
   [frontend-tests.ui.inspect-geometry-test]
   [frontend-tests.ui.inspect-gradient-css-test]
   [frontend-tests.ui.inspect-motion-test]
   [frontend-tests.ui.inspect-stroke-tokens-test]
   [frontend-tests.ui.inspect-text-list-test]
   [frontend-tests.ui.jobs-progress-test]
   [frontend-tests.ui.layer-select-test]
   [frontend-tests.ui.layout-container-multiple-test]
   [frontend-tests.ui.layout-item-sizing-test]
   [frontend-tests.ui.mcp-authorize-test]
   [frontend-tests.ui.measurements-test]
   [frontend-tests.ui.measures-3d-test]
   [frontend-tests.ui.measures-menu-props-test]
   [frontend-tests.ui.motion-animation-list-test]
   [frontend-tests.ui.motion-numeric-fields-test]
   [frontend-tests.ui.motion-split-test]
   [frontend-tests.ui.move-distances-test]
   [frontend-tests.ui.narrow-tablet-test]
   [frontend-tests.ui.numeric-keyboard-test]
   [frontend-tests.ui.offset-lines-menu-test]
   [frontend-tests.ui.options-path-editing-test]
   [frontend-tests.ui.organization-team-switch-test]
   [frontend-tests.ui.perspective-slider-test]
   [frontend-tests.ui.phone-canvas-test]
   [frontend-tests.ui.phone-sheet-test]
   [frontend-tests.ui.prototype-preview-test]
   [frontend-tests.ui.root-attribute-test]
   [frontend-tests.ui.routes-test]
   [frontend-tests.ui.scale-sidebar-test]
   [frontend-tests.ui.selection-press-test]
   [frontend-tests.ui.settings-password-schema-test]
   [frontend-tests.ui.settings-shortcuts-test]
   [frontend-tests.ui.shape-filters-test]
   [frontend-tests.ui.shortcuts-labels-test]
   [frontend-tests.ui.sidebar-scroll-test]
   [frontend-tests.ui.sortable-auto-scroll-test]
   [frontend-tests.ui.static-test]
   [frontend-tests.ui.stroke-menu-test]
   [frontend-tests.ui.subscription-dashboard-test]
   [frontend-tests.ui.subscription-test]
   [frontend-tests.ui.team-container-test]
   [frontend-tests.ui.text-attrs-multiple-test]
   [frontend-tests.ui.text-styles-test]
   [frontend-tests.ui.text-units-svg-test]
   [frontend-tests.ui.tilt-tool-test]
   [frontend-tests.ui.timeline-keying-test]
   [frontend-tests.ui.timeline-lanes-test]
   [frontend-tests.ui.timeline-middle-drag-test]
   [frontend-tests.ui.timeline-recording-test]
   [frontend-tests.ui.timeline-selection-test]
   [frontend-tests.ui.timeline-time-test]
   [frontend-tests.ui.truncated-text-test]
   [frontend-tests.ui.update-ref-test]
   [frontend-tests.ui.viewer-board-change-test]
   [frontend-tests.ui.viewer-zoom-widget-test]
   [frontend-tests.ui.viewport-outlines-test]
   [frontend-tests.ui.viewport-texts-html-test]
   [frontend-tests.ui.viewport-top-bar-test]
   [frontend-tests.ui.workspace-export-handlers-test]
   [frontend-tests.ui.workspace-libraries-test]
   [frontend-tests.util-clipboard-test]
   [frontend-tests.util-dom-pointer-test]
   [frontend-tests.util-dom-test]
   [frontend-tests.util-http-test]
   [frontend-tests.util-i18n-test]
   [frontend-tests.util-object-test]
   [frontend-tests.util-quadtree-test]
   [frontend-tests.util-queue-test]
   [frontend-tests.util-range-tree-test]
   [frontend-tests.util-simple-math-test]
   [frontend-tests.util-text-clipboard-test]
   [frontend-tests.util-text-editor-test]
   [frontend-tests.util-theme-test]
   [frontend-tests.util-webapi-test]
   [frontend-tests.util-zip-test]
   [frontend-tests.util.audio-test]
   [frontend-tests.util.code-gen-markup-svg-wasm-test]
   [frontend-tests.util.code-gen-motion-svg-test]
   [frontend-tests.util.code-gen-trim-test]
   [frontend-tests.util.dom.dnd-test]
   [frontend-tests.viewer-backdrop-test]
   [frontend-tests.viewer-background-test]
   [frontend-tests.viewer-change-place-test]
   [frontend-tests.viewer-fixed-pins-test]
   [frontend-tests.viewer-hotspots-test]
   [frontend-tests.viewer-overlay-test]
   [frontend-tests.viewer-render-passes-test]
   [frontend-tests.viewer-sticky-boxes-test]
   [frontend-tests.viewer-turn-test]
   [frontend-tests.worker-snap-test]
   [frontend-tests.worker.component-thumbnails-test]
   [frontend-tests.worker.exports-test]
   [frontend-tests.worker.fonts-sync-test]
   [frontend-tests.worker.index-preview-test]
   [frontend-tests.worker.index-test]
   [frontend-tests.worker.messages-test]
   [frontend-tests.worker.selection-test]
   [frontend-tests.worker.trim-test]
   [goog.object :as gobj]))

(enable-console-print!)

(defmethod t/report [:cljs.test/default :begin-test-var] [m]
  (let [v (:var m)]
    (println (str "  ▸ " (:ns (meta v)) "/" (:name (meta v))))))

(defmethod t/report [:cljs.test/default :end-run-tests] [m]
  (if (cljs.test/successful? m)
    (.exit js/process 0)
    (.exit js/process 1)))

(def test-namespaces
  ['frontend-tests.basic-shapes-test
   'frontend-tests.code-gen-style-test
   'frontend-tests.composable-tests.comp.sync-test
   'frontend-tests.config-test
   'frontend-tests.copy-as-svg-test
   'frontend-tests.data.auth-test
   'frontend-tests.data.comments-batches-test
   'frontend-tests.data.comments-filters-test
   'frontend-tests.data.comments-moments-test
   'frontend-tests.data.common-test
   'frontend-tests.data.copy-svg-motion-test
   'frontend-tests.data.dashboard-test
   'frontend-tests.data.event-test
   'frontend-tests.data.fix-deleted-fonts-test
   'frontend-tests.data.modal-test
   'frontend-tests.data.nitrate-test
   'frontend-tests.data.persistence-commits-test
   'frontend-tests.data.persistence-lock-test
   'frontend-tests.data.persistence-retry-test
   'frontend-tests.data.persistence-rollback-test
   'frontend-tests.data.persistence-test
   'frontend-tests.data.pointer-map-test
   'frontend-tests.data.profile-test
   'frontend-tests.data.prototype-preview-test
   'frontend-tests.data.repo-test
   'frontend-tests.data.store-test
   'frontend-tests.data.exports-assets-test
   'frontend-tests.data.animation-diamonds-test
   'frontend-tests.data.animation-follow-test
   'frontend-tests.data.animation-groups-test
   'frontend-tests.data.animation-handles-test
   'frontend-tests.data.animation-ik-test
   'frontend-tests.data.animation-keying-test
   'frontend-tests.data.animation-morph-test
   'frontend-tests.data.animation-multi-test
   'frontend-tests.data.animation-path-test
   'frontend-tests.data.animation-pivot-test
   'frontend-tests.data.animation-playback-test
   'frontend-tests.data.animation-styles-test
   'frontend-tests.data.animation-tilt-test
   'frontend-tests.data.animation-wiggle-test
   'frontend-tests.data.changes-wasm-gesture-test
   'frontend-tests.data.export-animation-job-test
   'frontend-tests.data.export-job-workspace-test
   'frontend-tests.data.exports-animation-test
   'frontend-tests.data.exports-animation-formats-test
   'frontend-tests.data.exports-animation-frames-test
   'frontend-tests.data.exports-avif-test
   'frontend-tests.data.exports-files-test
   'frontend-tests.data.fonts-test
   'frontend-tests.data.imports-test
   'frontend-tests.data.jobs-test
   'frontend-tests.worker.component-thumbnails-test
   'frontend-tests.worker.exports-test
   'frontend-tests.worker.fonts-sync-test
   'frontend-tests.worker.index-preview-test
   'frontend-tests.worker.index-test
   'frontend-tests.worker.messages-test
   'frontend-tests.worker.selection-test
   'frontend-tests.worker.trim-test
   'frontend-tests.data.svg-upload-test
   'frontend-tests.data.svg-vectors-test
   'frontend-tests.data.team-test
   'frontend-tests.data.uploads-test
   'frontend-tests.data.viewer-canvas-test
   'frontend-tests.data.viewer-export-job-test
   'frontend-tests.data.viewer-devices-test
   'frontend-tests.data.viewer-fold-test
   'frontend-tests.data.viewer-playback-test
   'frontend-tests.data.touch-devices-test
   'frontend-tests.data.viewer-scroll-test
   'frontend-tests.data.viewer-tablet-test
   'frontend-tests.data.viewer-test
   'frontend-tests.data.viewer-turn-test
   'frontend-tests.data.workspace-audio-recording-test
   'frontend-tests.data.workspace-audio-test
   'frontend-tests.data.workspace-board-link-test
   'frontend-tests.data.workspace-colors-test
   'frontend-tests.data.workspace-comments-test
   'frontend-tests.data.workspace-compact-test
   'frontend-tests.data.workspace-context-menu-test
   'frontend-tests.data.workspace-fit-content-test
   'frontend-tests.data.workspace-focus-test
   'frontend-tests.data.workspace-heal-undo-test
   'frontend-tests.data.workspace-hug-parents-test
   'frontend-tests.data.workspace-interactions-test
   'frontend-tests.data.workspace-layout-other-page-test
   'frontend-tests.data.workspace-libraries-link-test
   'frontend-tests.data.workspace-libraries-load-test
   'frontend-tests.data.workspace-libraries-sync-test
   'frontend-tests.data.workspace-mcp-test
   'frontend-tests.data.workspace-media-test
   'frontend-tests.data.workspace-notifications-test
   'frontend-tests.data.workspace-pages-test
   'frontend-tests.data.workspace-path-edition-test
   'frontend-tests.data.workspace-position-data-test
   'frontend-tests.data.workspace-reflow-test
   'frontend-tests.data.workspace-remove-layout-wasm-test
   'frontend-tests.data.workspace-shape-layout-test
   'frontend-tests.data.workspace-shortcuts-test
   'frontend-tests.data.workspace-sync-text-wasm-test
   'frontend-tests.data.workspace-texts-test
   'frontend-tests.data.workspace-thumbnails-test
   'frontend-tests.data.workspace-thumbnails-wasm-test
   'frontend-tests.data.workspace-undo-test
   'frontend-tests.data.workspace-undo-translation-test
   'frontend-tests.data.workspace-variant-rename-test
   'frontend-tests.data.workspace-variants-test
   'frontend-tests.data.workspace-versions-test
   'frontend-tests.data.workspace-wasm-text-test
   'frontend-tests.debug-logging-test
   'frontend-tests.errors-governor-test
   'frontend-tests.errors-test
   'frontend-tests.fonts-test
   'frontend-tests.helpers-shapes-test
   'frontend-tests.helpers.async-test
   'frontend-tests.logic.animation-clipboard-test
   'frontend-tests.logic.bool-move-test
   'frontend-tests.logic.comp-remove-swap-slots-test
   'frontend-tests.logic.comp-watcher-test
   'frontend-tests.logic.components-and-tokens
   'frontend-tests.logic.copy-paste-typography-test
   'frontend-tests.logic.copying-and-duplicating-test
   'frontend-tests.logic.drag-on-save-failure-test
   'frontend-tests.logic.frame-guides-test
   'frontend-tests.logic.groups-test
   'frontend-tests.logic.ignore-tree-test
   'frontend-tests.logic.move-shapes-to-frame-test
   'frontend-tests.logic.multi-variant-switch-test
   'frontend-tests.logic.nudge-selected-shapes-test
   'frontend-tests.logic.path-actions-test
   'frontend-tests.logic.path-clipboard-test
   'frontend-tests.logic.path-helpers-test
   'frontend-tests.logic.path-lifecycle-test
   'frontend-tests.logic.path-tools-test
   'frontend-tests.logic.pasting-in-containers-test
   'frontend-tests.logic.scale-selected-test
   'frontend-tests.main.rasterizer-test
   'frontend-tests.main.refs-test
   'frontend-tests.main.worker-test
   'frontend-tests.main-errors-test
   'frontend-tests.logic.sidebar-transform-coalescing-test
   'frontend-tests.logic.update-position-test
   'frontend-tests.logic.wasm-modifiers-nil-id-test
   'frontend-tests.logic.wasm-pixel-snap-test
   'frontend-tests.plugins.comments-test
   'frontend-tests.plugins.context-shapes-test
   'frontend-tests.plugins.creation-parent-test
   'frontend-tests.plugins.events-test
   'frontend-tests.plugins.management-test
   'frontend-tests.plugins.file-test
   'frontend-tests.plugins.flex-test
   'frontend-tests.plugins.format-test
   'frontend-tests.plugins.grid-test
   'frontend-tests.plugins.interactions-test
   'frontend-tests.plugins.library-test
   'frontend-tests.plugins.local-storage-test
   'frontend-tests.plugins.location-test
   'frontend-tests.plugins.motion-test
   'frontend-tests.plugins.offset-lines-test
   'frontend-tests.plugins.page-active-validation-test
   'frontend-tests.plugins.page-test
   'frontend-tests.plugins.parser-test
   'frontend-tests.plugins.read-only-test
   'frontend-tests.plugins.register-test
   'frontend-tests.plugins.runtime-unavailable-test
   'frontend-tests.plugins.shape-bugfixes-test
   'frontend-tests.plugins.shape-tilt-test
   'frontend-tests.plugins.system-events-test
   'frontend-tests.plugins.text-test
   'frontend-tests.plugins.tokens-test
   'frontend-tests.plugins.user-test
   'frontend-tests.plugins.utils-test
   'frontend-tests.plugins.value-objects-test
   'frontend-tests.plugins.wait-for-save-test
   'frontend-tests.render-wasm.call-test
   'frontend-tests.render-wasm.modifiers-test
   'frontend-tests.render-wasm.fonts-test
   'frontend-tests.render-wasm.mem-tests
   'frontend-tests.render-wasm.process-objects-test
   'frontend-tests.render-wasm.property-changes-test
   'frontend-tests.render-wasm.render-options-test
   'frontend-tests.render-wasm.render-passes-test
   'frontend-tests.render-wasm.serialization-test
   'frontend-tests.render-wasm.set-objects-async-test
   'frontend-tests.render-wasm.shape-proxy-test
   'frontend-tests.render-wasm.text-serialization-test
   'frontend-tests.render-wasm.stale-text-selrects-test
   'frontend-tests.render-wasm.store-svg-image-test
   'frontend-tests.render-wasm.text-editor-apply-styles-test
   'frontend-tests.render-wasm.text-editor-caret-color-test
   'frontend-tests.render-wasm.text-editor-content-range-test
   'frontend-tests.render-wasm.text-editor-merge-test
   'frontend-tests.render-wasm.text-paste-test
   'frontend-tests.render-wasm.text-units-serializer-test
   'frontend-tests.render-wasm.readback-test
   'frontend-tests.render-wasm.transform-start-test
   'frontend-tests.render-wasm.unit-outlines-test
   'frontend-tests.render-wasm.webgl-test
   'frontend-tests.browser-history-test
   'frontend-tests.router-test
   'frontend-tests.svg-fills-test
   'frontend-tests.svg-filters-test
   'frontend-tests.tokens.copy-paste-props-test
   'frontend-tests.tokens.context-menu-test
   'frontend-tests.tokens.export-modal-test
   'frontend-tests.tokens.import-export-test
   'frontend-tests.tokens.logic.token-actions-test
   'frontend-tests.tokens.logic.token-data-test
   'frontend-tests.tokens.logic.token-dimension-application-test
   'frontend-tests.tokens.logic.token-remapping-test
   'frontend-tests.tokens.motion-tokens-test
   'frontend-tests.tokens.referenced-token-value-test
   'frontend-tests.tokens.shadow-form-test
   'frontend-tests.tokens.style-dictionary-test
   'frontend-tests.tokens.theme-create-modal-test
   'frontend-tests.tokens.token-application-test
   'frontend-tests.tokens.token-color-test
   'frontend-tests.tokens.token-errors-test
   'frontend-tests.tokens.token-format-test
   'frontend-tests.tokens.token-group-test
   'frontend-tests.tokens.token-parsing-test
   'frontend-tests.tokens.token-path-test
   'frontend-tests.tokens.token-pill-test
   'frontend-tests.tokens.token-tree-test
   'frontend-tests.tokens.token-warnings-test
   'frontend-tests.tokens.tokenscript-test
   'frontend-tests.tokens.typography-form-test
   'frontend-tests.tokens.logic.tokens-source-test
   'frontend-tests.tokens.logic.tokens-status-test
   'frontend-tests.tokens.workspace-tokens-remap-test
   'frontend-tests.ui.board-play-test
   'frontend-tests.ui.canvas-comments-test
   'frontend-tests.ui.canvas-window-test
   'frontend-tests.ui.capture-guards-test
   'frontend-tests.ui.check-menu-item-test
   'frontend-tests.ui.check-updates-test
   'frontend-tests.ui.color-selection-test
   'frontend-tests.ui.component-svg-test
   'frontend-tests.ui.context-menu-a11y-test
   'frontend-tests.ui.ds-menu-test
   'frontend-tests.ui.color-token-position-test
   'frontend-tests.ui.colorpicker-position-test
   'frontend-tests.ui.colorpicker-token-set-order-test
   'frontend-tests.ui.comment-input-ime-test
   'frontend-tests.ui.comment-mentions-test
   'frontend-tests.ui.comments-bubble-test
   'frontend-tests.ui.comments-clustering-test
   'frontend-tests.ui.comments-docked-test
   'frontend-tests.ui.comments-position-modifier-test
   'frontend-tests.ui.compact-bar-test
   'frontend-tests.ui.context-menu-submenu-test
   'frontend-tests.ui.dashboard-file-menu-test
   'frontend-tests.ui.dashboard-fonts-test
   'frontend-tests.ui.dashboard-import-linking-test
   'frontend-tests.ui.device-fold-test
   'frontend-tests.ui.device-frame-test
   'frontend-tests.ui.device-menu-test
   'frontend-tests.ui.drag-scroll-test
   'frontend-tests.ui.gizmo-test
   'frontend-tests.ui.measures-3d-test
   'frontend-tests.ui.perspective-slider-test
   'frontend-tests.ui.phone-canvas-test
   'frontend-tests.ui.phone-sheet-test
   'frontend-tests.ui.drawarea-test
   'frontend-tests.ui.ds-combobox-disabled-reason-test
   'frontend-tests.ui.ds-controls-numeric-input-test
   'frontend-tests.ui.animated-export-formats-test
   'frontend-tests.ui.audio-effects-test
   'frontend-tests.ui.dashboard-templates-test
   'frontend-tests.ui.dynamic-modifiers-test
   'frontend-tests.ui.easing-menu-test
   'frontend-tests.ui.editable-select-test
   'frontend-tests.ui.error-boundary-test
   'frontend-tests.ui.export-animation-test
   'frontend-tests.ui.export-preview-test
   'frontend-tests.ui.exports-menu-test
   'frontend-tests.ui.file-restored-modal-test
   'frontend-tests.ui.frame-titles-test
   'frontend-tests.ui.inspect-animated-export-test
   'frontend-tests.ui.inspect-exports-kind-test
   'frontend-tests.ui.inspect-exports-test
   'frontend-tests.ui.gradient-handlers-test
   'frontend-tests.ui.history-test
   'frontend-tests.ui.inspect-color-copy-test
   'frontend-tests.ui.inspect-geometry-test
   'frontend-tests.ui.inspect-gradient-css-test
   'frontend-tests.ui.inspect-motion-test
   'frontend-tests.ui.inspect-stroke-tokens-test
   'frontend-tests.ui.inspect-text-list-test
   'frontend-tests.ui.jobs-progress-test
   'frontend-tests.ui.layer-select-test
   'frontend-tests.ui.layout-container-multiple-test
   'frontend-tests.ui.layout-item-sizing-test
   'frontend-tests.ui.measurements-test
   'frontend-tests.ui.measures-menu-props-test
   'frontend-tests.ui.motion-animation-list-test
   'frontend-tests.ui.motion-numeric-fields-test
   'frontend-tests.ui.motion-split-test
   'frontend-tests.ui.move-distances-test
   'frontend-tests.ui.narrow-tablet-test
   'frontend-tests.ui.numeric-keyboard-test
   'frontend-tests.ui.offset-lines-menu-test
   'frontend-tests.ui.options-path-editing-test
   'frontend-tests.ui.organization-team-switch-test
   'frontend-tests.ui.mcp-authorize-test
   'frontend-tests.ui.prototype-preview-test
   'frontend-tests.ui.root-attribute-test
   'frontend-tests.ui.routes-test
   'frontend-tests.ui.scale-sidebar-test
   'frontend-tests.render-dimensions-test
   'frontend-tests.render-export-images-test
   'frontend-tests.text-editor-paste-guard-test
   'frontend-tests.ui.selection-press-test
   'frontend-tests.ui.settings-password-schema-test
   'frontend-tests.ui.settings-shortcuts-test
   'frontend-tests.ui.shape-filters-test
   'frontend-tests.ui.shortcuts-labels-test
   'frontend-tests.ui.sidebar-scroll-test
   'frontend-tests.ui.sortable-auto-scroll-test
   'frontend-tests.ui.static-test
   'frontend-tests.ui.stroke-menu-test
   'frontend-tests.ui.subscription-dashboard-test
   'frontend-tests.ui.subscription-test
   'frontend-tests.ui.team-container-test
   'frontend-tests.ui.text-attrs-multiple-test
   'frontend-tests.ui.text-styles-test
   'frontend-tests.ui.text-units-svg-test
   'frontend-tests.ui.tilt-tool-test
   'frontend-tests.ui.timeline-keying-test
   'frontend-tests.ui.timeline-lanes-test
   'frontend-tests.ui.timeline-middle-drag-test
   'frontend-tests.ui.timeline-recording-test
   'frontend-tests.ui.timeline-selection-test
   'frontend-tests.ui.timeline-time-test
   'frontend-tests.ui.truncated-text-test
   'frontend-tests.ui.update-ref-test
   'frontend-tests.ui.viewer-board-change-test
   'frontend-tests.ui.viewer-zoom-widget-test
   'frontend-tests.ui.viewport-outlines-test
   'frontend-tests.ui.viewport-texts-html-test
   'frontend-tests.ui.viewport-top-bar-test
   'frontend-tests.ui.workspace-export-handlers-test
   'frontend-tests.ui.workspace-libraries-test
   'frontend-tests.util-clipboard-test
   'frontend-tests.util-dom-pointer-test
   'frontend-tests.util-dom-test
   'frontend-tests.util-http-test
   'frontend-tests.util-i18n-test
   'frontend-tests.util-object-test
   'frontend-tests.util-quadtree-test
   'frontend-tests.util-queue-test
   'frontend-tests.util-range-tree-test
   'frontend-tests.util-simple-math-test
   'frontend-tests.util-text-clipboard-test
   'frontend-tests.util-text-editor-test
   'frontend-tests.util-theme-test
   'frontend-tests.util-webapi-test
   'frontend-tests.util.audio-test
   'frontend-tests.util.code-gen-markup-svg-wasm-test
   'frontend-tests.util.code-gen-motion-svg-test
   'frontend-tests.util.code-gen-trim-test
   'frontend-tests.util.dom.dnd-test
   'frontend-tests.util-zip-test
   'frontend-tests.viewer-backdrop-test
   'frontend-tests.viewer-background-test
   'frontend-tests.viewer-change-place-test
   'frontend-tests.viewer-fixed-pins-test
   'frontend-tests.viewer-hotspots-test
   'frontend-tests.viewer-sticky-boxes-test
   'frontend-tests.viewer-overlay-test
   'frontend-tests.viewer-render-passes-test
   'frontend-tests.viewer-turn-test
   'frontend-tests.worker-snap-test])

(assert (every? find-ns-obj test-namespaces)
        "test-namespaces contains a namespace that isn't required in runner.cljs")

;; This runner intentionally mirrors common-tests.runner. Both runners need
;; forwarded CLI args, focused namespace/var execution, fixture preservation,
;; and app log-level setup. A shared helper could own those mechanics, but we
;; keep the logic local while there are only two test targets because sharing
;; it would add cross-module test classpath coupling.
(def ^:private log-levels
  #{:trace :debug :info :warn :error})

(def cli-options
  [["-f" "--focus FOCUS" "Run one test namespace or one test var, e.g. frontend-tests.logic.components-and-tokens/change-token-in-main"]
   ["-l" "--log-level LEVEL" "Set app logger level: trace|debug|info|warn|error"
    :parse-fn keyword
    :validate [log-levels "must be one of trace, debug, info, warn, error"]]
   ["-h" "--help"]])

(defn- argv
  []
  (let [args (->> (.-argv js/process)
                  (array-seq)
                  (drop 2))]
    ;; `pnpm run test -- --focus ...` forwards the separator to the node
    ;; process, so drop one leading `--` before handing args to tools.cli.
    (cond-> args
      (= "--" (first args)) rest)))

(defn- usage
  [summary]
  (str "Usage: pnpm run test -- [options]\n\n"
       "Options:\n"
       summary "\n\n"
       "Focus examples:\n"
       "  pnpm run test -- --focus frontend-tests.logic.components-and-tokens\n"
       "  pnpm run test -- --focus frontend-tests.logic.components-and-tokens/change-token-in-main\n\n"
       "Log level example (quiets app logging during the run):\n"
       "  pnpm run test -- --focus frontend-tests.logic.groups-test --log-level warn"))

(defn- fail!
  [message]
  (js/console.error message)
  (.exit js/process 1))

(defn- parse-focus
  [focus]
  (let [[ns-name test-name & extra] (str/split focus #"/")]
    (cond
      (or (str/blank? ns-name) (seq extra))
      (fail! (str "Invalid --focus value: " focus))

      (some? test-name)
      {:ns (symbol ns-name) :test test-name}

      :else
      {:ns (symbol ns-name)})))

(defn- fixture-value
  [ns-obj fixture-name]
  (let [value (gobj/get ns-obj (munge fixture-name))]
    (when-not (undefined? value)
      value)))

(defn- ns-test-vars
  [ns-sym]
  (when-let [ns-obj (find-ns-obj ns-sym)]
    (->> (js-keys ns-obj)
         (keep (fn [key]
                 (some-> (gobj/get ns-obj key)
                         (.-cljs$lang$var))))
         (filter (comp :test meta))
         (sort-by (comp :line meta)))))

(defn- ns-fixtures
  [ns-sym vars]
  (when-let [ns-obj (find-ns-obj ns-sym)]
    (let [ns-key        (or (some-> vars first meta :ns) ns-sym)
          once-fixtures (fixture-value ns-obj "cljs-test-once-fixtures")
          each-fixtures (fixture-value ns-obj "cljs-test-each-fixtures")]
      {:once (when once-fixtures {ns-key once-fixtures})
       :each (when each-fixtures {ns-key each-fixtures})})))

(defn- selected-tests
  [{:keys [ns test]}]
  (when-not (some #{ns} test-namespaces)
    (fail! (str "Unknown test namespace: " ns)))
  (let [vars (vec (ns-test-vars ns))]
    (when (empty? vars)
      (fail! (str "No tests found in namespace: " ns)))
    (if test
      (let [test-sym (symbol test)
            test-var (some #(when (= test-sym (:name (meta %))) %) vars)]
        (if test-var
          {:vars [test-var]
           :fixtures (ns-fixtures ns [test-var])}
          (fail! (str "Unknown test var: " ns "/" test))))
      {:vars vars
       :fixtures (ns-fixtures ns vars)})))

(defn- merge-fixtures
  [fixtures]
  {:once (apply merge (keep :once fixtures))
   :each (apply merge (keep :each fixtures))})

(defn- run-test-vars!
  [tests]
  (let [vars     (vec (mapcat :vars tests))
        fixtures (merge-fixtures (map :fixtures tests))
        env      (assoc (t/empty-env)
                        :once-fixtures (:once fixtures)
                        :each-fixtures (:each fixtures))
        summary  (volatile! {:test 0 :pass 0 :fail 0 :error 0 :type :summary})]

    (t/set-env! env)

    (t/run-block
     (concat (t/test-vars-block vars)
             [(fn []
                (vswap! summary
                        (partial merge-with +)
                        (:report-counters (t/get-current-env))))
              (fn []
                (t/report @summary)
                (t/report (assoc @summary :type :end-run-tests)))]))))

(defn- run-focused-test!
  [focus]
  (run-test-vars! [(selected-tests (parse-focus focus))]))

(defn init
  []
  (let [{:keys [options errors summary]} (parse-opts (argv) cli-options)]
    (cond
      (seq errors)
      (fail! (str/join "\n" errors))

      (:help options)
      (do
        (println (usage summary))
        (.exit js/process 0))

      :else
      (do
        (l/setup! {:app (or (:log-level options) :warn)})

        (if (:focus options)
          (run-focused-test! (:focus options))
          (run-test-vars! (map #(selected-tests {:ns %}) test-namespaces)))))))
