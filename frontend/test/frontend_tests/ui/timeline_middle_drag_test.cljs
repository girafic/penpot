;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.timeline-middle-drag-test
  "A middle-drag pans the timeline and, with Ctrl/Cmd, zooms it: what each
  pixel of the drag does. The pointer itself (capture, the press taken
  before the lanes) is checked in Chrome
  (`checks/forum-wishes-2/middle-drag.mjs`)."
  (:require
   [app.common.math :as mth]
   [app.main.ui.workspace.timeline :as timeline]
   [app.main.ui.workspace.timeline.lanes :as lanes]
   [cljs.test :as t :include-macros true]))

(t/deftest a-drag-right-zooms-in-and-left-zooms-out
  (t/is (= 2 (timeline/middle-drag-zoom 2 0)))
  (t/is (> (timeline/middle-drag-zoom 2 50) 2))
  (t/is (< (timeline/middle-drag-zoom 2 -50) 2))
  ;; as far right as left, back where it was
  (t/is (mth/close? 2 (timeline/middle-drag-zoom (timeline/middle-drag-zoom 2 80) -80))))

(t/deftest a-drag-of-about-120-px-doubles-the-zoom-as-the-wheel-does
  (t/is (< 1.9 (/ (timeline/middle-drag-zoom 1 120) 1) 2.1)))

(t/deftest the-zoom-stays-in-its-range
  (t/is (= 20 (timeline/middle-drag-zoom 10 100000)))
  (t/is (= 0.1 (timeline/middle-drag-zoom 1 -100000))))

(t/deftest a-drag-up-makes-the-rows-taller-and-down-shorter
  (t/is (= 40 (timeline/middle-drag-row-height 40 0)))
  (t/is (= 50 (timeline/middle-drag-row-height 40 -40)))
  (t/is (= 30 (timeline/middle-drag-row-height 40 40)))
  (t/is (integer? (timeline/middle-drag-row-height 40 -3))))

(t/deftest the-rows-stay-as-tall-as-they-can-be
  (t/is (= lanes/max-row-height (timeline/middle-drag-row-height 40 -100000)))
  (t/is (= lanes/default-row-height (timeline/middle-drag-row-height 40 100000))))

(t/deftest a-pan-follows-the-pointer
  ;; dragged right and down, the view shows what was left and above
  (t/is (= 70 (timeline/middle-drag-scroll 100 30)))
  (t/is (= 130 (timeline/middle-drag-scroll 100 -30)))
  ;; never before the start
  (t/is (= 0 (timeline/middle-drag-scroll 10 30))))
