;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.viewer-change-place-test
  "A change of boards in the view mode with an animation: both boards in
  a wrapper as large as the larger, each where it shows alone (in the
  middle of what it fits in, at the start of what it is longer than), the
  one that leaves as far as it was scrolled. Centered in the wrapper, a
  board 874 px high next to one 1814 px high jumped 470 px down."
  (:require
   [app.common.geom.point :as gpt]
   [app.main.ui.viewer :as viewer]
   [cljs.test :as t :include-macros true]))

(def ^:private screen
  "The section of an iPad held across under the header of the view mode."
  {:width 1112 :height 786})

(def ^:private short-board {:width 402 :height 874})
(def ^:private long-board {:width 402 :height 1814})
(def ^:private wrapper {:width 402 :height 1814})

(t/deftest a-board-longer-than-the-screen-stays-at-its-top
  (t/is (= (gpt/point 0 0) (viewer/alone-offset short-board wrapper screen nil))
        "874 px on a screen 786 px high: at the top, as alone, not 470 px down")
  (t/is (= (gpt/point 0 0) (viewer/alone-offset long-board wrapper screen nil))))

(t/deftest a-board-that-leaves-scrolled-stays-as-it-showed
  (t/is (= (gpt/point 0 -234) (viewer/alone-offset long-board wrapper screen 234))
        "scrolled 234 px, it leaves from there, the section back at its top"))

(t/deftest boards-that-fit-the-screen-stay-in-its-middle
  (let [screen  {:width 1440 :height 2000}
        wrapper {:width 402 :height 1814}]
    (t/is (= (gpt/point 0 470) (viewer/alone-offset short-board wrapper screen nil))
          "both fit: the shorter in the middle of the wrapper, which is in the middle of the section")
    (t/is (= (gpt/point 0 0) (viewer/alone-offset long-board wrapper screen nil)))))

(t/deftest a-short-board-next-to-a-long-one-stays-in-the-middle-of-the-screen
  (let [board {:width 402 :height 600}]
    (t/is (= (gpt/point 0 93) (viewer/alone-offset board wrapper screen nil))
          "600 px on a screen 786 px high: 93 px down, as alone, not 607")))

(t/deftest boards-across-stay-in-the-middle-of-what-they-fit-in
  (let [wrapper {:width 874 :height 874}]
    (t/is (= (gpt/point 236 0) (viewer/alone-offset short-board wrapper screen nil))
          "a board upright next to one across: in the middle across")))

(t/deftest the-style-of-a-container-places-it
  (let [style (viewer/container-style short-board wrapper screen nil)]
    (t/is (= "start" (unchecked-get style "alignSelf")))
    (t/is (= 0 (unchecked-get style "top")))
    (t/is (= 402 (unchecked-get style "width"))))
  (let [style (viewer/container-style long-board wrapper nil 120)]
    (t/is (= -120 (unchecked-get style "top"))
          "in a device (no screen), at the top of its screen, the one that leaves as scrolled")
    (t/is (undefined? (unchecked-get style "alignSelf")))))

(t/deftest the-fixed-layers-of-a-board-that-leaves-scrolled-stay-on-the-screen
  (t/is (= "234px" (unchecked-get (viewer/container-style long-board wrapper screen 234) "--fixed-shift"))
        "as far down as the board is up: the board moves as it animates, they stay")
  (t/is (undefined? (unchecked-get (viewer/container-style short-board wrapper screen nil) "--fixed-shift"))
        "the board that comes in has none"))
