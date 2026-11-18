;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.colorpicker-position-test
  "Where the color picker shows: never higher than the window, its content
  scrolling. With a gradient it is 820 px high, more than an iPad held
  across (764 px): it sat at the bottom with `calc(100vh -1rem` as its
  highest, no length, and ran over the top of the screen."
  (:require
   [app.main.ui.workspace.colorpicker :as colorpicker]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]))

(defn- balanced?
  [s]
  (= (count (filter #{\(} s)) (count (filter #{\)} s))))

(t/deftest a-gradient-picker-on-a-short-window-stays-on-the-screen
  (let [style (colorpicker/calculate-position {:height 700} :left 900 400 true true)]
    (t/is (= "1rem" (unchecked-get style "bottom")) "longer than the window: at its bottom")
    (t/is (= "calc(100dvh - 1rem - 1rem)" (unchecked-get style "maxHeight"))
          "and as high as what the browser shows, 1rem from its top")))

(t/deftest a-picker-below-its-swatch-ends-above-the-bottom
  (let [style (colorpicker/calculate-position {:height 1200} :left 900 300 false false)]
    (t/is (= "230px" (unchecked-get style "top")))
    (t/is (= "calc(100dvh - 230px - 1rem)" (unchecked-get style "maxHeight")))))

(t/deftest every-highest-is-a-length
  (doseq [[position y gradient?] [[:left 100 true] [:right 600 true] [:bottom 300 false] [:left 900 false]]]
    (let [height (unchecked-get (colorpicker/calculate-position {:height 764} position 500 y gradient? false) "maxHeight")]
      (t/is (and (balanced? height) (not (str/includes? height " -1")) (str/starts-with? height "calc(100dvh - "))
            (str position " " y " " height)))))
