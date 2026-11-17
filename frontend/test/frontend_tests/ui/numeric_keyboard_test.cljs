;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.numeric-keyboard-test
  "The fields of numbers open the keyboard of a screen (a tablet's) on
  its numbers: text fields, as they take an expression or the name of a
  token, which ask for its numbers by their input mode."
  (:require
   [app.main.ui.components.numeric-input :as ni]
   [app.main.ui.ds.controls.numeric-input :as ds-ni]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(t/deftest the-numeric-input-asks-for-numbers
  (thd/with-dom
    (fn [{:keys [root document]}]
      (thd/render! root (mf/element ni/numeric-input* #js {:value 10 :onChange (fn [_])}))
      (let [input (.querySelector document "input")]
        (t/is (= "text" (.getAttribute input "type")) "an expression takes more than a number")
        (t/is (= "decimal" (.getAttribute input "inputmode")))))))

(t/deftest the-numeric-input-of-the-design-system-asks-for-numbers
  (thd/with-dom
    (fn [{:keys [root document]}]
      (thd/render! root (mf/element ds-ni/numeric-input* #js {:value 10 :onChange (fn [_])}))
      (let [input (.querySelector document "input")]
        (t/is (= "text" (.getAttribute input "type")) "the name of a token too")
        (t/is (= "decimal" (.getAttribute input "inputmode")))))))
