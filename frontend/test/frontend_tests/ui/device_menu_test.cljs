;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.device-menu-test
  "The menu of the devices in the header of the view mode, and the
  button beside it that turns a phone or a tablet; the row that fits the
  whole board in the device."
  (:require
   [app.main.ui.viewer.device-menu :refer [device-menu* device-items*]]
   [app.util.i18n :refer [tr]]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(t/deftest a-phone-or-a-tablet-turns-from-the-header
  (thd/with-dom
    (fn [{:keys [root document]}]
      (let [render!  #(thd/render! root (mf/element device-menu*
                                                    #js {:device {:choice "iphone-island" :finish "dark"}
                                                         :turns %}))
            buttons  #(.querySelectorAll document "button")]
        (render! false)
        (t/is (= 1 (.-length (buttons))) "the menu alone")
        (render! true)
        (t/is (= 2 (.-length (buttons))))
        ;; the menu is named too, by a label of its own (its words go in a
        ;; narrow window): the turn is named by its tooltip
        (let [turn  (aget (buttons) 1)
              named (some #(when (and (not (identical? % (aget (buttons) 0))) (.contains % turn)) %)
                          (array-seq (.querySelectorAll document "[aria-label]")))]
          (t/is (some? named) "named by its tooltip")
          (t/is (.startsWith (str (some-> (aget (buttons) 0) (.getAttribute "aria-label")))
                             (tr "viewer.header.device"))
                "the menu named by what it shows"))))))

(t/deftest a-board-fits-in-the-device-by-the-menu
  ;; with a device, the rows of how a board fits in it, one ticked
  ;; (to its width by default); none without a device, nor where nothing
  ;; takes them (the preview of the prototype)
  (thd/with-dom
    (fn [{:keys [root document]}]
      (let [got     (atom [])
            render! (fn [props] (thd/render! root (mf/element device-items* (clj->js props))))
            row     (fn [label] (some (fn [e] (when (= label (.-textContent e)) (.closest e "[role]")))
                                      (array-seq (.querySelectorAll document "li, li *"))))
            checked #(some-> (row (tr %)) (.getAttribute "aria-checked"))]
        (render! {:choice "iphone-island" :finish "dark" :onChoice identity :onFinish identity
                  :onFit #(swap! got conj %)})
        (t/is (every? some? (map #(row (tr %)) ["viewer.device.fit-width" "viewer.device.fit-height" "viewer.device.fit-whole"]))
              "with a device, three rows")
        (t/is (= "true" (checked "viewer.device.fit-width")) "to its width by default")
        (.click (row (tr "viewer.device.fit-whole")))
        (.click (row (tr "viewer.device.fit-height")))
        (t/is (= ["whole" "height"] @got) "each gives its way")
        (render! {:choice "iphone-island" :finish "dark" :fit "height" :onChoice identity :onFinish identity
                  :onFit identity})
        (t/is (= ["false" "true" "false"] (mapv checked ["viewer.device.fit-width" "viewer.device.fit-height" "viewer.device.fit-whole"]))
              "the one picked ticked")
        (render! {:choice "none" :finish "dark" :onChoice identity :onFinish identity :onFit identity})
        (t/is (nil? (row (tr "viewer.device.fit-whole"))) "no device, no rows")
        (render! {:choice "iphone-island" :finish "dark" :onChoice identity :onFinish identity})
        (t/is (nil? (row (tr "viewer.device.fit-whole"))) "nothing takes them: no rows")))))
