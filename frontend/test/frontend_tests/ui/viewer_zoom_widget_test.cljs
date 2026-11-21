;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.viewer-zoom-widget-test
  "The zoom of the header of the view mode under a device (Penpot
  Motion): a device shows the board as wide as its screen, so the zoom
  is locked and says so."
  (:require
   ["react-dom/server" :as rds]
   [app.main.ui.viewer.header :as header]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(defn- render
  [framed]
  (rds/renderToStaticMarkup
   (mf/element header/zoom-widget #js {:zoom 1 :framed framed})))

(t/deftest the-zoom-under-a-device-is-disabled
  (t/is (str/includes? (render true) "aria-disabled=\"true\"")))

(t/deftest the-zoom-without-a-device-is-not
  (let [markup (render false)]
    (t/is (str/includes? markup "aria-disabled=\"false\""))
    (t/is (not (str/includes? markup "aria-disabled=\"true\"")))))

(t/deftest the-menu-of-a-narrow-header-works-by-keyboard
  ;; its items said menu to a screen reader and took no key
  (let [picked (atom [])
        menu   @#'header/more-menu*]
    (thd/with-dom
      (fn [{:keys [root document window]}]
        (thd/render! root (mf/element menu #js {:items [["Edit" #(swap! picked conj :edit)]
                                                        ["Share" #(swap! picked conj :share)]]
                                                :onClose #(swap! picked conj :close)}))
        (let [items (vec (js/Array.from (.querySelectorAll document "[role=menuitem]")))]
          (t/is (= (first items) (.-activeElement document)) "its first item focused as it opens")
          (thd/key-down! window (first items) "ArrowDown")
          (t/is (= (second items) (.-activeElement document)) "an arrow goes to the next")
          (thd/key-down! window (second items) "ArrowDown")
          (t/is (= (first items) (.-activeElement document)) "and round")
          (thd/key-down! window (first items) "Enter")
          (t/is (= [:close :edit] @picked) "Enter picks it, the menu closed first"))))))
