;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.narrow-tablet-test
  "The dashboard and the settings of a tablet in a narrow window keep
  their sidebar in a drawer, as the window turns or resizes; a phone
  lays them out for itself, a desktop never."
  (:require
   [app.main.ui.dashboard.phone-drawer :as pd]
   [app.util.touch :as touch]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(mf/defc probe*
  [{:keys [phone]}]
  [:div {:id "probe" :data-narrow (str (pd/use-narrow-tablet phone))}])

(defn- resize!
  "The window of jsdom `width` CSS px wide, as a tablet turned."
  [^js window width]
  (js/Object.defineProperty window "innerWidth" #js {:value width :configurable true})
  (thd/act #(.dispatchEvent window (new (.-Event window) "resize"))))

(defn- narrow
  [^js document]
  (.getAttribute (.getElementById document "probe") "data-narrow"))

(t/deftest a-tablet-turning
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (with-redefs [touch/primary-coarse? (constantly true)]
        (js/Object.defineProperty window "innerWidth" #js {:value 744 :configurable true})
        (thd/render! root (mf/element probe* #js {:phone false}))
        (t/is (= "true" (narrow document)) "held upright: a drawer")
        (resize! window 1133)
        (t/is (= "false" (narrow document)) "held across: the sidebar of a desktop")
        (resize! window 820)
        (t/is (= "true" (narrow document)) "upright again")))))

(t/deftest a-phone-and-a-desktop
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (js/Object.defineProperty window "innerWidth" #js {:value 600 :configurable true})
      (with-redefs [touch/primary-coarse? (constantly true)]
        (thd/render! root (mf/element probe* #js {:phone true}))
        (t/is (= "false" (narrow document)) "a phone lays them out for itself"))
      (with-redefs [touch/primary-coarse? (constantly false)]
        (thd/render! root (mf/element probe* #js {:phone false :key "desktop"}))
        (t/is (= "false" (narrow document)) "a desktop, in a narrow window too")))))
