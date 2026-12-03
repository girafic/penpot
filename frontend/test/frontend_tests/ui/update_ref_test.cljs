;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.update-ref-test
  "`hooks/use-update-ref` holds the value of the last render, a fn too,
  and never runs a stored fn as the cleanup of its effect."
  (:require
   [app.main.ui.hooks :as hooks]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(mf/defc holder*
  [{:keys [value on-ref]}]
  (on-ref (hooks/use-update-ref value))
  [:div])

(t/deftest a-ref-updated-with-a-fn-never-calls-it
  (thd/with-dom
    (fn [{:keys [root]}]
      (let [calls (atom 0)
            ref*  (atom nil)
            a     (fn [& _] (swap! calls inc))
            b     (fn [& _] (swap! calls inc))
            ;; props in camel case, as rumext reads them
            el    #(mf/element holder* #js {:value % :onRef (fn [r] (reset! ref* r))})]
        (thd/render! root (el a))
        (t/is (identical? a (mf/ref-val @ref*)))
        (thd/render! root (el b))
        (t/is (identical? b (mf/ref-val @ref*)) "it holds the new one")
        (thd/render! root nil)
        (t/is (zero? @calls) "neither ran as the cleanup of an effect")))))
