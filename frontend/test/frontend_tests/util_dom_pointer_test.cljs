;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.util-dom-pointer-test
  "The capture of a pointer (see `app.util.dom/capture-pointer`)."
  (:require
   [app.main.ui.workspace.viewport.viewport-ref :as uwvv]
   [app.util.dom :as dom]
   [cljs.test :as t :include-macros true]))

(defn- target
  "An element whose capture of a pointer throws when `gone?`, as a
  browser's does once the pointer is gone, and remembers the calls."
  [calls gone?]
  #js {:setPointerCapture
       (fn [id]
         (swap! calls conj [:capture id])
         (when gone? (throw (js/Error. "No active pointer with the given id is found."))))
       :releasePointerCapture
       (fn [id]
         (swap! calls conj [:release id])
         (when gone? (throw (js/Error. "No active pointer with the given id is found."))))})

(defn- event
  [target]
  #js {:target target :pointerId 7})

(t/deftest a-pointer-is-captured-while-it-is-there
  (let [calls (atom [])
        e     (event (target calls false))]
    (t/is (true? (dom/capture-pointer e)) "captured")
    (dom/release-pointer e)
    (t/is (= [[:capture 7] [:release 7]] @calls))))

(t/deftest a-pointer-that-is-gone-is-left-alone
  ;; the press of a finger that comes once it lifted (a tap on a guide)
  (let [calls (atom [])
        e     (event (target calls true))]
    (t/is (false? (dom/capture-pointer e)) "not captured, and no throw")
    (t/is (nil? (dom/release-pointer e)) "no throw")
    (t/is (= [[:capture 7] [:release 7]] @calls) "it tried")))

(t/deftest a-pointer-is-captured-to-the-node-given
  (let [calls (atom [])
        other (atom [])
        e     (event (target other false))]
    (t/is (true? (dom/capture-pointer e (target calls false))))
    (t/is (= [[:capture 7]] @calls) "the node given")
    (t/is (empty? @other) "not the target")
    (t/is (false? (dom/capture-pointer e nil)) "no node")))

(t/deftest the-viewport-captures-a-pointer-while-it-is-there
  ;; a node of a path being edited captures to the viewport: the press of
  ;; a tap on it came once the finger lifted, and threw
  (let [calls (atom [])
        saved @uwvv/viewport-ref]
    (try
      (reset! uwvv/viewport-ref (target calls false))
      (t/is (true? (uwvv/capture-pointer (event nil))) "captured")
      (reset! uwvv/viewport-ref (target calls true))
      (t/is (false? (uwvv/capture-pointer (event nil))) "gone: not, and no throw")
      (reset! uwvv/viewport-ref nil)
      (t/is (false? (uwvv/capture-pointer (event nil))) "no viewport")
      (t/is (= [[:capture 7] [:capture 7]] @calls))
      (finally
        (reset! uwvv/viewport-ref saved)))))
