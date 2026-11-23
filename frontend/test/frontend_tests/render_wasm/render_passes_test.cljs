;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.render-passes-test
  "Whether a device draws in fewer passes of the GPU (see
  `app.render-wasm.render-passes`), and its choice in the options of the
  settings."
  (:require
   [app.main.store :as st]
   [app.main.ui.settings.options :as options]
   [app.render-wasm.render-passes :as render-passes]
   [app.util.i18n :refer [tr]]
   [app.util.storage :as storage]
   [app.util.touch :as touch]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [rumext.v2 :as mf]))

(defn- forget!
  []
  (swap! storage/global dissoc ::render-passes/mode))

(t/deftest a-phone-or-a-tablet-draws-in-fewer-passes-by-itself
  (t/is (true? (render-passes/reduce? :auto true false)) "a phone")
  (t/is (true? (render-passes/reduce? :auto false true)) "a tablet")
  (t/is (false? (render-passes/reduce? :auto false false)) "a computer")
  (t/testing "unless the user chose"
    (t/is (true? (render-passes/reduce? :on false false)))
    (t/is (false? (render-passes/reduce? :off false true)))))

(t/deftest the-device-keeps-the-choice
  (forget!)
  (try
    (t/is (= :auto (render-passes/mode)) "none yet")
    (render-passes/set-mode! :off)
    (t/is (= :off (render-passes/mode)))
    (swap! storage/global assoc ::render-passes/mode :fast)
    (t/is (= :auto (render-passes/mode)) "one it does not know")
    (finally (forget!))))

(t/deftest the-query-param-of-a-measure-goes-first
  (forget!)
  (try
    (with-redefs [touch/phone?  (constantly false)
                  touch/tablet? (constantly true)]
      (t/is (true? (render-passes/reduce-render-passes? nil)) "a tablet by itself")
      (t/is (false? (render-passes/reduce-render-passes? 2)) "passes=2: the usual ones")
      (render-passes/set-mode! :off)
      (t/is (false? (render-passes/reduce-render-passes? nil)) "as the user chose")
      (t/is (true? (render-passes/reduce-render-passes? 1)) "passes=1: fewer"))
    (finally (forget!))))

(t/deftest a-phone-or-a-tablet-renders-no-bands
  (forget!)
  (try
    (with-redefs [touch/phone?  (constantly false)
                  touch/tablet? (constantly false)]
      (t/is (true? (render-passes/settle-bands? nil)) "a computer"))
    (with-redefs [touch/phone?  (constantly true)
                  touch/tablet? (constantly false)]
      (t/is (false? (render-passes/settle-bands? nil)) "a phone"))
    (with-redefs [touch/phone?  (constantly false)
                  touch/tablet? (constantly true)]
      (t/is (false? (render-passes/settle-bands? nil)) "a tablet")
      (render-passes/set-mode! :off)
      (t/is (false? (render-passes/settle-bands? nil)) "whatever the passes")
      (t/is (true? (render-passes/settle-bands? 1)) "bands=1: bands")
      (t/is (false? (render-passes/settle-bands? 2)) "bands=2: none"))
    (finally (forget!))))

(t/deftest a-phone-or-a-tablet-renders-shorter-frames
  (with-redefs [touch/phone?  (constantly false)
                touch/tablet? (constantly false)]
    (t/is (nil? (render-passes/frame-budget-ms)) "a computer keeps the renderer's"))
  (with-redefs [touch/phone?  (constantly true)
                touch/tablet? (constantly false)]
    (t/is (= 12 (render-passes/frame-budget-ms)) "a phone"))
  (with-redefs [touch/phone?  (constantly false)
                touch/tablet? (constantly true)]
    (t/is (= 12 (render-passes/frame-budget-ms)) "a tablet")))

(t/deftest the-options-choose-for-this-device
  (forget!)
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (with-redefs [st/emit!      (mock/stub (fn [& _]))
                    touch/phone?  (constantly false)
                    touch/tablet? (constantly true)]
        (try
          (let [pressed #(.getAttribute (.querySelector document (str "[data-testid=render-passes-" % "] button"))
                                        "aria-pressed")]
            (thd/render! root (mf/element options/render-passes-settings*))
            (t/is (= "true" (pressed "auto")) "Automatic, as none was chosen")
            (t/is (true? (.includes (.-textContent (.-body document))
                                    (tr "dashboard.render-passes.auto-here-on")))
                  "and what it does here")
            (thd/click! window (.querySelector document "#render-passes-off"))
            (t/is (= :off (render-passes/mode)) "kept on the device")
            (t/is (= "true" (pressed "off")))
            (t/is (= "false" (pressed "auto"))))
          (finally (forget!)))))))
