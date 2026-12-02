;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.timeline-time-test
  "The time of the playhead in the timeline toolbar: a click turns it into
  a field, and the playhead goes to the time typed there. Typing itself is
  checked in Chrome (`checks/forum-quick-wins/playing.mjs`): the React of
  the tests hears no typing in jsdom."
  (:require
   [app.main.data.workspace.animation :as dwa]
   [app.main.store :as st]
   [app.main.ui.workspace.timeline :as timeline]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [rumext.v2 :as mf]))

(def ^:private current-time*
  @#'app.main.ui.workspace.timeline/current-time*)

(defn- ^:async render-with
  "Render the time in `unit` while `playing?`, at the playhead of the
  store, and call `f` with the DOM, recording in `calls` the pauses."
  [unit playing? calls f]
  (await
   (mock/with-mocks*
     {st/emit! (mock/emit-into (atom []))
      dwa/pause (fn [] (swap! calls conj [:pause]) nil)}
     (await
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (thd/render! root (mf/html [:> current-time* {:unit unit :fps 30 :duration 2000 :playing? playing?}]))
          (f document window)
          (thd/settle)))))))

(defn- shown-number
  "The number the time readout `button` shows, before its unit."
  [button]
  (first (str/split (.-textContent button) " ")))

(t/deftest ^:async a-click-gives-a-field-of-the-time
  (let [calls (atom [])]
    (await
     (render-with
      :ms false calls
      (fn [document window]
        (let [button (.querySelector document "button")
              shown  (shown-number button)]
          (t/is (str/ends-with? (.-textContent button) " ms") "the time of the playhead, in ms")
          (thd/click! window button)
          (t/is (= shown (some-> (.querySelector document "input") .-value)) "a field of it in its place")))))
    (t/is (= [] @calls) "nothing plays: nothing to pause")))

(t/deftest ^:async the-field-pauses-playback
  (let [calls (atom [])]
    (await
     (render-with
      :s true calls
      (fn [document window]
        (let [button (.querySelector document "button")
              shown  (shown-number button)]
          (t/is (str/ends-with? (.-textContent button) " s") "in seconds")
          (thd/click! window button)
          (t/is (= shown (some-> (.querySelector document "input") .-value)) "the field too")))))
    (t/is (= [[:pause]] @calls))))

(t/deftest a-time-typed-keeps-within-the-timeline
  (t/is (= 1200 (timeline/typed-time 1200 :ms 30 2000)))
  (t/is (= 1500 (timeline/typed-time 1.5 :s 30 2000)) "in seconds")
  (t/is (= 100 (timeline/typed-time 3 :frames 30 2000)) "in frames")
  (t/is (= 2000 (timeline/typed-time 5 :s 30 2000)) "no further than the end")
  (t/is (= 0 (timeline/typed-time -40 :ms 30 2000)) "nor before the start")
  (t/is (nil? (timeline/typed-time nil :ms 30 2000)) "no number, no time"))
