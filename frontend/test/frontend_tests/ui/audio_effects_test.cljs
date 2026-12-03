;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.audio-effects-test
  "The effects of the selected audio clips in the design tab: what they
  show for several clips, and the edits their checkboxes, fields and
  buttons give."
  (:require
   [app.common.types.animation :as cta]
   [app.common.types.audio-clip :as ctau]
   [app.common.uuid :as uuid]
   [app.main.data.workspace.audio :as dwaa]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.workspace.sidebar.options]
   [app.main.ui.workspace.sidebar.options.menus.audio-effects :as uae]
   [app.util.i18n :refer [tr]]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [rumext.v2 :as mf]))

(defn- clip
  [& {:as params}]
  (ctau/make-audio-clip (merge {:id (uuid/next) :audio-id (uuid/next) :name "x" :source-duration 3000
                                :start 0 :duration 1000}
                               params)))

(defn- checkbox
  [document effect]
  (.querySelector document (str "#audio-effect-" (name effect))))

(defn- placeholders
  "The placeholders of the number fields shown, in order."
  [document]
  (mapv #(.-placeholder %) (array-seq (.querySelectorAll document "input[inputmode=decimal]"))))

(defn- ^:async render-with
  "Render the effects of `clips` and call `f` with the DOM, recording in
  `calls` the edits of the effects asked for, as `[kind ids arg]`."
  [clips calls f]
  (await
   (mock/with-mocks*
     {st/emit! (mock/emit-into (atom []))
      dwaa/set-clips-effects (fn [ids effects] (swap! calls conj [:effects (set ids) effects]) nil)
      dwaa/apply-clips-preset (fn [ids preset] (swap! calls conj [:preset (set ids) preset]) nil)
      dwaa/normalize-clips (fn [ids] (swap! calls conj [:normalize (set ids)]) nil)}
     (await
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (thd/render! root (mf/element uae/audio-effects* #js {:clips clips}))
          (f document window)
          (thd/settle)))))))

(t/deftest ^:async several-clips-show-what-they-share
  (let [a     (clip :echo {:time 200} :low-cut 120)
        b     (clip :echo {:time 600})
        calls (atom [])]
    (await
     (render-with
      [a b] calls
      (fn [document window]
        (t/is (.-checked (checkbox document :echo)) "both have an echo")
        (t/is (not (.-checked (checkbox document :low-cut))) "one of them a low cut")
        (t/is (= (tr "settings.multiple") (nth (placeholders document) 2))
              "the time of the echoes differs: after the pan and the low cut of one")
        (thd/click! window (checkbox document :low-cut))
        (thd/click! window (checkbox document :echo))
        (thd/click! window (.querySelector document "[class*=effect-normalize]")))))
    (t/is (= [[:effects #{(:id b)} {:low-cut 120}]
              [:effects #{(:id a) (:id b)} {:echo nil}]
              [:normalize #{(:id a) (:id b)}]]
             @calls)
          "a low cut turned on for the one without; the echo off for both; both normalized")))

(t/deftest ^:async a-locked-clip-keeps-its-effects
  (let [a     (clip :pan 0.5)
        b     (clip :locked true :reverb {:decay 2})
        calls (atom [])]
    (await
     (render-with
      [a b] calls
      (fn [document window]
        (t/is (not (.-checked (checkbox document :reverb))) "the effects of the clips that take changes")
        (thd/click! window (checkbox document :reverb)))))
    (t/is (= [[:effects #{(:id a)} {:reverb (:reverb ctau/default-effects)}]] @calls)
          "turned on for the one that is not locked"))
  (let [calls (atom [])]
    (await
     (render-with
      [(clip :locked true :reverb {:decay 2})] calls
      (fn [document _]
        (t/is (.-checked (checkbox document :reverb)) "all locked: theirs show")
        (t/is (.-disabled (checkbox document :reverb)) "and take no change"))))))

(def ^:private empty-design-options*
  @#'app.main.ui.workspace.sidebar.options/empty-design-options*)

(t/deftest ^:async the-effects-show-with-nothing-selected-on-the-canvas
  (let [file-id  (uuid/next)
        page-id  (uuid/next)
        board-id (uuid/next)
        a        (clip :echo {:time 200})
        timeline (-> (cta/make-timeline {:board-id board-id :duration 3000})
                     (assoc :audio-clips {(:id a) a}))
        before   @st/state
        render   (fn [root motion?]
                   (thd/render! root (mf/element (mf/provider ctx/motion-mode?)
                                                 #js {:value motion?
                                                      :children (mf/element empty-design-options*)})))]
    ;; a board whose timeline has the clip, the clip selected in the
    ;; dock, no layer selected on the canvas
    (swap! st/state merge
           {:current-file-id file-id
            :current-page-id page-id
            :files {file-id {:data {:pages-index {page-id {:id page-id :objects {} :timelines {board-id timeline}}}}}}
            :workspace-animation {:board-id board-id :selected-clips #{(:id a)}}})
    (try
      (await
       (thd/with-dom
         (fn [{:keys [root document]}]
           (render root true)
           (t/is (some? (.querySelector document (str "section[aria-label=\""
                                                      (tr "workspace.options.canvas-background-section") "\"]")))
                 "the options of the page")
           (t/is (.-checked (checkbox document :echo)) "the effects of the clip")
           (render root false)
           (t/is (nil? (checkbox document :echo)) "out of motion mode, none")
           (thd/settle))))
      (finally
        (reset! st/state before)))))
