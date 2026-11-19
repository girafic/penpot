;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.compact-bar-test
  "The panels of the workspace over the canvas of a tablet in a narrow
  window: the buttons of the touch bar open them and show the one open,
  Escape closes it unless a field takes the key. And the touch bar
  turned upright or back by a button of its own."
  (:require
   [app.common.uuid :as uuid]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.compact :as dwc]
   [app.main.data.workspace.path :as drp]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.workspace.compact-bar :as cb]
   [app.main.ui.workspace.palette :as palette]
   [app.main.ui.workspace.touch-bar :as touch-bar]
   [app.util.storage :as storage]
   [app.util.touch :as touch]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [okulary.core :as l]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(t/deftest a-button-of-the-touch-bar-shows-and-toggles-its-panel
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (let [emitted (atom [])
            button  #(.querySelector document (str "[data-panel=" % "]"))]
        (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
          (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact true :panels #{:left}}))
          (t/is (some? (button "left")) "in a narrow window of a tablet the bar shows, though no finger touched yet")
          (t/is (= "true" (.getAttribute (button "left") "aria-pressed")) "the open one is pressed")
          (t/is (= "false" (.getAttribute (button "right") "aria-pressed")))
          (thd/click! window (button "right"))
          (t/is (= [::dwc/toggle-panel] (map ptk/type @emitted)))
          (t/is (= #{:left :right} (dwc/get-panels (ptk/update (first @emitted)
                                                               {:workspace-global {:compact-panels #{:left}}})))
                "the other panel opens too"))))))

(t/deftest no-panel-buttons-when-the-panels-dock
  (thd/with-dom
    (fn [{:keys [root document]}]
      (with-redefs [touch/touch-ui (l/atom true)]
        (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
        (t/is (some? (.querySelector document "[role=toolbar]")) "the bar, once a finger touched")
        (t/is (nil? (.querySelector document "[data-panel]")) "with no buttons of panels")))))

(t/deftest the-palette-keeps-inside-the-box-of-the-canvas
  ;; the box keeps a margin from the window, the ruler on its left: the
  ;; palette keeps clear of them as the panels do
  (let [style (palette/calculate-palette-style true true)]
    (t/is (= "var(--compact-left-start)" (unchecked-get style "paddingLeft")))
    (t/is (= "var(--compact-right-start)" (unchecked-get style "paddingRight")))))

(t/deftest the-bar-turns-upright-and-back
  ;; upright by the edge of the screen a hand holds its keys as the
  ;; other draws: the device keeps how it was turned
  (swap! storage/user assoc ::touch-bar/vertical true)
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (with-redefs [touch/touch-ui (l/atom true)]
        (let [bar      #(.querySelector document "[role=toolbar]")
              turn     #(.querySelector document "[data-testid=touch-turn]")
              upright? #(= "true" (.getAttribute (bar) "data-vertical"))]
          (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
          (t/is (upright?) "turned upright the last time: upright again")
          (t/is (= "vertical" (.getAttribute (bar) "aria-orientation")))
          (t/is (= "true" (.getAttribute (.-parentElement (bar)) "data-vertical"))
                "at the edge of the canvas, not the middle of its bottom")
          (t/is (= "true" (.getAttribute (turn) "aria-pressed")))
          (thd/click! window (turn))
          (t/is (not (upright?)) "across")
          (t/is (= "horizontal" (.getAttribute (bar) "aria-orientation")))
          (t/is (= "false" (.getAttribute (turn) "aria-pressed")))
          (t/is (false? (get @storage/user ::touch-bar/vertical)) "and kept so")
          (thd/click! window (turn))
          (t/is (upright?) "upright again")
          (t/is (true? (get @storage/user ::touch-bar/vertical)))))))
  (swap! storage/user dissoc ::touch-bar/vertical))

(t/deftest the-delete-key-removes-the-points-of-a-path-in-edition
  ;; a tablet has no Delete key, and none of the actions of a path
  ;; removes its points: the key of the touch bar does, as the Delete
  ;; key does
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (let [emitted (atom [])
            path-id (uuid/next)
            delete  #(.querySelector document "[data-testid=touch-delete]")]
        (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events)))
                      touch/touch-ui (l/atom true)
                      refs/selected-shapes (l/atom [{:id path-id :type :path}])
                      refs/selected-edition (l/atom path-id)
                      refs/workspace-edit-path (l/atom {path-id {:selection {:nodes #{2 3} :segments #{} :handlers #{}}}})]
          (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
          (t/is (some? (delete)) "two points selected: the key shows")
          (thd/click! window (delete))
          (t/is (= [(ptk/type (drp/delete-selected))] (map ptk/type @emitted)) "the points go, not the path")
          (thd/act #(reset! refs/workspace-edit-path {path-id {:selection {:nodes #{} :segments #{} :handlers #{}}}}))
          (t/is (nil? (delete)) "none selected: no key"))))))

(t/deftest a-dropped-bar-floats-over-the-page
  ;; dropped by a finger, in the box of the canvas Safari on an iPad cut
  ;; it off at its edge, under the timeline (user, 11-18): over the page
  ;; itself it is, as a portal; not dropped, over the canvas still
  (swap! storage/user assoc ::touch-bar/place {:x 0.4 :y 0.9})
  ;; a bar dropped follows the window as it resizes: the global object of
  ;; Node is none
  (unchecked-set js/globalThis "addEventListener" (fn [& _]))
  (unchecked-set js/globalThis "removeEventListener" (fn [& _]))
  (try
    (thd/with-dom
      (fn [{:keys [root document]}]
        (with-redefs [touch/touch-ui (l/atom true)]
          (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
          (let [bar (.querySelector document "[role=toolbar]")]
            (t/is (identical? (.-body document) (.-parentElement bar)) "in the page, out of the box of the canvas")
            (t/is (= "true" (.getAttribute bar "data-placed")))))))
    (finally
      (js-delete js/globalThis "addEventListener")
      (js-delete js/globalThis "removeEventListener")
      (swap! storage/user dissoc ::touch-bar/place)))
  (thd/with-dom
    (fn [{:keys [root document]}]
      (with-redefs [touch/touch-ui (l/atom true)]
        (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
        (let [bar (.querySelector document "[role=toolbar]")]
          (t/is (re-find #"touch-anchor" (.. bar -parentElement -className)) "not dropped: over the canvas"))))))

(t/deftest the-bar-floats-over-the-maximized-timeline
  ;; the canvas in a window of its own over the maximized timeline would
  ;; cut the bar: it floats over the whole window then (see `workspace*`)
  (thd/with-dom
    (fn [{:keys [root document]}]
      (with-redefs [touch/touch-ui (l/atom true)]
        (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false :overAll true}))
        (let [anchor (.-parentElement (.querySelector document "[role=toolbar]"))]
          (t/is (re-find #"over-all" (.-className anchor)) "over it all")))
      (with-redefs [touch/touch-ui (l/atom true)]
        (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
        (let [anchor (.-parentElement (.querySelector document "[role=toolbar]"))]
          (t/is (not (re-find #"over-all" (.-className anchor))) "over the canvas"))))))

(t/deftest the-delete-key-removes-a-guide-a-finger-tapped
  ;; a finger hovers nothing: a tap picks a guide (see `viewport.guides`),
  ;; and the key of the touch bar removes it as the Delete key does
  (thd/with-dom
    (fn [{:keys [root document window]}]
      (let [emitted (atom [])
            hover   (l/atom #{})
            delete  #(.querySelector document "[data-testid=touch-delete]")]
        (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events)))
                      touch/touch-ui (l/atom true)
                      refs/selected-shapes (l/atom [])
                      refs/workspace-guides-hover hover]
          (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
          (t/is (nil? (delete)) "nothing picked: no key")
          (thd/act #(reset! hover #{(uuid/next)}))
          (t/is (some? (delete)) "a guide picked: the key shows")
          (thd/click! window (delete))
          (t/is (= [(ptk/type (dw/delete-selected))] (map ptk/type @emitted))
                "it goes as by the Delete key"))))))

(mf/defc read-only-bar*
  {::mf/private true}
  [{:keys [read-only]}]
  [:& (mf/provider ctx/workspace-read-only?) {:value read-only}
   [:> touch-bar/touch-bar* {:compact false}]])

(t/deftest the-bar-stays-as-the-workspace-turns-read-only
  ;; the Inspect tab, and the renderer reloading after the GPU lost its
  ;; context, turn the workspace read-only: a hook the bar skipped then
  ;; broke the workspace ("Internal Error")
  (thd/with-dom
    (fn [{:keys [root document]}]
      (with-redefs [touch/touch-ui (l/atom true)
                    refs/selected-shapes (l/atom [])
                    refs/workspace-guides-hover (l/atom #{(uuid/next)})]
        (let [delete #(.querySelector document "[data-testid=touch-delete]")]
          (thd/render! root (mf/element read-only-bar* #js {:readOnly false}))
          (t/is (some? (delete)) "a guide picked: the key shows")
          (thd/render! root (mf/element read-only-bar* #js {:readOnly true}))
          (t/is (some? (.querySelector document "[role=toolbar]")) "the bar still shows")
          (t/is (nil? (delete)) "read-only: no key")
          (thd/render! root (mf/element read-only-bar* #js {:readOnly false}))
          (t/is (some? (delete)) "and back"))))))

(defn- key-event
  "A keydown of `key` on `target`, noting whether it was stopped."
  [key target stopped]
  #js {:key key
       :target target
       :preventDefault (fn [] (swap! stopped conj :default))
       :stopPropagation (fn [] (swap! stopped conj :propagation))})

(t/deftest escape-closes-the-panel-open
  (let [emitted (atom [])
        stopped (atom #{})]
    (with-redefs [st/state (l/atom {:workspace-global {:compact-panels #{:right}}})
                  st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
      (#'cb/on-escape (key-event "Escape" #js {:tagName "DIV"} stopped))
      (t/is (= [::dwc/close-panels] (map ptk/type @emitted)))
      (t/is (= #{:default :propagation} @stopped)
            "before the shortcuts of the workspace clear the selection")

      (reset! emitted [])
      (#'cb/on-escape (key-event "Escape" #js {:tagName "INPUT"} (atom #{})))
      (t/is (empty? @emitted) "a field takes it first")

      (#'cb/on-escape (key-event "a" #js {:tagName "DIV"} (atom #{})))
      (t/is (empty? @emitted) "another key"))

    (with-redefs [st/state (l/atom {:workspace-global {}})
                  st/emit! (mock/stub (fn [& events] (swap! emitted into events)))]
      (#'cb/on-escape (key-event "Escape" #js {:tagName "DIV"} (atom #{})))
      (t/is (empty? @emitted) "no panel open: the shortcuts get it"))))
