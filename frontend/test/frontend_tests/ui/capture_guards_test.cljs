;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.capture-guards-test
  "The drags of the canvas that end only once the pointer capture goes
  (`lostpointercapture`) start only when the pointer was captured: the
  press of a tap of a finger comes once it lifted (see
  `app.main.ui.workspace.viewport.touch`), Safari then throws on the
  capture, and a drag begun anyway never ended."
  (:require
   [app.common.geom.point :as gpt]
   [app.common.uuid :as uuid]
   [app.main.data.workspace.colors :as dc]
   [app.main.data.workspace.modifiers :as dwm]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.features :as features]
   [app.main.store :as st]
   [app.main.ui.flex-controls.gap :as gap]
   [app.main.ui.flex-controls.margin :as margin]
   [app.main.ui.flex-controls.padding :as padding]
   [app.main.ui.workspace.viewport.gradients :as gradients]
   [app.main.ui.workspace.viewport.grid-layout-editor :as gle]
   [app.main.ui.workspace.viewport.viewport-ref :as uwvv]
   [app.util.mouse :as mse]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(defn- pointer!
  "Dispatch the pointer event `type` at `x`, `y` on `node` (React reads
  its type, jsdom has no `PointerEvent`)."
  [window node type x y]
  (thd/act #(.dispatchEvent node (new (.-MouseEvent window) type
                                      #js {:bubbles true :clientX x :clientY y
                                           :button 0 :buttons 1}))))

(defn- capture!
  "Let the elements of `window` capture a pointer (`works?`) or throw as
  Safari does for a pointer already gone."
  [window works?]
  (set! (.. window -Element -prototype -setPointerCapture)
        (fn [_]
          (when-not works?
            (throw (js/Error. "No active pointer with the given id is found."))))))

(def ^:private modifier-events
  #{::dwm/set-modifiers ::dwm/set-wasm-modifiers})

(defn- handle-drags?
  "Whether a press and a move on the `selector` of the control `element`
  (rendered in an svg) set modifiers, the pointer captured or not
  (`capture?`)."
  [element selector capture?]
  (let [emitted (atom [])]
    (with-redefs [st/emit! (mock/emit-into emitted)]
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (capture! window capture?)
          (thd/render! root (mf/html [:svg element]))
          (let [node (.querySelector document selector)]
            (pointer! window node "pointerdown" 10 10)
            (pointer! window node "pointermove" 10 40)
            (boolean (some (comp modifier-events ptk/type) @emitted))))))))

(t/deftest a-tap-on-a-handle-of-a-flex-layout-starts-no-drag
  (let [frame-id  (uuid/custom 4 1)
        rect-data {:x 0 :y 0 :width 100 :height 10 :resize-axis :y :initial-value 10}
        ;; the props as literal maps: rumext passes no other map as props
        padding   (fn [] (mf/html [:> padding/padding-display*
                                   {:frame-id frame-id :zoom 1 :rect-data rect-data
                                    :mouse-pos (atom nil) :hover-value (atom 0)
                                    :padding-num :p1 :padding {:p1 10 :p2 10 :p3 10 :p4 10}}]))
        gap       (fn [] (mf/html [:> gap/gap-display*
                                   {:frame-id frame-id :zoom 1 :rect-data rect-data
                                    :mouse-pos (atom nil) :hover-value (atom 0)
                                    :gap-type :row-gap :gap {:row-gap 10 :column-gap 10}}]))
        margin    (fn [] (mf/html [:> margin/margin-display*
                                   {:shape-id frame-id :zoom 1 :rect-data rect-data
                                    :mouse-pos (atom nil) :hover-value (atom 0)
                                    :margin-num :m1 :margin {:m1 10 :m2 10 :m3 10 :m4 10}}]))]
    (t/testing "the padding"
      (t/is (false? (handle-drags? (padding) "rect.handle" false)) "a tap: no drag")
      (t/is (true? (handle-drags? (padding) "rect.handle" true)) "a press held: a drag"))
    (t/testing "the gap"
      (t/is (false? (handle-drags? (gap) "rect.handle" false)))
      (t/is (true? (handle-drags? (gap) "rect.handle" true))))
    (t/testing "the margin"
      (t/is (false? (handle-drags? (margin) "rect.margin-rect" false)))
      (t/is (true? (handle-drags? (margin) "rect.margin-rect" true))))))

(t/deftest a-held-drag-of-a-flex-handle-applies-once-the-capture-goes
  ;; with the renderer of WASM, the end of the drag applies the modifiers
  ;; and ends the transform at once: two events to `st/emit!`
  (let [emitted   (atom [])
        rect-data {:x 0 :y 0 :width 100 :height 10 :resize-axis :y :initial-value 10}]
    (with-redefs [st/emit!                 (mock/emit-into emitted)
                  features/active-feature? (fn [_ feature] (= feature "render-wasm/v1"))]
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (capture! window true)
          (thd/render! root (mf/html [:svg [:> padding/padding-display*
                                            {:frame-id (uuid/custom 4 1) :zoom 1 :rect-data rect-data
                                             :mouse-pos (atom nil) :hover-value (atom 0)
                                             :padding-num :p1 :padding {:p1 10 :p2 10 :p3 10 :p4 10}}]]))
          (let [node  (.querySelector document "rect.handle")
                types #(mapv ptk/type @emitted)]
            (pointer! window node "pointerdown" 10 10)
            (pointer! window node "pointermove" 10 40)
            (t/is (some #{::dwm/set-wasm-modifiers} (types)) "the drag sets modifiers")
            (t/is (not-any? #{::dwm/apply-wasm-modifiers ::dwt/finish-transform} (types))
                  "nothing applied while the pointer is held")
            (pointer! window node "lostpointercapture" 10 40)
            (t/is (some #{::dwm/apply-wasm-modifiers} (types)) "its end applies them")
            (t/is (some #{::dwt/finish-transform} (types)) "and ends the transform")))))))

(mf/defc ^:private drag-probe*
  [{:keys [on-drag-start on-drag-delta]}]
  (let [{:keys [handle-pointer-down handle-pointer-move handle-lost-pointer-capture]}
        (gle/use-drag {:on-drag-start on-drag-start :on-drag-delta on-drag-delta})]
    [:rect {:width 10 :height 10
            :on-pointer-down handle-pointer-down
            :on-pointer-move handle-pointer-move
            :on-lost-pointer-capture handle-lost-pointer-capture}]))

(t/deftest a-tap-on-a-handle-of-a-grid-layout-starts-no-drag
  (doseq [capture? [false true]]
    (let [started (atom 0)
          moved   (atom 0)]
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (capture! window capture?)
          (thd/render! root (mf/html [:svg [:> drag-probe* {:on-drag-start (fn [_ _] (swap! started inc))
                                                            :on-drag-delta (fn [_ _] (swap! moved inc))}]]))
          (let [node (.querySelector document "rect")]
            (pointer! window node "pointerdown" 1 1)
            (pointer! window node "pointermove" 5 5))))
      (if capture?
        (t/is (= [1 1] [@started @moved]) "a press held starts a drag and moves")
        (t/is (= [0 0] [@started @moved]) "a tap starts no drag, a move after it moves nothing")))))

(defn- gradient-handlers
  [on-change-start]
  (mf/html
   [:> gradients/gradient-handler-transformed*
    {:from-p (gpt/point 100 100)
     :to-p (gpt/point 300 100)
     :width-p (gpt/point 100 200)
     :zoom 1
     :editing 0
     :stops [{:color "#000000" :opacity 1 :offset 0}
             {:color "#ffffff" :opacity 1 :offset 1}]
     :on-change-start on-change-start}]))

(t/deftest a-tap-on-a-handle-of-a-gradient-picks-it-and-starts-no-drag
  (doseq [capture? [false true]]
    (let [emitted (atom [])
          moves   (atom [])
          stream  (rx/subject)
          types   #(mapv ptk/type @emitted)
          ;; as its constructor makes it (the name of its type differs)
          picked  (ptk/type (dc/select-colorpicker-gradient-stop 0))]
      ;; no viewport rendered: its points are those of the page
      (with-redefs [st/emit!  (mock/emit-into emitted)
                    st/stream stream
                    uwvv/point->viewport identity]
        (thd/with-dom
          (fn [{:keys [root document window]}]
            (capture! window capture?)
            (thd/render! root (mf/html [:svg (gradient-handlers #(swap! moves conj %))]))
            ;; the start of the gradient: it follows the pointer while held
            (let [start (->> (.querySelectorAll document "circle[pointer-events=\"all\"]")
                             (array-seq)
                             (filter #(and (= "100" (.getAttribute % "cx"))
                                           (= "100" (.getAttribute % "cy"))))
                             (first))]
              (pointer! window start "pointerdown" 100 100)
              (thd/act #(rx/push! stream (mse/->PointerEvent :viewport (gpt/point 120 100) false false false false nil)))
              (t/is (some #{picked} (types)) "the tap picks the stop of the start")
              (t/is (= (if capture? 1 0) (count @moves))
                    (if capture? "held, the start follows the pointer" "tapped, it does not")))
            ;; a stop of the gradient: dragged along it while held
            (reset! emitted [])
            (let [marker (.querySelector document "rect[data-index=\"1\"]")]
              (pointer! window marker "pointerdown" 300 100)
              (pointer! window marker "pointermove" 250 100)
              (t/is (some #{picked} (types)) "the tap picks the stop")
              (t/is (= (if capture? 1 0) (count (filter #{::dc/update-colorpicker-stops} (types))))
                    (if capture? "held, the stop moves" "tapped, it does not"))))))
      (rx/end! stream))))
