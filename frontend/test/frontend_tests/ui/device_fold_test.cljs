;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.device-fold-test
  "The iPhone Duo of the view mode unfolding over the stage: the device
  hidden meanwhile, the halves and the cover drawn, from closed to open."
  (:require
   [app.main.data.viewer.devices :as dvd]
   [app.main.data.viewer.fold :as dvfold]
   [app.main.ui.viewer.device-fold :refer [device-fold*]]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [rumext.v2 :as mf]))

(defn- layout-of
  [choice bw bh]
  (dvd/layout (dvd/resolve-device choice bw bh) 1400 800 dvd/stage-padding nil true))

(defn- fold-of
  [change]
  (let [open   (layout-of "auto" 890 626)
        closed (layout-of "auto" 466 678)]
    {:key 1 :change change :open open :closed closed :picture nil}))

(defn- live-layers
  "The drawing, the screen and the cutouts of a device in `document`, and
  refs of them."
  [^js document]
  (let [nodes (mapv (fn [_] (.appendChild (.-body document) (.createElement document "div"))) (range 3))]
    [nodes (mapv (fn [node] #js {:current node}) nodes)]))

(defn- opacities
  [nodes]
  (mapv #(.. ^js % -style -opacity) nodes))

(defn- as-styled
  "The CSS transform `transform` as the style of an element of `document`
  keeps it, its numbers rounded."
  [^js document transform]
  (let [node (.createElement document "div")]
    (set! (.. node -style -transform) (str "translate(0px,0px) " transform))
    (.. node -style -transform)))

(t/deftest an-unfold-hides-the-device-then-shows-it-open
  (t/async
    done
    (-> (thd/with-dom
          (fn [{:keys [root document]}]
            (let [{:keys [open closed] :as fold} (fold-of :unfold)
                  plan        (dvfold/plan open closed)
                  [nodes refs] (live-layers document)
                  finished    (js/Promise. (fn [resolve]
                                             (thd/render! root (mf/element device-fold*
                                                                           #js {:fold fold
                                                                                :finish "dark"
                                                                                :screenRef (second refs)
                                                                                :live refs
                                                                                :ready #(js/Promise.resolve nil)
                                                                                :onDone resolve}))))
                  group       (.querySelector document "[class*='group']")]
              (t/is (= ["0" "0" "0"] (opacities nodes)) "the device hides")
              (t/is (= "none" (.. ^js (first (rest nodes)) -style -pointerEvents)) "its screen takes no tap")
              (t/is (= (as-styled document (dvfold/pose-transform plan (dvfold/pose plan 0))) (.. group -style -transform))
                    "closed, where the closed device was")
              (t/is (= 4 (.-length (.querySelectorAll document "canvas")))
                    "the halves of the open screen, the cover and the cover blurred")
              (.then finished
                     (fn []
                       (t/is (= ["" "" ""] (opacities nodes)) "the device shows again")
                       (t/is (= "" (.. ^js (second nodes) -style -pointerEvents)))
                       (t/is (= (as-styled document (dvfold/pose-transform plan (dvfold/pose plan 1))) (.. group -style -transform))
                             "open, where the open device is"))))))
        (.finally done))))

(t/deftest a-fold-gone-before-its-end-shows-the-device
  (thd/with-dom
    (fn [{:keys [root document]}]
      (let [[nodes refs] (live-layers document)]
        (thd/render! root (mf/element device-fold*
                                      #js {:fold (fold-of :fold)
                                           :finish "light"
                                           :screenRef (second refs)
                                           :live refs
                                           ;; drawn never
                                           :ready #(js/Promise. (fn [_]))
                                           :onDone (fn [])}))
        (t/is (= ["0" "0" "0"] (opacities nodes)))
        (t/is (= "rotateY(0deg)" (.. (.querySelector document "[class*='flap']") -style -transform))
              "open, the halves side by side")
        (thd/render! root nil)
        (t/is (= ["" "" ""] (opacities nodes)) "the device shows")))))
