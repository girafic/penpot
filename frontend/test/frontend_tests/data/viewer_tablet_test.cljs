;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.viewer-tablet-test
  "The view mode on a tablet: as on a desktop (user 11-18: \"den
  prototype screen auf tablet kann genauso aussehen wie penpot bisher\"),
  its bars round the board, a device picked round any board; on a phone
  the board fills the screen, no device round it."
  (:require
   [app.common.uuid :as uuid]
   [app.main.data.viewer :as dv]
   [app.main.ui.viewer.thumbnails :as thumbnails]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [potok.v2.core :as ptk]))

(def ^:private page-id (uuid/next))

(defn- board
  [name w h]
  {:id (uuid/next) :name name :type :frame :frame-id uuid/zero :parent-id uuid/zero
   :selrect {:x 0 :y 0 :width w :height h}})

(def ^:private ipad (board "Home" 1024 1366))
(def ^:private web (board "Landing" 1440 900))
(def ^:private phone (board "Menu" 393 852))
(def ^:private phone-across (board "Menu (landscape)" 852 393))

(defn- tablet-state
  "The view mode of a tablet, an iPad Air held upright, showing the board
  at `index` of the page, with the iPhone picked as the device."
  [index & {:as local}]
  (let [frames [ipad web phone phone-across]]
    {:route {:params {:query {:page-id (str page-id) :index (str index) :section "interactions"}}}
     :viewer {:pages {page-id {:frames frames :all-frames frames}}}
     :viewer-local (merge {:device {:choice "iphone-island"}
                           :viewport-size {:width 820 :height 1180}}
                          local)}))

(defn- emitted
  "The types of the events the watch of `event` emits on `state`."
  [event state]
  (let [out (atom [])]
    (rx/sub! (ptk/watch event state nil) #(swap! out conj (ptk/type %)))
    @out))

(t/deftest a-tablet-shows-the-view-mode-as-a-desktop
  (t/is (false? (dv/fills-screen? (tablet-state 0))) "a tablet's board in the bars of the view mode")
  (t/is (false? (dv/fills-screen? (tablet-state 1))) "a desktop's too")
  (t/is (some? (dv/device-shown (tablet-state 0))) "the device picked round it, as on a desktop")
  (t/is (some? (dv/device-shown (tablet-state 2))) "and round a phone's board"))

(t/deftest a-phone-fills-its-screen
  (t/is (true? (dv/fills-screen? (tablet-state 0 :phone? true))) "every board")
  (t/is (nil? (dv/device-shown (tablet-state 0 :phone? true))) "no device round it, though one is picked"))

(t/deftest the-zoom-follows-the-board-shown
  (t/is (= [::dv/zoom-to-width] (emitted dv/refit-zoom (tablet-state 0 :phone? true :device {:choice nil})))
        "on a phone: as wide as the screen, with no zoom type yet")
  (t/is (= [::dv/zoom-to-device] (emitted dv/refit-zoom (tablet-state 0 :zoom-type :width)))
        "on a tablet a board in the device picked: as wide as the screen of the device")
  (t/is (= [::dv/zoom-to-fit] (emitted dv/refit-zoom (tablet-state 0 :zoom-type :fit :device {:choice nil})))
        "fitted, as the user asked")
  (t/is (empty? (emitted dv/refit-zoom (tablet-state 0 :device {:choice nil})))
        "a tablet at a zoom of its own keeps it, as a desktop"))

(t/deftest the-thumbnails-scroll-across
  ;; a finger moves the row of the thumbnails as the row scrolls itself
  ;; now (user 11-18: "lässt sich nicht scrollen mit touch"); a wheel
  ;; turned up and down scrolls it across
  (t/is (= 120 (thumbnails/wheel-scroll 0 120)) "a wheel turned down: on")
  (t/is (= -100 (thumbnails/wheel-scroll 0 -100)) "up: back")
  (t/is (nil? (thumbnails/wheel-scroll 40 0)) "a trackpad across scrolls it itself")
  (t/is (nil? (thumbnails/wheel-scroll 0 0))))
