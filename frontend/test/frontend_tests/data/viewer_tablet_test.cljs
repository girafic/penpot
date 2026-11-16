;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.viewer-tablet-test
  "The view mode on a tablet: a board too big for a phone fills its
  screen as a phone's boards fill a phone, with no device round it; a
  board made for a phone keeps its device, also turned on its side."
  (:require
   [app.common.uuid :as uuid]
   [app.main.data.viewer :as dv]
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
     :viewer-local (merge {:tablet? true
                           :device {:choice "iphone-island"}
                           :viewport-size {:width 820 :height 1180}}
                          local)}))

(defn- emitted
  "The types of the events the watch of `event` emits on `state`."
  [event state]
  (let [out (atom [])]
    (rx/sub! (ptk/watch event state nil) #(swap! out conj (ptk/type %)))
    @out))

(t/deftest which-boards-fill-the-screen
  (t/testing "on a tablet, a board too big for a phone"
    (t/is (true? (dv/board-fills-screen? false true false ipad)) "a tablet's")
    (t/is (true? (dv/board-fills-screen? false true false web)) "a desktop's, as wide as the tablet")
    (t/is (false? (dv/board-fills-screen? false true false phone)) "a phone's keeps its device")
    (t/is (false? (dv/board-fills-screen? false true false phone-across))
          "the counterpart of a phone's, on its side, too"))
  (t/is (true? (dv/board-fills-screen? true false false phone)) "on a phone, every board")
  (t/is (false? (dv/board-fills-screen? false false false ipad)) "on a desktop, none")
  (t/is (false? (dv/board-fills-screen? false true true ipad)) "in the preview of the workspace, none")
  (t/is (false? (dv/board-fills-screen? false true false nil)) "no board yet"))

(t/deftest a-tablet-board-has-no-device
  (t/is (true? (dv/fills-screen? (tablet-state 0))))
  (t/is (nil? (dv/device-shown (tablet-state 0))) "though one is picked")
  (t/is (false? (dv/fills-screen? (tablet-state 2))))
  (t/is (some? (dv/device-shown (tablet-state 2))) "a phone's board shows in the device picked"))

(t/deftest turning-a-phone-board-keeps-its-device
  (let [turned (tablet-state 2 :device {:choice "iphone-island" :hold :landscape})]
    (t/is (false? (dv/fills-screen? turned)) "decided on the board as drawn, not as turned")
    (t/is (some? (dv/device-shown turned)))))

(t/deftest a-tablet-board-is-as-wide-as-the-screen
  (let [zoomed (ptk/update dv/zoom-to-width (tablet-state 0))]
    (t/is (= (/ 820 1024) (get-in zoomed [:viewer-local :zoom])))
    (t/is (= :width (get-in zoomed [:viewer-local :zoom-type])))))

(t/deftest the-zoom-follows-the-board-shown
  (t/is (= [::dv/zoom-to-width] (emitted dv/refit-zoom (tablet-state 0)))
        "a board that fills the screen: as wide as it, with no zoom type yet")
  (t/is (= [::dv/zoom-to-device] (emitted dv/refit-zoom (tablet-state 2 :zoom-type :width)))
        "a phone's board after it: as wide as the screen of its device")
  (t/is (= [::dv/zoom-to-fit] (emitted dv/refit-zoom (tablet-state 0 :zoom-type :fit)))
        "fitted, as the user asked")
  (t/is (empty? (emitted dv/refit-zoom (tablet-state 0 :tablet? false :device {:choice nil})))
        "a desktop at a zoom of its own keeps it"))
