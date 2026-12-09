;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.viewer-test
  (:require
   [app.common.geom.point :as gpt]
   [app.common.uuid :as uuid]
   [app.main.data.viewer :as dv]
   [app.main.router :as rt]
   [app.main.store :as st]
   [app.main.ui.viewer.shapes :as viewer-shapes]
   [app.util.dom :as dom]
   [app.util.storage :as storage]
   [beicon.v2.core :as rx]
   [cljs.test :as t]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.mock :as mock]
   [potok.v2.core :as ptk]))

(def ^:private page-id
  (uuid/custom 1 1))

(defn- base-state
  "Build a minimal viewer state with the given frames and query-params."
  [{:keys [frames index]}]
  {:route {:params {:query {:page-id (str page-id)
                            :index   (str index)}}}
   :viewer {:pages {page-id {:frames frames}}}
   :viewer-local {:viewport-size {:width 1000 :height 800}}})

(t/deftest zoom-to-fit-clamps-out-of-bounds-index
  (t/testing "index exceeds frame count"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}]
                             :index  1})
          result (ptk/update dv/zoom-to-fit state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fit))
      (t/is (number? (get-in result [:viewer-local :zoom])))))

  (t/testing "index is zero with single frame (normal case)"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}]
                             :index  0})
          result (ptk/update dv/zoom-to-fit state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fit))
      (t/is (number? (get-in result [:viewer-local :zoom])))))

  (t/testing "index within valid range with multiple frames"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}
                                      {:selrect {:width 200 :height 200}}]
                             :index  1})
          result (ptk/update dv/zoom-to-fit state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fit))
      (t/is (number? (get-in result [:viewer-local :zoom]))))))

(t/deftest a-board-a-hair-apart-keeps-the-zoom
  ;; boards of 402 px drawn by hand come out 401.9999999999998 px wide:
  ;; a zoom off by 1e-15 drew all the layers of the next board again
  (let [state  (fn [width zoom]
                 (-> (base-state {:frames [{:selrect {:width width :height 874}}] :index 0})
                     (assoc-in [:viewer-local :zoom] zoom)))
        zoomed (fn [event width zoom] (get-in (ptk/update event (state width zoom)) [:viewer-local :zoom]))
        zoom   (/ 1000 402)]
    (t/is (identical? zoom (zoomed dv/zoom-to-width 401.9999999999998 zoom)) "as wide")
    (t/is (identical? zoom (zoomed dv/zoom-to-fill 401.9999999999998 zoom)) "filled")
    (t/is (= (/ 800 874) (zoomed dv/zoom-to-fit 401.9999999999998 zoom)) "fitted to its height, a real change")
    (t/is (= (/ 1000 300) (zoomed dv/zoom-to-width 300 zoom)) "another width")))

(t/deftest zoom-to-fill-clamps-out-of-bounds-index
  (t/testing "index exceeds frame count"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}]
                             :index  1})
          result (ptk/update dv/zoom-to-fill state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fill))
      (t/is (number? (get-in result [:viewer-local :zoom])))))

  (t/testing "index is zero with single frame (normal case)"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}]
                             :index  0})
          result (ptk/update dv/zoom-to-fill state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fill))
      (t/is (number? (get-in result [:viewer-local :zoom])))))

  (t/testing "index within valid range with multiple frames"
    (let [state (base-state {:frames [{:selrect {:width 100 :height 100}}
                                      {:selrect {:width 200 :height 200}}]
                             :index  1})
          result (ptk/update dv/zoom-to-fill state)]
      (t/is (= (get-in result [:viewer-local :zoom-type]) :fill))
      (t/is (number? (get-in result [:viewer-local :zoom]))))))

(defn ^:async watch-events
  "Collect the events a watch emits, waiting for its stream to terminate."
  [event state]
  (let [out (atom [])]
    (await (async/observe (or (ptk/watch event state nil) (rx/empty))
                          :on-next #(swap! out conj %)))
    @out))

(defn- watch-events-now
  "Collect the events an event's watch emits synchronously."
  [event state]
  (let [out (atom [])]
    (some-> (ptk/watch event state nil)
            (rx/subscribe #(swap! out conj %)))
    @out))

(defn- zoom-state
  "Build a viewer state with the given `:zoom` query param and zoom type."
  [zoom-param zoom-type]
  {:route {:params {:query (cond-> {:page-id (str page-id) :index "0"}
                             (some? zoom-param)
                             (assoc :zoom zoom-param))}}
   :viewer-local (cond-> {}
                   (some? zoom-type)
                   (assoc :zoom-type zoom-type))})

(t/deftest ^:async update-zoom-querystring-does-not-navigate-when-url-already-matches
  (t/testing "zoom type already described by the query string"
    (t/is (empty? (await (watch-events dv/update-zoom-querystring
                                       (zoom-state "fit" :fit))))))

  (t/testing "no zoom type and no zoom query param"
    (t/is (empty? (await (watch-events dv/update-zoom-querystring
                                       (zoom-state nil nil)))))))

(t/deftest ^:async update-zoom-querystring-navigates-when-zoom-changes
  (t/testing "zoom type differs from the query string"
    (let [events (await (watch-events dv/update-zoom-querystring
                                      (zoom-state "fit" :fill)))
          {:keys [id params options]} (some-> (first events) deref)]
      (t/is (= 1 (count events)))
      (t/is (= :viewer id))
      (t/is (= :fill (:zoom params)))
      (t/is (true? (::rt/replace options)))))

  (t/testing "zoom query param absent, other params preserved"
    (let [events (await (watch-events dv/update-zoom-querystring
                                      (zoom-state nil :fit)))
          {:keys [params]} (some-> (first events) deref)]
      (t/is (= 1 (count events)))
      (t/is (= :fit (:zoom params)))
      (t/is (= (str page-id) (:page-id params)))
      (t/is (= "0" (:index params)))))

  (t/testing "zoom type cleared drops the query param"
    (let [events (await (watch-events dv/update-zoom-querystring
                                      (zoom-state "fit" nil)))
          {:keys [params]} (some-> (first events) deref)]
      (t/is (= 1 (count events)))
      (t/is (not (contains? params :zoom))))))

(t/deftest ^:async bundle-fetched-with-zoom-fill-url-does-not-navigate
  ;; Regression test for the React "maximum update depth exceeded"
  ;; error (2.18.0-RC5): loading the viewer with a URL that already
  ;; contains `zoom=fill` re-entered the cycle zoom-to-fill →
  ;; update-zoom-querystring → nav → navigated → zoom-to-fill…,
  ;; because update-zoom-querystring navigated unconditionally.
  ;; At HEAD the guard breaks the cycle, so a bundle fetch must not
  ;; emit any navigation.
  (let [state (as-> (base-state {:frames [{:selrect {:width 100 :height 100}}]
                                 :index  0}) state
                ;; The router stores the same query map under both keys.
                (let [query (assoc (rt/get-params state) :zoom "fill")]
                  (-> state
                      (assoc-in [:route :params :query] query)
                      (assoc-in [:route :query-params] query))))]
    (let [events (await (watch-events (dv/bundle-fetched
                                       {:file {:id page-id
                                               :data {:pages [page-id]
                                                      :pages-index {page-id {:objects {}}}}}
                                        :project {}
                                        :team {:features []}
                                        :share-links []
                                        :libraries []
                                        :users []
                                        :permissions {}
                                        :thumbnails {}})
                                      state))
          ;; `update-page-position-data` and `go-to-frame-auto` are part
          ;; of the normal init sequence; the navigation events are the
          ;; ones that can restart the zoom cycle.
          navigations (filter #(= :app.main.router/navigate (ptk/type %)) events)]
      (t/is (empty? navigations)))))

(t/deftest a-link-without-a-page-shows-the-first-one
  ;; a tap on a file in the dashboard of a phone opens the view mode with
  ;; no page in its URL: the first page goes in, and the view mode,
  ;; starting again on it, takes the bundle it has
  (let [file-id (uuid/custom 1 2)
        bundle  {:file {:id file-id
                        :data {:pages [page-id (uuid/custom 1 3)]
                               :pages-index {page-id {:objects {}}}}}
                 :project {}
                 :team {:features []}
                 :share-links []
                 :libraries []
                 :users []
                 :permissions {}
                 :thumbnails {}}
        query   {:file-id (str file-id) :section "interactions"}
        fetched (dv/bundle-fetched bundle)
        state   (ptk/update fetched {:route {:params {:query query} :query-params query}})]
    (t/testing "the first page goes in the URL, without a step in the history"
      (let [[nav & more] (watch-events-now fetched state)
            {:keys [params options]} (some-> nav deref)]
        (t/is (= :app.main.router/navigate (ptk/type nav)))
        (t/is (= (assoc query :page-id page-id) params))
        (t/is (true? (::rt/replace options)))
        (t/is (empty? more) "nothing else until it shows that page")))
    (t/testing "the view mode on that page does not fetch the bundle again"
      (let [types (map ptk/type (watch-events-now (dv/initialize {:file-id file-id :page-id page-id}) state))]
        (t/is (some #{::dv/bundle-fetched} types))
        (t/is (not-any? #{:app.main.data.viewer/fetch-bundle} types))))
    (t/testing "the bundle kept goes once the URL has the page"
      (let [query (assoc query :page-id (str page-id))]
        (t/is (contains? state ::dv/page-less-bundle))
        (t/is (not (contains? (ptk/update fetched (assoc state :route {:params {:query query} :query-params query}))
                              ::dv/page-less-bundle)))))))

(defn- navigation
  "The navigation `event` ends in, through the events its watch emits."
  [event state]
  (if (= :app.main.router/navigate (ptk/type event))
    event
    (some #(navigation % state) (watch-events-now event state))))

(t/deftest a-link-to-no-board-starts-at-its-first-flow
  (let [[a b c] (map #(uuid/custom 2 %) [1 2 3])
        flow-id (uuid/custom 3 1)
        query   {:page-id (str page-id)}
        state   {:route {:params {:query query} :query-params query}
                 :viewer {:pages {page-id {:frames [{:id a} {:id b} {:id c}]}}}}
        index   #(-> (navigation (dv/go-to-frame-auto) %) deref :params :index)]
    (t/is (= 2 (index (assoc-in state [:viewer :pages page-id :flows]
                                {flow-id {:id flow-id :name "Flow 1" :starting-frame c}}))))
    (t/is (= 0 (index state)) "no flow: the first board")))


;; --- Devices

(defn- device-state
  "A view mode showing a board `bw` × `bh` in a viewport `vw` wide, the
  device `choice` picked, with the query params `query`."
  [choice bw bh vw query]
  {:route {:params {:query (merge {:page-id (str page-id) :index "0"} query)}}
   :viewer {:pages {page-id {:frames [{:selrect {:width bw :height bh}}]}}}
   :viewer-local {:viewport-size {:width vw :height 800}
                  :device {:choice choice :finish "dark"}}})

(t/deftest a-device-shows-the-board-as-wide-as-its-screen
  (let [state (device-state "iphone-island" 402 874 201 {})]
    (t/is (= :iphone-island (:kind (dv/device-shown state))))
    (t/is (= 0.5 (get-in (ptk/update dv/zoom-to-device state) [:viewer-local :zoom])))

    (t/testing "the zoom of the menus rests, their zoom type kept"
      (let [fitted (ptk/update dv/zoom-to-fit state)
            filled (ptk/update dv/zoom-to-fill state)]
        (t/is (= [0.5 :fit] (mapv #(get-in fitted [:viewer-local %]) [:zoom :zoom-type])))
        (t/is (= [0.5 :fill] (mapv #(get-in filled [:viewer-local %]) [:zoom :zoom-type])))
        (t/is (= 0.5 (get-in (ptk/update dv/reset-zoom state) [:viewer-local :zoom])))
        (t/is (= state (ptk/update dv/increase-zoom state)))
        (t/is (= state (ptk/update dv/decrease-zoom state)))))

    (t/testing "it refits as the viewport resizes"
      (t/is (= [dv/zoom-to-device] (watch-events-now dv/refit-zoom state))))))

(t/deftest without-a-device-the-zoom-is-as-it-was
  (let [state (device-state "none" 402 874 201 {})]
    (t/is (nil? (dv/device-shown state)))
    (t/is (= (/ 200 874) (get-in (ptk/update dv/zoom-to-fit
                                             (assoc-in state [:viewer-local :viewport-size :height] 200))
                                 [:viewer-local :zoom]))
          "fitted in a low viewport")
    (t/is (= 1.3 (get-in (ptk/update dv/increase-zoom (assoc-in state [:viewer-local :zoom] 1))
                         [:viewer-local :zoom])))
    (t/is (= [dv/zoom-to-fit]
             (watch-events-now dv/refit-zoom (assoc-in state [:viewer-local :zoom-type] :fit)))
          "fitted again once the device goes")
    (t/is (empty? (watch-events-now dv/refit-zoom state)) "at a zoom of its own it stays"))
  (t/is (nil? (dv/device-shown (device-state "auto" 1920 1080 800 {})))
        "automatic leaves a slide alone")
  (t/is (nil? (dv/device-shown (device-state "iphone-island" 402 874 201 {:section "comments"})))
        "only in the Interactions section"))

(t/deftest a-phone-turns-on-its-side-and-back
  (let [state  (device-state "iphone-island" 402 874 402 {})
        turned (ptk/update dv/turn-device state)]
    (t/is (= :landscape (:hold (dv/device turned))))
    (t/is (= [true 874 402] ((juxt :landscape? :screen-w :screen-h) (dv/device-shown turned))))
    (t/is (= (/ 402 874) (get-in (ptk/update dv/zoom-to-device turned) [:viewer-local :zoom]))
          "the board as wide as the screen on its side")
    (t/is (nil? (:hold (dv/device (ptk/update dv/turn-device turned))))
          "turned back, as it is drawn")
    (t/is (nil? (:hold (dv/device (ptk/update (dv/set-device "ipad" "dark") turned))))
          "another device stands as the boards do"))
  (let [state (device-state "watch" 416 496 402 {})]
    (t/is (= state (ptk/update dv/turn-device state)) "a watch does not turn"))
  (let [state (device-state "none" 402 874 402 {})]
    (t/is (= state (ptk/update dv/turn-device state)) "nor does no device")))

(defn- board
  [n name w h & {:as attrs}]
  (merge {:id (uuid/custom 2 n) :type :frame :name name
          :parent-id uuid/zero :frame-id uuid/zero
          :selrect {:width w :height h}}
         attrs))

(defn- phone-state
  "The view mode of a phone (no device drawn round its boards) showing
  the first of `frames`, a page `vw` × `vh` CSS px."
  [frames vw vh]
  {:route {:params {:query {:page-id (str page-id) :index "0"}}}
   :viewer {:pages {page-id {:frames frames :all-frames frames}}}
   :viewer-local {:viewport-size {:width vw :height vh}
                  :phone? true
                  :device {:choice "none" :finish "dark"}}})

(t/deftest a-phone-shows-the-board-held-as-it-is
  ;; Safari on an iPhone 13 mini: 375 × 610 CSS px standing, 812 × 311
  ;; on its side, where the board stood as tall as the page was wide
  (let [menu (board 1 "Menu" 402 874)
        zoom #(get-in (ptk/update dv/zoom-to-width %) [:viewer-local :zoom])]
    (t/is (= :portrait (dv/phone-hold {:width 375 :height 610})))
    (t/is (= :landscape (dv/phone-hold {:width 812 :height 311})))
    (t/is (nil? (dv/phone-hold nil)) "none before the page has a size")
    (t/is (= (/ 375 402) (zoom (phone-state [menu] 375 610))) "standing, as wide as the board")
    (t/is (= (/ 812 874) (zoom (phone-state [menu] 812 311)))
          "on its side, as wide as the board turned to the screen of a phone")
    (let [land (board 2 "Menu landscape" 900 402)
          menu (assoc menu :counterpart (:id land))]
      (t/is (= (/ 812 900) (zoom (phone-state [menu land] 812 311)))
            "on its side, as wide as its counterpart"))
    (t/is (nil? (dv/device-shown (phone-state [menu] 812 311))) "no device round it")))

(t/deftest picking-a-device-keeps-it-in-the-url
  (let [state  (device-state "none" 402 874 201 {:zoom "fit"})
        ;; the state it leaves and the navigation of the URL it asks
        set-to (fn [choice finish]
                 (let [event (dv/set-device choice finish)
                       state (ptk/update event state)]
                   [state (some-> (watch-events-now (first (watch-events-now event state)) state) first deref)]))
        [picked {:keys [id params options]}] (set-to "macbook" "light")]
    (t/is (= {:choice "macbook" :finish "light" :fit "width"} (dv/device picked)))
    (t/is (= :viewer id))
    (t/is (= ["macbook" "light" "fit"] ((juxt :device :device-color :zoom) params)) "other params kept")
    (t/is (true? (::rt/replace options)))
    (t/is (not (contains? (:params (second (set-to "ipad" "dark"))) :device-color))
          "dark is the default")
    (t/is (= {:choice "none" :finish "dark" :fit "width"} (dv/device (first (set-to "toaster" "pink"))))
          "a choice it does not know is none")
    (let [framed (assoc-in state [:route :params :query :device] "ipad")
          event  (dv/set-device "none" "dark")
          after  (ptk/update event framed)
          {:keys [params]} (some-> (watch-events-now (first (watch-events-now event after)) after) first deref)]
      (t/is (not (contains? params :device)) "none drops it"))
    (let [same  (assoc-in state [:route :params :query :device] "ipad")
          after (ptk/update (dv/set-device "ipad" "dark") same)]
      (t/is (empty? (watch-events-now (first (watch-events-now (dv/set-device "ipad" "dark") after)) after))
            "the URL says it already"))))

(t/deftest the-view-mode-keeps-the-device-for-the-next-time
  (let [before [(get storage/user ::dv/device) (get storage/user ::dv/device-color)]
        state  (device-state "none" 402 874 201 {})]
    (ptk/effect (dv/set-device "watch" "light") state nil)
    (t/is (= ["watch" "light"] [(get storage/user ::dv/device) (get storage/user ::dv/device-color)]))
    (ptk/effect (dv/set-device "ipad" "dark") (assoc state :viewer-preview {}) nil)
    (t/is (= "watch" (get storage/user ::dv/device)) "not the device of the preview")

    (t/testing "it starts with the device of its URL, else the one kept"
      (let [init (fn [query] (dv/device (ptk/update (dv/initialize {:file-id page-id})
                                                    {:route {:params {:query query}}})))]
        (t/is (= {:choice "watch" :finish "light" :fit "width"} (init {})))
        (t/is (= {:choice "ipad" :finish "dark" :fit "width"} (init {:device "ipad"})))
        (t/is (= {:choice "none" :finish "dark" :fit "width"} (init {:preview "true"}))
              "the preview says its own")))
    (swap! storage/user (fn [kept]
                          (reduce (fn [kept [k v]] (if (some? v) (assoc kept k v) (dissoc kept k)))
                                  kept
                                  [[::dv/device (first before)] [::dv/device-color (second before)]])))))

(t/deftest the-fit-of-the-device-goes-in-the-url-and-for-the-next-time
  (let [before (get storage/user ::dv/device-fit)
        state  (device-state "ipad" 834 1194 417 {})
        url    (fn [event state]
                 (let [after (ptk/update event state)]
                   [after (some-> (watch-events-now (first (watch-events-now event after)) after) first deref :params)]))]
    (let [[fitted params] (url (dv/set-device-fit "whole") state)]
      (t/is (= "whole" (:fit (dv/device fitted))))
      (t/is (= "whole" (:device-fit params)) "in the URL")
      (let [[back params] (url (dv/set-device-fit "width") (assoc-in fitted [:route :params :query :device-fit] "whole"))]
        (t/is (= "width" (:fit (dv/device back))))
        (t/is (not (contains? params :device-fit)) "the default leaves it out"))
      (t/is (= "whole" (:fit (dv/device (ptk/update (dv/set-device "iphone-island" "dark") fitted))))
            "another device keeps it"))
    (t/is (= "width" (:fit (dv/device (ptk/update (dv/set-device-fit "sideways") state))))
          "one it does not know is the width")

    (ptk/effect (dv/set-device-fit "height") state nil)
    (t/is (= "height" (get storage/user ::dv/device-fit)) "kept for the next time")
    (ptk/effect (dv/set-device-fit "whole") (assoc state :viewer-preview {}) nil)
    (t/is (= "height" (get storage/user ::dv/device-fit)) "not the one of the preview")

    (t/testing "it starts with the fit of its URL, else the one kept"
      (let [init (fn [query] (:fit (dv/device (ptk/update (dv/initialize {:file-id page-id})
                                                          {:route {:params {:query query}}}))))]
        (t/is (= "height" (init {})))
        (t/is (= "whole" (init {:device "ipad" :device-fit "whole"})))
        (t/is (= "width" (init {:device "ipad"})) "a URL with a device says its fit")
        (t/is (= "width" (init {:device "ipad" :device-fit "sideways"})))))
    (swap! storage/user #(if (some? before) (assoc % ::dv/device-fit before) (dissoc % ::dv/device-fit)))))

(t/deftest a-fitted-board-zooms-to-the-screen-it-fits
  ;; a board as tall as the screen of a tablet, its width fitted: the
  ;; zoom shows the screen of the device as wide as the viewport
  (let [state  (device-state "ipad" 834 1194 417 {})
        fitted (assoc-in state [:viewer-local :device :fit] "height")
        zoom   #(get-in (ptk/update dv/zoom-to-device %) [:viewer-local :zoom])]
    (t/is (some? (dv/device-shown fitted)))
    (t/is (= (/ 417 (:screen-w (dv/device-shown fitted))) (zoom fitted))
          "the viewport by the screen as it is fitted")))

;; --- The board that leaves as it showed

(def ^:private dissolve
  {:animation-type :dissolve :duration 300 :easing :linear})

(defn- navigating-state
  "The first board of a page shown, a second one to go to."
  []
  (let [from (uuid/custom 5 1)]
    {:route {:query-params {:page-id (str page-id) :index "0"}}
     :viewer {:pages {page-id {:frames [{:id from} {:id (uuid/custom 5 2)}]}}}}))

(t/deftest a-board-left-by-an-animation-keeps-how-far-it-was-scrolled
  (let [state (navigating-state)
        from  (uuid/custom 5 1)
        to    (uuid/custom 5 2)]
    (t/is (= 120 (get-in (ptk/update (dv/go-to-frame to dissolve 120) state)
                         [:viewer-animations from :nav-shift]))
          "its animation carries it")
    (t/is (empty? (:viewer-animations (ptk/update (dv/go-to-frame to nil 120) state)))
          "no animation, nothing to keep")))

(t/deftest a-navigation-shifts-the-board-it-leaves-by-what-the-next-one-keeps
  ;; scrolled 300 px: kept by the next board (preserve scroll), the one
  ;; that leaves is where it was; else it leaves 300 px further up
  (let [state    (navigating-state)
        from     (uuid/custom 5 1)
        to       (uuid/custom 5 2)
        activate @#'viewer-shapes/activate-interaction
        shift    (fn [preserve?]
                   (let [emitted (atom [])]
                     (with-redefs [dom/get-element    (mock/stub (fn [_] #js {}))
                                   dom/get-scroll-pos (mock/stub (fn [_] 300))
                                   ;; called with two events: its variadic arity
                                   st/emit!           (fn
                                                        ([] nil)
                                                        ([event] (swap! emitted conj event))
                                                        ([event & more] (swap! emitted into (cons event more))))]
                       (activate {:action-type :navigate :destination to :animation dissolve
                                  :preserve-scroll preserve?}
                                 nil nil nil {} nil))
                     (let [after (reduce #(ptk/update %2 %1) state @emitted)]
                       [(get-in after [:viewer-local :nav-scroll])
                        (get-in after [:viewer-animations from :nav-shift])])))]
    (t/is (= [300 0] (shift true)) "the next one as far scrolled: no shift")
    (t/is (= [0 300] (shift false)) "the next one at its top: the one that leaves 300 px")))

;; --- Scroll of containers (Penpot Motion, see `app.main.data.viewer.scroll`)

(t/deftest the-containers-scroll-for-the-board-shown
  (let [board (uuid/custom 1 2)
        other (uuid/custom 1 3)
        list  (uuid/custom 1 4)
        chips (uuid/custom 1 5)
        s1    (ptk/update (dv/scroll-container board list [0 100] [0 0]) {:viewer-local {:zoom 1}})
        s2    (ptk/update (dv/scroll-container board chips [20 0] [0 -8]) s1)
        s3    (ptk/update (dv/scroll-container other list [0 10] [0 0]) s2)]
    (t/is (= {:board-id board :containers {list {:offset [0 100] :past [0 0]}}}
             (get-in s1 [:viewer-local :scroll])))
    (t/is (= {:offset [20 0] :past [0 -8]} (get-in s2 [:viewer-local :scroll :containers chips])))
    (t/is (= {list {:offset [0 10] :past [0 0]}} (get-in s3 [:viewer-local :scroll :containers]))
          "another board forgets them")
    (t/is (nil? (get-in (ptk/update (dv/reset-container-scroll) s2) [:viewer-local :scroll])))
    (t/is (= {:zoom 1} (dv/steady-local (assoc (:viewer-local s2) :timeline {:time 3})))
          "what changes at each frame is left out of what renders the view mode")))

(t/deftest an-overlay-opens-with-its-containers-at-rest
  (let [board   (uuid/custom 1 2)
        overlay (uuid/custom 1 6)
        inner   (uuid/custom 1 7)
        list    (uuid/custom 1 4)
        frame   {:id overlay :type :frame :parent-id uuid/zero :frame-id uuid/zero :shapes [inner]}
        objects {overlay frame
                 inner   {:id inner :type :frame :parent-id overlay :frame-id overlay :shapes []}}
        state   {:route {:params {:query {:page-id (str page-id)}}
                         :query-params {:page-id (str page-id)}}
                 :viewer {:pages {page-id {:objects objects :all-frames [frame]}}}
                 :viewer-local {:scroll {:board-id board
                                         :containers {inner {:offset [0 50] :past [0 0]}
                                                      list  {:offset [0 100] :past [0 0]}}}}}
        opened  (ptk/update (dv/open-overlay overlay (gpt/point 0 0) nil false false nil false :screen) state)]
    (t/is (= 1 (count (:viewer-overlays opened))))
    (t/is (= {list {:offset [0 100] :past [0 0]}} (get-in opened [:viewer-local :scroll :containers]))
          "the screen's list stays scrolled")))

(defn- minimal-bundle
  [page-ids]
  {:file {:id (uuid/custom 2 2)
          :data {:pages (vec page-ids)
                 :pages-index (into {} (map (fn [id] [id {:objects {}}])) page-ids)}}
   :project {}
   :team {:features []}
   :share-links []
   :libraries []
   :users []
   :permissions {}
   :thumbnails {}})

(defn- route-without-page-id
  []
  (let [query {:file-id (str (uuid/custom 2 2)) :section "interactions" :index "0"}]
    {:route {:params {:query query} :query-params query}}))

(t/deftest ^:async initialize-without-page-id-fetches-the-bundle
  ;; The viewer route passes `:page-id nil` when the URL has none; the
  ;; params check used to reject it before any fetch.
  (let [events (await (watch-events (dv/initialize {:file-id (uuid/custom 2 2)
                                                    :page-id nil
                                                    :share-id nil})
                                    {}))]
    ;; then the device of the view mode goes in the URL (Penpot Motion)
    (t/is (= [::dv/fetch-bundle ::dv/update-device-querystring]
             (map ptk/type (remove nil? events))))))

(t/deftest ^:async bundle-fetched-without-page-id-names-the-first-page
  (t/testing "the route is replaced by one naming the first page"
    (let [first-page (uuid/custom 3 1)
          events     (await (watch-events (dv/bundle-fetched
                                           (minimal-bundle [first-page (uuid/custom 3 2)]))
                                          (route-without-page-id)))
          {:keys [id params options]} (some-> (first events) deref)]
      (t/is (= 1 (count events)))
      (t/is (= :viewer id))
      (t/is (= first-page (:page-id params)))
      (t/is (= "interactions" (:section params)))
      (t/is (true? (::rt/replace options)))))

  (t/testing "a file without pages keeps the route"
    (let [events      (await (watch-events (dv/bundle-fetched (minimal-bundle []))
                                           (route-without-page-id)))
          navigations (filter #(= :app.main.router/navigate (ptk/type %)) events)]
      (t/is (empty? navigations)))))

;; --- Frame navigation ------------------------------------------------------
;; The viewer arrows emit `close-thread` and a navigation to the next or
;; previous index, and nothing at the ends of the sequence.

(t/deftest ^:async select-next-frame-navigates-to-the-next-frame
  (let [events (await (watch-events dv/select-next-frame
                                    (base-state {:frames [{} {} {}] :index 1})))
        {:keys [id params]} (some-> (second events) deref)]
    (t/is (= 2 (count events)))
    (t/is (= :app.main.data.comments/close-comment-thread (ptk/type (first events))))
    (t/is (= :viewer id))
    (t/is (= 2 (:index params)))
    (t/is (= (str page-id) (:page-id params)))))

(t/deftest ^:async select-next-frame-stays-on-the-last-frame
  (t/is (empty? (await (watch-events dv/select-next-frame
                                     (base-state {:frames [{} {} {}] :index 2}))))))

(t/deftest ^:async select-prev-frame-navigates-to-the-previous-frame
  (let [events (await (watch-events dv/select-prev-frame
                                    (base-state {:frames [{} {} {}] :index 1})))
        {:keys [id params]} (some-> (second events) deref)]
    (t/is (= 2 (count events)))
    (t/is (= :app.main.data.comments/close-comment-thread (ptk/type (first events))))
    (t/is (= :viewer id))
    (t/is (= 0 (:index params)))
    (t/is (= (str page-id) (:page-id params)))))

(t/deftest ^:async select-prev-frame-stays-on-the-first-frame
  (t/is (empty? (await (watch-events dv/select-prev-frame
                                     (base-state {:frames [{} {} {}] :index 0}))))))
