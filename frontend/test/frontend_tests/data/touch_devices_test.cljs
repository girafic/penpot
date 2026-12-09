;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.touch-devices-test
  "Penpot on phones and tablets: what kind of screen it is, the view
  mode as wide as a phone, its link from the workspace, the view mode
  that follows the board selected in the workspace, and fingers on the
  canvas, and a dashboard and a view mode light enough for a phone."
  (:require
   [app.common.geom.point :as gpt]
   [app.common.time :as ct]
   [app.common.uuid :as uuid]
   [app.main.data.viewer :as dv]
   [app.main.data.viewer.follow :as dvf]
   [app.main.data.workspace.path :as drp]
   [app.main.data.workspace.phone :as dwph]
   [app.main.data.workspace.touch :as dwt]
   [app.main.data.workspace.undo :as dwu]
   [app.main.render-viewer-wasm :as rwv]
   [app.main.store :as st]
   [app.main.ui.dashboard.grid :as grid]
   [app.main.ui.ds.tooltip.tooltip :as tooltip]
   [app.main.ui.workspace.phone-link :as phone-link]
   [app.main.ui.workspace.touch-bar :as touch-bar]
   [app.main.ui.workspace.viewport.guides :as guides]
   [app.main.ui.workspace.viewport.selection :as selection]
   [app.main.ui.workspace.viewport.touch :as vtouch]
   [app.util.dom.dnd :as dnd]
   [app.util.keyboard :as kbd]
   [app.util.mouse :as mse]
   [app.util.touch :as touch]
   [app.util.touch-drag :as tdrag]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [okulary.core :as l]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(def ^:private page-id (uuid/next))
(def ^:private board-a (uuid/next))
(def ^:private board-b (uuid/next))
(def ^:private other-page (uuid/next))
(def ^:private board-c (uuid/next))

(defn- viewer-state
  "The view mode of a page of two boards, B listed first, at `index`; a
  page of its own lists C."
  [index]
  {:route {:params {:query (cond-> {:page-id (str page-id)}
                             (some? index) (assoc :index (str index)))}}
   :viewer {:pages {page-id {:frames [{:id board-b :selrect {:width 780}}
                                      {:id board-a :selrect {:width 390}}]}
                    other-page {:frames [{:id board-c :selrect {:width 390}}]}}}})

(t/deftest phone-screens
  (t/is (true? (touch/phone-screen? 393 852 true)) "an iPhone")
  (t/is (true? (touch/phone-screen? 852 393 true)) "an iPhone held across")
  (t/is (false? (touch/phone-screen? 744 1133 true)) "an iPad mini is a tablet")
  (t/is (false? (touch/phone-screen? 393 852 false)) "not touched: no phone")
  (t/is (false? (touch/phone-screen? nil nil true)) "no screen"))

(t/deftest tablet-screens
  (t/is (true? (touch/tablet-screen? 744 1133 true)) "an iPad mini")
  (t/is (true? (touch/tablet-screen? 1366 1024 true)) "a 13-inch iPad held across")
  (t/is (false? (touch/tablet-screen? 393 852 true)) "a phone")
  (t/is (false? (touch/tablet-screen? 1920 1080 false))
        "a computer, with a touch screen or not: its main pointer is no finger")
  (t/is (false? (touch/tablet-screen? nil nil true)) "no screen"))

(t/deftest compact-workspaces
  (t/testing "a tablet's window too narrow for both sidebars and a canvas"
    (t/is (true? (touch/compact-workspace? 744 true false)) "an iPad mini upright")
    (t/is (true? (touch/compact-workspace? 820 true false)) "an iPad Air upright")
    (t/is (true? (touch/compact-workspace? 834 true false)) "an iPad Pro 11 upright")
    (t/is (true? (touch/compact-workspace? 1133 true false)) "an iPad mini held across"))
  (t/testing "a tablet's window wide enough"
    (t/is (false? (touch/compact-workspace? 1180 true false)) "an iPad Air held across")
    (t/is (false? (touch/compact-workspace? 1366 true false)) "a 13-inch iPad held across"))
  (t/is (false? (touch/compact-workspace? 1000 false false))
        "a computer in a narrow window, also one with a touch screen")
  (t/is (false? (touch/compact-workspace? 980 true true))
        "a phone keeps the workspace of a desktop page")
  (t/is (false? (touch/compact-workspace? nil true false)) "no window"))

(t/deftest narrow-dashboards
  (t/is (true? (touch/narrow-dashboard? 744 true false)) "an iPad mini upright")
  (t/is (true? (touch/narrow-dashboard? 834 true false)) "an iPad Pro 11 upright")
  (t/is (false? (touch/narrow-dashboard? 1024 true false)) "an iPad held across")
  (t/is (false? (touch/narrow-dashboard? 700 false false)) "a computer in a narrow window")
  (t/is (false? (touch/narrow-dashboard? 393 true true)) "a phone lays it out for itself"))

(t/deftest a-press-that-acted-has-no-click
  ;; a finger on a hotspot of the view mode: the board changes as it
  ;; lifts, and the click Safari sends 0.6 to 1.5 s later landed on the
  ;; next board, showing its hotspots as for a click on none
  (let [swallowed (atom [])
        event     (fn [type] #js {:type type
                                  :preventDefault #(swap! swallowed conj type)
                                  :stopPropagation (fn [])})
        lift!     #(#'touch/on-lift-click (event %))]
    (touch/press-acted!)
    (lift! "mouseup")
    (lift! "click")
    (lift! "click")
    (t/is (= ["click"] @swallowed) "its click is none, once; its mouse goes on")
    (reset! swallowed [])
    (touch/press-acted!)
    (#'touch/on-press-down #js {:pointerType "mouse"})
    (lift! "click")
    (t/is (empty? @swallowed) "a new press clicks again")))

(t/deftest viewport-tags
  (t/is (= "width=device-width, initial-scale=1, viewport-fit=cover"
           (touch/viewport-content :viewer true true)
           (touch/viewport-content :viewer false false))
        "the view mode is as wide as the device, under its notch")
  (t/is (nil? (touch/viewport-content :workspace true true))
        "a phone keeps the workspace as wide as a desktop page")
  (t/is (= "width=device-width, initial-scale=1, viewport-fit=cover"
           (touch/viewport-content :dashboard-recent true true)
           (touch/viewport-content :dashboard-files true true)
           (touch/viewport-content :settings-profile true true))
        "a phone lays the dashboard and the settings out at its own width")
  (t/is (= "width=device-width, initial-scale=1, viewport-fit=cover"
           (touch/viewport-content :auth-login true true)
           (touch/viewport-content :auth-register-validate true true)
           (touch/viewport-content :auth-recovery true true)
           (touch/viewport-content :auth-verify-token true true))
        "and so the pages of login and sign-up")
  (t/is (= "width=device-width, initial-scale=1"
           (touch/viewport-content :workspace false true)
           (touch/viewport-content :dashboard-recent false true))
        "a tablet lays Penpot out at its own width")
  (t/is (nil? (touch/viewport-content :workspace false false)) "a desktop has no tag"))

(t/deftest phone-layouts
  (t/testing "a phone lays the view mode and the pages of its own out at its width"
    (doseq [screen [:viewer :dashboard-recent :settings-profile :auth-login :auth-verify-token]]
      (t/is (true? (touch/phone-layout? screen true)) (str "screen: " screen))))
  (t/testing "it keeps the workspace and a route it does not know as wide as a desktop page"
    (doseq [screen [:workspace :frame-preview nil]]
      (t/is (false? (touch/phone-layout? screen true)) (str "screen: " screen))))
  (t/testing "nothing is a phone's layout off a phone"
    (doseq [screen [:viewer :dashboard-recent :auth-login :workspace]]
      (t/is (false? (touch/phone-layout? screen false)) (str "screen: " screen)))))

(t/deftest phone-links
  (let [file-id (uuid/next)
        url     (phone-link/link "https://pc.example:3449/" file-id page-id board-a)]
    (t/is (= (str "https://pc.example:3449/?screen=viewer&file-id=" file-id
                  "&page-id=" page-id "&section=interactions&frame-id=" board-a
                  "&follow=true")
             url))
    (t/is (not (re-find #"frame-id" (phone-link/link "/" file-id page-id nil)))
          "without a board selected, the page")
    (t/is (phone-link/local-host? "localhost"))
    (t/is (phone-link/local-host? "127.0.0.1"))
    (t/is (not (phone-link/local-host? "studio-mac.tail1234.ts.net")))))

(t/deftest qr-modules
  (t/is (= "M0 0h1v1h-1zM1 1h1v1h-1z"
           (phone-link/qr-path [[true false] [false true]]))))

(t/deftest width-zoom
  (let [state (-> (viewer-state 1)
                  (assoc :viewer-local {:viewport-size {:width 393 :height 852}}))
        zoomed (ptk/update dv/zoom-to-width state)]
    (t/is (= (/ 393 390) (get-in zoomed [:viewer-local :zoom])) "board A as wide as the screen")
    (t/is (= :width (get-in zoomed [:viewer-local :zoom-type]))))
  (let [zoomed (ptk/update dv/zoom-to-width (assoc (viewer-state 0) :viewer-local {:zoom 1}))]
    (t/is (= 1 (get-in zoomed [:viewer-local :zoom])) "no size yet: the zoom it had")
    (t/is (= :width (get-in zoomed [:viewer-local :zoom-type])) "to fit once it has its size")))

(t/deftest follow-steps
  (t/is (dvf/follow? {:follow "true"}))
  (t/is (not (dvf/follow? {})))
  (t/is (= [:frame board-a] (dvf/board-step (viewer-state 0) page-id board-a))
        "another board of the page shown")
  (t/is (= [:frame board-b] (dvf/board-step (viewer-state nil) page-id board-b))
        "no index in the route yet: it goes there")
  (t/is (nil? (dvf/board-step (viewer-state 1) page-id board-a)) "shown already")
  (t/is (= [:page other-page 0] (dvf/board-step (viewer-state 0) other-page board-c))
        "a board of another page")
  (t/is (nil? (dvf/board-step (viewer-state 0) page-id (uuid/next))) "not listed"))

(t/deftest follow-pending-board
  (let [unknown (uuid/next)
        waiting (ptk/update (dvf/go-to-board page-id unknown) (viewer-state 0))]
    (t/is (= [page-id unknown] (get-in waiting [:viewer-local ::dvf/pending]))
          "a board not listed yet is kept")
    (t/is (nil? (get-in (ptk/update (dvf/go-to-board page-id board-a) waiting)
                        [:viewer-local ::dvf/pending]))
          "a board listed takes its place")))

(t/deftest follow-messages
  (let [file-id (uuid/next)]
    (t/is (= {:type :broadcast :event :viewer-follow :file-id file-id}
             (dvf/hello-message file-id)))
    (t/is (= {:type :broadcast :event :workspace-board :file-id file-id
              :page-id page-id :frame-id board-a}
             (dvf/board-message file-id page-id board-a)))))

(t/deftest workspace-followed
  (let [file-id (uuid/next)
        now     (inst-ms (ct/now))
        state   {:current-file-id file-id
                 :workspace-local {::dwph/told [page-id board-a]}}
        heard   (ptk/update (dwph/view-mode-heard {:file-id file-id}) state)]
    (t/is (dwph/followed? heard now) "followed once it heard the view mode")
    (t/is (not (dwph/followed? heard (+ now dvf/followed-ms 1000))) "for a while")
    (t/is (nil? (get-in heard [:workspace-local ::dwph/told]))
          "a view mode that starts gets the board selected again")
    (t/is (= state (ptk/update (dwph/view-mode-heard {:file-id (uuid/next)}) state))
          "the view mode of another file")
    (let [told (ptk/update (dwph/board-selected page-id board-b) heard)]
      (t/is (= [page-id board-b] (get-in told [:workspace-local ::dwph/told])))
      (t/is (= told (ptk/update (dwph/board-selected page-id board-b) told))
            "told once"))
    (t/is (= state (ptk/update (dwph/board-selected page-id board-b) state))
          "nothing told while no view mode follows")))

(t/deftest finger-gestures
  (t/is (= (gpt/point 5 10) (touch/middle [(gpt/point 0 0) (gpt/point 10 20)])))
  (let [{:keys [dx dy scale middle]} (touch/pinch-step [(gpt/point 0 0) (gpt/point 100 0)]
                                                       [(gpt/point 10 5) (gpt/point 210 5)])]
    (t/is (= [60 5] [dx dy]) "their middle moved")
    (t/is (= 2 scale) "twice as far apart")
    (t/is (= (gpt/point 110 5) middle)))
  (t/is (= 1 (:scale (touch/pinch-step [(gpt/point 0 0) (gpt/point 0 0)]
                                       [(gpt/point 0 0) (gpt/point 10 0)])))
        "no spread from fingers at one point")
  (let [{:keys [x y center]} (touch/view-step {:x 100 :y 50} 2 20 10 (gpt/point 40 30))]
    (t/is (= [90 45] [x y]) "the canvas follows the fingers")
    (t/is (= (gpt/point 110 60) center) "it zooms about the point under them")))

(t/deftest fingers-pan-with-a-pen
  (let [pen @touch/pen-seen
        pan @touch/fingers-pan]
    (try
      (reset! touch/pen-seen false)
      (reset! touch/fingers-pan true)
      (t/is (not (touch/fingers-pan?)) "no pen used: a finger uses the tool")
      (reset! touch/pen-seen true)
      (t/is (touch/fingers-pan?) "a pen used: a finger moves the canvas")
      (reset! touch/fingers-pan false)
      (t/is (not (touch/fingers-pan?)) "unless turned off")
      (finally
        (reset! touch/pen-seen pen)
        (reset! touch/fingers-pan pan)))))

(t/deftest a-press-given-late-says-whether-the-finger-lifted
  ;; the tap of a finger on the selection over a guide: the canvas gives
  ;; the press to the selection once the finger lifted, its release to its
  ;; tool, not to the page: what waits for a release (the drag of a
  ;; guide) takes it for a tap
  (thd/with-dom
    (fn [{:keys [document window]}]
      (let [target (.createElement document "div")
            seen   (atom [])
            saved  (unchecked-get js/globalThis "PointerEvent")
            native (js/MouseEvent. "pointerdown" #js {:bubbles true})]
        ;; jsdom has no pointer events: a mouse event as one
        (unchecked-set js/globalThis "PointerEvent" (.-MouseEvent window))
        (try
          (.appendChild (.-body document) target)
          (.dispatchEvent target native)
          (.addEventListener target "pointerdown" #(swap! seen conj (vtouch/lifted-replay? %)))
          (#'vtouch/replay! #js {:nativeEvent native} true)
          (#'vtouch/replay! #js {:nativeEvent native} false)
          (t/is (= [true false] @seen) "lifted, a tap; held, the release comes still")
          (t/is (not (vtouch/lifted-replay? native)) "the press as it came is none")
          (t/is (false? (#'vtouch/replay! #js {:nativeEvent native} true)) "none took it: the tool hears the rest")
          (.addEventListener target "pointerdown" #(vtouch/take-replay! %))
          (t/is (true? (#'vtouch/replay! #js {:nativeEvent native} true))
                "a guide took it: the tool of the canvas hears neither its release nor its click")
          (vtouch/take-replay! native)
          (t/is (nil? (.-penpotTaken native)) "the press as it came is not given")
          (finally
            (if (some? saved)
              (unchecked-set js/globalThis "PointerEvent" saved)
              (js-delete js/globalThis "PointerEvent"))))))))

(t/deftest a-finger-held-on-a-part-opens-its-menu
  ;; held on the title of a board or a handle of the selection (a part
  ;; with its own handler): the canvas sends a right click there, where
  ;; the finger is; a title opens the menu of its board and keeps it from
  ;; the canvas, a handle has none and lets it come up to the canvas,
  ;; which knows it held (it opens the menu of the selection then)
  (thd/with-dom
    (fn [{:keys [document window]}]
      (let [canvas (.createElement document "div")
            title  (.createElement document "div")
            handle (.createElement document "div")
            seen   (atom [])
            saved  (unchecked-get js/globalThis "MouseEvent")
            press  (fn [target]
                     (let [e (js/MouseEvent. "pointerdown" #js {:bubbles true :clientX 120 :clientY 340})]
                       (.dispatchEvent target e)
                       #js {:nativeEvent e}))]
        (unchecked-set js/globalThis "MouseEvent" (.-MouseEvent window))
        (try
          (.appendChild canvas title)
          (.appendChild canvas handle)
          (.appendChild (.-body document) canvas)
          (.addEventListener title "contextmenu" (fn [e] (swap! seen conj [:title (.-clientX e) (.-clientY e)]) (.stopPropagation e)))
          (.addEventListener canvas "contextmenu" (fn [e] (swap! seen conj [:canvas (#'vtouch/held-menu? e)])))
          (#'vtouch/menu-on-part! (press title))
          (t/is (= [[:title 120 340]] @seen) "the title opens its menu where the finger is, the canvas hears none")
          (reset! seen [])
          (#'vtouch/menu-on-part! (press handle))
          (t/is (= [[:canvas true]] @seen) "a handle has none: up at the canvas, which knows a finger held")
          (t/is (not (#'vtouch/held-menu? (js/MouseEvent. "contextmenu"))) "a right click is none")
          (finally
            (if (some? saved)
              (unchecked-set js/globalThis "MouseEvent" saved)
              (js-delete js/globalThis "MouseEvent"))))))))

(t/deftest a-finger-drags-a-number-across-and-scrolls-up-and-down
  ;; a number field dragged: a mouse after 3 px across, as it was; a
  ;; finger after 8 px and mostly across (a tap wobbles, it edits the
  ;; number then), up or down it scrolls the panel and leaves the number
  (t/is (= :drag (touch/scrub-start "mouse" 3 10)) "a mouse, 3 px across, however far up")
  (t/is (nil? (touch/scrub-start "mouse" 2 0)))
  (t/is (nil? (touch/scrub-start "touch" 5 2)) "a tap of a finger that wobbled 5 px edits the number")
  (t/is (= :drag (touch/scrub-start "touch" 9 3)) "a finger 9 px across")
  (t/is (= :drag (touch/scrub-start "pen" -12 4)) "a pen, the other way")
  (t/is (= :scroll (touch/scrub-start "touch" 4 9)) "a finger up or down scrolls the panel")
  (t/is (= :scroll (touch/scrub-start "touch" 9 10)) "more up than across: it scrolls")
  (t/is (nil? (touch/scrub-start nil 2 0)) "a pointer of no kind is a mouse"))

(t/deftest a-tooltip-shows-for-a-focus-of-the-keyboard-only
  ;; a tap of a finger focuses the button it taps: its tooltip stayed
  ;; there over the touch bar (a mouse shows it as it hovers)
  (t/is (true? (tooltip/keyboard-focus? #js {:matches (fn [_] true)})) "moved there by the keyboard")
  (t/is (false? (tooltip/keyboard-focus? #js {:matches (fn [_] false)})) "a tap or a click")
  (t/is (true? (tooltip/keyboard-focus? #js {:matches (fn [_] (throw (js/Error. "unknown selector")))}))
        "a browser that knows no such focus: as a keyboard's"))

(t/deftest keyboard-room
  (t/is (= 124 (touch/keyboard-lift 700 600 24)) "under the keyboard: up by as much, and a margin")
  (t/is (= 0 (touch/keyboard-lift 500 600 24)) "above it: it stays"))

(t/deftest keyboard-lift-steps
  (t/is (= [0 312] (touch/keyboard-lift-steps 694 [378 150] 312 8))
        "the pages and the layers move up together first: the list stays")
  (t/is (= [308] (touch/keyboard-lift-steps 694 [378] 400 8))
        "a list alone no further than where it shows the field still")
  (t/is (= [0 142] (touch/keyboard-lift-steps 300 [250 150] 200 8))
        "nor the panel: the field under the keyboard rather than out of sight")
  (t/is (= [0 0] (touch/keyboard-lift-steps 694 [378 150] 0 8)) "above it: none")
  (t/is (= [] (touch/keyboard-lift-steps 694 [] 100 8)) "nothing scrolls it"))

(defn- fake-box!
  "`node` as it would be laid out (jsdom lays nothing out): where it is
  on the screen, how high it shows and how much it holds, which grows
  by the room the keyboard gives it; its scrolls go to `scrolled` under
  `k`."
  [^js node {:keys [top bottom client content]} scrolled k]
  (let [room    #(or (some-> (.. node -dataset -keyboardRoom) js/parseFloat) 0)
        define! (fn [prop get] (js/Object.defineProperty node prop #js {:get get :configurable true}))]
    (set! (.. node -style -overflowY) "auto")
    (set! (.-getBoundingClientRect node) (fn [] #js {:top top :bottom bottom}))
    (define! "clientHeight" (fn [] client))
    (define! "scrollHeight" (fn [] (max client (+ content (room)))))
    (define! "scrollTop" (fn [] 0))
    (set! (.-scrollBy node) (fn [_ y] (swap! scrolled conj [k y])))
    node))

(t/deftest a-field-above-the-keyboard
  (thd/with-dom
    (fn [{:keys [document]}]
      (let [scrolled (atom [])
            list     (fake-box! (.createElement document "div")
                                {:top 100 :bottom 760 :client 660 :content 400} scrolled :list)
            field    (.createElement document "input")]
        (set! (.-getBoundingClientRect field) (fn [] #js {:top 694 :bottom 722}))
        (.appendChild list field)
        (.appendChild (.-body document) list)
        (#'touch-bar/lift-field! field 300)
        (t/is (= [[:list 300]] @scrolled) "what holds it scrolls it up as far as the keyboard covers it")
        (t/is (= "560px" (.. list -style -paddingBlockEnd))
              "with the room below it that it lacked: it holds less than it shows")
        (#'touch-bar/drop-keyboard-room!)
        (t/is (= "" (.. list -style -paddingBlockEnd)) "the keyboard gone, the room goes")
        (t/is (nil? (.getAttribute list "data-keyboard-room")))))))

(t/deftest the-pages-and-the-layers-move-up-above-the-keyboard
  ;; an iPad across: the keyboard covers 400 px of the 768, the list of
  ;; the layers begins at 378 below the pages: as it alone scrolls, the
  ;; layer renamed shows in the 60 px of it above the keyboard at most
  (let [height (unchecked-get js/globalThis "innerHeight")]
    (unchecked-set js/globalThis "innerHeight" 768)
    (try
      (thd/with-dom
        (fn [{:keys [document]}]
          (let [scrolled (atom [])
                panel    (fake-box! (.createElement document "article")
                                    {:top 150 :bottom 760 :client 610 :content 610} scrolled :panel)
                list     (fake-box! (.createElement document "div")
                                    {:top 378 :bottom 760 :client 382 :content 300} scrolled :list)
                field    (.createElement document "input")
                room     #(.getPropertyValue (.-style panel) "--keyboard-room")]
            (.setAttribute panel "data-keyboard-scroll" "true")
            (set! (.-getBoundingClientRect field) (fn [] #js {:top 694 :bottom 722}))
            (.appendChild list field)
            (.appendChild panel list)
            (.appendChild (.-body document) panel)
            (.focus field)
            (#'touch-bar/keep-edited-visible! #js {:offsetTop 0 :height 368})
            (t/is (= "392px" (room)) "room for a finger to scroll them up as far as the keyboard covers them")
            (t/is (= [[:panel 378]] @scrolled) "they move up together: the field above the keyboard, the list stays")
            (t/is (= "" (.. list -style -paddingBlockEnd)))
            (#'touch-bar/keep-edited-visible! #js {:offsetTop 0 :height 768})
            (t/is (= "" (room)) "the keyboard gone, the room goes")
            (t/is (nil? (.getAttribute panel "data-keyboard-room"))))))
      (finally
        (if (some? height)
          (unchecked-set js/globalThis "innerHeight" height)
          (js-delete js/globalThis "innerHeight"))))))

(t/deftest the-keyboard-follows-the-page-scrolled-back
  ;; iPadOS scrolls the page up under its keyboard as it opens (`resize`,
  ;; the page less high meanwhile) and back as the page asks: only
  ;; `scroll` comes then, with the part of the page the keyboard leaves
  ;; (real iPad, 11-18: a layer renamed stayed under it)
  (let [saved-vv   (unchecked-get js/globalThis "visualViewport")
        saved-h    (unchecked-get js/globalThis "innerHeight")
        ;; of Node, as the viewport: those of jsdom do not mix with them
        node-event js/Event
        vv         (js/EventTarget.)
        inset      #(.getPropertyValue (.. ^js % -documentElement -style) "--keyboard-inset")]
    (unchecked-set js/globalThis "innerHeight" 764)
    (unchecked-set js/globalThis "visualViewport" vv)
    (try
      (thd/with-dom
        (fn [{:keys [root document]}]
          (with-redefs [touch/touch-ui (l/atom true)]
            (thd/render! root (mf/element touch-bar/touch-bar* #js {:compact false}))
            (set! (.-offsetTop vv) 0)
            (set! (.-height vv) 356)
            (thd/act #(.dispatchEvent vv (new node-event "scroll")))
            (t/is (= "408px" (inset document)) "the page back under the keyboard: it is seen")
            (set! (.-height vv) 764)
            (thd/act #(.dispatchEvent vv (new node-event "resize")))
            (t/is (= "" (inset document)) "the keyboard gone"))))
      (finally
        (if (some? saved-vv)
          (unchecked-set js/globalThis "visualViewport" saved-vv)
          (js-delete js/globalThis "visualViewport"))
        (if (some? saved-h)
          (unchecked-set js/globalThis "innerHeight" saved-h)
          (js-delete js/globalThis "innerHeight"))))))

(t/deftest a-dragged-bar-keeps-above-the-keyboard
  ;; a fixed element takes its place from the window, which an iPad keeps
  ;; as high with its keyboard up: the bar is placed on the window, the
  ;; part the keyboard covers kept clear (it showed 0.9 of the window
  ;; down, under the keyboard)
  (t/is (= {:bottom 408} (touch-bar/keyboard-insets 764 #js {:offsetTop 0 :height 356})))
  (t/is (= {:bottom 0} (touch-bar/keyboard-insets 498 #js {:offsetTop 266 :height 356}))
        "the page still scrolled up under it: nothing known yet")
  (t/is (= {:bottom 0} (touch-bar/keyboard-insets 764 nil)) "no visual viewport")
  (let [place (touch/kept-floating-place {:x 0.5 :y 0.9} 442 60 {:width 1112 :height 764} {:bottom 408})
        top   (- (* (:y place) 764) 30)]
    (t/is (<= (+ top 60) (- 356 8)) "above the keyboard, 8 px clear of it")
    (t/is (= 0.5 (:x place)) "where it was across"))
  (t/is (= {:x 0.5 :y 0.9}
           (update (touch/kept-floating-place {:x 0.5 :y 0.9} 442 60 {:width 1112 :height 764} {:bottom 0})
                   :y #(/ (js/Math.round (* % 1000)) 1000)))
        "the keyboard gone: where it was dropped"))

(t/deftest the-keyboard-opens-as-the-touch-ends
  ;; iOS opens it only for a field focused while it handles the touch:
  ;; a hidden one takes the focus then, the editor of the text after it
  (thd/with-dom
    (fn [{:keys [document]}]
      (touch/prime-keyboard!)
      (let [field (.-activeElement document)]
        (t/is (= "TEXTAREA" (.-tagName field)) "a field has the focus")
        (t/is (= "16px" (.. field -style -fontSize)) "no smaller font: Safari would zoom in for it")
        (t/is (= "fixed" (.. field -style -position)) "in view: nothing scrolls to it")
        (t/is (= "true" (.getAttribute field "aria-hidden")))
        (touch/prime-keyboard!)
        (t/is (identical? field (.-activeElement document)) "the same field the next time")))))

(t/deftest keyboard-field-keeps-its-focus-through-the-mouse-of-the-touch
  ;; iOS sends a mousedown after the touch ends: on the canvas, it would
  ;; move the focus to nothing and close the keyboard before the editor
  ;; takes it
  (thd/with-dom
    (fn [{:keys [document window]}]
      (touch/prime-keyboard!)
      (let [field (.-activeElement document)
            down  (fn [] (let [event (new (.-MouseEvent window) "mousedown" #js {:bubbles true :cancelable true})]
                           (.dispatchEvent (.-body document) event)
                           event))]
        (t/is (true? (.-defaultPrevented (down))) "the mousedown of the touch moves no focus")
        (t/is (identical? field (.-activeElement document)))
        (t/is (false? (.-defaultPrevented (down))) "the next one is a press of its own")))))

(def ^:private on-pointer-down @#'touch/on-pointer-down)

(t/deftest a-mouse-on-a-computer-without-touch-drops-the-touch-ui
  ;; a browser that emulated a tablet (a finger used) and then no more:
  ;; the touch bar and the large handles go with the first mouse press
  (thd/with-dom
    (fn [_]
      (with-redefs [touch/touch-ui (atom true)
                    touch/touch-device? (constantly true)]
        (on-pointer-down #js {:pointerType "mouse"})
        (t/is (true? (touch/touch-ui?)) "a tablet with a trackpad keeps them"))
      (with-redefs [touch/touch-ui (atom true)
                    touch/touch-device? (constantly false)]
        (on-pointer-down #js {:pointerType "mouse"})
        (t/is (false? (touch/touch-ui?)) "a computer without a touch screen drops them")
        (on-pointer-down #js {:pointerType "touch"})
        (t/is (true? (touch/touch-ui?)) "a finger again brings them back")))))

(t/deftest what-a-guide-takes-the-tool-hears-none-of
  ;; a guide tapped by a finger took its press as the canvas gave it late:
  ;; the tool heard its release and its click, and selected the board
  ;; under it, which the Delete key of the touch bar then removed
  (t/is (= :tool (vtouch/tool-hears :up {})))
  (t/is (= :none (vtouch/tool-hears :up {:taken? true})) "no release of a finger a guide took")
  (t/is (= :wait (vtouch/tool-hears :click {:tapping? true})) "a click before its tap waits for it")
  (t/is (= :none (vtouch/tool-hears :click {:taken? true})) "no click of it")
  (t/is (= :tool (vtouch/tool-hears :click {})))
  (t/is (= :none (vtouch/tool-hears :menu {:taken? true :other? true})) "no menu over a guide picked")
  (t/is (= :part (vtouch/tool-hears :menu {:other? true})) "a title or a handle opens its own")
  (t/is (= :tool (vtouch/tool-hears :menu {}))))

(t/deftest a-guide-takes-the-press-of-a-finger-and-is-picked-by-a-tap
  (t/is (= #{:take :drag} (guides/guide-press true true false))
        "the press the canvas gave late, the finger still down: the guide takes it and drags")
  (t/is (= #{:take :pick} (guides/guide-press true true true))
        "a tap, its release gone: picked, nothing drags")
  (t/is (= #{:drag} (guides/guide-press true false false)) "a mouse drags it")
  (t/is (= #{} (guides/guide-press false true true)) "off a guide, nothing")
  (t/is (every? guides/picks-guide? ["touch" "pen"]) "a finger or a pen picks it, letting the shapes go")
  (t/is (not (guides/picks-guide? "mouse")) "a mouse's click leaves the hover for a double click"))

(def ^:private calculate-handlers @#'selection/calculate-handlers)

(t/deftest handles-outside-the-shape-for-a-finger
  ;; a finger that means to move a shape grabbed its handles, which take
  ;; much of it inside at the size a finger needs: they go outside it
  (let [aligns (fn [touch?]
                 (with-redefs [touch/touch-ui (atom touch?)]
                   (->> (calculate-handlers {:x 0 :y 0 :width 200 :height 120} {:type :rect} 1 false false false)
                        (keep #(some-> (.-props %) (.-align)))
                        (set))))]
    (t/is (= #{:inside} (aligns false)) "a mouse keeps them on the edges of a shape this large")
    (t/is (= #{:outside} (aligns true)) "a finger finds them outside")))

(t/deftest the-name-of-a-board-stays-free-for-a-finger
  ;; outside a board on the page its top side lay over its name: a
  ;; finger's second tap of a double tap, after the first selected the
  ;; board, resized it instead of renaming it (iPad, 11-18), and the
  ;; button at the end of the name that plays an animated board took no
  ;; tap; the corners resize it still
  (let [handles (fn [touch? titled?]
                  (with-redefs [touch/touch-ui (atom touch?)]
                    (into #{}
                          (map #(vector (.-type %) (.-position %)))
                          (calculate-handlers {:x 0 :y 0 :width 200 :height 120} {:type :frame} 1 false false titled?))))]
    (t/is (not (contains? (handles true true) [:resize-side :top])) "a finger: no top side under the name")
    (t/is (every? (handles true true) [[:resize-side :bottom] [:resize-side :left] [:resize-side :right]
                                       [:resize-point :top-left] [:resize-point :top-right]])
          "the other sides and the corners stay")
    (t/is (contains? (handles true false) [:resize-side :top]) "a board with no name shown keeps it")
    (t/is (contains? (handles false true) [:resize-side :top]) "a mouse's lies on the edge, under the name")
    (t/testing "a mouse on a small board, its handles outside it, keeps it too"
      (with-redefs [touch/touch-ui (atom false)]
        (t/is (some #(= [:resize-side :top] [(.-type %) (.-position %)])
                    (calculate-handlers {:x 0 :y 0 :width 20 :height 20} {:type :frame} 1 false false true)))))
    (t/testing "a finger on a board turned upside down: its name lies along its local bottom"
      (with-redefs [touch/touch-ui (atom true)]
        (t/is (some #(= [:resize-side :top] [(.-type %) (.-position %)])
                    (calculate-handlers {:x 0 :y 0 :width 200 :height 120} {:type :frame :rotation 180} 1 false false true)))))))

(t/deftest the-names-of-boards-selected-together-stay-free-for-a-finger
  ;; two boards side by side, selected together by a frame: the top side
  ;; of their selection, outside it for a finger, lay over both names,
  ;; and a finger that dragged a name to move them resized them (iPad,
  ;; 11-23)
  (let [board  (fn [y & {:as more}]
                 (merge {:id (uuid/next) :type :frame :frame-id uuid/zero
                         :selrect {:x 0 :y y :width 100 :height 80}}
                        more))
        over?  (fn [& shapes] (selection/name-over-top? shapes 0 20))]
    (t/is (over? (board 0) (board 0)) "side by side: their names lie over the top")
    (t/is (over? (board 0) (board 200)) "one at the top is enough")
    (t/is (over? (board 12)) "a board just below the top: its name reaches up into the side")
    (t/is (not (over? (board 40))) "a board lower down: its name lies in the selection, which moves")
    (t/is (not (over? (board 0 :frame-id (uuid/next)))) "a board in a board shows no name")
    (t/is (not (over? (board 0 :type :rect))) "a shape has none")
    (t/is (not (over? (board 0 :rotation 90))) "a turned board's name lies along another side"))
  (with-redefs [touch/touch-ui (atom true)]
    (t/is (not-any? #(= [:resize-side :top] [(.-type %) (.-position %)])
                    (calculate-handlers {:x 0 :y 0 :width 300 :height 120} {:type :multiple} 1 false false true))
          "so the selection of them has no top side for a finger")))

(defn- emitted-by
  "The events the event `event` emits in `state`, by their types."
  [event state]
  (let [out (atom [])]
    (rx/sub! (ptk/watch event state (rx/empty)) #(swap! out conj (ptk/type %)))
    @out))

(t/deftest the-undo-of-a-finger-follows-what-is-edited
  ;; the undo of the workspace does nothing while a path is edited: its
  ;; keys undo the changes of the path, and so do the keys of the touch
  ;; bar and fingers tapped together
  (let [path-id (uuid/next)
        editing {:workspace-local {:edition path-id
                                   :edit-path {path-id {:selection {:nodes #{}}}}}}]
    (t/is (= [(ptk/type (drp/undo-path))] (emitted-by dwt/undo editing)) "a path in edition")
    (t/is (= [(ptk/type (drp/redo-path))] (emitted-by dwt/redo editing)))
    (t/is (= [(ptk/type dwu/undo)] (emitted-by dwt/undo {:workspace-local {}})) "nothing edited")
    (t/is (= [(ptk/type dwu/redo)] (emitted-by dwt/redo {:workspace-local {}})))))

(t/deftest a-tap-ends-a-drawing-that-listens-late
  ;; a finger's tap gives its press and its lift at once: the drawing
  ;; listens for its end once the worker snapped its first point
  (let [stream  (rx/subject)
        up      (mse/->MouseEvent :up false false false false)
        heard   (mse/heard-drag-stopper stream)
        plain   (mse/drag-stopper stream)
        seen    (fn [ob] (let [out (atom [])] (rx/sub! ob #(swap! out conj %)) @out))]
    (t/is (= [] (seen heard)) "no end yet")
    (rx/push! stream up)
    (t/is (= [up] (seen heard)) "the end that came before it listened")
    (t/is (= [] (seen plain)) "where the plain stopper misses it")
    (rx/push! stream (mse/->MouseEvent :up false false false false))
    (t/is (= [up] (seen heard)) "the first end only")))

(t/deftest touch-keys
  (t/is (= [:shift :alt :meta] (map :latch (touch-bar/modifier-keys true))) "a Mac or an iPad")
  (t/is (= ["⇧" "⌥" "⌘"] (map :label (touch-bar/modifier-keys true))))
  (t/is (= ["shift" "option" "command"] (map :icon (touch-bar/modifier-keys true)))
        "drawn by icons: a sign of a font looks different on each system")
  (t/is (= ["shift" nil nil] (map :icon (touch-bar/modifier-keys false))) "Alt and Ctrl as words")
  (t/is (= [:shift :alt :ctrl] (map :latch (touch-bar/modifier-keys false))) "the others")
  (try
    (kbd/latch! :shift true)
    (t/is (true? (kbd/shift? #js {})) "held from the bar, an event counts it pressed")
    (t/is (false? (kbd/alt? #js {})))
    (kbd/latch! :shift false)
    (t/is (false? (kbd/shift? #js {})) "let go")
    (t/is (true? (kbd/shift? #js {:shiftKey true})) "its key still counts")
    (finally
      (kbd/latch! :shift false))))

(t/deftest the-alt-of-the-bar-shows-the-measures
  ;; as the Alt key of a keyboard does (the shortcut `:show-measure`)
  (let [hold!   @#'touch-bar/hold!
        emitted (atom [])
        shown?  (fn [] (reduce (fn [state event]
                                 (if (satisfies? ptk/UpdateEvent event) (ptk/update event state) state))
                               {} @emitted))]
    (with-redefs [st/emit! (mock/emit-into emitted)]
      (try
        (hold! :alt "Alt" true)
        (t/is (true? (get-in (shown?) [:workspace-global :show-distances?])) "held")
        (hold! :alt "Alt" false)
        (t/is (false? (get-in (shown?) [:workspace-global :show-distances?])) "let go")
        (reset! emitted [])
        (hold! :shift "Shift" true)
        (t/is (nil? (get-in (shown?) [:workspace-global :show-distances?])) "Shift does not")
        (finally
          (kbd/latch! :alt false)
          (kbd/latch! :shift false))))))

(def ^:private render-thumbnail? @#'grid/render-thumbnail?)

(t/deftest dashboard-thumbnails-on-a-phone
  (t/is (true? (render-thumbnail? true true nil false)) "a computer draws a missing thumbnail")
  (t/is (false? (render-thumbnail? true true nil true)) "a phone does not")
  (t/is (false? (render-thumbnail? true true (uuid/next) false)) "nor anyone when it exists")
  (t/is (false? (render-thumbnail? false true nil false)) "nor a viewer of the team")
  (t/is (false? (render-thumbnail? true false nil false)) "nor before the file is in sight"))

(t/deftest view-mode-canvas-pixels-on-a-phone
  (let [close? (fn [a b] (< (abs (- a b)) 0.01))]
    (t/is (= 3 (rwv/canvas-dpr 3 393 852 393 852 true)) "a board of one screen keeps the ratio")
    (t/is (= 3 (rwv/canvas-dpr 3 393 1773 393 852 false)) "anything goes on a computer")
    (t/is (close? 2.08 (rwv/canvas-dpr 3 393 1773 393 852 true))
          "a board of two screens: the pixels of one")
    (t/is (= 1 (rwv/canvas-dpr 3 393 20000 393 852 true)) "never below ratio 1")
    (t/is (= 1 (rwv/canvas-dpr 1 393 1773 393 852 true)) "never above the screen's")))

(t/deftest two-taps-soon-and-near-are-a-double-tap
  (let [tap {:t 1000 :x 100 :y 100}]
    (t/is (touch/double-tap? tap {:t 1200 :x 110 :y 105}))
    (t/is (not (touch/double-tap? tap {:t 1350 :x 100 :y 100})) "too late")
    (t/is (not (touch/double-tap? tap {:t 1100 :x 150 :y 100})) "too far")
    (t/is (not (touch/double-tap? nil tap)))))

(defn- taps-of
  "The taps of fingers after `steps`: `[:down id x y t]`, `[:move id x y]`,
  `[:up id t]`, `[:mouse]` (a mouse came down) or `[:other id]` (a second
  finger came down)."
  [steps]
  (reduce (fn [taps [kind id x y t]]
            (case kind
              :down  (touch/tap-down taps {:id id :x x :y y :tap? true} t)
              :other (touch/tap-down taps {:id id :x 0 :y 0 :tap? false} 0)
              :mouse (touch/tap-down taps {:id 99 :x 0 :y 0 :tap? false} 0)
              :move  (touch/tap-move taps {:id id :x x :y y})
              :up    (touch/tap-up taps {:id id} x)))
          {}
          steps))

(t/deftest two-taps-of-a-finger-make-a-double-click
  (t/is (= {:x 102 :y 101}
           (:double (taps-of [[:down 1 100 100 0] [:up 1 80]
                              [:down 2 102 101 250] [:up 2 330]])))
        "soon and near: where the second came down")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:up 1 80]
                                 [:down 2 100 100 420] [:up 2 500]])))
        "the second too late")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:up 1 80]
                                 [:down 2 140 100 200] [:up 2 280]])))
        "the second too far")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:move 1 120 100] [:up 1 80]
                                 [:down 2 100 100 200] [:up 2 280]])))
        "the first moved: a swipe")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:up 1 600]
                                 [:down 2 100 100 700] [:up 2 780]])))
        "the first held: a long press")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:other 5] [:up 1 80]
                                 [:down 2 100 100 200] [:up 2 280]])))
        "two fingers tapped: no tap of one")
  (t/is (nil? (:double (taps-of [[:down 1 100 100 0] [:up 1 80] [:mouse]
                                 [:down 2 100 100 200] [:up 2 280]])))
        "a mouse in between")
  (let [taps (taps-of [[:down 1 100 100 0] [:up 1 80]
                       [:down 2 100 100 200] [:up 2 280]
                       [:down 3 100 100 400] [:up 3 480]])]
    (t/is (nil? (:double taps)) "a third tap starts anew")
    (t/is (= {:x 100 :y 100}
             (:double (touch/tap-up (touch/tap-down taps {:id 4 :x 100 :y 100 :tap? true} 600)
                                    {:id 4} 680)))
          "and the fourth is a double tap again")))

(t/deftest the-press-the-canvas-gives-again-is-no-tap
  ;; the canvas gives the press of a tap to its target again as the
  ;; finger lifts (see `vtouch/replay!`), on an iPad before the touch
  ;; ended: taken for a new tap, it lost the double tap of the lift
  (let [event  (fn [replay?] (cond-> #js {:pointerId 1 :clientX 100 :clientY 100 :pointerType "touch" :isPrimary true}
                               replay? (doto (unchecked-set "penpotReplay" true))))
        down   (fn [taps e now] (if-let [p (touch/tap-pointer e)] (touch/tap-down taps p now) taps))
        taps   (-> {}
                   (down (event false) 0)
                   (touch/tap-up {:id 1} 70)
                   (down (event true) 75)
                   (down (event false) 160)
                   (touch/tap-up {:id 1} 230)
                   (down (event true) 235))]
    (t/is (= {:id 1 :x 100 :y 100 :tap? true} (touch/tap-pointer (event false))) "a finger's press")
    (t/is (nil? (touch/tap-pointer (event true))) "the press given again: none")
    (t/is (= {:x 100 :y 100} (:double taps)) "the double tap holds till the touch ends")))

(t/deftest a-finger-drags-what-it-rested-on
  (let [drag (tdrag/press 1 100 100 0)]
    (t/is (= drag (tdrag/moved drag 104 103 100)) "moved a little: still a tap")
    (t/is (nil? (tdrag/moved drag 100 140 120)) "moved far soon: the list scrolls, no drag")
    (t/is (= :dragging (:phase (tdrag/moved drag 100 140 300))) "moved far after resting: a drag")
    (t/is (= :dragging (:phase (tdrag/moved (tdrag/moved drag 100 140 300) 300 300 310)))
          "and it drags on")
    (t/is (false? (tdrag/held? drag 200)) "before resting, the list may scroll")
    (t/is (true? (tdrag/held? drag tdrag/hold-ms)) "after, it may not")
    (t/is (true? (tdrag/held? (assoc drag :phase :dragging) 0)) "nor while it drags")))

(t/deftest what-a-finger-drags-carries
  (let [dt    (tdrag/data-transfer)
        event #js {:dataTransfer dt}]
    (dnd/set-data! event "penpot/files" {:ids [1 2]})
    (.setData dt "Text/Plain" "a")
    (.setData dt "text/plain" "b")
    (t/is (= ["penpot/files" "text/plain"] (vec (.-types dt))) "each type once, as a browser keeps it")
    (t/is (true? (dnd/has-type? event "penpot/files")))
    (t/is (= {:ids [1 2]} (dnd/get-data event "penpot/files")) "the data of the page, as it put it")
    (t/is (= "b" (.getData dt "text/plain")))
    (t/is (= "" (.getData dt "penpot/component")) "none of a type: empty")
    (dnd/set-drag-image! event :image 3 4)
    (t/is (= [:image 3 4] (vec (.-penpotImage dt))) "the image of its ghost")))
