;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.util.touch
  "Phones, tablets and pens: what kind of screen Penpot runs on, the
  pages a phone lays out at its own width, their viewport tag and the
  web app tags, whether a finger or a pen was used yet (the `touch-ui`
  class on the document then, and `touch-ui?`), and how two fingers pan
  and zoom a view. Never the user agent: Safari on an iPad says it is a
  Mac."
  (:require
   [app.common.geom.point :as gpt]
   [app.common.math :as mth]
   [app.main.constants :as mconst]
   [app.util.dom :as dom]
   [app.util.globals :as g]
   [app.util.storage :as storage]
   [cuerdas.core :as str]
   [okulary.core :as l]))

(def ^:private phone-side
  "The short side of a screen, in CSS px, under which it is a phone's:
  an iPad mini has 744."
  600)

(defn phone-sized?
  "Whether `width` × `height` CSS px is as small as the screen of a phone
  (see `phone-side`): a phone's screen, or a board made for one."
  [width height]
  (and (number? width)
       (number? height)
       (< (min width height) phone-side)))

(defn phone-screen?
  "Whether a screen `width` × `height` CSS px, `coarse?` (touched), is a
  phone's."
  [width height coarse?]
  (and (boolean coarse?)
       (phone-sized? width height)))

(defn- matches?
  [query]
  (boolean (some-> (unchecked-get g/global "matchMedia") (.call g/global query) (.-matches))))

(defn coarse?
  "Whether any pointer of the device is a finger: a phone, a tablet, a
  touch screen (also with a trackpad or a mouse next to it)."
  []
  (matches? "(any-pointer: coarse)"))

(defn phone?
  "Whether Penpot runs on a phone."
  []
  (let [screen (unchecked-get g/global "screen")]
    (phone-screen? (some-> screen .-width) (some-> screen .-height) (coarse?))))

(defn primary-coarse?
  "Whether the main pointer of the device is a finger: a phone or a
  tablet. A computer with a touch screen is `coarse?` too, but its main
  pointer is its mouse or trackpad: the layouts of a tablet are not for
  it."
  []
  (matches? "(pointer: coarse)"))

(defn tablet-screen?
  "Whether a screen `width` × `height` CSS px, its main pointer a finger
  (`primary-coarse?`), is a tablet's: one too big for a phone's (see
  `phone-side`)."
  [width height primary-coarse?]
  (and (boolean primary-coarse?)
       (number? width)
       (number? height)
       (>= (min width height) phone-side)))

(defn tablet?
  "Whether Penpot runs on a tablet."
  []
  (let [screen (unchecked-get g/global "screen")]
    (tablet-screen? (some-> screen .-width) (some-> screen .-height) (primary-coarse?))))

(def compact-workspace-width
  "The width (CSS px) of a window under which a tablet floats the panels
  of the workspace over its canvas: both sidebars at their width and
  500 px of canvas to work on between them. Every iPad held upright
  and the iPad mini held across are under it, the bigger iPads held
  across are not."
  (+ mconst/left-sidebar-default-width mconst/right-sidebar-default-width 500))

(defn compact-workspace?
  "Whether the workspace in a window `window-width` CSS px wide floats
  its panels over the canvas: on a tablet (main pointer a finger, not a
  `phone?`, which keeps the workspace of a desktop page) whose window,
  the screen or a part of it, leaves the canvas too little room between
  the sidebars (see `compact-workspace-width`)."
  [window-width primary-coarse? phone?]
  (boolean (and primary-coarse?
                (not phone?)
                (number? window-width)
                (< window-width compact-workspace-width))))

(def narrow-dashboard-width
  "The width (CSS px) of a window under which a tablet keeps the sidebar
  of the dashboard and of the settings in a drawer: the iPads held
  upright."
  900)

(defn narrow-dashboard?
  "Whether the dashboard and the settings in a window `window-width` CSS
  px wide keep their sidebar in a drawer, as a phone does: on a tablet
  (main pointer a finger, not a `phone?`, which lays them out for
  itself) in a window narrower than `narrow-dashboard-width`."
  [window-width primary-coarse? phone?]
  (boolean (and primary-coarse?
                (not phone?)
                (number? window-width)
                (< window-width narrow-dashboard-width))))

(defn- phone-page?
  "Whether `screen`, the name of a route, is a page a phone lays out for
  itself: of the dashboard, of the settings of the account, or of login
  and sign-up."
  [screen]
  (and (keyword? screen)
       (or (str/starts-with? (name screen) "dashboard")
           (str/starts-with? (name screen) "settings")
           (str/starts-with? (name screen) "auth"))))

(defn phone-layout?
  "Whether a `phone?` lays the page of the route `screen` out at its own
  width: the view mode and the pages of `phone-page?`, as its viewport
  tag says (see `viewport-content`). Other routes, the workspace above
  all, it keeps at the width of a desktop page. A component that can show
  over any route (the exception page and its dialogs) asks this rather
  than `phone?` alone, so that its layout and the viewport tag agree; the
  pages of these routes themselves may ask `phone?`."
  [screen phone?]
  (boolean (and phone? (or (= screen :viewer) (phone-page? screen)))))

(defn viewport-content
  "The content of the viewport tag for the `screen` (the name of the
  route) on a `phone?` or another `coarse?` device; nil for none. The
  view mode is as wide as the device and may reach under its notch, and
  so are the pages a phone lays out for itself (`phone-layout?`);
  elsewhere a tablet lays Penpot out at its own width, and a phone or a
  desktop keeps the width of a desktop page (no tag)."
  [screen phone? coarse?]
  (cond
    (= screen :viewer)              "width=device-width, initial-scale=1, viewport-fit=cover"
    (phone-layout? screen phone?)   "width=device-width, initial-scale=1, viewport-fit=cover"
    phone?                          nil
    coarse?                         "width=device-width, initial-scale=1"
    :else                           nil))

(defn- head-tag!
  "The tag in the head of the document matching `selector`, made with
  `attrs` when missing."
  [selector tag attrs]
  (or (dom/query selector)
      (let [node (dom/create-element tag)]
        (doseq [[k v] attrs]
          (dom/set-attribute! node k v))
        (dom/append-child! (dom/query "head") node)
        node)))

(defn set-viewport!
  "The viewport tag of the document with `content`; none for nil."
  [content]
  (if (some? content)
    (-> (head-tag! "meta[name=viewport]" "meta" {"name" "viewport"})
        (dom/set-attribute! "content" content))
    (some-> (dom/query "meta[name=viewport]") (dom/remove!))))

(defn link-web-app!
  "On a device that is touched, the tags that let it keep Penpot on its
  home screen as an app of its own: without a start address, it opens
  the page it was kept from (the prototype on a phone)."
  []
  (when (coarse?)
    (head-tag! "link[rel=manifest]" "link" {"rel" "manifest" "href" "app-manifest.json"})
    (head-tag! "link[rel=apple-touch-icon]" "link" {"rel" "apple-touch-icon" "href" "images/app-icon-180.png"})
    (head-tag! "meta[name=apple-mobile-web-app-capable]" "meta"
               {"name" "apple-mobile-web-app-capable" "content" "yes"})
    (head-tag! "meta[name=mobile-web-app-capable]" "meta"
               {"name" "mobile-web-app-capable" "content" "yes"})
    (head-tag! "meta[name=apple-mobile-web-app-status-bar-style]" "meta"
               {"name" "apple-mobile-web-app-status-bar-style" "content" "black-translucent"})))

;; --- Fingers and pens

(defn touch-device?
  "Whether the device has a touch screen: a pointer of it is a finger,
  or it takes touches. A computer with none shows nothing for the
  finger that was used on it once (a browser that emulated a tablet)."
  []
  (or (coarse?)
      (pos? (or (some-> (unchecked-get g/global "navigator") (.-maxTouchPoints)) 0))))

(defonce touch-ui
  (l/atom (and (boolean (get storage/global ::touch-ui))
               (touch-device?))))

(defonce pen-seen
  (l/atom (boolean (get storage/global ::pen-seen))))

(defonce fingers-pan
  (l/atom (not (false? (get storage/global ::fingers-pan)))))

(defn fingers-pan?
  "Whether a finger alone moves the canvas: once a pen was used, and
  until it is turned off (see `set-fingers-pan!`), only the pen draws
  and selects."
  []
  (and @pen-seen @fingers-pan))

(defn set-fingers-pan!
  [on?]
  (reset! fingers-pan (boolean on?))
  (swap! storage/global assoc ::fingers-pan (boolean on?)))

(defn touch-ui?
  "Whether a finger or a pen was used on this device: Penpot shows what
  helps them then (bigger targets, the touch bar)."
  []
  @touch-ui)

(defn keyboard-lift
  "How far (px) the canvas moves up for what is edited, its bottom at
  `bottom`, to show above a keyboard that leaves the page visible down
  to `visible-bottom`, with `margin` below it; 0 when it shows."
  [bottom visible-bottom margin]
  (max 0 (- (+ bottom margin) visible-bottom)))

(defn keyboard-lift-steps
  "How far each element that scrolls round a field scrolls for the field
  to move up `lift` px (see `keyboard-lift`): `tops` are where what each
  shows begins (px of the screen, the nearest to the field first), `top`
  where the field begins. The outermost first, as far as the field still
  shows in it and in those round it, `margin` px below their tops (a
  scroll moves what it holds, the elements that scroll inside it too),
  then the next inside it the rest, and so on; what none can, the field
  stays down. As many steps as `tops`, the nearest first."
  [top tops lift margin]
  (let [n (count tops)]
    (loop [i     (dec n)
           field top
           clip  ##-Inf
           moved 0
           left  lift
           steps (vec (repeat n 0))]
      (if (or (neg? i) (<= left 0))
        steps
        (let [clip (max clip (- (nth tops i) moved))
              step (min left (max 0 (- field clip margin)))]
          (recur (dec i) (- field step) clip (+ moved step) (- left step)
                 (assoc steps i step)))))))

(defn grab-scale
  "How much larger the handles of the canvas are to grab: a finger needs
  more room than a mouse."
  []
  (if @touch-ui 2.5 1))

(defn- mark-touch-ui!
  []
  (dom/add-class! (.-documentElement ^js g/document) "touch-ui")
  (when-not @touch-ui
    (reset! touch-ui true)
    (swap! storage/global assoc ::touch-ui true)))

(defn- unmark-touch-ui!
  []
  (dom/remove-class! (.-documentElement ^js g/document) "touch-ui")
  (reset! touch-ui false)
  (swap! storage/global dissoc ::touch-ui))

(defn- on-pointer-down
  [^js event]
  (case (.-pointerType event)
    "touch" (mark-touch-ui!)
    ;; a mouse on a computer that takes no touches: the finger that was
    ;; used on it (a browser that emulated a tablet, turned off since)
    ;; is gone; a tablet with a trackpad keeps what helps its fingers
    "mouse" (when (and @touch-ui (not (touch-device?)))
              (unmark-touch-ui!))
    "pen"   (do (mark-touch-ui!)
                (when-not @pen-seen
                  (reset! pen-seen true)
                  (swap! storage/global assoc ::pen-seen true)))
    nil))

;; --- A bar a finger drags over the screen

(def drag-slop-px
  "How far a finger on a bar of buttons moves before it drags the bar:
  less, it taps the button under it."
  8)

(def ^:private screen-gap-px
  "How far a bar dragged over the screen keeps from its edges."
  8)

(defn floating-place
  "Where a bar on a `screen` (`{:width :height}`, px) goes, dragged `dx dy`
  px from the box `rect` (`{:left :top :width :height}`): the middle of
  its box, as parts of the screen (`{:x :y}`, 0 to 1), so that it holds
  as the device turns, the box whole on the screen, clear of its `insets`
  too (`{:top :right :bottom :left}`, px: the room the screen keeps for
  its sensor housing and its home bar)."
  ([rect dx dy screen]
   (floating-place rect dx dy screen nil))
  ([rect dx dy screen insets]
   (let [{:keys [left top width height]} rect
         sw     (:width screen)
         sh     (:height screen)
         half-w (/ width 2)
         half-h (/ height 2)
         gap    #(+ screen-gap-px (get insets % 0))
         cx     (mth/clamp (+ left half-w dx) (+ half-w (gap :left)) (- sw half-w (gap :right)))
         cy     (mth/clamp (+ top half-h dy) (+ half-h (gap :top)) (- sh half-h (gap :bottom)))]
     {:x (/ cx (max 1 sw)) :y (/ cy (max 1 sh))})))

(defn kept-floating-place
  "Where a bar dropped at `place` (see `floating-place`) shows, `width` by
  `height` px now, on a `screen` with `insets`: from there, whole on it.
  Turned back, or narrower again, it shows where it was dropped."
  [place width height screen insets]
  (floating-place {:left   (- (* (:x place) (:width screen)) (/ width 2))
                   :top    (- (* (:y place) (:height screen)) (/ height 2))
                   :width  width
                   :height height}
                  0 0 screen insets))

(defn swallow-next-click!
  "Keep the click that follows a drag from anything: it was no tap."
  []
  ;; the window of now: a test may take the global one away before the
  ;; timeout runs
  (let [^js window js/window]
    (letfn [(swallow [event]
              (.stopPropagation event)
              (.preventDefault event)
              (.removeEventListener window "click" swallow true))]
      (.addEventListener window "click" swallow true)
      ;; the click comes in the same task as the release, or not at all
      (js/setTimeout #(.removeEventListener window "click" swallow true) 0))))

;; --- The keyboard of the screen

(def ^:private primer-ms
  "How long the field that opened the keyboard of the screen keeps it
  open for an editor to take its focus."
  2500)

(defonce ^:private primer
  (volatile! nil))

(defn- primer-node
  "The hidden field that opens the keyboard (see `prime-keyboard!`): in
  view at the top of the page, so that nothing scrolls to it, and with
  a 16 px font, so that Safari does not zoom in for it."
  []
  (or (let [^js node @primer]
        (when (and (some? node) (.-isConnected node)
                   (identical? (.-ownerDocument node) g/document))
          node))
      (let [node (dom/create-element "textarea")]
        (dom/set-attribute! node "aria-hidden" "true")
        (dom/set-attribute! node "tabindex" "-1")
        (set! (.. node -style -cssText)
              (str "position:fixed;top:0;left:0;width:1px;height:1px;padding:0;border:0;"
                   "opacity:0;font-size:16px;pointer-events:none;"))
        (dom/append-child! (.-body ^js g/document) node)
        (vreset! primer node)
        node)))

(def ^:private primed-mouse-ms
  "How long after the touch that primed the keyboard the mouse the
  browser sends for it may come (iOS: some 50 ms after the touch ends)."
  1000)

(defn- keep-primed-focus!
  "The mousedown a browser sends for the touch that focused `node` (iOS
  sends one after the touch ends, on the canvas) moves the focus away
  from it, to nothing focusable, and the keyboard closes before the
  editor takes it: kept from moving it."
  [^js node]
  (let [until (+ (js/Date.now) primed-mouse-ms)
        opts  #js {:capture true}]
    (letfn [(on-down [^js event]
              (.removeEventListener g/window "mousedown" on-down opts)
              (when (and (< (js/Date.now) until)
                         (identical? (.-activeElement ^js g/document) node))
                (.preventDefault event)))]
      (.addEventListener g/window "mousedown" on-down opts)
      (js/setTimeout #(.removeEventListener g/window "mousedown" on-down opts)
                     primed-mouse-ms))))

(defn prime-keyboard!
  "Opens the keyboard of the screen for what is edited next. iOS opens it
  only for a field focused while it handles a touch, and an editor that
  mounts after the finger lifted (the text the text tool just made, or
  one a double tap edits) takes its focus too late. Called as the
  touch ends, a hidden field takes the focus and the keyboard opens,
  and keeps it through the mouse of the touch; the editor taking the
  focus from it keeps the keyboard open. Should none take it in
  `primer-ms`, the field lets it go and the keyboard closes."
  []
  (let [^js node (primer-node)]
    (.focus node #js {:preventScroll true})
    (keep-primed-focus! node)
    (js/setTimeout #(when (identical? (.-activeElement ^js g/document) node)
                      (.blur node))
                   primer-ms)))

;; --- A finger held: the context menu

(def long-press-ms
  "How long a finger stays still for the context menu."
  500)

(def ^:private press-slop-px 8)

(def ^:private lift-ms
  "How long after the finger held lifts what the browser sends for it,
  a click and its mouse, is no click."
  700)

(defonce ^:private press
  (volatile! nil))

(defonce ^:private swallow
  (volatile! {:armed false :until 0}))

(def ^:private act-ms
  "How long after a press acted the click the browser sends for it may
  come: a finger's comes once the page did what the press does, up to a
  second and a half later on a busy phone."
  2000)

(defonce ^:private acted
  (volatile! 0))

(defn press-acted!
  "A press did what it does itself (an interaction of the view mode):
  the click the browser sends as it ends is none. A finger's comes late,
  on what the press brought up, where it showed the hotspots of the
  next board as for a click on none of them (see `dv/flash-interactions`)."
  []
  (vreset! acted (+ (js/Date.now) act-ms)))

(defn- acted-click?
  "Whether `event` is the click of a press that acted (see
  `press-acted!`): the first one after it, in time."
  [^js event]
  (when (and (= "click" (.-type event)) (< (js/Date.now) @acted))
    (vreset! acted 0)
    true))

(defn menu-opened!
  "A finger held opened a context menu: as it lifts, the browser clicks
  where it was, on the menu now; that click is none."
  []
  (vswap! swallow assoc :armed true))

(defn menu-open?
  "Whether the finger still down held a context menu open (see
  `open-menu!`)."
  []
  (boolean (:opened @press)))

(defn- cancel-press!
  []
  (when-let [timer (:timer @press)]
    (js/clearTimeout timer))
  (vreset! press nil))

(defn- open-menu!
  "The context menu of what the finger holds, as a right click opens it:
  Safari opens none for a finger."
  []
  (when-let [{:keys [^js target x y]} @press]
    (vswap! press assoc :timer nil :opened true)
    (menu-opened!)
    (.dispatchEvent target (js/MouseEvent. "contextmenu"
                                           #js {:bubbles true :cancelable true
                                                :clientX x :clientY y
                                                :button 2 :buttons 2
                                                :view g/global}))))

(defn- on-press-down
  [^js event]
  (cancel-press!)
  (vreset! swallow {:armed false :until 0})
  (vreset! acted 0)
  (when (= "touch" (.-pointerType event))
    (let [target (.-target event)]
      ;; the canvas holds its fingers itself (see
      ;; `app.main.ui.workspace.viewport.touch`)
      (when-not (some-> target (.closest ".viewport-controls"))
        (vreset! press {:id (.-pointerId event)
                        :target target
                        :x (.-clientX event)
                        :y (.-clientY event)
                        :timer (js/setTimeout open-menu! long-press-ms)})))))

(defn- on-press-move
  [^js event]
  (when-let [{:keys [id x y opened]} @press]
    (when (and (= id (.-pointerId event)) (not opened)
               (> (js/Math.hypot (- (.-clientX event) x) (- (.-clientY event) y)) press-slop-px))
      (cancel-press!))))

(defn- on-press-up
  [^js event]
  (when (= "touch" (.-pointerType event))
    (cancel-press!)
    (when (:armed @swallow)
      (vreset! swallow {:armed false :until (+ (js/Date.now) lift-ms)}))))

(defn- on-lift-click
  "A click, or its mouse, the browser sends for the finger that held a
  menu open, or the click of a press that acted: swallowed."
  [^js event]
  (when (or (< (js/Date.now) (:until @swallow)) (acted-click? event))
    (.preventDefault event)
    (.stopPropagation event)))

(defn- on-press-menu
  "A menu the browser opens for the finger itself: the press opens none
  then, or, once it opened one, the browser's comes twice."
  [^js event]
  (when (.-isTrusted event)
    (cond
      (:opened @press)   (do (.preventDefault event)
                             (.stopPropagation event))
      (some? @press)     (cancel-press!))))

;; --- Two taps: a double click

(def double-tap-ms
  "How soon, ms, a second tap coming down after the first ended makes a
  double tap."
  300)

(def ^:private double-tap-px
  "How near, px of the screen, a second tap makes a double tap."
  24)

(defn double-tap?
  "Whether the `tap` coming down (`{:t :x :y}`, ms and px of the screen)
  is the second of a double tap after the tap `before` ended: soon and
  near enough."
  [before tap]
  (and (some? before)
       (< (- (:t tap) (:t before)) double-tap-ms)
       (< (mth/hypot (- (:x tap) (:x before)) (- (:y tap) (:y before))) double-tap-px)))

(defn tap-down
  "The `taps` of fingers and pens (`{:down :last :double}`) once a
  pointer (`{:id :x :y :tap?}`, `tap?` for the first finger or pen
  down) came down at `now` (ms): it may tap, unless another finger is
  down too (two fingers tapped undo, see the canvas) or a mouse came
  down."
  [taps {:keys [id x y tap?]} now]
  (if tap?
    (assoc taps :down {:id id :t now :x x :y y} :double nil)
    (assoc taps :down nil :last nil :double nil)))

(defn tap-move
  "The `taps` once the pointer `id` moved to `x y`: further than a press
  allows from where it came down, it taps no more."
  [taps {:keys [id x y]}]
  (let [down (:down taps)]
    (if (and (some? down)
             (= id (:id down))
             (> (mth/hypot (- x (:x down)) (- y (:y down))) press-slop-px))
      (assoc taps :down nil :last nil)
      taps)))

(defn tap-up
  "The `taps` once the pointer `id` lifted at `now` (ms): a tap if it
  came down shortly before and stayed (a finger held opens a menu
  instead), and with the tap before it a double tap (`:double`, where it
  came down: `{:x :y}`), after which a third tap starts anew."
  [taps {:keys [id]} now]
  (let [{:keys [down last]} taps]
    (cond
      (or (nil? down) (not= id (:id down)))
      taps

      (>= (- now (:t down)) long-press-ms)
      (assoc taps :down nil :last nil :double nil)

      (double-tap? last down)
      (assoc taps :down nil :last nil :double (select-keys down [:x :y]))

      :else
      (assoc taps :down nil :last {:t now :x (:x down) :y (:y down)} :double nil))))

(def ^:private native-double-ms
  "How long after a double tap made a double click the one the browser
  may send for it comes."
  700)

(defonce ^:private taps
  (volatile! {:down nil :last nil :double nil :target nil :made 0}))

(defn tap-pointer
  "The pointer of `event` for the taps (see `tap-down`); nil for the
  press the canvas gives its target again as the finger lifts (see
  `vtouch/replay!`): that finger counted already, and taken for a new
  one it lost the double tap it ended (Safari on an iPad sends it before
  the touch ends)."
  [^js event]
  (when-not (true? (.-penpotReplay event))
    {:id (.-pointerId event)
     :x (.-clientX event)
     :y (.-clientY event)
     :tap? (and (contains? #{"touch" "pen"} (.-pointerType event))
                (true? (.-isPrimary event)))}))

(defn- on-tap-down
  [^js event]
  (when-let [pointer (tap-pointer event)]
    (vswap! taps tap-down pointer (js/Date.now))))

(defn- on-tap-move
  [^js event]
  (when (some? (:down @taps))
    (vswap! taps tap-move (tap-pointer event))))

(defn- on-tap-up
  [^js event]
  (vswap! taps #(-> (tap-up % (tap-pointer event) (js/Date.now))
                    (assoc :target (.-target event)))))

(defn- on-tap-cancel
  [_]
  (vswap! taps assoc :down nil :last nil :double nil))

(defn- on-tap-end
  "The touch of a double tap ended: a double click where it tapped, on
  what it tapped. Safari sends none for a finger, and as the touch ends,
  a field focused for it opens the keyboard of the screen (an editor a
  double click opens, a name to rename)."
  [^js event]
  (when (zero? (.. event -touches -length))
    (let [{:keys [double ^js target]} @taps]
      (vswap! taps assoc :double nil :target nil)
      (when (some? double)
        (let [{:keys [x y]} double
              ^js target (if (and (some? target) (.-isConnected target))
                           target
                           (.elementFromPoint ^js g/document x y))]
          (when (some? target)
            (vswap! taps assoc :made (js/Date.now))
            (.dispatchEvent target (js/MouseEvent. "dblclick"
                                                   #js {:bubbles true :cancelable true :composed true
                                                        :detail 2 :clientX x :clientY y
                                                        :view g/global}))))))))

(defn- on-native-double
  "The double click a browser sends for a double tap that made one
  already (Chrome does): it would come twice."
  [^js event]
  (when (and (.-isTrusted event)
             (< (- (js/Date.now) (:made @taps)) native-double-ms))
    (.preventDefault event)
    (.stopPropagation event)))

(defn middle
  "The middle of the `points` (`{:x :y}`)."
  [points]
  (let [n (count points)]
    (gpt/point (/ (reduce + (map :x points)) n)
               (/ (reduce + (map :y points)) n))))

(defn pinch-step
  "From two fingers at `before` to `after` (two points each): how far
  their middle moved, `:dx :dy` (px), how much more they spread,
  `:scale`, and where their middle is now, `:middle`."
  [before after]
  (let [m0     (middle before)
        m1     (middle after)
        d0     (apply gpt/distance before)
        d1     (apply gpt/distance after)]
    {:dx (- (:x m1) (:x m0))
     :dy (- (:y m1) (:y m0))
     :scale (if (and (pos? d0) (pos? d1)) (/ d1 d0) 1)
     :middle m1}))

(defn view-step
  "The view box at `vbox`, `zoom`, after fingers moved it `dx dy` (px)
  and spread it `scale` about `middle` (px from the corner of the
  viewport): `{:x :y}` of its corner, then the point of the canvas to
  zoom about, which stays under the fingers."
  [{:keys [x y]} zoom dx dy middle]
  (let [x' (- x (/ dx zoom))
        y' (- y (/ dy zoom))]
    {:x x'
     :y y'
     :center (gpt/point (+ x' (/ (:x middle) zoom))
                        (+ y' (/ (:y middle) zoom)))}))

(defn init!
  "Notes the first finger or pen, links the web app tags, opens the
  context menu for a finger held still, and makes two taps a double
  click."
  []
  (when @touch-ui
    (dom/add-class! (.-documentElement ^js g/document) "touch-ui"))
  (link-web-app!)
  (let [opts #js {:capture true :passive true}]
    (.addEventListener g/global "pointerdown" on-pointer-down opts)
    (.addEventListener g/global "pointerdown" on-press-down opts)
    (.addEventListener g/global "pointermove" on-press-move opts)
    (.addEventListener g/global "pointerup" on-press-up opts)
    (.addEventListener g/global "pointercancel" cancel-press! opts)
    (.addEventListener g/global "pointerdown" on-tap-down opts)
    (.addEventListener g/global "pointermove" on-tap-move opts)
    (.addEventListener g/global "pointerup" on-tap-up opts)
    (.addEventListener g/global "pointercancel" on-tap-cancel opts)
    (.addEventListener g/global "touchend" on-tap-end opts))
  (doseq [type ["mousedown" "mouseup" "click"]]
    (.addEventListener g/global type on-lift-click #js {:capture true}))
  (.addEventListener g/global "dblclick" on-native-double #js {:capture true})
  (.addEventListener g/global "contextmenu" on-press-menu #js {:capture true}))

(def scrub-px
  "How far a finger or a pen moves across a number field before it drags
  the number: a tap moves a little, and edits it (see `scrub-start`)."
  8)

(defn scrub-start
  "What a pointer of `kind` (its `pointerType`) that went down on a number
  and moved `dx` `dy` px since does: drags the number (`:drag`), once
  across far enough, 3 px a mouse, `scrub-px` a finger or a pen and
  mostly across; up or down a finger scrolls the panel (`:scroll`), the
  number left as it is; nil yet."
  [kind dx dy]
  (let [touch? (and (some? kind) (not= kind "mouse"))
        far    (if touch? scrub-px 3)
        adx    (mth/abs dx)
        ady    (mth/abs dy)]
    (cond
      (and touch? (>= ady far) (>= ady adx)) :scroll
      (>= adx far) (if (or (not touch?) (> adx ady)) :drag :scroll)
      :else nil)))
