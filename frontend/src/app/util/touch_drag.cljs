;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.util.touch-drag
  "Drag and drop by a finger or a pen. Safari on an iPad lifts what is
  `draggable` only once a finger held it 0.7 s, after the context menu
  of a finger held (see `touch/init!`) opened, and Chrome on a tablet
  drags as it likes: the drags of the page (layers and pages in their
  order, assets onto the canvas, files onto a project) start here
  instead, and the browser's own are kept from starting. A finger held
  still `hold-ms` on something `draggable`, then moved, drags it: the
  events a mouse's drag sends (`dragstart`, `dragenter`, `dragover`,
  `dragleave`, `drop`, `dragend`) go to what is under it, with one
  `DataTransfer` (see `data-transfer`) that carries what the start of
  the drag put in it, so the handlers of a mouse's drag do what it
  drops. Moved sooner, the finger scrolls the list it is on; held still
  longer, the context menu opens, which closes as the finger moves and
  the drag starts (as on iPadOS)."
  (:require
   [app.common.math :as mth]
   [app.util.dom :as dom]
   [app.util.globals :as g]
   [app.util.touch :as touch]))

(def hold-ms
  "How long a finger rests on what it drags before it may move it:
  moved sooner, it scrolls."
  250)

(def ^:private slop-px
  "How far a finger moves before it counts as moved: a tap moves less."
  8)

(def ^:private over-ms
  "How often a drag that rests says again where it is, as a mouse's
  does: a list under it scrolls on near its edge."
  50)

(defn press
  "A drag that may start: the pointer `id` came down at `x y` (px of the
  screen) at `now` (ms, the time of its event: a busy page hears it
  late, a finger that moved at once moved soon after it all the same)."
  [id x y now]
  {:id id :x x :y y :t now :phase :held})

(defn held?
  "Whether the finger of `drag` rested long enough to drag at `now`: it
  keeps the list from scrolling then (see `on-touch-move`)."
  [drag now]
  (case (:phase drag)
    :held     (>= (- now (:t drag)) hold-ms)
    :dragging true
    false))

(defn moved
  "The `drag` once its pointer moved to `x y` at `now`: dragging once it
  moved further than a tap after it rested `hold-ms`; nil, no drag (the
  list scrolls), when it moved that far sooner; else as it was."
  [drag x y now]
  (case (:phase drag)
    :held     (cond
                (<= (mth/hypot (- x (:x drag)) (- y (:y drag))) slop-px) drag
                (held? drag now) (assoc drag :phase :dragging)
                :else nil)
    :dragging drag
    nil))

(defn data-transfer
  "What a drag carries, as the `DataTransfer` of a browser's drag: its
  data by type (`setData`, `getData`, `types`), and the image the start
  of the drag gives its ghost (`setDragImage`, kept as `penpotImage`:
  `[element x y]`). One of its own: Safari makes none for a page."
  []
  (let [data #js {}
        ^js dt #js {:types #js []
                    :files #js []
                    :items #js []
                    :effectAllowed "all"
                    :dropEffect "none"
                    :penpotImage nil}]
    (set! (.-setData dt)
          (fn [type value]
            (let [type (.toLowerCase (str type))]
              (when-not (.includes (.-types dt) type)
                (.push (.-types dt) type))
              (unchecked-set data type (str value)))))
    (set! (.-getData dt)
          (fn [type]
            (or (unchecked-get data (.toLowerCase (str type))) "")))
    (set! (.-clearData dt)
          (fn [& _]
            (set! (.-length (.-types dt)) 0)))
    (set! (.-setDragImage dt)
          (fn [image x y]
            (set! (.-penpotImage dt) #js [image x y])))
    dt))

(defn- drag-event
  "A drag event of `type` at `x y` carrying `dt`, from or to `related`."
  [type ^js dt x y related]
  (let [init #js {:bubbles true
                  :cancelable (not (contains? #{"dragleave" "dragend"} type))
                  :composed true
                  :clientX x
                  :clientY y
                  :relatedTarget related
                  :view g/window}]
    ;; a mouse event with the data of the drag: a `DragEvent` takes
    ;; only a browser's `DataTransfer`
    (doto (js/MouseEvent. type init)
      (js/Object.defineProperty "dataTransfer" #js {:value dt}))))

(defn- dispatch!
  "The drag event of `type` at `x y` sent to `target`: the event."
  [^js target type dt x y related]
  (when (some? target)
    (let [event (drag-event type dt x y related)]
      (.dispatchEvent target event)
      event)))

(defonce ^:private state
  (volatile! nil))

(defn- invisible?
  "Whether the image the start of a drag gave is none to see (see
  `dnd/invisible-image`): a mouse's drag of a layer shows no ghost."
  [^js image]
  (and (instance? js/HTMLImageElement image)
       (<= (.-width image) 1)))

(defn- ghost!
  "What shows under the finger while it drags `source`, picked up at
  `x y`: the element the start of the drag gave as its image (`dt`), or
  `source` itself, as a mouse's drag shows it; none for an image none
  can see."
  [^js source ^js dt x y]
  (let [[^js image ix iy] (some-> (.-penpotImage dt) array-seq)]
    (when-not (invisible? image)
      (let [^js node  (if (instance? js/Element image) image source)
            rect      (dom/get-bounding-rect node)
            [ox oy]   (if (some? image)
                        [ix iy]
                        [(- x (:left rect)) (- y (:top rect))])
            ^js ghost (.cloneNode node true)]
        (set! (.. ghost -style -cssText)
              (str "position:fixed;margin:0;pointer-events:none;z-index:10000;opacity:0.8;"
                   "left:0;top:0;width:" (:width rect) "px;height:" (:height rect) "px;"
                   "transform:translate(" (- x ox) "px," (- y oy) "px);"))
        (dom/remove-attribute! ghost "id")
        (dom/append-child! (.-body ^js g/document) ghost)
        {:node ghost :ox ox :oy oy}))))

(defn- move-ghost!
  [{:keys [^js node ox oy]} x y]
  (when (some? node)
    (set! (.. node -style -transform) (str "translate(" (- x ox) "px," (- y oy) "px)"))))

(defn- under
  "What is under `x y`: the ghost lets it through."
  [x y]
  (.elementFromPoint ^js g/document x y))

(defn- over!
  "The drag is at `x y`: what it left hears it left, what it is over
  hears it entered and that it is over it, which says whether it takes
  a drop (by preventing the default of `dragover`)."
  [x y]
  (when-let [{:keys [source dt over]} @state]
    (let [target (under x y)]
      (when-not (identical? target over)
        (dispatch! over "dragleave" dt x y target)
        (dispatch! target "dragenter" dt x y over))
      (dispatch! source "drag" dt x y nil)
      (let [^js event (dispatch! target "dragover" dt x y nil)]
        (vswap! state assoc
                :over target :x x :y y
                :takes? (boolean (some-> event .-defaultPrevented)))))))

(defn- pressed!
  "A finger is on something it may drag: the browser drags none of it
  meanwhile (see `base.scss`)."
  [pressed?]
  (let [root (.-documentElement ^js g/document)]
    (if pressed?
      (dom/set-attribute! root "data-touch-press" "true")
      (dom/remove-attribute! root "data-touch-press"))))

(defn- end!
  []
  (when-let [{:keys [ghost timer]} @state]
    (some-> timer js/clearInterval)
    (some-> ghost :node dom/remove!))
  (vreset! state nil)
  (pressed! false))

(defn- start!
  "The finger moved after it rested: the drag starts at `x y`, unless
  what it drags says no (prevents the default of `dragstart`). A menu
  the finger held open closes first, as iPadOS closes it."
  [x y]
  (when-let [{:keys [source]} @state]
    (when (touch/menu-open?)
      ;; a press elsewhere closes it (see `dropdown-content*`)
      (.dispatchEvent (.-body ^js g/document)
                      (js/MouseEvent. "click" #js {:bubbles true :cancelable true :view g/window})))
    (let [dt    (data-transfer)
          start (dispatch! source "dragstart" dt x y nil)]
      (if (or (nil? start) (.-defaultPrevented ^js start))
        (end!)
        (do (vswap! state assoc
                    :dt dt
                    :ghost (ghost! source dt x y)
                    :timer (js/setInterval #(when-let [{:keys [x y]} @state] (over! x y)) over-ms))
            (over! x y))))))

(defn- drop!
  "The finger lifted at `x y`: what it is over gets the drop if it takes
  one, and what was dragged hears the drag ended; the click the browser
  may send for the touch is none."
  [x y]
  (when-let [{:keys [source dt over takes?]} @state]
    (move-ghost! (:ghost @state) x y)
    (if takes?
      (dispatch! over "drop" dt x y nil)
      (dispatch! over "dragleave" dt x y nil))
    (dispatch! source "dragend" dt x y nil)
    (touch/swallow-next-click!)))

(defn- tap-pointer?
  [^js event]
  (and (contains? #{"touch" "pen"} (.-pointerType event))
       (true? (.-isPrimary event))))

(defn- on-down
  [^js event]
  ;; a second finger leaves the drag of the first as it is
  (when (tap-pointer? event)
    (end!)
    (let [^js target (.-target event)
          source     (some-> target (.closest "[draggable=\"true\"]"))]
      (when (some? source)
        (pressed! true)
        (vreset! state (assoc (press (.-pointerId event) (.-clientX event) (.-clientY event) (.-timeStamp event))
                              :source source))))))

(defn- on-move
  [^js event]
  (when-let [drag @state]
    (when (= (.-pointerId event) (:id drag))
      (let [x     (.-clientX event)
            y     (.-clientY event)
            drag' (moved drag x y (.-timeStamp event))]
        (cond
          (nil? drag')
          (end!)

          (= :dragging (:phase drag) (:phase drag'))
          (do (move-ghost! (:ghost drag) x y)
              (over! x y))

          (= :dragging (:phase drag'))
          (do (vswap! state assoc :phase :dragging)
              (start! x y)))))))

(defn- on-up
  [^js event]
  (when-let [drag @state]
    (when (= (.-pointerId event) (:id drag))
      (when (= :dragging (:phase drag))
        (drop! (.-clientX event) (.-clientY event)))
      (end!))))

(defn- on-cancel
  [^js event]
  (when-let [{:keys [id phase source dt over x y]} @state]
    (when (= (.-pointerId event) id)
      (when (= :dragging phase)
        (dispatch! over "dragleave" dt x y nil)
        (dispatch! source "dragend" dt x y nil))
      (end!))))

(defn- on-touch-move
  "A finger that rested on what it drags moves it: the list it is on
  does not scroll."
  [^js event]
  (when-let [drag @state]
    (when (and (held? drag (.-timeStamp event)) (.-cancelable event))
      (.preventDefault event))))

(defn- on-native-drag
  "The browser's own drag of what a finger is on (Safari lifts it once
  the finger held it 0.7 s): kept from starting, the drag starts here."
  [^js event]
  (when (and (.-isTrusted event) (some? @state))
    (.preventDefault event)))

(defn init!
  "Lets a finger or a pen drag what the page drags by a mouse, on a
  device with a touch screen."
  []
  (when (touch/touch-device?)
    (let [opts #js {:capture true :passive true}]
      (.addEventListener g/global "pointerdown" on-down opts)
      (.addEventListener g/global "pointermove" on-move opts)
      (.addEventListener g/global "pointerup" on-up opts)
      (.addEventListener g/global "pointercancel" on-cancel opts)
      ;; not passive: it keeps a list from scrolling (see `on-touch-move`)
      (.addEventListener g/global "touchmove" on-touch-move #js {:capture true :passive false})
      (.addEventListener g/global "dragstart" on-native-drag #js {:capture true}))))
