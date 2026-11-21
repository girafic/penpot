;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.viewport.touch
  "Fingers on the canvas (an iPad, a touch screen): two fingers move it
  and zoom it as they spread, two fingers tapped undo and three redo, a
  finger held still opens the context menu where it is, a double tap
  is a double click (see `touch/init!`). A finger alone waits
  `hold-ms` (or until it moves `slop-px`) before its tool starts, so
  that a second finger still makes a gesture of it.
  Once a pen was used, a finger alone moves the canvas and only the pen
  draws and selects (see `touch/fingers-pan?`). A mouse and a pen go to
  the viewport as they come."
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.touch :as dwt]
   [app.main.store :as st]
   [app.main.ui.workspace.viewport.actions :as actions]
   [app.main.ui.workspace.viewport.viewport-ref :as uwvv]
   [app.util.mouse :as mse]
   [app.util.timers :as ts]
   [app.util.touch :as touch]
   [rumext.v2 :as mf]))

(def hold-ms
  "How long a finger alone waits before its tool starts."
  120)

(def slop-px
  "How far a finger moves before it counts as moved."
  6)

(def tap-ms
  "How long a tap of fingers lasts at most."
  300)

(def long-press-ms
  "How long a finger stays still for its context menu."
  500)

(defn- text-tool?
  "Whether the tool of the canvas is the text tool: a touch that ends on
  the canvas makes or edits a text then, and the keyboard of the screen
  opens for it (see `touch/prime-keyboard!`)."
  []
  (= :text (dm/get-in @st/state [:workspace-drawing :tool])))

(defn- text-to-edit?
  "Whether a double tap at `point` (client px) edits a text (see
  `actions/on-double-click`): one selected under it, not edited yet, in
  a file the user may edit."
  [point]
  (let [state    @st/state
        edition  (dm/get-in state [:workspace-local :edition])
        objects  (dsh/lookup-page-objects state)
        pt       (uwvv/point->viewport point)]
    (and (some? pt)
         (not (dm/get-in state [:workspace-global :read-only?]))
         (some (fn [id]
                 (let [shape (get objects id)]
                   (and (cfh/text-shape? shape)
                        (not= id edition)
                        (gsh/has-point? shape pt))))
               (dm/get-in state [:workspace-local :selected])))))

(def hover-wait-ms
  "How long a finger waits at most for the shape under it to be found
  (see `uwvv/hover-answered`) before its tool gets it: the first time,
  the index of the shapes may still be built."
  500)

(defn- client-point
  [^js event]
  (gpt/point (.-clientX event) (.-clientY event)))

(defn- move-view!
  "The canvas moved `dx dy` (px) and zoomed `scale` about `middle`
  (client px)."
  [dx dy scale middle]
  (let [state  @st/state
        vbox   (dm/get-in state [:workspace-local :vbox])
        zoom   (dm/get-in state [:workspace-local :zoom] 1)
        corner (or (uwvv/point->viewport-relative middle) middle)
        {:keys [x y center]} (touch/view-step vbox zoom dx dy corner)]
    (when (some? vbox)
      (st/emit! (dw/update-viewport-position {:x (constantly x) :y (constantly y)}))
      (when (not (mth/close? scale 1))
        (st/emit! (dw/set-zoom center scale))))))

(defn- schedule-view!
  "The moves of the fingers gathered until the next frame (as the wheel
  does, see `schedule-zoom!` of the viewport actions)."
  [^js g dx dy scale middle]
  (set! (.-dx g) (+ (.-dx g) dx))
  (set! (.-dy g) (+ (.-dy g) dy))
  (set! (.-scale g) (* (.-scale g) scale))
  (set! (.-middle g) middle)
  (when (zero? (.-raf g))
    (set! (.-raf g)
          (ts/raf
           (fn []
             (let [dx (.-dx g) dy (.-dy g) scale (.-scale g) middle (.-middle g)]
               (set! (.-dx g) 0)
               (set! (.-dy g) 0)
               (set! (.-scale g) 1)
               (set! (.-raf g) 0)
               (move-view! dx dy scale middle)))))))

(defn- fingers
  "The points of the fingers down, in the order they came."
  [^js g]
  (vec (vals (.-points g))))

(defn- replayed?
  "Whether `event` is the press of a finger given to its target late (see
  `replay!`)."
  [^js event]
  (true? (.-penpotReplay (.-nativeEvent event))))

(defn lifted-replay?
  "Whether the native `event` is the press of a finger given to its
  target late (see `replay!`) once the finger lifted already: a tap, whose
  release went to the tool of the canvas, not to the page; what waits for
  a `pointerup` of it waits for none."
  [^js event]
  (and (true? (.-penpotReplay event))
       (true? (.-penpotLifted event))))

(defn take-replay!
  "What the press of a finger given late (see `replay!`) is on takes it,
  and the rest of that finger with it (a guide picked or dragged, see
  `viewport.guides`): the tool of the canvas hears neither its release nor
  its click, which would select the shape under it."
  [^js event]
  (when (true? (.-penpotReplay event))
    (set! (.-penpotTaken event) true)))

(defn- replay!
  "The press of a finger on a part of the canvas with its own handler (a
  handle to resize or rotate, a title, the selection): given to it as it
  came, once the finger waited (see `use-touch-handlers`), or once it
  lifted (`lifted?`, a tap, see `lifted-replay?`). Whether what it is on
  took it (see `take-replay!`)."
  [^js event lifted?]
  (let [native (.-nativeEvent event)
        target (.-target native)
        copy   (js/PointerEvent. "pointerdown" native)]
    (set! (.-penpotReplay copy) true)
    (set! (.-penpotLifted copy) (boolean lifted?))
    (.dispatchEvent target copy)
    (true? (.-penpotTaken copy))))

(defn- held-menu?
  "Whether `event` is the `contextmenu` a finger held on a part of the
  canvas with its own handler sent there (see `menu-on-part!`)."
  [^js event]
  (true? (.-penpotHeld (or (.-nativeEvent event) event))))

(defn- menu-on-part!
  "The context menu of a finger held on a part of the canvas with its own
  handler (see `replay!`): sent there as a right click there comes, the
  title of a board or the selection opening theirs; one with none (a
  handle) lets it come up to the canvas (see `on-menu`)."
  [^js press]
  (let [native (.-nativeEvent press)
        menu   (js/MouseEvent. "contextmenu"
                               #js {:bubbles true :cancelable true :composed true
                                    :clientX (.-clientX native) :clientY (.-clientY native)
                                    :screenX (.-screenX native) :screenY (.-screenY native)
                                    :button 2})]
    (set! (.-penpotHeld menu) true)
    (.dispatchEvent (.-target native) menu)))

(defn- selection-menu!
  "The context menu of the selection where `event` is, or of the canvas
  without one: a finger held on a handle of the selection (see
  `menu-on-part!`), which has no menu of its own."
  [^js event]
  (let [state    @st/state
        position (gpt/point (.-clientX event) (.-clientY event))]
    (when-not (dm/get-in state [:workspace-global :read-only?])
      (st/emit! (if (seq (dm/get-in state [:workspace-local :selected]))
                  (dw/show-shape-context-menu {:position position})
                  (dw/show-context-menu {:position position}))))))

(defn tool-hears
  "Who hears `heard` (`:up`, `:click` or `:menu`) of a finger: `:tool`,
  the tool of the canvas; `:part`, the part of the canvas the finger is
  on with its own handler (its own menu, see `menu-on-part!`); `:wait`, a
  click that comes before its tap reached the tool (it waits for it);
  `:none`, neither, what the finger is on having taken it (`taken?`, a
  guide, see `take-replay!`): its release and its click would select the
  shape under it, its menu open over it. `tapping?` whether a tap waits
  for the shape under it, `other?` whether the finger is on such a part."
  [heard {:keys [taken? tapping? other?]}]
  (case heard
    :up    (if taken? :none :tool)
    :click (cond tapping? :wait taken? :none :else :tool)
    :menu  (cond taken? :none other? :part :else :tool)))

(defn- end-tool!
  "The tool a finger started ended where it is: a second finger makes a
  gesture of it."
  []
  (st/emit! (mse/->MouseEvent :up false false false false)
            (dw/finish-panning)
            (dw/finish-zooming)))

(defn use-touch-handlers
  "The pointer handlers of the viewport, `on-pointer-down`,
  `on-pointer-move` and `on-pointer-up`, its `on-click`, its
  `on-context-menu` and its `on-double-click`, with the fingers in
  between (see the namespace): `[on-pointer-down on-pointer-move
  on-pointer-up on-pointer-cancel on-click on-context-menu
  on-pointer-down-capture on-double-click]`. The click of a finger
  tapped waits for its tap to reach the tool, the double click of a
  double tap for the click of its second tap; a finger held opens the
  context menu itself. A finger on a part of the canvas with its own
  handler (a handle) waits as well (`on-pointer-down-capture`, its press
  replayed to it later): with a second finger it makes a gesture too."
  [on-pointer-down on-pointer-move on-pointer-up on-click on-context-menu on-double-click]
  (let [handlers-ref (mf/use-ref nil)
        g-ref        (mf/use-ref nil)
        _            (mf/set-ref-val! handlers-ref #js {:down on-pointer-down
                                                        :move on-pointer-move
                                                        :up on-pointer-up
                                                        :click on-click
                                                        :menu on-context-menu
                                                        :dblclick on-double-click})
        ^js g        (or (mf/ref-val g-ref)
                         (let [g #js {:points (sorted-map) :order 0 :mode :idle
                                      :held nil :timer nil :start nil :moved false
                                      :count 0 :t0 0 :last nil :tapping false :click nil
                                      :press nil :press-timer nil :other false :latest nil
                                      :starting nil :lifted nil :rendered 0
                                      :dx 0 :dy 0 :scale 1 :middle nil :raf 0
                                      :canvas-touch false :dblclick nil :double-timer nil
                                      :double-tapped false}]
                           (mf/set-ref-val! g-ref g)
                           g))

        _           (set! (.-rendered g) (js/performance.now))

        handler     (fn [k] (unchecked-get (mf/ref-val handlers-ref) k))

        clear-timer!
        (fn []
          (when-let [timer (.-timer g)]
            (ts/dispose! timer)
            (set! (.-timer g) nil)))

        clear-press!
        (fn []
          (when-let [timer (.-press-timer g)]
            (ts/dispose! timer)
            (set! (.-press-timer g) nil)))

        ;; the double click of a double tap, once the click of its second
        ;; tap reached the tool (or none came): as a mouse's comes
        deliver-double!
        (fn []
          (when-let [timer (.-double-timer g)]
            (ts/dispose! timer)
            (set! (.-double-timer g) nil))
          (when-let [event (.-dblclick g)]
            (set! (.-dblclick g) nil)
            ((handler "dblclick") event)))

        ;; the tap reached the tool: its click comes now, or none
        wait-double!
        (fn []
          (when (and (some? (.-dblclick g)) (nil? (.-double-timer g)))
            (set! (.-double-timer g) (ts/schedule tap-ms deliver-double!))))

        ;; the finger held still: its tool ends, its context menu opens
        ;; where it is (as a right click there would)
        long-press!
        (fn []
          (set! (.-press-timer g) nil)
          (when (and (= 1 (count (.-points g))) (not (.-moved g)))
            (clear-timer!)
            (when (= :tool (.-mode g))
              (end-tool!))
            ;; a tool still waiting for the shape under it never comes
            (set! (.-starting g) nil)
            (set! (.-held g) nil)
            (set! (.-mode g) :menu)
            (touch/menu-opened!)
            ;; a guide picked or dragged has none; a title or a handle
            ;; its own (see `menu-on-part!`)
            (case (tool-hears :menu {:taken? (.-taken g) :other? (.-other g)})
              :none nil
              :part (menu-on-part! (.-press g))
              ((handler "menu") (.-press g)))))

        ;; the press of the finger to what it is on: the canvas, or a
        ;; part of it with its own handler, which hears whether the finger
        ;; lifted already (`lifted?`); whether that took the finger (see
        ;; `take-replay!`): its release and its click are none for the tool
        deliver-down!
        (fn [^js held lifted?]
          (if (and (.-other g) (replay! held lifted?))
            (do (set! (.-taken g) true) true)
            (do (when-not (.-other g)
                  ((handler "down") held))
                false)))

        ;; once the shape under the finger is found, and the viewport
        ;; drew it as hovered when it changed, its handlers knowing it
        ;; (or it waited too long for it): `f`
        when-hovered
        (fn when-hovered [f]
          (let [[answered changed?] @uwvv/hover-answered
                now (js/performance.now)]
            (if (or (and (>= answered (.-t0 g))
                         (or (not changed?) (>= (.-rendered g) answered)))
                    (> (- now (.-t0 g)) hover-wait-ms))
              (f)
              (ts/schedule 16 #(when-hovered f)))))

        ;; the finger alone gets its tool, once the shape under it is
        ;; known: where it went down, then where it is (its moves wait
        ;; meanwhile)
        start-tool!
        (fn [^js latest]
          (clear-timer!)
          (when-let [^js held (.-held g)]
            (set! (.-held g) nil)
            (set! (.-mode g) :starting)
            (set! (.-starting g) held)
            (set! (.-latest g) latest)
            (set! (.-lifted g) nil)
            (when-hovered
             ;; unless a second finger made a gesture of it meanwhile
             (fn []
               (when (identical? held (.-starting g))
                 (set! (.-starting g) nil)
                 (when (= :starting (.-mode g))
                   (set! (.-mode g) :tool))
                 (let [taken? (deliver-down! held (some? (.-lifted g)))]
                   (when-let [^js latest (.-latest g)]
                     (when-not (or taken? (identical? latest held))
                       ((handler "move") latest)))
                   (when-let [^js up (.-lifted g)]
                     (set! (.-lifted g) nil)
                     (when-not taken?
                       ((handler "up") up)))))))))

        start-gesture!
        (fn []
          (clear-timer!)
          (clear-press!)
          (set! (.-starting g) nil)
          (when (= :tool (.-mode g))
            (end-tool!))
          (set! (.-held g) nil)
          (set! (.-mode g) :gesture)
          (set! (.-last g) (fingers g))
          (set! (.-count g) (max (.-count g) (count (.-points g)))))

        ;; a finger down, on the canvas or (`other?`) on a part of it
        ;; with its own handler
        down!
        (fn [^js event other?]
          (let [id  (.-pointerId event)
                pt  (client-point event)
                n   (count (.-points g))]
            (set! (.-points g) (assoc (.-points g) [(.-order g) id] pt))
            (set! (.-order g) (inc (.-order g)))
            (if (zero? n)
              (do (set! (.-taken g) false)
                  (set! (.-start g) pt)
                  (set! (.-t0 g) (js/performance.now))
                  (set! (.-moved g) false)
                  (set! (.-count g) 1)
                  (set! (.-other g) other?)
                  (if (touch/fingers-pan?)
                    (do (set! (.-mode g) :pan)
                        (set! (.-last g) [pt]))
                    (do (set! (.-mode g) :pending)
                        (set! (.-held g) event)
                        (set! (.-press g) event)
                        (set! (.-press-timer g) (ts/schedule long-press-ms long-press!))
                        ;; where it is, now: the shape under it is found
                        ;; meanwhile, as under a mouse that moved there
                        ((handler "move") event)
                        (set! (.-timer g) (ts/schedule hold-ms #(start-tool! nil))))))
              (start-gesture!))))

        on-down
        (mf/use-fn
         (fn [^js event]
           (when (and (not (replayed? event))
                      (contains? #{"touch" "pen"} (.-pointerType event)))
             (set! (.-canvas-touch g) true))
           ;; a finger held back for its tool is kept from the rest of
           ;; the page now, as its handler does once it gets it: the
           ;; drawing of a path ends on a press elsewhere
           (when (and (not (replayed? event))
                      (= "touch" (.-pointerType event))
                      (actions/canvas-press? (.-target event)))
             (.stopPropagation event))
           (if (or (not= "touch" (.-pointerType event)) (replayed? event))
             ((handler "down") event)
             (down! event false))))

        ;; a finger on a part of the canvas with its own handler: it waits
        ;; as one on the canvas does
        on-down-capture
        (mf/use-fn
         (fn [^js event]
           (when (and (= "touch" (.-pointerType event))
                      (not (replayed? event))
                      (not (identical? (.-target event) (.-currentTarget event))))
             (set! (.-canvas-touch g) true)
             (.stopPropagation event)
             (down! event true))))

        on-move
        (mf/use-fn
         (fn [^js event]
           (if (not= "touch" (.-pointerType event))
             ((handler "move") event)
             (let [id  (.-pointerId event)
                   pt  (client-point event)
                   k   (some #(when (= id (second %)) %) (keys (.-points g)))]
               (when (some? k)
                 (set! (.-points g) (assoc (.-points g) k pt))
                 (when (and (some? (.-start g))
                            (> (gpt/distance pt (.-start g)) slop-px))
                   (set! (.-moved g) true)
                   (clear-press!))
                 (case (.-mode g)
                   :pending  (when (.-moved g) (start-tool! event))
                   :starting (set! (.-latest g) event)
                   :tool     ((handler "move") event)
                   :pan     (let [[before] (.-last g)]
                              (set! (.-last g) [pt])
                              (schedule-view! g (- (:x pt) (:x before)) (- (:y pt) (:y before)) 1 pt))
                   :gesture (let [before (.-last g)
                                  after  (fingers g)]
                              (set! (.-last g) after)
                              (when (and (= 2 (count before)) (= 2 (count after)))
                                (let [{:keys [dx dy scale middle]} (touch/pinch-step before after)]
                                  (when (or (> (mth/abs dx) 0) (> (mth/abs dy) 0) (not (mth/close? scale 1)))
                                    (when (or (> (mth/abs (- scale 1)) 0.03)
                                              (> (+ (mth/abs dx) (mth/abs dy)) slop-px))
                                      (set! (.-moved g) true))
                                    (schedule-view! g dx dy scale middle)))))
                   nil))))))

        on-up
        (mf/use-fn
         (fn [^js event]
           (if (not= "touch" (.-pointerType event))
             ((handler "up") event)
             (let [id (.-pointerId event)
                   k  (some #(when (= id (second %)) %) (keys (.-points g)))]
               (when (some? k)
                 (set! (.-points g) (dissoc (.-points g) k))
                 (case (.-mode g)
                   ;; a tap: its tool starts and ends at once, once the
                   ;; shape under it is known
                   :pending (let [^js held (.-held g)]
                              (clear-timer!)
                              (set! (.-held g) nil)
                              (set! (.-tapping g) true)
                              (when-hovered
                               (fn []
                                 (if (deliver-down! held true)
                                   ;; what it is on took the tap: its click,
                                   ;; come or to come, is none for the tool
                                   (do (set! (.-tapping g) false)
                                       (when (some? (.-click g))
                                         (set! (.-click g) nil)
                                         (set! (.-taken g) false)))
                                   (do ((handler "up") event)
                                       (set! (.-tapping g) false)
                                       (if-let [click (.-click g)]
                                         (do (set! (.-click g) nil)
                                             ((handler "click") click)
                                             (deliver-double!))
                                         (wait-double!)))))))
                   ;; lifted before its tool got it: it ends once it starts
                   ;; (see `start-tool!`)
                   :starting (set! (.-lifted g) event)
                   :tool    (when (= :tool (tool-hears :up {:taken? (.-taken g)}))
                              ((handler "up") event))
                   nil)
                 (if (empty? (.-points g))
                   (do
                     ;; fingers tapped together: two undo, three redo
                     (when (and (= :gesture (.-mode g))
                                (not (.-moved g))
                                (< (- (js/performance.now) (.-t0 g)) tap-ms))
                       (case (.-count g)
                         2 (st/emit! dwt/undo)
                         3 (st/emit! dwt/redo)
                         nil))
                     (clear-timer!)
                     (clear-press!)
                     (set! (.-mode g) :idle)
                     (set! (.-held g) nil)
                     (set! (.-start g) nil))
                   ;; one finger left of a gesture: it waits for the others
                   (set! (.-last g) (fingers g))))))))

        ;; the click of a tap that waits comes after it
        on-tap-click
        (mf/use-fn
         (fn [event]
           (case (tool-hears :click {:tapping? (.-tapping g) :taken? (.-taken g)})
             :wait (set! (.-click g) event)
             ;; the finger whose press a guide took (see `take-replay!`):
             ;; the next click is the tool's again
             :none (set! (.-taken g) false)
             (do ((handler "click") event)
                 (deliver-double!)))))

        ;; the double click of a double tap comes as its touch ends (see
        ;; `touch/init!`), before its second tap reached the tool and
        ;; before the click of it: it waits for both, a mouse's comes after
        ;; them (a press that came late would end what it starts, the
        ;; edition of a text)
        on-tap-double-click
        (mf/use-fn
         (fn [event]
           (if (.-canvas-touch g)
             (do (set! (.-double-tapped g) true)
                 (deliver-double!)
                 (set! (.-dblclick g) event)
                 (when-not (.-tapping g)
                   (wait-double!)))
             ((handler "dblclick") event))))

        ;; a finger held opens the menu itself (see `long-press!`): the
        ;; one a browser opens for it then would come twice
        on-menu
        (mf/use-fn
         (fn [event]
           (cond
             ;; held on a part with no menu of its own: the selection's
             (held-menu? event)
             (do (.preventDefault ^js event)
                 (selection-menu! (or (.-nativeEvent ^js event) event)))

             (seq (.-points g))
             (.preventDefault ^js event)

             :else
             ((handler "menu") event))))]

    ;; a finger lifted where the canvas did not hear it (its element went
    ;; as the page rendered anew) is let go all the same, once what heard
    ;; it had its turn: else the next finger would count as a second one,
    ;; its tap would make a gesture and reach no tool
    (mf/with-effect []
      (let [on-lift
            (fn [^js event]
              (when (= "touch" (.-pointerType event))
                (let [id (.-pointerId event)]
                  (js/setTimeout
                   (fn []
                     (when-let [k (some #(when (= id (second %)) %) (keys (.-points g)))]
                       (set! (.-points g) (dissoc (.-points g) k))
                       (when (empty? (.-points g))
                         (when (= :tool (.-mode g))
                           (end-tool!))
                         (clear-timer!)
                         (clear-press!)
                         (set! (.-starting g) nil)
                         (set! (.-held g) nil)
                         (set! (.-start g) nil)
                         (set! (.-mode g) :idle))))
                   0))))
            opts #js {:capture true}]
        (.addEventListener js/window "pointerup" on-lift opts)
        (.addEventListener js/window "pointercancel" on-lift opts)
        (fn []
          (.removeEventListener js/window "pointerup" on-lift opts)
          (.removeEventListener js/window "pointercancel" on-lift opts))))

    ;; a finger or a pen on the canvas with the text tool, or tapped
    ;; twice on a text it edits then, lifted: the keyboard of the screen
    ;; opens for the text, as the touch ends (iOS opens it then only, see
    ;; `touch/prime-keyboard!`; the double click of the double tap came
    ;; just before, see `on-tap-double-click`); not for two fingers,
    ;; which move the canvas
    (mf/with-effect []
      (let [on-touch-end
            (fn [^js event]
              (when (and (.-canvas-touch g)
                         (zero? (.. event -touches -length)))
                (let [double? (.-double-tapped g)
                      ^js touch (aget (.-changedTouches event) 0)]
                  (set! (.-canvas-touch g) false)
                  (set! (.-double-tapped g) false)
                  (when (and (= 1 (.-count g))
                             (or (text-tool?)
                                 (and double? (some? touch)
                                      (text-to-edit? (gpt/point (.-clientX touch) (.-clientY touch))))))
                    (touch/prime-keyboard!)))))
            opts #js {:capture true :passive true}]
        (.addEventListener js/window "touchend" on-touch-end opts)
        #(.removeEventListener js/window "touchend" on-touch-end opts)))

    [on-down on-move on-up on-up on-tap-click on-menu on-down-capture on-tap-double-click]))
