;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.viewer.device-fold
  "The iPhone Duo of the view mode unfolding as it goes from closed to
  open, and folding back (see `app.main.data.viewer.fold`). Over the
  stage, in place of the drawing of the device, its screen and its
  cutouts, hidden meanwhile, the half with the cover turns about the
  hinge over the half behind, in perspective, shaded as it turns away
  and as thick as it is, while the device goes to where and how large
  it shows. As the real one does (see `dvfold/moment`), the cover blurs
  from its free end to the hinge as it starts to open, its glass catching
  the light, the open screen on the half that turns is blurred as it
  moves, and the one on the half that stays is sharp throughout. The
  screen that comes shows as the view mode draws it, frame by frame; the
  one that goes, as it was."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data.macros :as dm]
   [app.common.math :as mth]
   [app.main.data.viewer.devices :as dvd]
   [app.main.data.viewer.fold :as dvfold]
   [app.main.ui.viewer.device-frame :refer [parts-drawing*]]
   [app.util.dom :as dom]
   [rumext.v2 :as mf]))

(def ^:private wait-ms
  "How long, at most, the Duo waits for the screen that comes to be
  drawn, ms: it shows as it showed meanwhile."
  400)

(def ^:private shade
  "How dark a half gets as it turns away, at most."
  0.6)

(def ^:private shadow
  "How dark the shadow the half that turns casts on the other gets."
  0.45)

(def ^:private screen-blur
  "How blurred a screen gets as the Duo folds, at the most, px of the open
  drawing (see `dvfold/moment`): what it shows changes its size."
  16)

(def ^:private blur-pad
  "Px of the open drawing a screen is drawn on past its edges, its edges
  drawn on out (see `draw-screen!`): it blurs to its edges."
  (* 2.5 screen-blur))

(def ^:private seam
  "Px of the open drawing the half behind takes past the hinge, under the
  half that turns: their edges meet without a gap."
  1)

(defn- visible?
  [^js node]
  (if (fn? (.-checkVisibility node))
    (.checkVisibility node #js {:visibilityProperty true})
    true))

(defn screen-picture
  "What the screen `section` of the view mode shows now, as a canvas
  (`into`, else a new one) as many px as it shows on the device: the
  canvases the board is drawn on where they show in it, over its
  background. Nil when it shows none (the SVG renderer draws none)."
  [^js section ^js into]
  (when-let [canvases (some-> section (dom/query-all "canvas") (seq))]
    (let [rect   (.getBoundingClientRect section)
          dpr    (or (.-devicePixelRatio js/window) 1)
          w      (max 1 (mth/round (* dpr (.-width rect))))
          h      (max 1 (mth/round (* dpr (.-height rect))))
          ^js canvas (or into (.createElement js/document "canvas"))]
      (when (or (not= w (.-width canvas)) (not= h (.-height canvas)))
        (set! (.-width canvas) w)
        (set! (.-height canvas) h))
      (when-let [^js ctx (.getContext canvas "2d")]
        (.setTransform ctx 1 0 0 1 0 0)
        (.clearRect ctx 0 0 w h)
        (set! (.-fillStyle ctx) (.-backgroundColor (js/getComputedStyle section)))
        (.fillRect ctx 0 0 w h)
        (doseq [^js c canvases]
          (when (and (pos? (.-width c)) (pos? (.-height c)) (visible? c))
            (let [r (.getBoundingClientRect c)]
              (.drawImage ctx c
                          (* dpr (- (.-left r) (.-left rect)))
                          (* dpr (- (.-top r) (.-top rect)))
                          (* dpr (.-width r))
                          (* dpr (.-height r)))))))
      canvas)))

(defn- draw-screen!
  "The part of the screen from `u0` to `u1` of its width, as the device
  stands, of `picture` (see `screen-picture`) on the canvas `target`,
  `pad` px in from each of its edges: past them, what the screen shows
  on, and where the screen ends its edges drawn on out, so that it blurs
  to its edges as a screen does, not into the dark."
  [^js target ^js picture landscape? u0 u1 pad]
  (when (and (some? target) (some? picture))
    (when-let [^js ctx (.getContext target "2d")]
      (let [tw (.-width target)
            th (.-height target)
            p  (mth/floor (min pad (/ tw 4) (/ th 4)))
            iw (- tw (* 2 p))
            ih (- th (* 2 p))
            [a b c d e f] (dvfold/screen-matrix landscape? u0 u1
                                                (.-width picture) (.-height picture) iw ih)]
        (.setTransform ctx 1 0 0 1 0 0)
        (.clearRect ctx 0 0 tw th)
        ;; across a hinge the screen goes on
        (let [x0 (if (pos? u0) 0 p)
              x1 (if (< u1 1) tw (+ p iw))]
          (.save ctx)
          (.beginPath ctx)
          (.rect ctx x0 p (- x1 x0) ih)
          (.clip ctx)
          (.setTransform ctx a b c d (+ e p) (+ f p))
          (.drawImage ctx picture 0 0)
          (.restore ctx)
          ;; at its ends, its edges drawn on out, each a row or a column as
          ;; it is (smoothed, it would take in what is clear past it)
          (when (pos? p)
            (set! (.-imageSmoothingEnabled ctx) false)
            (when (zero? u0) (.drawImage ctx target p p 1 ih 0 p p ih))
            (when (= 1 u1) (.drawImage ctx target (+ p iw -1) p 1 ih (+ p iw) p p ih))
            (.drawImage ctx target 0 p tw 1 0 0 tw p)
            (.drawImage ctx target 0 (+ p ih -1) tw 1 0 (+ p ih) tw p)
            (set! (.-imageSmoothingEnabled ctx) true)))))))

(defn- box-style
  "The style of a box `{:x :y :w :h}` with its corners round by `radii`
  (`[top-left top-right bottom-right bottom-left]`), as React takes it."
  ([box] (box-style box nil))
  ([{:keys [x y w h]} radii]
   (let [style #js {:left x :top y :width w :height h}]
     (when (vector? radii)
       (let [[tl tr br bl] radii]
         (unchecked-set style "borderRadius" (dm/str tl "px " tr "px " br "px " bl "px"))))
     style)))

(defn- off-middle
  "How far the middle of the stage `node` is from the middle of the
  device that comes in `fold` (see `use-fold`), which the view mode lays
  out in the middle of its stage: `[dx dy]`, none before it is laid out."
  [^js node {:keys [change open closed]}]
  (let [{:keys [x y w h]} (if (= change :unfold) open closed)
        sw (some-> node .-clientWidth)
        sh (some-> node .-clientHeight)]
    (if (and (pos? sw) (pos? sh) (number? x))
      [(- (/ sw 2) (+ x (/ w 2))) (- (/ sh 2) (+ y (/ h 2)))]
      [0 0])))

(defn- radii-of
  "The corners of a rect of a drawing (see `dvd/geometry`), as a vector."
  [{:keys [r]}]
  (if (vector? r) r [r r r r]))

(mf/defc device-fold*
  "The fold `fold` of the iPhone Duo (see `use-fold`) in its `finish`,
  over the stage it is in, the layers of the device (`live`, refs)
  hidden meanwhile: from the picture its screen had (`:picture`), to
  the screen of `screen-ref` as it is drawn, once `ready` (a fn that
  gives a promise) says it shows the board, or a while. `on-done` is
  called once it ends."
  [{:keys [fold finish screen-ref live ready on-done]}]
  (let [{:keys [change open closed picture]} fold
        plan       (mf/with-memo [open closed] (dvfold/plan open closed))
        unfold?    (= change :unfold)

        group-ref  (mf/use-ref nil)
        flap-ref   (mf/use-ref nil)
        left-ref   (mf/use-ref nil)
        right-ref  (mf/use-ref nil)
        cover-ref  (mf/use-ref nil)
        ;; the cover blurred, shown from its free end on (see `dvfold/moment`)
        blurred-ref (mf/use-ref nil)
        sweep-ref  (mf/use-ref nil)
        front-ref  (mf/use-ref nil)
        back-ref   (mf/use-ref nil)
        shadow-ref (mf/use-ref nil)
        spine-ref  (mf/use-ref nil)
        glint-ref  (mf/use-ref nil)
        plan-ref   (mf/use-ref nil)
        fold-box-ref (mf/use-ref nil)
        fold-ref   (mf/use-ref nil)
        ;; poses the fold again, its plan changed
        again-ref  (mf/use-ref nil)]

    ;; the latest plan, for the frames to come: the stage of the device
    ;; that comes may change meanwhile (see `use-fold`)
    (mf/set-ref-val! plan-ref plan)
    (mf/set-ref-val! fold-ref fold)

    (mf/with-layout-effect []
      (when (some? plan)
        (let [section  (mf/ref-val screen-ref)
              nodes    (into [] (keep mf/ref-val) live)
              opacity  (mapv #(.. ^js % -style -opacity) nodes)
              scratch  (.createElement js/document "canvas")
              state    (volatile! {:cancelled false :frame nil :moment (dvfold/moment change 0) :scale nil})

              halves   (fn []
                         (let [{go :open :keys [hinge]} (mf/ref-val plan-ref)
                               {:keys [x w]} (:screen go)]
                           [(/ (- hinge x) w) (/ (- hinge seam x) w)]))
              open!    (fn [picture]
                         (let [[u u-seam] (halves)
                               landscape? (:landscape? (:open (mf/ref-val fold-ref)))]
                           (draw-screen! (mf/ref-val left-ref) picture landscape? 0 u (:pad @state))
                           (draw-screen! (mf/ref-val right-ref) picture landscape? u-seam 1 (:pad @state))))
              cover!   (fn [picture]
                         (doseq [ref [cover-ref blurred-ref]]
                           (draw-screen! (mf/ref-val ref) picture
                                         (:landscape? (:closed (mf/ref-val fold-ref))) 0 1 (:pad @state))))
              ;; the screen that comes, as it is drawn now
              mirror!  (fn []
                         (when-let [picture (screen-picture section scratch)]
                           (if unfold? (open! picture) (cover! picture))))

              ;; its canvases as many px as the screens show at the most,
              ;; the one that goes drawn again on them
              size!    (fn []
                         (let [{go :open gc :closed :keys [hinge cover scale]} (mf/ref-val plan-ref)
                               {:keys [x w h]} (:screen go)
                               k     (* scale (or (.-devicePixelRatio js/window) 1))
                               ;; as large as its screen and its pad round it
                               size  (fn [^js canvas cw ch]
                                       (when (some? canvas)
                                         (set! (.-width canvas) (max 1 (mth/ceil (* k (+ cw (* 2 blur-pad))))))
                                         (set! (.-height canvas) (max 1 (mth/ceil (* k (+ ch (* 2 blur-pad))))))
                                         (let [style (.-style canvas)]
                                           (unchecked-set style "left" (dm/str (- blur-pad) "px"))
                                           (unchecked-set style "top" (dm/str (- blur-pad) "px"))
                                           (unchecked-set style "width" (dm/str (+ cw (* 2 blur-pad)) "px"))
                                           (unchecked-set style "height" (dm/str (+ ch (* 2 blur-pad)) "px")))))]
                           (when (not= scale (:scale @state))
                             (vswap! state assoc :scale scale :pad (* k blur-pad))
                             (size (mf/ref-val left-ref) (- hinge x) h)
                             (size (mf/ref-val right-ref) (- (+ x w) (- hinge seam)) h)
                             (doseq [ref [cover-ref blurred-ref]]
                               (size (mf/ref-val ref)
                                     (* (get-in gc [:screen :w]) (/ (:w cover) (:w gc)))
                                     (* (get-in gc [:screen :h]) (/ (:h cover) (:h gc)))))
                             (if unfold? (cover! picture) (open! picture)))))

              pose!    (fn [{:keys [p sweep left glint] :as moment}]
                         (let [plan  (mf/ref-val plan-ref)
                               blur  (fn [k]
                                       (let [px (* screen-blur k)]
                                         (if (< px 0.05) "none" (dm/str "blur(" px "px)"))))
                               pose  (dvfold/pose plan p)
                               angle (:angle pose)
                               cos   (js/Math.cos (/ (* angle js/Math.PI) 180))
                               sin   (js/Math.sin (/ (* angle js/Math.PI) 180))
                               over  (max 0 (- cos))]
                           (vswap! state assoc :moment moment)
                           ;; about the middle of the stage as it is now: the
                           ;; layouts follow a frame later (see `use-fold`)
                           (some-> (mf/ref-val group-ref) .-style
                                   (unchecked-set "transform"
                                                  (let [[ox oy] (off-middle (mf/ref-val fold-box-ref)
                                                                            (mf/ref-val fold-ref))]
                                                    (dm/str "translate(" ox "px," oy "px) "
                                                            (dvfold/pose-transform plan pose)))))
                           (some-> (mf/ref-val flap-ref) .-style
                                   (unchecked-set "transform" (dm/str "rotateY(" angle "deg)")))
                           ;; each face darker as it turns away
                           (some-> (mf/ref-val front-ref) .-style
                                   (unchecked-set "opacity" (* shade (min 1 (max 0 (- 1 cos))))))
                           (some-> (mf/ref-val back-ref) .-style
                                   (unchecked-set "opacity" (* shade (min 1 (max 0 (+ 1 cos))))))
                           ;; the shadow of the half that turns, under it
                           (when-let [^js node (mf/ref-val shadow-ref)]
                             (unchecked-set (.-style node) "opacity" (* shadow sin))
                             (unchecked-set (.-style node) "background"
                                            (dm/str "linear-gradient(to right, rgb(0 0 0 / 85%) 0%, "
                                                    "rgb(0 0 0 / 0%) " (+ 15 (* 85 over)) "%)")))
                           ;; closed, the half behind shows past the hinge
                           (some-> (mf/ref-val spine-ref) .-style
                                   (unchecked-set "opacity" (max 0 (- 1 (/ p 0.3)))))
                           ;; what the screens show, blurred as it changes size
                           ;; the open screen on the half that turns blurred as it
                           ;; moves; the cover blurred from its free end on
                           (some-> (mf/ref-val left-ref) .-style (unchecked-set "filter" (blur left)))
                           (when-let [^js node (mf/ref-val sweep-ref)]
                             (let [at   (- (* sweep 140) 40)
                                   mask (dm/str "linear-gradient(to left, #000 " at "%, transparent " (+ at 40) "%)")
                                   style (.-style node)]
                               (unchecked-set style "visibility" (if (pos? sweep) "visible" "hidden"))
                               (unchecked-set style "maskImage" mask)
                               (unchecked-set style "WebkitMaskImage" mask)))
                           ;; a gleam crossing the glass of the cover
                           (when-let [^js node (mf/ref-val glint-ref)]
                             (unchecked-set (.-style node) "opacity" (if (some? glint) (js/Math.sin (* js/Math.PI glint)) 0))
                             (unchecked-set (.-style node) "backgroundPositionX" (dm/str (* 100 (- 1 (or glint 0))) "%")))))

              done!    (fn []
                         (vswap! state assoc :cancelled true)
                         (some-> (:frame @state) js/cancelAnimationFrame)
                         (some-> ^js (:observer @state) (.disconnect))
                         (mf/set-ref-val! again-ref nil)
                         (doseq [[^js node value] (map vector nodes opacity)]
                           (unchecked-set (.-style node) "opacity" value))
                         (dom/set-style! section "pointer-events" ""))

              play!    (fn []
                         (let [duration (dvfold/duration change)]
                           (letfn [(step [now]
                                     (when-not (:cancelled @state)
                                       ;; from its first frame, on the clock of the frames
                                       (let [start (or (:start @state) (:start (vswap! state assoc :start now)))
                                             t     (/ (- now start) duration)]
                                         (mirror!)
                                         (pose! (dvfold/moment change t))
                                         (if (< t 1)
                                           (vswap! state assoc :frame (js/requestAnimationFrame step))
                                           (do (done!) (on-done))))))]
                             (vswap! state assoc :frame (js/requestAnimationFrame step)))))]

          ;; the device that goes, as it was
          (size!)
          (doseq [^js node nodes]
            (unchecked-set (.-style node) "opacity" "0"))
          (dom/set-style! section "pointer-events" "none")
          (pose! (:moment @state))
          ;; posed again as the plan changes, and as the stage does, before
          ;; it shows so (the preview of the workspace moves it)
          (mf/set-ref-val! again-ref (fn [] (size!) (pose! (:moment @state))))
          (when-let [observer (.-ResizeObserver js/window)]
            (vswap! state assoc :observer
                    (doto (new observer (fn [] (pose! (:moment @state))))
                      (.observe (mf/ref-val fold-box-ref)))))

          (-> (js/Promise.race #js [(ready) (js/Promise. #(js/setTimeout % wait-ms))])
              (.then (fn [_] (when-not (:cancelled @state) (play!)))))
          done!)))

    (mf/with-layout-effect [plan]
      (some-> (mf/ref-val again-ref) (apply [])))

    (when (some? plan)
      (let [{go :open gc :closed :keys [hinge left right cover thickness perspective]} plan
            screen   (:screen go)
            [rtl rtr rbr rbl] (:radii screen)
            middle   (+ (:y left) (/ (:h left) 2))
            cscreen  (:screen gc)
            ;; px of the closed drawing on the open one
            cx       (/ (:w cover) (:w gc))
            cy       (/ (:h cover) (:h gc))
            body     (first (dvfold/cover-parts gc))
            edge-in  (:edge-inset plan)
            sheet    #js {:width (:w go) :height (:h go)}]
        [:div {:ref fold-box-ref :class (stl/css :fold)}
         [:div {:ref group-ref
                :class (stl/css :group)
                :style sheet}

          ;; the half behind, right of the hinge
          [:div {:class (stl/css :sheet)
                 :style #js {:width (:w go)
                             :height (:h go)
                             :clipPath (dm/str "inset(0 0 0 " (- hinge seam) "px)")}}
           [:> parts-drawing* {:parts (:parts go) :w (:w go) :h (:h go) :finish finish}]
           [:div {:class (stl/css :screen)
                  :style (box-style {:x (- hinge seam) :y (:y screen)
                                     :w (- (+ (:x screen) (:w screen)) (- hinge seam)) :h (:h screen)}
                                    [0 rtr rbr 0])}
            [:canvas {:ref right-ref :class (stl/css :pixels)}]]
           [:div {:ref shadow-ref
                  :class (stl/css :shadow)
                  :style (box-style right (radii-of right))}]]

          ;; closed, the half behind past the hinge
          [:div {:ref spine-ref
                 :class (stl/css :sheet)
                 :style (box-style cover)}
           [:> parts-drawing* {:parts (dvfold/spine-parts gc) :w (:w gc) :h (:h gc) :finish finish}]]

          ;; the half that turns about the hinge, about the middle of its
          ;; thickness, looked at from in front of the hinge: lying, its
          ;; faces are as large as the half behind
          [:div {:class (stl/css :sheet)
                 :style #js {:width (:w go)
                             :height (:h go)
                             :perspective (dm/str perspective "px")
                             :perspectiveOrigin (dm/str hinge "px " middle "px")}}
           [:div {:ref flap-ref
                  :class (stl/css :flap)
                  :style {:width hinge
                          :height (:h go)
                          :transformOrigin (dm/str hinge "px " middle "px " (- (/ thickness 2)) "px")}}
            ;; open, the left half of the screen
            [:div {:class (stl/css :face :front)}
             [:div {:class (stl/css :sheet) :style sheet}
              [:> parts-drawing* {:parts (:parts go) :w (:w go) :h (:h go) :finish finish}]
              [:div {:class (stl/css :screen)
                     :style (box-style {:x (:x screen) :y (:y screen)
                                        :w (- hinge (:x screen)) :h (:h screen)}
                                       [rtl 0 0 rbl])}
               [:canvas {:ref left-ref :class (stl/css :pixels)}]]
              [:div {:ref front-ref :class (stl/css :sheet :shade) :style sheet}
               [:> parts-drawing* {:parts [(assoc left :role :shade)] :w (:w go) :h (:h go)}]]]]

            ;; its side at its free end, round at its ends, as it shows past
            ;; the face that turns
            [:div {:class (stl/css :edge)
                   :data-finish (dvd/parse-finish finish)
                   :style {:left (:x left)
                           :top (+ (:y left) edge-in)
                           :width thickness
                           :height (- (:h left) (* 2 edge-in))
                           :borderRadius (/ thickness 2)}}]

            ;; closed, the cover
            [:div {:class (stl/css :face :back)
                   :style {:transform (dm/str "translateZ(" (- thickness) "px) rotateY(180deg)")}}
             [:div {:class (stl/css :sheet)
                    :style (box-style (update cover :x - hinge))}
              [:> parts-drawing* {:parts (dvfold/cover-parts gc) :w (:w gc) :h (:h gc) :finish finish}]
              [:div {:class (stl/css :screen)
                     :style (box-style {:x (* cx (:x cscreen)) :y (* cy (:y cscreen))
                                        :w (* cx (:w cscreen)) :h (* cy (:h cscreen))}
                                       (mapv #(* cx %) (:radii cscreen)))}
               [:canvas {:ref cover-ref :class (stl/css :pixels)}]
               [:div {:ref sweep-ref :class (stl/css :layer)}
                [:canvas {:ref blurred-ref
                          :class (stl/css :pixels)
                          :style {:filter (dm/str "blur(" screen-blur "px)")}}]]
               [:div {:ref glint-ref :class (stl/css :glint)}]]
              [:> parts-drawing* {:parts (:cutouts gc) :w (:w gc) :h (:h gc) :finish finish}]
              [:div {:ref back-ref :class (stl/css :sheet :shade) :style #js {:width (:w cover) :height (:h cover)}}
               [:> parts-drawing* {:parts [(assoc body :role :shade)] :w (:w gc) :h (:h gc)}]]]]]]]]))))

(defn- reduced-motion?
  "Whether whoever looks asked their system for less motion."
  []
  (and (fn? (.-matchMedia js/window))
       (true? (.-matches (.matchMedia js/window "(prefers-reduced-motion: reduce)")))))

(defn- middle
  "The middle of the device of `layout` (see `dvd/layout`), the middle of
  its stage."
  [{:keys [x y w h]}]
  [(+ x (/ w 2)) (+ y (/ h 2))])

(defn- moved
  "`layout` (see `dvd/layout`) moved by `[dx dy]` on its stage."
  [layout [dx dy]]
  (-> layout
      (update :x + dx)
      (update :y + dy)
      (update-in [:screen :x] + dx)
      (update-in [:screen :y] + dy)))

(defn- followed
  "`fold` (see `use-fold`) as the device that comes shows now, at
  `layout`: its stage changed (the preview of the workspace makes room
  for both devices meanwhile). The one that goes stays as large where it
  was about the middle of the stage."
  [{:keys [change] :as fold} layout]
  (let [coming (if (= change :unfold) :open :closed)
        going  (if (= change :unfold) :closed :open)
        [x0 y0] (middle (get fold coming))
        [x1 y1] (middle layout)]
    (-> fold
        (assoc coming layout)
        (update going moved [(- x1 x0) (- y1 y0)]))))

(defn use-fold
  "The iPhone Duo of `layout` (see `dvd/layout`), the device `kind`,
  unfolding or folding as it goes from closed to open or back: `[fold
  done]`, the fold to show (see `device-fold*`) until `done` is called,
  else nil. The screen of `screen-ref` is taken as it shows while the
  view mode renders the device that comes: drawn, the one that goes is
  gone. None for whoever asked for less motion, or without a picture of
  the screen (the SVG renderer). `on-fold`, if any, is called with true
  as one starts, before anything else hears of the device that comes,
  and with false once none shows any more."
  ([screen-ref layout kind]
   (use-fold screen-ref layout kind nil))
  ([screen-ref layout kind on-fold]
   (let [before-ref (mf/use-ref nil)
         taken-ref  (mf/use-ref nil)
         count-ref  (mf/use-ref 0)
         shown-ref  (mf/use-ref false)
         fold*      (mf/use-state nil)
         fold       (deref fold*)
         before     (mf/ref-val before-ref)
         done       (mf/use-fn #(reset! fold* nil))]

     ;; once for each change, before it shows
     (when (and (some? layout)
                (some? (dvfold/change (:kind before) kind))
                (not (identical? before (:before (mf/ref-val taken-ref)))))
       (mf/set-ref-val! taken-ref {:before before
                                   :picture (screen-picture (mf/ref-val screen-ref) nil)}))

     (mf/with-layout-effect [layout kind]
       (let [before (mf/ref-val before-ref)
             taken  (mf/ref-val taken-ref)
             change (when (some? layout) (dvfold/change (:kind before) kind))]
         (mf/set-ref-val! before-ref (when (some? layout) {:layout layout :kind kind}))
         (mf/set-ref-val! taken-ref nil)
         (cond
           (and (some? change)
                (identical? before (:before taken))
                (some? (:picture taken))
                (not (reduced-motion?)))
           (let [n (inc (mf/ref-val count-ref))]
             (mf/set-ref-val! count-ref n)
             (reset! fold* {:key n
                            :change change
                            :open (if (= change :unfold) layout (:layout before))
                            :closed (if (= change :unfold) (:layout before) layout)
                            :picture (:picture taken)})
             (when (fn? on-fold) (on-fold true)))

           ;; the same device, its stage changed
           (and (some? layout) (= kind (:kind before)))
           (swap! fold* #(when (some? %) (followed % layout)))

           :else
           (reset! fold* nil))))

     ;; once it ends, by itself or for another device
     (mf/with-effect [(some? fold)]
       (let [shown? (some? fold)]
         (when (and (not shown?) (mf/ref-val shown-ref) (fn? on-fold))
           (on-fold false))
         (mf/set-ref-val! shown-ref shown?)))

     [fold done])))
