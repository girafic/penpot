;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns common-tests.types.animation-test
  (:require
   [app.common.animation.css :as acss]
   [app.common.animation.export :as aexp]
   [app.common.animation.lottie :as alottie]
   [app.common.animation.svg :as asvg]
   [app.common.data :as d]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.modifiers :as cgm]
   [app.common.geom.path-walk :as gpw]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.schema :as sm]
   [app.common.types.animation :as cta]
   [app.common.types.animation-follow :as ctaf]
   [app.common.types.animation-layout :as ctal]
   [app.common.types.animation-outline :as ctao]
   [app.common.types.animation-paint :as ctap]
   [app.common.types.animation-style :as ctas]
   [app.common.types.animation-text-style :as ctat]
   [app.common.types.audio-clip :as ctau]
   [app.common.types.color :as clr]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.path.morph :as morph]
   [app.common.types.shape :as cts]
   [app.common.types.text :as txt]
   [app.common.types.text-units :as tu]
   [app.common.uuid :as uuid]
   [clojure.string :as str]
   [clojure.test :as t]
   [common-tests.types.shape-decode-encode-test :refer [json-roundtrip]]))

(defn- mk-timeline []
  (cta/make-timeline {:board-id (uuid/next) :name "Test" :duration 1000}))

(t/deftest make-timeline-defaults
  (let [board-id (uuid/next)
        tl (cta/make-timeline {:board-id board-id})]
    (t/is (= board-id (:board-id tl)))
    (t/is (= "Animation" (:name tl)))
    (t/is (= cta/default-duration (:duration tl)))
    (t/is (= {} (:tracks tl)))
    (t/is (cta/valid-timeline? tl))))

(t/deftest timeline-requires-board-id
  (t/is (cta/valid-timeline? (mk-timeline)))
  (t/is (not (cta/valid-timeline? (dissoc (mk-timeline) :board-id)))))

(t/deftest add-and-remove-keyframe
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 500 :property :x :value 100}))
        kfs (get-in tl [:tracks sid :keyframes])]
    (t/is (= 2 (count kfs)))
    (t/is (= [0 500] (mapv :time kfs)))
    (t/is (cta/valid-timeline? tl))

    (t/testing "re-adding the same time/property replaces the value"
      (let [tl2 (cta/add-keyframe tl sid {:time 0 :property :x :value 42})
            kfs (get-in tl2 [:tracks sid :keyframes])]
        (t/is (= 2 (count kfs)))
        (t/is (= 42 (:value (first kfs))))))

    (t/testing "removing the last keyframe drops the track"
      (let [first-id  (:id (first kfs))
            second-id (:id (second kfs))
            tl2 (-> tl
                    (cta/remove-keyframe sid first-id)
                    (cta/remove-keyframe sid second-id))]
        (t/is (nil? (cta/get-track tl2 sid)))))))

(t/deftest linear-interpolation
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing :linear})
                (cta/add-keyframe sid {:time 1000 :property :x :value 100 :easing :linear}))]
    (t/testing "before first / after last keyframe clamps"
      (t/is (= 0 (get-in (cta/values-at tl -50) [sid :x])))
      (t/is (= 100 (get-in (cta/values-at tl 2000) [sid :x]))))

    (t/testing "midpoint interpolates linearly"
      (t/is (mth/close? 50.0 (double (get-in (cta/values-at tl 500) [sid :x])) 0.001)))

    (t/testing "quarter point"
      (t/is (mth/close? 25.0 (double (get-in (cta/values-at tl 250) [sid :x])) 0.001)))))

(t/deftest step-interpolation-holds-value
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :opacity :value 0 :interpolation :step})
                (cta/add-keyframe sid {:time 1000 :property :opacity :value 1}))]
    (t/is (= 0 (get-in (cta/values-at tl 999) [sid :opacity])))
    (t/is (= 1 (get-in (cta/values-at tl 1000) [sid :opacity])))))

(t/deftest cubic-bezier-bounds-and-monotonic
  (let [curve [0.42 0.0 0.58 1.0]]
    (t/is (= 0.0 (cta/cubic-bezier curve 0.0)))
    (t/is (= 1.0 (cta/cubic-bezier curve 1.0)))
    (t/testing "ease-in-out stays within [0,1] and is monotonic"
      (loop [t 0.0 prev -1.0]
        (when (<= t 1.0)
          (let [v (cta/cubic-bezier curve t)]
            (t/is (and (>= v -0.0001) (<= v 1.0001)))
            (t/is (>= v (- prev 0.0001)))
            (recur (+ t 0.1) v)))))))

(t/deftest values-at-multiple-properties
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 1000 :property :x :value 200})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        vs  (cta/values-at tl 500)]
    (t/is (mth/close? 100.0 (double (get-in vs [sid :x])) 0.001))
    (t/is (mth/close? 0.5 (double (get-in vs [sid :opacity])) 0.001))))

(t/deftest values-at-follows-the-keyframes
  (let [sid   (uuid/next)
        other (uuid/next)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 1000 :property :x :value 200})
                  (cta/add-keyframe sid {:time 0 :property :x :value 0})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        x     #(double (get-in (cta/values-at %1 %2) [%3 :x]))]
    (t/testing "the same keyframes give the same values every time"
      (t/is (= (cta/values-at tl 250) (cta/values-at tl 250)))
      (t/is (mth/close? 50.0 (x tl 250 sid) 0.001))
      (t/is (mth/close? 150.0 (x tl 750 sid) 0.001)))
    (t/testing "changed keyframes play as they are now"
      (let [moved (cta/add-keyframe tl sid {:time 1000 :property :x :value 400})]
        (t/is (mth/close? 200.0 (x moved 500 sid) 0.001))
        (t/is (mth/close? 100.0 (x tl 500 sid) 0.001))))
    (t/testing "two layers with the same keyframes both play them"
      (let [shared (assoc-in tl [:tracks other] (assoc (cta/get-track tl sid) :shape-id other))
            values (cta/values-at shared 500)]
        (t/is (= (get values sid) (get values other)))
        (t/is (mth/close? 0.5 (double (get-in values [other :opacity])) 0.001))))))

(t/deftest timeline->opacity-only-opacity
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                (cta/add-keyframe sid {:time 1000 :property :opacity :value 0})
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 1000 :property :x :value 50}))
        op  (cta/timeline->opacity tl 500)]
    (t/is (contains? op sid))
    (t/is (mth/close? 0.5 (double (get op sid)) 0.001))))

(t/deftest the-modifiers-of-a-shape-follow-its-values
  (let [shape  (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        origin (gpt/point 0 0)
        mods   #(cta/shape->modifiers shape %1 origin nil %2)
        held   (mods {:x 10 :opacity 0.5} nil)]
    (t/testing "the same values give the same modifiers, a held layer each frame"
      (t/is (= held (mods {:x 10 :opacity 0.5} nil)))
      #?(:cljs (t/is (identical? held (mods {:x 10 :opacity 0.5} nil)) "not made again")))
    (t/testing "other values give the modifiers of those"
      (let [moved (mods {:x 20 :opacity 0.5} nil)]
        (t/is (not= held moved))
        (t/is (mth/close? 20.0 (double (:x (gpt/transform (gpt/point 0 0) (ctm/modifiers->transform moved))))))))
    (t/testing "another shape, origin or track gives its own"
      (let [other (assoc shape :opacity 0.9)]
        (t/is (= held (cta/shape->modifiers other {:x 10 :opacity 0.5} origin nil nil)))
        (t/is (not= held (cta/shape->modifiers shape {:x 10 :opacity 0.5} (gpt/point 5 0) nil nil)))
        (t/is (= held (mods {:x 10 :opacity 0.5} {:shape-id (:id shape)})))))))

(t/deftest timeline->modif-tree-moves-shape
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        objects {sid shape}
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :x :value (-> shape :selrect :x)})
                  (cta/add-keyframe sid {:time 1000 :property :x
                                         :value (+ (-> shape :selrect :x) 100)}))
        ;; at t=0 there is no displacement -> empty modifiers (no entry)
        tree0 (ctaf/timeline->modif-tree tl objects 0)
        ;; at t=1000 the shape should move +100 in x
        tree1 (ctaf/timeline->modif-tree tl objects 1000)]
    (t/is (not (contains? tree0 sid)))
    (t/is (contains? tree1 sid))
    (t/is (some? (get-in tree1 [sid :modifiers])))))

(t/deftest width-and-height-resize-the-shape
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 40})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :width :value 100})
                  (cta/add-keyframe sid {:time 1000 :property :width :value 200})
                  (cta/add-keyframe sid {:time 0 :property :height :value 40})
                  (cta/add-keyframe sid {:time 1000 :property :height :value 80}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        shape' (gsh/transform-shape shape mods)]
    (t/is (mth/close? 200.0 (double (-> shape' :selrect :width)) 0.01))
    (t/is (mth/close? 80.0 (double (-> shape' :selrect :height)) 0.01))))

(t/deftest a-turned-shape-resizes-along-its-sides
  ;; As its width changes in the design tab: no skew.
  (let [rect   (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 40})
        shape  (gsh/transform-shape rect (ctm/rotation (ctm/empty) (gpt/point 50 20) 30))
        sid    (:id shape)
        tl     (-> (mk-timeline)
                   (cta/add-keyframe sid {:time 0 :property :width :value 100})
                   (cta/add-keyframe sid {:time 1000 :property :width :value 200}))
        mods   (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        shape' (gsh/transform-shape shape mods)]
    (t/is (mth/close? 30.0 (double (:rotation shape)) 0.01))
    (t/is (mth/close? 200.0 (double (-> shape' :selrect :width)) 0.01))
    (t/is (mth/close? 40.0 (double (-> shape' :selrect :height)) 0.01))
    (t/is (mth/close? 30.0 (double (:rotation shape')) 0.01) "still turned as it was")
    (t/is (mth/close? 50.0 (double (:x (gsh/shape->center shape'))) 0.01) "around its middle")))

(t/deftest an-svg-stretches-a-turned-layer-along-its-sides
  ;; An ellipse of an image, which keeps the size it rests at: a turned
  ;; rectangle resizes on its outline, an ellipse of other fills on its
  ;; element (see `an-svg-resizes-a-turned-rectangle-on-its-outline`,
  ;; `an-svg-plays-sizes-where-lottie-can-not`).
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        rect    (-> (cts/setup-shape {:type :circle :x 100 :y 100 :width 100 :height 40
                                      :fills [{:fill-image {:id (uuid/next) :width 10 :height 10 :mtype "image/png"}}]})
                    (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 150 120) 30)))
        [bid sid] (map :id [board rect])
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :width :value 100})
                    (cta/add-keyframe sid {:time 1000 :property :width :value 200}))
        svg     (asvg/timeline->svg tl {bid (assoc board :shapes [sid])
                                        sid (assoc rect :parent-id bid :frame-id bid)}
                                    {sid {:markup "<rect></rect>"}})]
    (t/is (str/includes? svg "100% { transform: translate(0px, 0px) rotate(0deg) rotate(30deg) scale(2, 1) rotate(-30deg); }"))))

(t/deftest a-text-plays-its-fill-on-the-fills-of-its-spans
  ;; A text has no fills of its own: it paints its glyphs in those of its
  ;; spans, which its animated fill takes from the first.
  (let [blue  [{:fill-color "#0000ff" :fill-opacity 0.5}]
        text  (cts/setup-shape {:type :text :x 0 :y 0 :width 100 :height 20
                                :content {:type "root"
                                          :children [{:type "paragraph-set"
                                                      :children [{:type "paragraph"
                                                                  :children [{:text "Hi" :fills blue}]}]}]}})
        tid   (:id text)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe tid {:time 0 :property :fill-color :index 0 :value "#ff0000"})
                  (cta/add-keyframe tid {:time 1000 :property :fill-color :index 0 :value "#00ff00"}))
        mods  (get-in (ctaf/timeline->modif-tree tl {tid text} 1000) [tid :modifiers])
        fills (some #(when (= :fills (:property %)) (:value %)) (:structure-parent mods))]
    (t/is (= blue (cta/paint-fills text)))
    (t/is (= [{:fill-color "#00ff00" :fill-opacity 0.5}] fills) "its colour on the fill of its span")
    (t/is (= txt/default-text-fills
             (cta/paint-fills (assoc-in text [:content :children 0 :children 0 :children 0] {:text "Hi"})))
          "spans without fills paint in those of a text by default")))

(t/deftest opacity-is-a-change-property-modifier
  ;; Opacity must ride the modifier pipeline (so it works in the WASM
  ;; renderer via set-shape-opacity, and in SVG/export via transform-shape).
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        tree  (ctaf/timeline->modif-tree tl {sid shape} 500)
        modifiers (get-in tree [sid :modifiers])]
    (t/testing "opacity-only track still yields a (non-empty) modifier"
      (t/is (contains? tree sid))
      (t/is (not (ctm/empty? modifiers))))
    (t/testing "applying the modifier sets the interpolated opacity"
      (let [shape' (ctm/apply-structure-modifiers shape modifiers)]
        (t/is (mth/close? 0.5 (double (:opacity shape')) 0.001))))))

(t/deftest a-tilt-plays-around-the-pivot-from-where-it-rests
  ;; The tilt rides the modifier pipeline as a change of the shape, with
  ;; the pivot of its track and the tilt it rests at (see `gtl/lift`).
  (let [shape  (assoc (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100}) :rotate-y 10)
        sid    (:id shape)
        tl     (-> (mk-timeline)
                   (cta/add-keyframe sid {:time 0 :property :rotate-y :value 0})
                   (cta/add-keyframe sid {:time 1000 :property :rotate-y :value 90})
                   (cta/set-track-origin sid 0 0.5))
        mods   (get-in (ctaf/timeline->modif-tree tl {sid shape} 500) [sid :modifiers])
        shape' (ctm/apply-structure-modifiers shape mods)]
    (t/is (mth/close? 45 (:rotate-y shape') 0.001))
    (t/is (mth/close? 0 (:rotate-x shape') 0.001) "the other axis stays where it rests")
    (t/is (= [0.0 0.5 0 10]
             ((juxt :x :y :rest-x :rest-y) (:tilt-pivot shape'))))
    (t/is (= 0 (cta/rest-value shape :rotate-x nil)))
    (t/is (= 10 (cta/rest-value shape :rotate-y nil)))))

(t/deftest a-prototype-plays-to-a-marker
  (let [tl (-> (mk-timeline)
               (cta/add-marker {:time 0 :name "One"})
               (cta/add-marker {:time 900 :name "Two"})
               (cta/add-marker {:time 1800 :name "Three"}))
        [one two three] (:markers tl)]
    (t/is (= two (cta/target-marker tl 0 {:marker-step :next})))
    (t/is (= three (cta/target-marker tl 900 {:marker-step :next})) "from the one it is at")
    (t/is (= two (cta/target-marker tl 1200 {:marker-step :previous})) "back from between two")
    (t/is (= one (cta/target-marker tl 900 {:marker-step :previous})))
    (t/is (nil? (cta/target-marker tl 1800 {:marker-step :next})) "none past the last")
    (t/is (nil? (cta/target-marker tl 0 {:marker-step :previous})))
    (t/is (= three (cta/target-marker tl 0 {:marker-id (:id three)})))
    (t/is (nil? (cta/target-marker tl 0 {:marker-id (uuid/next)})) "a marker since removed")))

(t/deftest a-depth-plays-as-a-change-of-the-layer
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :translate-z :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :translate-z :value 100}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 500) [sid :modifiers])]
    (t/is (mth/close? 50 (:translate-z (ctm/apply-structure-modifiers shape mods)) 0.001))
    (t/is (= 0 (cta/rest-value shape :translate-z nil)))
    (t/testing "CSS plays it before the tilt"
      (let [css (acss/timeline->css tl {sid shape})]
        (t/is (str/includes? css "translateZ(100px) rotateX(0deg) rotateY(0deg) scale(1, 1);"))))))

(t/deftest the-camera-of-a-board-plays
  ;; The perspective and the vanishing point of a board ride the modifier
  ;; pipeline as changes of the board, all of them when one plays.
  (let [board (assoc (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                     :perspective 800)
        bid   (:id board)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe bid {:time 0 :property :perspective-x :value 0})
                  (cta/add-keyframe bid {:time 1000 :property :perspective-x :value 1}))
        mods  (get-in (ctaf/timeline->modif-tree tl {bid board} 250) [bid :modifiers])
        board' (ctm/apply-structure-modifiers board mods)]
    (t/is (mth/close? 0.25 (:perspective-x board') 0.001))
    (t/is (= [800 0.5] ((juxt :perspective :perspective-y) board')) "the rest of it as it rests")
    (t/is (= [800 0.5 0.5] (mapv #(cta/rest-value board % nil) [:perspective :perspective-x :perspective-y])))
    (t/is (= 1000 (cta/rest-value (dissoc board :perspective) :perspective nil)) "the default distance")
    (t/testing "only boards have one"
      (let [rect (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})]
        (t/is (true? (cta/fits-keyframe? board {:property :perspective})))
        (t/is (false? (cta/fits-keyframe? rect {:property :perspective-y})))
        (t/is (nil? (cta/rest-value rect :perspective nil)))))
    (t/testing "CSS plays it on the board"
      (let [css (acss/timeline->css tl {bid board})]
        (t/is (str/includes? css "perspective: 800px;"))
        (t/is (str/includes? css "perspective-origin: 0% 50%;"))
        (t/is (str/includes? css "perspective-origin: 100% 50%;"))))))

(t/deftest an-orthographic-board-plays-no-camera-in-css
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid   (:id board)
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-keyframe bid {:time 0 :property :perspective :value 400})
                  (cta/add-keyframe bid {:time 1000 :property :perspective :value 1200}))]
    (t/is (str/includes? (acss/timeline->css tl {bid board}) "perspective: 400px;"))
    (t/is (not (str/includes? (acss/timeline->css tl {bid (assoc board :orthographic true)}) "perspective"))
          "seen without perspective, none plays")))

;; the camera of a board in the CSS of its layers

(defn- css-matrix
  "The 4×4 matrix of the CSS functions `css` (translate3d and rotations,
  px and deg), composed as CSS composes them, left to right."
  [css]
  (reduce (fn [m [_ f args]]
            (let [[a b c] (map #(d/parse-double (str/replace % #"px|deg" "")) (str/split args #",\s*"))]
              (#'gtl/mul44 m (case f
                               "translate3d" (#'gtl/translate44 a b c)
                               "rotateX"     (#'gtl/rotate-x44 a)
                               "rotateY"     (#'gtl/rotate-y44 a)
                               "rotateZ"     (#'gtl/rotate-z44 a)))))
          [1 0 0 0 0 1 0 0 0 0 1 0 0 0 0 1]
          (re-seq #"(\w+)\(([^)]*)\)" css)))

(defn- close-matrices?
  [a b]
  (every? true? (map #(mth/close? %1 %2 1e-6) a b)))

(t/deftest the-camera-of-a-board-goes-before-the-layers-in-css
  (let [board (assoc (cts/setup-shape {:type :frame :x 0 :y 0 :width 1200 :height 800})
                     :perspective 900 :perspective-x 0.3 :perspective-y 0.6
                     :camera-x 40 :camera-y -25 :camera-z -300
                     :camera-pan 20 :camera-tilt -12 :camera-roll 7)
        [ox oy :as origin] [150 220]
        about (fn [m] (reduce #'gtl/mul44 [(#'gtl/translate44 (- ox) (- oy) 0) m (#'gtl/translate44 ox oy 0)]))]
    (t/testing "turned and moved: the view of the canvas about the origin of the layer"
      (t/is (close-matrices? (about (gtl/camera-view board))
                             (css-matrix (acss/camera-transform origin (acss/camera-values board))))))

    (t/testing "only moved: one move back"
      (let [moved (dissoc board :camera-pan :camera-tilt :camera-roll)
            css   (acss/camera-transform origin (acss/camera-values moved))]
        (t/is (= "translate3d(-40px, 25px, 300px)" css))
        (t/is (close-matrices? (about (gtl/camera-view moved)) (css-matrix css)))))

    (t/testing "an orthographic board turns about its vanishing point"
      (let [ortho (assoc board :orthographic true)]
        (t/is (close-matrices? (about (gtl/camera-view ortho))
                               (css-matrix (acss/camera-transform origin (acss/camera-values ortho)))))))

    (t/testing "at rest, nothing"
      (t/is (nil? (acss/camera-transform origin (acss/camera-values (cts/setup-shape {:type :frame :x 0 :y 0 :width 10 :height 10}))))))

    (t/testing "the custom properties of the board, the same"
      (let [cam  (acss/camera-values board)
            vars (acss/camera-transform origin nil)
            ;; the properties as the board sets them
            css  (reduce (fn [css [var-name value]] (str/replace css (str "var(" var-name ")") value))
                         vars
                         (acss/camera-var-literals cam))
            ;; calc() as CSS sums it
            css  (str/replace css #"calc\(([^()]*(\([^()]*\)[^()]*)*)\)"
                              (fn [[_ expr]]
                                (let [neg?  (str/starts-with? expr "-1 * ")
                                      expr  (str/replace expr #"^-1 \* \(?|\)$" "")
                                      unit  (if (str/includes? expr "deg") "deg" "px")
                                      terms (re-seq #"([+-]?)\s*(-?[\d.]+)(px|deg)" expr)
                                      sum   (reduce (fn [acc [_ sign n _]]
                                                      ((if (= "-" sign) - +) acc (d/parse-double n)))
                                                    0 terms)]
                                  (str (if neg? (- sum) sum) unit))))]
        (t/is (close-matrices? (about (gtl/camera-view board)) (css-matrix css)))))))

(t/deftest a-camera-that-plays-moves-the-layers-of-its-board-in-css
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid   (:id board)
        still (assoc (cts/setup-shape {:type :rect :x 50 :y 40 :width 100 :height 60}) :parent-id bid :frame-id bid)
        moves (assoc (cts/setup-shape {:type :rect :x 200 :y 100 :width 80 :height 80}) :parent-id bid :frame-id bid)
        board (assoc board :shapes [(:id still) (:id moves)])
        objs  {bid board (:id still) still (:id moves) moves}
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-keyframe bid {:time 0 :property :camera-pan :value 0})
                  (cta/add-keyframe bid {:time 1000 :property :camera-pan :value 30})
                  (cta/add-keyframe (:id moves) {:time 0 :property :x :value 200})
                  (cta/add-keyframe (:id moves) {:time 1000 :property :x :value 250}))
        css   (acss/timeline->css tl objs)
        class #(str "." (acss/shape-css-class %))]
    (t/is (str/includes? css "@property --penpot-camera-pan {\n  syntax: \"<angle>\";") "registered, so it plays smoothly")
    (t/is (str/includes? css "--penpot-camera-pan: 30deg;") "the board plays it")
    (t/is (str/includes? css "  --penpot-camera-pan: 0deg;\n") "and rests at it in its rule")
    (t/is (str/includes? css "  perspective: 1000px;\n") "its perspective, which the layers need")
    (t/is (str/includes? css (str (class (:id still)) " {\n  transform: translate3d(calc(var(--penpot-eye-x) - 100px)"))
          "a layer that plays nothing sees it about its middle")
    (t/is (str/includes? css "transform: translate3d(calc(var(--penpot-eye-x) - 240px), calc(var(--penpot-eye-y) - 140px)")
          "a layer that moves sees it in its keyframes, about its pivot")
    (t/testing "a camera at rest plays nothing of that"
      (let [css (acss/timeline->css (update tl :tracks dissoc bid) objs)]
        (t/is (not (str/includes? css "penpot-camera")))))
    (t/testing "a camera that rests away: the layers that move see it in numbers"
      (let [objs (assoc-in objs [bid :camera-x] 20)
            css  (acss/timeline->css (update tl :tracks dissoc bid) objs)]
        (t/is (not (str/includes? css "var(")))
        (t/is (str/includes? css "transform: translate3d(-20px, 0px, 0px) translate("))))
    (t/testing "a layer the code wraps: its wrapper sees it, kept in 3D"
      (let [css (acss/timeline->css tl objs {:wrapper #(when (= (:id moves) (:id %)) ".moves-wrapper")})]
        (t/is (str/includes? css ".moves-wrapper {\n  transform: translate3d(calc(var(--penpot-eye-x) - 240px)"))
        (t/is (str/includes? css "  transform-style: preserve-3d;\n}"))
        (t/is (str/includes? css "{ transform: translate(0px, 0px) rotate(0deg) scale(1, 1);")
              "the layer moves in its wrapper, the camera not again")))))

(t/deftest the-dash-of-a-trim
  (t/is (= {:dash 1 :gap 0 :offset 0} (cta/trim-dash {} 0)) "no trim draws it all")
  (t/is (= {:dash 0.5 :gap 0.5 :offset -0.25}
           (cta/trim-dash {:trim-start 0.25 :trim-end 0.75} 0)))
  (t/is (= {:dash 0 :gap 1 :offset -0.6} (cta/trim-dash {:trim-start 0.6 :trim-end 0.4} nil))
        "an end before the start draws nothing")
  (let [{:keys [dash gap offset]} (cta/trim-dash {:trim-start -0.2 :trim-end 1.3 :trim-offset 0.1} 0.05)]
    (t/is (= [1 0] [dash gap]) "at most all of it")
    (t/is (mth/close? 0.15 offset) "moved by its offset, on a piece that starts at 0.05"))
  (t/is (true? (cta/trim-keyframe? {:property :trim-offset})))
  (t/is (false? (cta/trim-keyframe? {:property :opacity}))))

(t/deftest a-group-trims-the-layers-in-it
  ;; a group holding two stroked squares, one round of 100 px and one of
  ;; 300 px (the second on top), its trim end going 0 to 1 in a second
  (let [stroke  [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2 :stroke-style :solid :stroke-alignment :center}]
        board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid     (:id board)
        small   (assoc (cts/setup-shape {:type :rect :x 10 :y 10 :width 25 :height 25}) :strokes stroke)
        large   (assoc (cts/setup-shape {:type :rect :x 100 :y 10 :width 75 :height 75}) :strokes stroke)
        group   (cts/setup-shape {:type :group :x 10 :y 10 :width 165 :height 75})
        gid     (:id group)
        in      #(assoc % :parent-id gid :frame-id bid)
        objects {bid (assoc board :shapes [gid])
                 gid (assoc group :parent-id bid :frame-id bid :shapes [(:id small) (:id large)])
                 (:id small) (in small)
                 (:id large) (in large)}
        tl      (-> (mk-timeline)
                    (assoc :board-id bid :duration 1000)
                    (cta/add-keyframe gid {:time 0 :property :trim-end :value 0 :easing :linear})
                    (cta/add-keyframe gid {:time 1000 :property :trim-end :value 1}))
        ends    (fn [tl t] (mapv #(mth/precision (get-in (cta/values-at (cta/resolve-animations tl objects) t) [% :trim-end] 1) 3)
                                 [(:id small) (:id large)]))]
    (t/is (true? (cta/fits-keyframe? group {:property :trim-end})))
    (t/is (= :together (cta/trim-mode-of tl gid)))
    (t/testing "all at once"
      (t/is (= [0.5 0.5] (ends tl 500)))
      (t/is (empty? (get-in (cta/resolve-animations tl objects) [:tracks gid :keyframes]))
            "the group draws nothing itself"))
    (t/testing "one after another, the topmost first, by their lengths"
      (let [turn (cta/set-trim-mode tl gid :in-turn)]
        (t/is (= :in-turn (get-in turn [:tracks gid :trim-mode])))
        (t/is (= [0.0 0.667] (ends turn 500)) "200 of 400 px: two thirds of the large one")
        (t/is (= [1.0 1.0] (ends turn 1000)))
        (t/is (nil? (get-in (cta/set-trim-mode turn gid :together) [:tracks gid :trim-mode]))
              "all at once as absence")))))

(defn- trimmed-lines
  "A board with a group `outer` holding a group `inner` that holds two
  100 px lines (`top` on top of `bottom`), and a 100 px line `side` of
  its own, each stroked: `[objects ids]`."
  []
  (let [stroke [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2 :stroke-style :solid :stroke-alignment :center}]
        board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        line   (fn [y] (assoc (cts/setup-shape {:type :path :content (path/from-string (str "M 0 " y " L 100 " y))})
                              :strokes stroke))
        [top bottom side] [(line 10) (line 20) (line 30)]
        inner  (cts/setup-shape {:type :group :x 0 :y 10 :width 100 :height 10})
        outer  (cts/setup-shape {:type :group :x 0 :y 10 :width 100 :height 20})
        bid    (:id board)
        ids    {:board bid :outer (:id outer) :inner (:id inner) :top (:id top) :bottom (:id bottom) :side (:id side)}
        in     (fn [shape parent] (assoc shape :parent-id parent :frame-id bid))]
    [{bid (assoc board :shapes [(:id outer)])
      (:id outer) (assoc (in outer bid) :shapes [(:id side) (:id inner)])
      (:id inner) (assoc (in inner (:id outer)) :shapes [(:id bottom) (:id top)])
      (:id top) (in top (:id inner))
      (:id bottom) (in bottom (:id inner))
      (:id side) (in side (:id outer))}
     ids]))

(defn- trims-at
  "`[start end offset]` of the layer `id` as `timeline` plays it at `t`."
  [timeline objects id t]
  (let [values (get (cta/values-at (cta/resolve-animations timeline objects) t) id)]
    (mapv #(mth/precision (get values % (get cta/trim-properties %)) 3) [:trim-start :trim-end :trim-offset])))

(t/deftest a-group-shows-its-own-trim
  (let [[objects {:keys [board inner top]}] (trimmed-lines)
        tl     (-> (mk-timeline)
                   (assoc :board-id board :duration 1000)
                   (cta/add-keyframe inner {:time 0 :property :trim-end :value 0 :easing :linear})
                   (cta/add-keyframe inner {:time 1000 :property :trim-end :value 1}))
        played (cta/resolve-animations tl objects)]
    (t/is (empty? (get-in played [:tracks inner :keyframes])) "the group draws nothing itself")
    (t/is (= 0.5 (get-in (cta/shown-values played [inner top] 500) [inner :trim-end]))
          "what the Design tab and the dock show of it")
    (t/is (= 0.5 (get-in (cta/shown-values played [inner top] 500) [top :trim-end])) "and of its layers")))

(t/deftest the-nearest-trimmed-group-draws-its-layers
  (let [[objects {:keys [board outer inner top bottom side]}] (trimmed-lines)
        trims  (fn [order]
                 (let [tl (-> (mk-timeline)
                              (assoc :board-id board :duration 1000)
                              (cta/add-keyframe outer {:time 0 :property :trim-end :value 0.4 :easing :linear})
                              (cta/add-keyframe inner {:time 0 :property :trim-end :value 0.8 :easing :linear}))]
                   (update tl :tracks #(into (array-map) (map (fn [id] [id (get % id)])) order))))]
    (doseq [order [[outer inner] [inner outer]]]
      (let [tl (trims order)]
        (t/is (= [[0.0 0.8 0.0] [0.0 0.8 0.0] [0.0 0.4 0.0]]
                 (mapv #(trims-at tl objects % 500) [top bottom side]))
              (if (= order [outer inner]) "the outer track first" "the inner track first"))))))

(t/deftest a-trim-in-turn-goes-on-past-the-end
  ;; two 100 px lines in turn, as one 200 px outline
  (let [[objects {:keys [board inner top bottom]}] (trimmed-lines)
        trim   (fn [s e o]
                 (-> (mk-timeline)
                     (assoc :board-id board :duration 1000)
                     (cta/set-trim-mode inner :in-turn)
                     (cta/add-keyframe inner {:time 0 :property :trim-start :value s})
                     (cta/add-keyframe inner {:time 0 :property :trim-end :value e})
                     (cta/add-keyframe inner {:time 0 :property :trim-offset :value o})))]
    (t/testing "a part from 180 px on, 50 px long: the last 20 px, then the first 30"
      (let [tl (trim 0 0.25 0.9)]
        (t/is (= [0.0 0.3 0.0] (trims-at tl objects top 500)) "the topmost first")
        (t/is (= [0.0 0.2 0.8] (trims-at tl objects bottom 500)) "from its offset, as long as its end")))
    (t/testing "a layer holding both ends draws them as one part going on past its end"
      (let [tl (trim 0 0.9 0.3)]
        (t/is (= [0.0 0.8 0.6] (trims-at tl objects top 500)) "from 60 % past the end to 40 %")
        (t/is (= [0.0 1.0 0.0] (trims-at tl objects bottom 500)))))))

(defn- drawn?
  "Whether a layer whose trim is `[start end offset]` draws the point `u`
  (a share of its outline) of it, as the canvas draws a trim."
  [[s e o] u]
  (let [s (mth/clamp s 0 1) e (mth/clamp e 0 1)]
    (cond
      (>= (- e s) 1) true
      (<= e s)       false
      :else          (< (mod (- u (mod (+ s o) 1)) 1) (- e s)))))

(t/deftest a-trim-in-turn-goes-round-smoothly
  ;; a third of two 100 px lines as one, going round them in 2 s: between
  ;; the times it is sampled at too, each draws its share of it
  (let [[objects {:keys [board inner top bottom]}] (trimmed-lines)
        tl     (-> (mk-timeline)
                   (assoc :board-id board :duration 2000)
                   (cta/set-trim-mode inner :in-turn)
                   (cta/add-keyframe inner {:time 0 :property :trim-end :value 0.3})
                   (cta/add-keyframe inner {:time 0 :property :trim-offset :value 0 :easing :linear})
                   (cta/add-keyframe inner {:time 2000 :property :trim-offset :value 1}))
        played (cta/resolve-animations tl objects)
        wrong  (for [t      (range 3 2000 7)
                     :let   [values (cta/values-at played t)
                             from   (mod (/ t 2000) 1)]
                     [id a] [[top 0] [bottom 0.5]]
                     :let   [trim (mapv #(get-in values [id %] (get cta/trim-properties %))
                                        [:trim-start :trim-end :trim-offset])]
                     u      (range 0.01 1 0.02)
                     :let   [x (mod (- (+ a (* u 0.5)) from) 1)]
                     ;; clear of the ends of the part, which move between samples
                     :when  (and (> (mth/abs (- x 0.3)) 0.02) (> x 0.02) (< x 0.98))
                     :when  (not= (< x 0.3) (drawn? trim u))]
                 [t id u])]
    (t/is (empty? wrong) (str (count wrong) " points drawn wrong, first " (first wrong)))))

(defn- lines-in-turn
  "A board with a group drawing in turn the lines of `lengths` (px, the
  topmost first), its trim from 0 to `end` with the offset `offset`, each
  `[at-start at-end]` of 2 s, linear: `[played ids]`, the timeline as it
  plays and the ids of the lines."
  [lengths [end0 end1] [offset0 offset1]]
  (let [stroke  [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2 :stroke-style :solid :stroke-alignment :center}]
        board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid     (:id board)
        lines   (map-indexed (fn [i len]
                               (assoc (cts/setup-shape {:type :path :content (path/from-string (str "M 0 " (* 10 i) " L " len " " (* 10 i)))})
                                      :strokes stroke :parent-id bid :frame-id bid))
                             lengths)
        group   (cts/setup-shape {:type :group :x 0 :y 0 :width 100 :height 100})
        gid     (:id group)
        ids     (mapv :id lines)
        objects (into {bid (assoc board :shapes [gid])
                       gid (assoc group :parent-id bid :frame-id bid :shapes (vec (reverse ids)))}
                      (map (fn [l] [(:id l) (assoc l :parent-id gid)]))
                      lines)
        tl      (-> (mk-timeline)
                    (assoc :board-id bid :duration 2000)
                    (cta/set-trim-mode gid :in-turn)
                    (cta/add-keyframe gid {:time 0 :property :trim-end :value end0 :easing :linear})
                    (cta/add-keyframe gid {:time 2000 :property :trim-end :value end1})
                    (cta/add-keyframe gid {:time 0 :property :trim-offset :value offset0 :easing :linear})
                    (cta/add-keyframe gid {:time 2000 :property :trim-offset :value offset1}))]
    [(cta/resolve-animations tl objects) ids]))

(t/deftest a-trim-in-turn-has-a-value-at-every-time
  (t/testing "a layer it never reaches: zero, not nothing"
    (let [[played [_ bottom]] (lines-in-turn [100 100] [0.3 0.3] [0 0.1])]
      (t/is (seq (get-in played [:tracks bottom :keyframes])))
      (t/is (every? (comp number? :value) (get-in played [:tracks bottom :keyframes])))
      (t/is (every? zero? (map #(get-in (cta/values-at played %) [bottom :trim-end]) [0 1000 2000])))))
  (t/testing "a layer it reaches later: the offset it is first reached at, from the start"
    ;; a part growing from nothing at 70 %: the bottom one from 40 % of it
    (let [[played [_ bottom]] (lines-in-turn [100 100] [0 0.3] [0.7 0.7])
          offset              #(get-in (cta/values-at played %) [bottom :trim-offset])]
      (t/is (mth/close? (offset 17) (offset 0) 0.05)
            (str "from " (offset 0) " to " (offset 17))))))

(t/deftest a-short-layer-in-turn-is-drawn-as-the-others
  ;; 4 px of 204: its part comes and goes within a few samples
  (let [[played [top short bottom]] (lines-in-turn [100 4 100] [0.3 0.3] [0 1])
        shares {top [0 (/ 100 204)] short [(/ 100 204) (/ 4 204)] bottom [(/ 104 204) (/ 100 204)]}
        wrong  (for [t      (range 3 2000 7)
                     :let   [values (cta/values-at played t)
                             from   (mod (/ t 2000) 1)]
                     [id [a len]] shares
                     :let   [trim (mapv #(get-in values [id %] (get cta/trim-properties %))
                                        [:trim-start :trim-end :trim-offset])]
                     u      (range 0.05 1 0.1)
                     :let   [x (mod (- (+ a (* u len)) from) 1)]
                     :when  (and (> (mth/abs (- x 0.3)) 0.02) (> x 0.02) (< x 0.98))
                     :when  (not= (< x 0.3) (drawn? trim u))]
                 [t id u])]
    (t/is (empty? wrong) (str (count wrong) " points drawn wrong, first " (first wrong)))))

(t/deftest the-light-of-a-board-plays
  (let [board (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                  (assoc :light {:angle 90 :height 30 :ambient 0.2}))
        bid   (:id board)
        card  (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
                  (assoc :parent-id bid :frame-id bid :rotate-y 60))
        cid   (:id card)
        objects {bid (assoc board :shapes [cid]) cid card}
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-keyframe bid {:time 0 :property :light-angle :value 90 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :light-angle :value 270}))
        mods  (get-in (ctaf/timeline->modif-tree tl objects 500) [bid :modifiers])]
    (t/is (= {:angle 180 :height 30 :ambient 0.2}
             (update (:light (ctm/apply-structure-modifiers board mods)) :angle mth/round))
          "the rest of it as it rests")
    (t/is (= [90 30 0.2] (mapv #(cta/rest-value board % nil) [:light-angle :light-height :light-ambient])))
    (t/testing "only boards with a light have one"
      (t/is (true? (cta/fits-keyframe? board {:property :light-angle})))
      (t/is (false? (cta/fits-keyframe? (dissoc board :light) {:property :light-height})))
      (t/is (false? (cta/fits-keyframe? card {:property :light-ambient}))))
    (t/testing "CSS shades the card frame by frame"
      (let [css (acss/timeline->css tl objects)]
        (t/is (fn? (get (acss/scene-layers tl objects) cid)) "its board's light plays")
        (t/is (str/includes? css (str "penpot-anim-" cid)))
        (t/is (str/includes? css "brightness(1.667)") "turned to the light at the start")
        (t/is (str/includes? css "brightness(0.333)") "turned away at the end")))))

(t/deftest a-board-without-a-light-plays-none
  ;; its light turned off, the rows of its light stay
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid   (:id board)
        card  (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
                  (assoc :parent-id bid :frame-id bid :rotate-y 60))
        cid   (:id card)
        objects {bid (assoc board :shapes [cid]) cid card}
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-keyframe bid {:time 0 :property :light-angle :value 90 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :light-angle :value 270}))
        mods  (get-in (ctaf/timeline->modif-tree tl objects 500) [bid :modifiers])]
    (t/is (nil? (:light (ctm/apply-structure-modifiers board mods))) "the canvas lights nothing")
    (t/is (= {} (acss/scene-layers tl objects)) "nor does CSS")
    (t/is (nil? (cta/played-light board {:light-angle 180})))
    (t/is (= {:angle 180 :height 30 :ambient 0.2}
             (cta/played-light (assoc board :light {:angle 90 :height 30 :ambient 0.2}) {:light-angle 180}))
          "once it has one, they play again")))

(t/deftest the-depth-cues-of-a-board-play
  (let [board (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                  (assoc :depth-fade 0.3 :depth-blur 1 :depth-focus 0))
        bid   (:id board)
        card  (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
                  (assoc :parent-id bid :frame-id bid :rotate-y 60))
        cid   (:id card)
        objects {bid (assoc board :shapes [cid]) cid card}
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-keyframe bid {:time 0 :property :depth-fade :value 0 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :depth-fade :value 1})
                  (cta/add-keyframe bid {:time 0 :property :depth-blur :value 0 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :depth-blur :value 300}))
        played (fn [t] (ctm/apply-structure-modifiers
                        board (get-in (ctaf/timeline->modif-tree tl objects t) [bid :modifiers])))]
    (t/testing "each cue plays, within what a board keeps"
      (t/is (mth/close? 0.5 (:depth-fade (played 500))))
      (t/is (mth/close? 100 (:depth-blur (played 500))) "150 kept at the most, 100")
      (t/is (= 0 (:depth-focus (played 500))) "the one without keyframes as it rests"))
    (t/is (= [0 0.3 1] (mapv #(cta/rest-value board % nil) cta/depth-cue-properties)))
    (t/testing "only boards with depth cues have them"
      (t/is (true? (cta/fits-keyframe? board {:property :depth-fade})))
      (t/is (true? (cta/fits-keyframe? (-> board (dissoc :depth-fade :depth-blur)) {:property :depth-blur}))
            "the focus alone turns them on")
      (t/is (false? (cta/fits-keyframe? (apply dissoc board cta/depth-cue-properties) {:property :depth-focus})))
      (t/is (false? (cta/fits-keyframe? card {:property :depth-fade}))))
    (t/testing "CSS cues the card frame by frame"
      (t/is (fn? (get (acss/scene-layers tl objects) cid)) "its board's cues play"))))

(t/deftest depth-cues-a-style-plays-cue-their-layers-in-css
  ;; cues at rest without an effect, which a style turns up
  (let [board (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                  (assoc :depth-focus 0))
        bid   (:id board)
        card  (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
                  (assoc :parent-id bid :frame-id bid :rotate-y 60))
        cid   (:id card)
        objects {bid (assoc board :shapes [cid]) cid card}
        style (ctas/make-animation-style
               {:name "Fade far"
                :entries [{:type :keys :property :depth-fade :start 0 :duration 1000
                           :keyframes [{:time 0 :value 0 :easing :linear} {:time 1000 :value 0.8}]}]})
        tl    (-> (mk-timeline)
                  (assoc :board-id bid)
                  (cta/add-animation bid (ctas/make-use style (uuid/next) 0)))]
    (t/is (fn? (get (acss/scene-layers tl objects) cid)) "its cues play from its style")
    (t/is (= {} (acss/scene-layers (mk-timeline) objects)) "and without them, nothing")))

(t/deftest a-turning-light-turns-the-shadows-it-casts
  (let [board  (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                   (assoc :light {:angle 315 :height 45 :ambient 0.3 :shadows true}))
        bid    (:id board)
        shadow {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 8 :spread 0 :hidden false
                :color {:color "#000000" :opacity 0.3}}
        card   (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
                   (assoc :parent-id bid :frame-id bid :shadow [shadow]))
        cid    (:id card)
        objects {bid (assoc board :shapes [cid]) cid card}
        tl     (-> (mk-timeline)
                   (assoc :board-id bid :duration 1000)
                   (cta/add-keyframe bid {:time 0 :property :light-angle :value 315 :easing :linear})
                   (cta/add-keyframe bid {:time 1000 :property :light-angle :value 405}))
        played (cta/resolve-animations tl objects)
        at     (fn [t] (mapv #(mth/precision (get-in (cta/values-at played t) [cid % 0]) 2)
                             [:shadow-offset-x :shadow-offset-y]))]
    (t/is (= [4.0 4.0] (at 0)) "as it rests")
    (t/is (every? true? (map #(mth/close? %1 %2 0.1) [0 5.66] (at 500)))
          "the light from the top, the shadow straight down, within the thinning")
    (t/is (= [-4.0 4.0] (at 1000)) "from the top right, to the bottom left")
    (t/is (< (count (:keyframes (get-in played [:tracks cid]))) 70) "thinned")
    (t/is (empty? (get-in (cta/resolve-animations tl (update objects bid update :light dissoc :shadows))
                          [:tracks cid :keyframes]))
          "a light that casts none")))

(t/deftest the-light-and-depth-cues-of-a-board-play-in-css
  ;; lit from the right, 30° up, a fifth all round; half gone 1000 px back
  (let [board   (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                    (assoc :light {:angle 90 :height 30 :ambient 0.2} :depth-fade 0.5))
        bid     (:id board)
        in      #(assoc % :parent-id bid :frame-id bid)
        card    (in (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100}))
        back    (in (assoc (cts/setup-shape {:type :rect :x 250 :y 100 :width 100 :height 100}) :translate-z -1000))
        still   (in (assoc (cts/setup-shape {:type :rect :x 250 :y 200 :width 50 :height 50}) :translate-z -1000))
        [cid kid sid] (map :id [card back still])
        objects {bid (assoc board :shapes [cid kid sid]) cid card kid back sid still}
        tl      (-> (mk-timeline)
                    (assoc :board-id bid)
                    (cta/add-keyframe cid {:time 0 :property :rotate-y :value 0 :easing :linear})
                    (cta/add-keyframe cid {:time 1000 :property :rotate-y :value 60})
                    (cta/add-keyframe kid {:time 0 :property :opacity :value 1})
                    (cta/add-keyframe kid {:time 1000 :property :opacity :value 0.5}))
        scenes  (acss/scene-layers tl objects)
        css     (acss/timeline->css tl objects)]
    (t/is (fn? (get scenes cid)) "turning, it shows anew")
    (t/is (= {:fade 0.5} (update (get scenes kid) :fade mth/precision 6)) "the same all along")
    (t/is (str/includes? css "filter: blur(0px) brightness(1);") "looking at the viewer")
    (t/is (str/includes? css "brightness(1.667);") "turned to the light at the end")
    (t/is (str/includes? css "opacity: 0.25;") "its opacity faded")
    (t/is (not (str/includes? css (str "penpot-anim-" sid))) "the static CSS shows a layer that does not move")
    (t/is (not (str/includes? (acss/timeline->css tl objects {:svg? true}) "brightness")) "an SVG draws 3D flat"))
  (t/testing "a layer of a 3D space group that turns plays them on its own"
    (let [board (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
                    (assoc :light {:angle 90 :height 30 :ambient 0.2}))
          bid   (:id board)
          face  (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
          group (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 100 :height 100})
                    (assoc :parent-id bid :frame-id bid :shapes [(:id face)] :preserve-depth true))
          face  (assoc face :parent-id (:id group) :frame-id bid)
          objects {bid (assoc board :shapes [(:id group)]) (:id group) group (:id face) face}
          tl    (-> (mk-timeline)
                    (assoc :board-id bid)
                    (cta/add-keyframe (:id group) {:time 0 :property :rotate-y :value 0 :easing :linear})
                    (cta/add-keyframe (:id group) {:time 1000 :property :rotate-y :value -60}))
          css   (acss/timeline->css tl objects)]
      (t/is (fn? (get (acss/scene-layers tl objects) (:id face))))
      (t/is (nil? (get (acss/scene-layers tl objects) (:id group))) "the space draws nothing itself")
      (t/is (str/includes? css (str "penpot-anim-" (:id face))))
      (t/is (str/includes? css "brightness(0.333);") "turned away at the end"))))

(t/deftest a-layer-of-a-sliding-3d-space-keeps-its-depth-in-css
  ;; a 3D space turned 60° about Y slides 600 px right; the face in it is
  ;; 200 px back, so its depth cues stay as they rest
  (let [board  (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 1000 :height 300})
                   (assoc :depth-fade 0.5 :depth-blur 2))
        bid    (:id board)
        face   (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 100})
        group  (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 100 :height 100})
                   (assoc :parent-id bid :frame-id bid :shapes [(:id face)] :preserve-depth true :rotate-y 60))
        face   (assoc face :parent-id (:id group) :frame-id bid :translate-z -200)
        gid    (:id group)
        fid    (:id face)
        objects {bid (assoc board :shapes [gid]) gid group fid face}
        tl     (-> (mk-timeline)
                   (assoc :board-id bid)
                   (cta/add-keyframe gid {:time 0 :property :x :value 100 :easing :linear})
                   (cta/add-keyframe gid {:time 1000 :property :x :value 700}))
        scene  (get (acss/scene-layers tl objects) fid)
        round  #(update-vals % (fn [v] (mth/precision v 3)))
        rest   (round (gtl/scene-effects objects face))]
    (t/is (fn? scene) "it moves as its space does")
    (t/is (= {:fade 0.933 :blur 2.0} rest))
    (t/is (= rest (round (scene 0)) (round (scene 500)) (round (scene 1000))) "the face moves with its space")))

(t/deftest a-flip-turns-the-layer-over-in-3d
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        at    (fn [tl shape t property]
                (get-in (cta/values-at (cta/resolve-animations tl {sid shape}) t) [sid property]))
        flip  (fn [type direction]
                (cta/add-animation (mk-timeline) sid {:type type :direction direction :start 0 :duration 400}))]
    (t/is (= [90 0] [(at (flip :flip-y :in) shape 0 :rotate-y) (at (flip :flip-y :in) shape 400 :rotate-y)])
          "in: from a quarter turn to where it rests")
    (t/is (= [0 90] [(at (flip :flip-x :out) shape 0 :rotate-x) (at (flip :flip-x :out) shape 400 :rotate-x)])
          "out: the other way, about X")
    (t/is (= [110 20] (mapv #(at (flip :flip-y :in) (assoc shape :rotate-y 20) % :rotate-y) [0 400]))
          "from where its tilt rests")
    (t/is (= [:rotation :number] (cta/animation-token-types :flip-y :amount)))
    (t/is (= :word (:split (cta/make-animation {:type :flip-y :split :word})))
          "the units of a text turn over too")))

(t/deftest remove-shapes-drops-tracks
  (let [a (uuid/next)
        b (uuid/next)
        tl (-> (mk-timeline)
               (cta/add-keyframe a {:time 0 :property :x :value 0})
               (cta/add-keyframe b {:time 0 :property :y :value 0}))
        tl2 (cta/remove-shapes tl [a])]
    (t/is (nil? (cta/get-track tl2 a)))
    (t/is (some? (cta/get-track tl2 b)))

    (t/testing "accepts a set of ids (as used by the deletion path)"
      (let [tl3 (cta/remove-shapes tl #{a b})]
        (t/is (empty? (:tracks tl3)))))))

(t/deftest easing->css-output
  (t/is (= "linear" (acss/easing->css :linear)))
  (t/is (= "ease-in-out" (acss/easing->css :ease-in-out)))
  (t/is (= "cubic-bezier(0.42, 0, 0.58, 1)"
           (acss/easing->css {:type :bezier :curve [0.42 0.0 0.58 1.0]}))))

(t/deftest timeline->css-output
  (let [shape (cts/setup-shape {:type :rect :x 10 :y 20 :width 100 :height 100})
        sid   (:id shape)
        bx    (-> shape :selrect :x)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})
                  (cta/add-keyframe sid {:time 0 :property :x :value bx :easing :ease-in})
                  (cta/add-keyframe sid {:time 1000 :property :x :value (+ bx 100)})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        css   (acss/timeline->css tl {sid shape})]
    (t/is (re-find #"@keyframes penpot-anim-" css))
    (t/is (re-find #"\.penpot-shape-" css))
    (t/is (re-find #"translate\(100px, 0px\)" css))
    (t/is (re-find #"opacity: 0;" css))
    (t/is (re-find #"animation-timing-function: ease-in;" css))
    (t/is (re-find #"linear infinite;" css))
    (t/testing "with reduced motion, the shape stays as designed"
      (t/is (re-find #"@media \(prefers-reduced-motion: reduce\) \{\s+\.penpot-shape-\S+ \{\s+animation: none;" css)))))

;; DESIGN TOKENS

(t/deftest presets-and-keyframes-keep-the-tokens-of-their-settings
  (let [fade (cta/make-animation {:type :fade :start 0 :duration 300
                                  :applied-tokens {:duration "motion.fast" :amount "opacity.half"
                                                   :offset-x "space.s" :easing 3}})
        key  (cta/make-keyframe {:time 0 :property :x :value 10
                                 :applied-tokens {:easing "ease.out" :value "space.s"}})]
    (t/is (= {:duration "motion.fast" :amount "opacity.half"} (:applied-tokens fade))
          "an offset belongs to a move only, and a name is a string")
    (t/is (= {:easing "ease.out"} (:applied-tokens key)) "a keyframe binds its easing only")
    (t/is (not (contains? (cta/make-keyframe {:time 0 :property :x :value 10 :applied-tokens {:easing 1}})
                          :applied-tokens)))
    (let [tl (-> (cta/make-timeline {:board-id (uuid/next)})
                 (cta/add-animation (uuid/next) fade))]
      (t/is (sm/validate cta/schema:timeline
                         (assoc-in tl [:tracks (first (keys (:tracks tl))) :keyframes] [key]))))))

(t/deftest a-setting-set-by-hand-lets-go-of-its-token
  (let [fade (cta/make-animation {:type :fade :start 100 :duration 300
                                  :applied-tokens {:start "motion.delay" :duration "motion.fast"
                                                   :easing "ease.out"}})]
    (t/testing "only the settings whose values change"
      (t/is (= {:start "motion.delay" :easing "ease.out"}
               (:applied-tokens (cta/set-by-hand fade {:duration 500}))))
      (t/is (= (:applied-tokens fade) (:applied-tokens (cta/set-by-hand fade {:duration 300})))
            "the same value keeps it")
      (t/is (not (contains? (cta/set-by-hand fade {:start 0 :duration 1 :easing :linear}) :applied-tokens))))
    (t/testing "moving or stretching in the dock sets times by hand"
      (let [sid   (uuid/next)
            tl    (cta/add-animation (cta/make-timeline {:board-id (uuid/next)}) sid fade)
            moved (cta/retime-keyframes tl [sid] [100 400] [200 500])
            grown (cta/retime-keyframes tl [sid] [100 400] [100 700])]
        (t/is (= {:duration "motion.fast" :easing "ease.out"}
                 (get-in moved [:tracks sid :animations 0 :applied-tokens]))
              "a move changes the start only")
        (t/is (= {:start "motion.delay" :easing "ease.out"}
                 (get-in grown [:tracks sid :animations 0 :applied-tokens]))
              "a stretch from the start changes the duration only")))))

(defn- bound-timeline
  "A timeline of a layer `shape` with a fade bound to `motion.fast`, a
  hidden move bound to `motion.slow`, keyframes of x bound to `ease.out`
  (a hold first) and a use of a style whose entry is bound to
  `motion.fast` too."
  [shape]
  (-> (cta/make-timeline {:board-id (uuid/next) :duration 2000})
      (cta/add-animation shape {:id (uuid/next) :type :fade :start 0 :duration 300
                                :applied-tokens {:duration "motion.fast"}})
      (cta/add-animation shape {:id (uuid/next) :type :move :start 500 :duration 300 :hidden true
                                :offset-x 10 :applied-tokens {:duration "motion.slow"}})
      (cta/add-animation shape {:type :style :style-ref-id (uuid/next) :style-ref-file (uuid/next)
                                :name "Pop" :start 1000
                                :entries [{:type :fade :start 0 :duration 300
                                           :applied-tokens {:duration "motion.fast"}}]})
      (cta/add-keyframe shape {:time 0 :property :x :value 0 :interpolation :step
                               :applied-tokens {:easing "ease.out"}})
      (cta/add-keyframe shape {:time 600 :property :x :value 40})))

(t/deftest the-tokens-of-a-timeline-set-its-presets-and-keyframes
  (let [shape    (uuid/next)
        tl       (bound-timeline shape)
        values   {"motion.fast" 150 "motion.slow" 450 "ease.out" [0 0 0.58 1]}
        resolved (cta/resolve-timeline-tokens tl values)
        [fade move use] (get-in resolved [:tracks shape :animations])
        k0       (first (get-in resolved [:tracks shape :keyframes]))]
    (t/is (= [150 450] [(:duration fade) (:duration move)]))
    (t/is (true? (:hidden move)) "a preset keeps its flags")
    (t/is (= (get-in tl [:tracks shape :animations 2]) use) "a use follows its style, not the timeline")
    (t/is (= {:type :bezier :curve [0 0 0.58 1]} (:easing k0)))
    (t/is (nil? (:interpolation k0)) "a held keyframe bound to a curve eases")
    (t/is (= {:easing "ease.out"} (:applied-tokens k0)) "the names stay")
    (t/is (= {:type :spring :stiffness 120 :damping 14 :mass 1}
             (-> (cta/resolve-timeline-tokens tl {"ease.out" {:stiffness 120 :damping 14 :mass 1}})
                 (get-in [:tracks shape :keyframes 0 :easing])))
          "or a spring")
    (t/is (= tl (cta/resolve-timeline-tokens tl {})) "nothing to resolve, the same timeline")
    (t/is (= resolved (cta/resolve-timeline-tokens resolved values)) "resolved, it stays")))

(t/deftest renamed-tokens-reach-presets-and-keyframes
  (let [shape   (uuid/next)
        rename  #(case % "motion.fast" "motion.quick" "ease.out" "ease.soft" %)
        renamed (cta/rename-timeline-tokens (bound-timeline shape) rename)
        [fade move use] (get-in renamed [:tracks shape :animations])]
    (t/is (= ["motion.quick" "motion.slow"] [(get-in fade [:applied-tokens :duration])
                                             (get-in move [:applied-tokens :duration])]))
    (t/is (= "motion.fast" (get-in use [:entries 0 :applied-tokens :duration]))
          "a use takes the names of its style by sync")
    (t/is (= {:easing "ease.soft"} (get-in renamed [:tracks shape :keyframes 0 :applied-tokens])))))

(t/deftest a-timeline-plays-in-the-prototype-unless-told-not-to
  (let [tl (cta/make-timeline {:board-id (uuid/next)})]
    (t/is (cta/autoplay? tl) "by default")
    (t/is (not (contains? tl :autoplay)))
    (t/is (false? (:autoplay (cta/make-timeline {:board-id (uuid/next) :autoplay false}))))
    (t/is (not (cta/autoplay? (cta/with-autoplay tl false))))
    (t/is (= tl (cta/with-autoplay (cta/with-autoplay tl false) true)) "only the exception is kept")
    (t/is (sm/validate cta/schema:timeline (cta/with-autoplay tl false)))))

(t/deftest timeline->css-keeps-the-rest-transform
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        fade  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 1}))
        move  (-> fade
                  (cta/add-keyframe sid {:time 0 :property :x :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :x :value 100}))
        rest  {:transform (constantly "matrix(0.866, 0.5, -0.5, 0.866, 0, 0)")}]
    (t/is (not (str/includes? (acss/timeline->css fade {sid shape} rest) "transform:"))
          "a fade leaves the transform of the shape at rest alone")
    (t/is (str/includes? (acss/timeline->css move {sid shape} rest)
                         "transform: translate(100px, 0px) rotate(0deg) matrix(0.866, 0.5, -0.5, 0.866, 0, 0) scale(1, 1);")
          "a move plays on top of it")
    (t/is (str/includes? (acss/timeline->css move {sid shape})
                         "transform: translate(100px, 0px) rotate(0deg) scale(1, 1);")
          "without one, as before")))

(t/deftest timeline->css-tilts-in-the-axes-of-the-layer
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        door  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :rotate-y :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :rotate-y :value 60})
                  (cta/set-track-origin sid 0 0.5))
        rest  {:transform (constantly "matrix(0.866, 0.5, -0.5, 0.866, 0, 0)")}
        css   (acss/timeline->css door {sid shape} rest)]
    (t/is (str/includes? css (str "transform: translate(0px, 0px) rotate(0deg) "
                                  "matrix(0.866, 0.5, -0.5, 0.866, 0, 0) "
                                  "rotateX(0deg) rotateY(60deg) scale(1, 1);"))
          "after the turn it rests at, before its scale")
    (t/is (str/includes? css "transform-origin: 0% 50%;") "around its hinge")
    (t/testing "a layer tilted at rest turns from where its pivot rests"
      (let [css (acss/timeline->css door {sid (assoc shape :rotate-y 30)})]
        ;; its left edge, 50 px left of its middle, comes 25 px forward
        (t/is (str/includes? css "translate3d(6.699px, 0px, 25px) rotateX(0deg) rotateY(0deg)"))))
    (t/testing "a move keeps the tilt it rests at"
      (let [move (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                     (cta/add-keyframe sid {:time 0 :property :x :value 0})
                     (cta/add-keyframe sid {:time 1000 :property :x :value 100}))
            css  (acss/timeline->css move {sid (assoc shape :rotate-x 20)})]
        (t/is (str/includes? css "rotate(0deg) rotateX(20deg) rotateY(0deg) scale(1, 1);"))
        (t/testing "about its tilt origin, which its animation turns about too"
          (let [hinged (assoc shape :rotate-y 30 :tilt-origin {:x 0 :y 0.5})
                css    (acss/timeline->css move {sid hinged})]
            (t/is (str/includes? css "transform-origin: 0% 50%;"))
            (t/is (str/includes? css "rotate(0deg) rotateX(0deg) rotateY(30deg) scale(1, 1);"))
            (t/is (not (str/includes? css "translate3d(")) "no lift about the same point")
            (t/testing "or about the middle, given as its pivot"
              ;; its middle, 50 px right of the hinge, goes 25 px back
              (t/is (str/includes? (acss/timeline->css (cta/set-track-origin move sid 0.5 0.5 hinged)
                                                       {sid hinged})
                                   "translate3d(-6.699px, 0px, -25px) rotateX(0deg) rotateY(30deg)")))
            (t/is (not (str/includes? (acss/timeline->css door {sid hinged}) "translate3d("))
                  "an animation turning it about the same point needs no lift")))))))

(t/deftest frame-values-are-what-css-plays
  (let [shape  (cts/setup-shape {:type :rect :x 10 :y 20 :width 100 :height 50})
        origin {:x 0 :y 0}]
    (t/is (= {:opacity 0.5} (acss/frame-values shape {:opacity 0.5} origin))
          "no transform while none of its properties plays")
    (let [{:keys [translate-x translate-y rotate scale-x scale-y]}
          (acss/frame-values shape {:x 40 :width 200} origin)]
      (t/is (== 30 translate-x))
      (t/is (== 0 translate-y))
      (t/is (== 0 rotate))
      (t/is (== 2 scale-x))
      (t/is (== 1 scale-y)))))

(t/deftest a-spring-over-a-segment-moves-as-the-stretched-one
  (doseq [{:keys [easing]} cta/spring-presets
          share [0.25 0.5 0.75]]
    (let [length 400
          spring (cta/spring-over easing length)]
      (t/is (< (mth/abs (- (cta/spring-free-progress spring (* share (/ length 1000.0)))
                           (cta/spring-progress easing share)))
               1e-6)
            (str (:stiffness easing) "/" (:damping easing) " at " share))
      (t/is (= (:mass easing) (:mass spring)) "its mass as it is"))))

(t/deftest timeline->css-stops-at-the-end
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing :linear})
                  (cta/add-keyframe sid {:time 2000 :property :x :value 200}))
        css   (acss/timeline->css tl {sid shape})]
    (t/is (re-find #"100% \{[^}]*translate\(100px, 0px\)" css)
          "the end, on the way to the keyframe past it")
    (t/is (not (re-find #"200%" css)) "no stop past the end")))

(t/deftest timeline->css-names-every-shape-apart
  ;; The ids of the shapes of a file begin alike.
  (let [a   (cts/setup-shape {:id #uuid "e7bdc995-7266-8021-8008-b4418c7390cd"
                              :type :rect :x 0 :y 0 :width 10 :height 10})
        b   (cts/setup-shape {:id #uuid "e7bdc995-7266-8021-8008-b442136429e5"
                              :type :rect :x 0 :y 0 :width 10 :height 10})
        tl  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                (cta/add-keyframe (:id a) {:time 0 :property :opacity :value 0})
                (cta/add-keyframe (:id b) {:time 0 :property :opacity :value 0}))
        css (acss/timeline->css tl {(:id a) a (:id b) b})]
    (t/is (not= (acss/shape-css-class (:id a)) (acss/shape-css-class (:id b))))
    (t/is (= 2 (count (set (re-seq #"@keyframes (\S+)" css)))))))

(t/deftest timeline->css-writes-fill-stroke-shadow-blur
  (let [shape (cts/setup-shape
               {:type :rect :x 0 :y 0 :width 100 :height 100
                :fills [{:fill-color "#000000" :fill-opacity 1}]
                :strokes [{:stroke-color "#111111" :stroke-opacity 1 :stroke-width 1}]
                :shadow [{:id (uuid/next) :style :drop-shadow
                          :offset-x 0 :offset-y 0 :blur 0 :spread 0
                          :hidden false
                          :color {:color "#000000" :opacity 1}}]
                :blur {:id (uuid/next) :type :layer-blur :value 0 :hidden false}})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#000000"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#ff0000"})
                  (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 8})
                  (cta/add-keyframe sid {:time 0 :property :shadow-offset-x :index 0 :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :shadow-offset-x :index 0 :value 10})
                  (cta/add-keyframe sid {:time 0 :property :blur :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :blur :value 4}))
        css   (acss/timeline->css tl {sid shape})]
    (t/is (re-find #"background-color: #ff0000;" css))
    (t/is (re-find #"border-width: 8px;" css))
    (t/is (re-find #"box-shadow:" css))
    (t/is (re-find #"filter: blur\(4px\);" css))))

(t/deftest timeline->lottie-output
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 800 :height 600})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 200 :height 100})
        sid   (:id shape)
        bx    (-> shape :selrect :x)
        tl    (-> (cta/make-timeline {:board-id bid :name "Anim" :duration 1000 :playback :loop})
                  (cta/add-keyframe sid {:time 0 :property :x :value bx :easing :ease-in})
                  (cta/add-keyframe sid {:time 1000 :property :x :value (+ bx 300)})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        L     (alottie/timeline->lottie tl {bid board sid shape})
        layer (first (:layers L))
        ks    (:ks layer)]
    (t/is (= "5.7.0" (:v L)))
    (t/is (= 60 (:fr L)))
    (t/is (= 60.0 (:op L)))                         ; 1000ms @ 60fps
    (t/is (= 800 (:w L)))
    (t/is (= 600 (:h L)))
    (t/is (= 4 (:ty layer)))
    (t/is (true? (get-in ks [:p :s])))              ; split position
    (t/is (= 1 (get-in ks [:p :x :a])))             ; x animated
    (t/is (= 1 (get-in ks [:o :a])))                ; opacity animated
    (t/is (= [100.0] (get-in ks [:o :k 0 :s])))     ; opacity 1 -> 100
    (t/is (= [0.0] (get-in ks [:o :k 1 :s])))       ; opacity 0 -> 0
    ;; anchor is the shape centre
    (t/is (= [200.0 150.0 0] (get-in ks [:a :k])))))

(defn- close-numbers?
  [expected actual]
  (and (= (count expected) (count actual))
       (every? true? (map #(mth/close? (double %1) (double %2) 0.001) expected actual))))

(defn- tilt-scene
  "A board 400×300 with a rect 200×100 at 100,100 in it, `f` of the rect,
  and a timeline of the rect `g` of an empty one of 1000 ms."
  [f g]
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid   (:id board)
        shape (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 200 :height 100})
                  (assoc :parent-id bid :frame-id bid)
                  (f))
        sid   (:id shape)]
    [(g (cta/make-timeline {:board-id bid :duration 1000}) sid)
     {bid (assoc board :shapes [sid]) sid shape}
     sid]))

(defn- lottie-k
  "The values of the 1D Lottie property `prop`."
  [prop]
  (if (= 1 (:a prop)) (mapv #(first (:s %)) (:k prop)) [(:k prop)]))

(t/deftest timeline->lottie-tilts-in-3d
  (let [[tl objects] (tilt-scene identity
                                 #(-> %1
                                      (cta/add-keyframe %2 {:time 0 :property :rotate-y :value 0})
                                      (cta/add-keyframe %2 {:time 1000 :property :rotate-y :value 60})))
        L     (alottie/timeline->lottie tl objects)
        layer (first (:layers L))
        ks    (:ks layer)]
    (t/is (= 1 (:ddd L)) "a 3D composition")
    (t/is (= 1 (:ddd layer)))
    (t/is (close-numbers? [0 -60] (lottie-k (:ry ks))) "Lottie turns the other way round")
    (t/is (close-numbers? [0] (lottie-k (:rx ks))))
    (t/is (nil? (:r ks)) "a 3D layer turns by rz")
    (t/is (nil? (:parent layer)) "no turn in the plane, no null")))

(t/deftest timeline->lottie-turns-a-tilted-layer-on-a-null
  (let [[tl objects sid] (tilt-scene #(-> %
                                          (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 200 150) 30))
                                          (assoc :rotate-x 45 :flip-x true))
                                     #(-> %1
                                          (cta/add-keyframe %2 {:time 0 :property :opacity :value 1})
                                          (cta/add-keyframe %2 {:time 1000 :property :opacity :value 0.5})))
        L      (alottie/timeline->lottie tl objects)
        layers (:layers L)
        child  (d/seek #(= 4 (:ty %)) layers)
        null   (d/seek #(= 3 (:ty %)) layers)]
    (t/is (some? (get objects sid)))
    (t/is (= (:ind null) (:parent child)) "the layer a child of the null")
    (t/is (= 1 (:ddd null)))
    (t/is (close-numbers? [30] (lottie-k (get-in null [:ks :rz]))) "the null turns it in the plane")
    (t/is (close-numbers? [-45] (lottie-k (get-in child [:ks :rx]))) "its tilt in its own axes")
    (t/is (close-numbers? [0] (lottie-k (get-in child [:ks :rz]))))
    (t/is (= 1 (get-in child [:ks :o :a])) "its opacity plays on it")))

(t/deftest timeline->lottie-hides-a-back-face-by-opacity
  (let [[tl objects] (tilt-scene #(assoc % :backface-hidden true)
                                 #(-> %1
                                      (cta/add-keyframe %2 {:time 0 :property :rotate-y :value 0 :easing :linear})
                                      (cta/add-keyframe %2 {:time 1000 :property :rotate-y :value 180})))
        L     (alottie/timeline->lottie tl objects)
        o     (get-in (first (:layers L)) [:ks :o])]
    (t/is (= 1 (:a o)))
    (t/is (close-numbers? [100 0] (lottie-k o)) "shown, then gone where its back turns")
    (t/is (every? #(= 1 (:h %)) (:k o)) "held")
    (t/is (< 25 (:t (second (:k o))) 35) "at about half of 60 frames")))

(t/deftest timeline->lottie-writes-fill-stroke-and-blur
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid   (:id board)
        shape (cts/setup-shape
               {:type :rect :x 0 :y 0 :width 40 :height 40
                :fills [{:fill-color "#000000" :fill-opacity 1}]
                :strokes [{:stroke-color "#111111" :stroke-opacity 1 :stroke-width 2}]
                :blur {:id (uuid/next) :type :layer-blur :value 0 :hidden false}})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#000000"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#ffffff"})
                  (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 2})
                  (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 8})
                  (cta/add-keyframe sid {:time 0 :property :blur :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :blur :value 6}))
        L     (alottie/timeline->lottie tl {bid board sid shape})
        layer (first (:layers L))
        items (get-in layer [:shapes 0 :it])
        fill  (d/seek #(= "fl" (:ty %)) items)
        stroke (d/seek #(= "st" (:ty %)) items)]
    (t/is (= 1 (get-in fill [:c :a])))
    (t/is (= 1 (get-in stroke [:w :a])))
    (t/is (= [8] (get-in stroke [:w :k 1 :s])))
    (t/is (= 29 (get-in layer [:ef 0 :ty])))))

(t/deftest loop-repeats-property-span
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 100 :property :x :value 0})
                (cta/add-keyframe sid {:time 300 :property :x :value 100})
                (cta/add-keyframe sid {:time 0 :property :y :value 5})
                (cta/toggle-loop sid :x))
        x   #(double (get-in (cta/values-at tl %) [sid :x]))]
    (t/is (cta/looping? tl sid :x))
    (t/is (not (cta/looping? tl sid :y)))
    (t/is (cta/valid-timeline? tl))
    (t/is (mth/close? 0.0 (x 50) 0.001))             ; before the first keyframe
    (t/is (mth/close? 50.0 (x 200) 0.001))
    (t/is (mth/close? 50.0 (x 400) 0.001))           ; second repetition
    (t/is (mth/close? 25.0 (x 750) 0.001))           ; 750 -> 150
    (t/is (= 5 (get-in (cta/values-at tl 400) [sid :y])))
    (t/testing "toggling again stops the loop"
      (let [tl (cta/toggle-loop tl sid :x)]
        (t/is (not (cta/looping? tl sid :x)))
        (t/is (nil? (get-in tl [:tracks sid :loops])))
        (t/is (= 100 (get-in (cta/values-at tl 400) [sid :x])))))))

(t/deftest remove-property-and-track
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 500 :property :x :value 100})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                (cta/toggle-loop sid :x))
        tl' (cta/remove-property tl sid :x)]
    (t/is (= [:opacity] (mapv :property (get-in tl' [:tracks sid :keyframes]))))
    (t/is (not (cta/looping? tl' sid :x)))
    (t/is (nil? (get-in (cta/remove-property tl' sid :opacity) [:tracks sid])))
    (t/is (nil? (get-in (cta/remove-track tl sid) [:tracks sid])))))

(t/deftest paste-track-onto-a-layer
  (let [src    (uuid/next)
        dst    (uuid/next)
        tl     (-> (mk-timeline)
                   (cta/add-keyframe src {:time 100 :property :opacity :value 0})
                   (cta/add-keyframe src {:time 400 :property :opacity :value 1}))
        kfs    (cta/property-keyframes tl src :opacity)
        track  {:shape-id  dst
                :keyframes (mapv #(-> % (dissoc :id) (update :time + 800)) kfs)
                :loops     #{:opacity}}
        tl'    (:timeline (cta/paste-track tl dst track :merge))
        pasted (get-in tl' [:tracks dst :keyframes])]
    (t/is (= [900 1200] (mapv :time pasted)))
    (t/is (= [0 1] (mapv :value pasted)))
    (t/is (not-any? (set (map :id kfs)) (map :id pasted)))
    (t/is (cta/looping? tl' dst :opacity))
    (t/is (= 1200 (:duration tl')))
    (t/is (cta/valid-timeline? tl'))))

(t/deftest paste-track-replaces-a-like-preset
  (let [sid   (uuid/next)
        fade  {:type :fade :start 0 :duration 300}
        tl    (-> (mk-timeline)
                  (cta/add-animation sid {:type :move :start 0 :duration 400})
                  (cta/add-animation sid fade))
        paste (fn [tl animation]
                (:timeline (cta/paste-track tl sid {:shape-id sid :keyframes [] :animations [animation]}
                                            :merge)))
        rows  #(mapv (juxt :type :direction :start :duration) (get-in % [:tracks sid :animations]))]

    (t/testing "pasted twice at the same time, it is there once"
      (t/is (= [[:move :in 0 400] [:fade :in 0 300]]
               (rows (-> tl (paste fade) (paste fade))))))

    (t/testing "it takes the place of the one there, in its row"
      (t/is (= [[:move :in 0 400] [:fade :in 0 500]]
               (rows (paste tl (assoc fade :duration 500)))))
      (t/is (cta/valid-timeline? (paste tl (assoc fade :duration 500)))))

    (t/testing "at another time or the other way, it is added"
      (t/is (= [[:move :in 0 400] [:fade :in 0 300] [:fade :in 600 300]]
               (rows (paste tl (assoc fade :start 600)))))
      (t/is (= [[:move :in 0 400] [:fade :in 0 300] [:fade :out 0 300]]
               (rows (paste tl (assoc fade :direction :out))))))

    (t/testing "a locked one stays, and takes nothing"
      (let [fid (:id (second (get-in tl [:tracks sid :animations])))
            tl  (cta/toggle-animation-flag tl sid fid :locked)]
        (t/is (= [[:move :in 0 400] [:fade :in 0 300]]
                 (rows (paste tl (assoc fade :duration 500)))))))))

(t/deftest expand-loops-matches-values-at
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 100 :property :x :value 0})
                (cta/add-keyframe sid {:time 300 :property :x :value 100})
                (cta/toggle-loop sid :x))
        ex  (cta/expand-loops tl)
        x   (fn [tl t] (double (get-in (cta/values-at tl t) [sid :x])))]
    (t/is (nil? (get-in ex [:tracks sid :loops])))
    (t/is (= 1000 (:time (peek (get-in ex [:tracks sid :keyframes])))))
    (t/is (cta/valid-timeline? ex))
    (doseq [t [0 150 200 450 620 999 1000]]
      (t/is (mth/close? (x tl t) (x ex t) 1.0) (str "t=" t)))))

(t/deftest keyframes-range-and-retime
  (let [a  (uuid/next)
        b  (uuid/next)
        tl (-> (mk-timeline)
               (cta/add-keyframe a {:time 100 :property :x :value 0})
               (cta/add-keyframe a {:time 300 :property :x :value 10})
               (cta/add-keyframe b {:time 500 :property :opacity :value 1}))]
    (t/is (= [100 500] (cta/keyframes-range tl [a b])))
    (t/is (= [100 300] (cta/keyframes-range tl [a])))
    (t/is (nil? (cta/keyframes-range tl [(uuid/next)])))
    (t/testing "moving keeps the spacing"
      (let [tl' (cta/retime-keyframes tl [a b] [100 500] [150 550])]
        (t/is (= [150 350] (mapv :time (get-in tl' [:tracks a :keyframes]))))
        (t/is (= [550] (mapv :time (get-in tl' [:tracks b :keyframes]))))))
    (t/testing "stretching from the start keeps the end"
      (let [tl' (cta/retime-keyframes tl [a b] [100 500] [300 500])]
        (t/is (= [300 400] (mapv :time (get-in tl' [:tracks a :keyframes]))))
        (t/is (= [500] (mapv :time (get-in tl' [:tracks b :keyframes]))))))
    (t/testing "other tracks are untouched, and times go before the start"
      (let [tl' (cta/retime-keyframes tl [a] [100 300] [-50 150])]
        (t/is (= [-50 150] (mapv :time (get-in tl' [:tracks a :keyframes]))))
        (t/is (= [500] (mapv :time (get-in tl' [:tracks b :keyframes]))))
        (t/is (cta/valid-timeline? tl'))))))

(defn- hex-close?
  [expected actual]
  (let [[er eg eb] (map int (clr/hex->rgb expected))
        [ar ag ab] (map int (clr/hex->rgb actual))]
    (and (<= (mth/abs (- er ar)) 1)
         (<= (mth/abs (- eg ag)) 1)
         (<= (mth/abs (- eb ab)) 1))))

(t/deftest color-keyframes-mix-in-rgb
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 0
                                       :value "#000000" :easing :linear})
                (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0
                                       :value "#ffffff"}))]
    (t/is (cta/valid-timeline? tl))
    (t/testing "midpoint is a mid grey"
      (t/is (hex-close? "#7f7f7f" (get-in (cta/values-at tl 500) [sid :fill-color 0]))))
    (t/testing "a step holds the start colour"
      (let [tl (cta/update-keyframe tl sid (:id (first (cta/property-keyframes tl sid :fill-color 0)))
                                    #(assoc % :interpolation :step))]
        (t/is (= "#000000" (get-in (cta/values-at tl 999) [sid :fill-color 0])))))))

(t/deftest same-time-property-and-index-replaces-keyframe
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#000000"})
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 1 :value "#ff0000"})
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#00ff00"}))
        kfs (get-in tl [:tracks sid :keyframes])]
    (t/is (= 2 (count kfs)))
    (t/is (= "#00ff00" (:value (d/seek #(= 0 (:index %)) kfs))))
    (t/is (= "#ff0000" (:value (d/seek #(= 1 (:index %)) kfs))))))

(t/deftest keyframes-added-at-once-as-one-by-one
  (let [sid    (uuid/next)
        kfs    [{:time 500 :property :x :value 5}
                {:time 0 :property :fill-color :index 0 :value "#000000"}
                {:time 0 :property :x :value 0}
                {:time 0 :property :fill-color :index 0 :value "#00ff00"}
                {:time 500 :property :x :value 7}]
        base   (cta/add-keyframe (mk-timeline) sid {:time 1000 :property :x :value 10})
        plain  #(mapv (juxt :time :property :index :value) (get-in % [:tracks sid :keyframes]))]
    (t/is (= (plain (reduce #(cta/add-keyframe %1 sid %2) base kfs))
             (plain (cta/add-keyframes base sid kfs))))
    (t/is (= [[0 :fill-color 0 "#00ff00"] [0 :x nil 0] [500 :x nil 7] [1000 :x nil 10]]
             (plain (cta/add-keyframes base sid kfs))))))

(t/deftest gradient-fill-stays-put
  (let [shape (cts/setup-shape
               {:type :rect :x 0 :y 0 :width 100 :height 100
                :fills [{:fill-color "#0000ff" :fill-opacity 1}
                        {:fill-color-gradient {:type :linear
                                               :start-x 0 :start-y 0
                                               :end-x 1 :end-y 1
                                               :width 1
                                               :stops [{:color "#ff0000" :offset 0}
                                                       {:color "#0000ff" :offset 1}]}}]})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#0000ff"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#ff0000"}))
        tree  (ctaf/timeline->modif-tree tl {sid shape} 1000)
        shape' (ctm/apply-structure-modifiers shape (get-in tree [sid :modifiers]))
        fills  (vec (:fills shape'))]
    (t/is (hex-close? "#ff0000" (:fill-color (first fills))))
    (t/is (some? (:fill-color-gradient (second fills))))
    (t/is (nil? (:fill-color (second fills))))))

(defn- linear-gradient
  [stops & {:as attrs}]
  (merge {:type :linear :start-x 0 :start-y 0 :end-x 1 :end-y 0 :width 1
          :stops stops}
         attrs))

(t/deftest a-gradient-fill-plays-its-keyframes
  (let [from  (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                {:color "#0000ff" :opacity 1 :offset 1}])
        to    (linear-gradient [{:color "#0000ff" :opacity 0 :offset 0.2}
                                {:color "#ff0000" :opacity 1 :offset 1}]
                               :end-x 0 :end-y 1 :width 0.5)
        shape (cts/setup-shape
               {:type :rect :x 0 :y 0 :width 100 :height 100
                :fills [{:fill-color "#00ff00" :fill-opacity 1}
                        {:fill-color-gradient from}]})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 1 :value from})
                  (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 1 :value to}))
        tree  (ctaf/timeline->modif-tree tl {sid shape} 500)
        shape' (ctm/apply-structure-modifiers shape (get-in tree [sid :modifiers]))
        fills (vec (:fills shape'))
        grad  (:fill-color-gradient (second fills))]
    (t/testing "the solid fill stays as it is"
      (t/is (= "#00ff00" (:fill-color (first fills)))))
    (t/testing "the points and the width mix"
      (t/is (mth/close? 0.5 (:end-x grad) 0.001))
      (t/is (mth/close? 0.5 (:end-y grad) 0.001))
      (t/is (mth/close? 0.75 (:width grad) 0.001)))
    (t/testing "stop by stop: colour, opacity and offset"
      (t/is (hex-close? "#800080" (get-in grad [:stops 0 :color])))
      (t/is (mth/close? 0.5 (get-in grad [:stops 0 :opacity]) 0.001))
      (t/is (mth/close? 0.1 (get-in grad [:stops 0 :offset]) 0.001)))
    (t/testing "a gradient keyframe fits a gradient fill only"
      (t/is (cta/fits-keyframe? shape {:property :fill-gradient :index 1}))
      (t/is (not (cta/fits-keyframe? shape {:property :fill-gradient :index 0})))
      (t/is (cta/keyframe-value-fits? {:property :fill-gradient :value to}))
      (t/is (not (cta/keyframe-value-fits? {:property :fill-gradient :value "#ff0000"}))))))

(t/deftest a-gradient-edited-at-the-playhead-is-a-keyframe
  (let [from    (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                  {:color "#0000ff" :opacity 1 :offset 1}])
        to      (assoc from :end-x 0 :end-y 1)
        edited  (assoc-in from [:stops 0 :color] "#00ff00")
        shape   (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10
                                  :fills [{:fill-color-gradient from}]})
        sid     (:id shape)
        objects {sid shape}
        tl      (-> (mk-timeline)
                    (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 0 :value from})
                    (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 0 :value to}))
        after   (assoc-in objects [sid :fills 0 :fill-color-gradient] edited)
        tl'     (cta/record-edit tl objects after 500)
        kf      (d/seek #(= 500 (:time %)) (get-in tl' [:tracks sid :keyframes]))]
    (t/is (= :fill-gradient (:property kf)))
    (t/is (= edited (:value kf)))
    (t/testing "auto-keyframe records a gradient not animated yet"
      (let [tl''  (cta/record-unanimated (mk-timeline) objects after [sid] 500)
            kfs   (get-in tl'' [:tracks sid :keyframes])]
        (t/is (= [[0 from] [500 edited]] (mapv (juxt :time :value) (sort-by :time kfs))))))))

(t/deftest gradients-of-other-stop-counts-blend
  (let [two   (linear-gradient [{:color "#000000" :offset 0}
                                {:color "#ffffff" :offset 1}])
        three (linear-gradient [{:color "#000000" :offset 0}
                                {:color "#ff0000" :offset 0.5}
                                {:color "#ffffff" :offset 1}])
        half  (ctap/lerp-gradient two three 0.5)]
    (t/testing "the gradient with fewer stops gets its colours at the others' offsets"
      (t/is (= 3 (count (:stops half))))
      (t/is (= [0.0 0.5 1.0] (mapv #(double (:offset %)) (:stops half))))
      ;; grey (#808080) half way to red
      (t/is (hex-close? "#c04040" (get-in half [:stops 1 :color]))))
    (t/testing "at the ends it is the one or the other"
      (t/is (hex-close? "#808080" (get-in (ctap/lerp-gradient two three 0) [:stops 1 :color])))
      (t/is (hex-close? "#ff0000" (get-in (ctap/lerp-gradient two three 1) [:stops 1 :color]))))
    (t/testing "a change of type holds until the next keyframe"
      (let [radial (assoc three :type :radial)]
        (t/is (= :linear (:type (ctap/lerp-gradient two radial 0.9))))
        (t/is (= radial (ctap/lerp-gradient two radial 1)))))
    (t/testing "a gradient keeps its own stops, those it gets draw as it does"
      (let [own    (linear-gradient [{:color "#000000" :offset 0.2}
                                     {:color "#ffffff" :offset 0.8}])
            padded (ctap/pad-stops own three)]
        (t/is (= [0.2 0.5 0.8] (mapv #(double (:offset %)) padded)))
        (t/is (hex-close? "#808080" (:color (second padded))))
        (t/is (= (ctap/gradient-stops own) (ctap/pad-stops own two)))))
    (t/testing "every frame of a row has as many stops as its keyframe with most"
      (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10
                                    :fills [{:fill-color-gradient two}]})
            sid   (:id shape)
            tl    (-> (mk-timeline)
                      (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 0 :value two})
                      (cta/add-keyframe sid {:time 500 :property :fill-gradient :index 0
                                             :value (assoc-in two [:stops 0 :color] "#ff0000")})
                      (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 0 :value three}))
            stops #(count (get-in (cta/values-at tl %) [sid :fill-gradient 0 :stops]))]
        (t/is (= [3 3 3 3 3] (mapv stops [0 250 500 750 1000])))))
    (t/testing "a spring overshoot keeps opacities and offsets in range"
      (let [over (ctap/lerp-gradient two (linear-gradient [{:color "#000000" :opacity 0 :offset 0.5}
                                                           {:color "#ffffff" :offset 1}])
                                     1.3)]
        (t/is (<= 0 (get-in over [:stops 0 :opacity]) 1))
        (t/is (<= 0 (get-in over [:stops 0 :offset]) 1))))))

(t/deftest a-morph-and-a-gradient-play-alike-on-layers-that-share-them
  ;; `values-at` keeps the rows of a track by its keyframes alone (in the
  ;; browser), so they must not depend on the layer that plays them
  (let [sid    (uuid/next)
        other  (uuid/next)
        two    (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                 {:color "#0000ff" :opacity 1 :offset 1}])
        three  (linear-gradient [{:color "#000000" :opacity 1 :offset 0}
                                 {:color "#808080" :opacity 1 :offset 0.5}
                                 {:color "#ffffff" :opacity 1 :offset 1}])
        tl     (-> (mk-timeline)
                   (cta/add-keyframe sid {:time 0 :property :content
                                          :value (path/from-string "M 0 0 L 30 0 L 30 30 Z")})
                   (cta/add-keyframe sid {:time 1000 :property :content
                                          :value (path/from-string "M 0 0 L 40 0 L 40 20 L 0 20 Z")})
                   (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 0 :value two})
                   (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 0 :value three}))
        track  (cta/get-track tl sid)
        shared (assoc-in tl [:tracks other] (assoc track :shape-id other))
        ;; the same keyframes in a vector of their own, which nothing keeps rows of
        fresh  (assoc-in tl [:tracks other] (assoc track :shape-id other :keyframes (into [] (:keyframes track))))]
    (doseq [t [0 250 500 1000]]
      (let [values (cta/values-at shared t)]
        (t/is (= (get values sid) (get values other)) (str "both layers at " t))
        (t/is (= (get values other) (get (cta/values-at fresh t) other)) (str "as worked out anew at " t))))
    (t/testing "the outlines are matched and the stops evened"
      (let [values (get (cta/values-at shared 500) other)]
        (t/is (some? (:content values)))
        (t/is (= 3 (count (get-in values [:fill-gradient 0 :stops]))))))))

(t/deftest shadow-offset-and-blur-follow-time
  (let [shape (cts/setup-shape
               {:type :rect :x 0 :y 0 :width 100 :height 100
                :shadow [{:id (uuid/next)
                          :style :drop-shadow
                          :offset-x 0 :offset-y 0 :blur 0 :spread 0
                          :hidden false
                          :color {:color "#000000" :opacity 1}}]
                :blur {:id (uuid/next) :type :layer-blur :value 0 :hidden false}})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :shadow-offset-x :index 0 :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :shadow-offset-x :index 0 :value 20})
                  (cta/add-keyframe sid {:time 0 :property :blur :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :blur :value 10}))
        tree  (ctaf/timeline->modif-tree tl {sid shape} 500)
        shape' (ctm/apply-structure-modifiers shape (get-in tree [sid :modifiers]))]
    (t/is (mth/close? 10.0 (double (get-in shape' [:shadow 0 :offset-x])) 0.001))
    (t/is (mth/close? 5.0 (double (get-in shape' [:blur :value])) 0.001))))

(t/deftest corner-radius-follows-time
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 40
                                :r1 0 :r2 0 :r3 0 :r4 0})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :r1 :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :r1 :value 20}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        shape' (ctm/apply-structure-modifiers shape mods)]
    (t/is (mth/close? 20.0 (double (:r1 shape')) 0.001))
    (t/is (= 0 (:r2 shape')))))

(t/deftest modifier-tree-puts-in-the-mixed-fill
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100
                                :fills [{:fill-color "#000000" :fill-opacity 1}]})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#000000"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#ffffff"})
                  (cta/add-keyframe sid {:time 0 :property :fill-opacity :index 0 :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :fill-opacity :index 0 :value 0}))
        tree  (ctaf/timeline->modif-tree tl {sid shape} 500)
        shape' (ctm/apply-structure-modifiers shape (get-in tree [sid :modifiers]))
        fill   (first (vec (:fills shape')))]
    (t/is (contains? tree sid))
    (t/is (hex-close? "#7f7f7f" (:fill-color fill)))
    (t/is (mth/close? 0.5 (double (:fill-opacity fill)) 0.001))))

(t/deftest positions-are-relative-to-the-board
  (let [board (cts/setup-shape {:type :frame :x 100 :y 50 :width 400 :height 300})
        bid   (:id board)
        rect  (cts/setup-shape {:type :rect :x 150 :y 80 :width 20 :height 20})
        sid   (:id rect)
        tl    (-> (cta/make-timeline {:board-id bid})
                  (cta/add-keyframe sid {:time 0 :property :x :value 10})
                  (cta/add-keyframe sid {:time 0 :property :y :value 20}))
        pos   (fn [objects]
                (let [mods (get-in (ctaf/timeline->modif-tree tl objects 0) [sid :modifiers])]
                  (-> (gsh/transform-shape (get objects sid) mods) :selrect ((juxt :x :y)))))
        close (fn [[ax ay] [bx by]] (and (mth/close? ax bx 0.001) (mth/close? ay by 0.001)))]
    (t/is (= (gpt/point 100 50) (cta/position-origin tl {bid board} sid)))
    (t/is (= (gpt/point 0 0) (cta/position-origin tl {bid board} bid)))
    (t/is (close [110 70] (pos {bid board sid rect})))
    (t/testing "moving the board moves the animation with it"
      (let [moved (update board :selrect assoc :x 300 :y 0)]
        (t/is (close [310 20] (pos {bid moved sid rect})))))))

(t/deftest frame-times-include-start-and-end
  (let [times (cta/frame-times 1000 30)]
    (t/is (= 31 (count times)))
    (t/is (= 0 (first times)))
    (t/is (= 1000 (last times)))
    (t/is (= 33 (second times)))
    (t/is (every? int? times))))

(t/deftest frame-times-zero-duration
  (t/is (= [0] (cta/frame-times 0 30)))
  (t/is (= [0] (cta/frame-times 1000 0))))

(t/deftest video-bitrate-grows-with-quality-and-area
  (let [low    (cta/video-bitrate 1920 1080 :low)
        medium (cta/video-bitrate 1920 1080 :medium)
        high   (cta/video-bitrate 1920 1080 :high)
        small  (cta/video-bitrate 960 540 :medium)]
    (t/is (< low medium))
    (t/is (< medium high))
    (t/is (< small medium))
    (t/is (pos? low))))

(t/deftest gif-colors-per-quality
  (t/is (= 64 (cta/gif-colors :low)))
  (t/is (= 128 (cta/gif-colors :medium)))
  (t/is (= 256 (cta/gif-colors :high)))
  (t/is (= cta/max-export-frames 1800)))

(t/deftest export-layer-ids-includes-siblings
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        a     (cts/setup-shape {:type :rect :x 10 :y 10 :width 20 :height 20})
        b     (cts/setup-shape {:type :rect :x 40 :y 10 :width 20 :height 20})
        child (cts/setup-shape {:type :rect :x 12 :y 12 :width 8 :height 8})
        bid   (:id board)
        aid   (:id a)
        bid-b (:id b)
        cid   (:id child)
        objects {bid (assoc board :shapes [aid bid-b])
                 aid (assoc a :parent-id bid :frame-id bid :shapes [cid])
                 bid-b (assoc b :parent-id bid :frame-id bid)
                 cid (assoc child :parent-id aid :frame-id bid)}
        tracks {aid {:shape-id aid :keyframes []}
                cid {:shape-id cid :keyframes []}}
        ids   (cta/export-layer-ids objects bid tracks)]
    (t/is (= [aid cid bid-b] ids))))

(t/deftest an-export-takes-the-layers-in-what-holds-them
  ;; One list for SVG and Lottie: the shapes in a board whose size plays,
  ;; in a board with an inner shadow and in a masked group are layers too.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        sized  (cts/setup-shape {:type :frame :x 10 :y 10 :width 100 :height 50})
        left   (cts/setup-shape {:type :rect :x 20 :y 20 :width 10 :height 10})
        shaded (cts/setup-shape {:type :frame :x 150 :y 10 :width 100 :height 50
                                 :fills [{:fill-color "#34c759" :fill-opacity 1}]
                                 :shadow [{:id (uuid/next) :style :inner-shadow :offset-x 0 :offset-y 8 :blur 10
                                           :spread 0 :hidden false :color {:color "#003300" :opacity 0.9}}]})
        inner  (cts/setup-shape {:type :rect :x 160 :y 20 :width 10 :height 10})
        group  (cts/setup-shape {:type :group :x 10 :y 100 :width 100 :height 100 :masked-group true})
        mask   (cts/setup-shape {:type :circle :x 10 :y 100 :width 100 :height 100})
        bar    (cts/setup-shape {:type :rect :x 10 :y 130 :width 100 :height 40})
        still  (cts/setup-shape {:type :rect :x 300 :y 200 :width 10 :height 10})
        [bid sid lid hid kid gid mid rid tid] (map :id [board sized left shaded inner group mask bar still])
        objects {bid (assoc board :shapes [sid hid gid tid])
                 sid (assoc sized :parent-id bid :frame-id bid :shapes [lid])
                 lid (assoc left :parent-id sid :frame-id sid)
                 hid (assoc shaded :parent-id bid :frame-id bid :shapes [kid])
                 kid (assoc inner :parent-id hid :frame-id hid)
                 gid (assoc group :parent-id bid :frame-id bid :shapes [mid rid])
                 mid (assoc mask :parent-id gid :frame-id bid)
                 rid (assoc bar :parent-id gid :frame-id bid)
                 tid (assoc still :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :width :value 100})
                    (cta/add-keyframe sid {:time 1000 :property :width :value 140}))
        ids     (aexp/export-layer-ids objects (cta/resolve-animations tl objects))]
    (t/is (= [sid lid hid kid gid mid rid tid] ids) "each before what it holds")
    (t/is (= #{sid hid gid tid}
             (set (cta/export-layer-ids objects bid (:tracks tl))))
          "without what holds them, only the siblings of what moves")))

(t/deftest timeline->lottie-with-assets-uses-image-layers
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 800 :height 600})
        bid   (:id board)
        ;; an image fill has no vectors
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 200 :height 100
                                :fills [{:fill-image {:id (uuid/next) :width 10 :height 10
                                                      :mtype "image/png"}}]})
        sid   (:id shape)
        bx    (-> shape :selrect :x)
        tl    (-> (cta/make-timeline {:board-id bid :name "Anim" :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :x :value bx})
                  (cta/add-keyframe sid {:time 1000 :property :x :value (+ bx 300)})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        assets {sid {:id "img_0" :w 200 :h 100 :p "data:image/png;base64,AAA" :e 1}}
        L     (alottie/timeline->lottie tl objects assets)
        layer (first (:layers L))]
    (t/is (= 2 (:ty layer)))
    (t/is (= "img_0" (:refId layer)))
    (t/is (= 1 (get-in layer [:ks :p :x :a])))
    (t/is (= 1 (get-in layer [:ks :o :a])))
    (t/is (= "img_0" (get-in L [:assets 0 :id])))
    (t/testing "the image, from the layer's origin, sits on the shape"
      (t/is (= [100.0 50.0 0] (get-in layer [:ks :a :k])))
      (t/is (= 200.0 (double (get-in layer [:ks :p :x :k 0 :s 0]))))
      (t/is (= 150.0 (double (get-in layer [:ks :p :y :k])))))
    (t/testing "embedded, or a file in a dotLottie archive"
      (t/is (= {:u "" :p "data:image/png;base64,AAA" :e 1}
               (select-keys (get-in L [:assets 0]) [:u :p :e])))
      (let [archived (alottie/timeline->lottie tl objects
                                               {sid {:id "img_0" :w 200 :h 100
                                                     :u "/images/" :p "img_0.png" :e 0}})]
        (t/is (= {:u "/images/" :p "img_0.png" :e 0}
                 (select-keys (get-in archived [:assets 0]) [:u :p :e])))))
    (t/testing "a timeline keeps dotLottie as its export format"
      (t/is (cta/valid-timeline? (assoc tl :export {:format :dotlottie}))))
    (t/testing "an SVG keeps whether it outlines its texts"
      (t/is (cta/valid-timeline? (assoc tl :export {:format :svg :outline true})))
      (t/is (not (cta/valid-timeline? (assoc tl :export {:format :svg :outline "yes"})))))))

(t/deftest lottie-image-layer-has-the-opacity-of-the-shape
  ;; its image is rasterized opaque
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        shape   (cts/setup-shape {:type :text :x 10 :y 10 :width 50 :height 20 :opacity 0.5})
        [bid sid] (map :id [board shape])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :x :value 10})
                    (cta/add-keyframe sid {:time 1000 :property :x :value 50}))
        L       (alottie/timeline->lottie tl objects {sid {:id "img_0" :w 50 :h 20 :p "data:," :e 1}})
        layer   (first (:layers L))]
    (t/is (= 2 (:ty layer)))
    (t/is (= 50.0 (double (get-in layer [:ks :o :k]))))))

(t/deftest timeline->svg-gives-a-layer-its-opacity
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        shape   (cts/setup-shape {:type :rect :x 10 :y 10 :width 20 :height 20 :opacity 0.5})
        [bid sid] (map :id [board shape])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 500})
                    (cta/add-keyframe sid {:time 0 :property :x :value 10}))]
    (t/is (re-find (re-pattern (str "class=\"" (acss/shape-css-class sid) "\" opacity=\"0.5\""))
                   (asvg/timeline->svg tl objects {})))))

(t/deftest timeline->svg-wraps-images-and-css
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 10 :y 10 :width 20 :height 20})
        sid   (:id shape)
        bx    (-> shape :selrect :x)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000 :playback :loop})
                  (cta/add-keyframe sid {:time 0 :property :x :value bx})
                  (cta/add-keyframe sid {:time 1000 :property :x :value (+ bx 40)}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        images {sid {:href "data:image/png;base64,AAA" :x 10 :y 10 :width 20 :height 20}}
        svg   (asvg/timeline->svg tl objects images)]
    (t/is (re-find #"<svg" svg))
    (t/is (re-find #"@keyframes" svg))
    (t/is (re-find (re-pattern (str "class=\"" (acss/shape-css-class sid) "\"")) svg))
    (t/is (re-find #"translate\(40px, 0px\)" svg))
    (t/is (re-find #"linear infinite;" svg))
    (t/is (re-find #"overflow=\"hidden\"" svg))))

(t/deftest timeline->svg-names-layers-and-boxes-the-board-on-request
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100 :name "01 · Intro"})
        bid   (:id board)
        a     (cts/setup-shape {:type :rect :x 10 :y 10 :width 20 :height 20 :name "Card front"})
        b     (cts/setup-shape {:type :rect :x 40 :y 10 :width 20 :height 20 :name "Card front"})
        [aid bid'] (map :id [a b])
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe aid {:time 0 :property :opacity :value 0})
                  (cta/add-keyframe aid {:time 1000 :property :opacity :value 1}))
        objects {bid (assoc board :shapes [aid bid'])
                 aid (assoc a :parent-id bid :frame-id bid)
                 bid' (assoc b :parent-id bid :frame-id bid)}
        images {bid {:href "data:image/png;base64,AAA"}
                aid {:href "data:image/png;base64,BBB" :x 10 :y 10 :width 20 :height 20}
                bid' {:href "data:image/png;base64,CCC" :x 40 :y 10 :width 20 :height 20}}
        plain (asvg/timeline->svg tl objects images)
        named (asvg/timeline->svg tl objects images {:ids? true :bbox? true})]
    (t/is (not (re-find #"<(g|image)[^>]* id=" plain)) "no ids by default")
    (t/is (not (re-find #"<rect width=" plain)) "nor a box")
    (t/is (re-find #"<image id=\"_01_·_Intro\"" named) "the board, its name made an XML name")
    (t/is (re-find #"<g class=\"[^\"]+\" id=\"Card_front\"" named))
    (t/is (re-find #" id=\"Card_front_2\"" named) "the second of a name")
    (t/is (re-find #"<rect width=\"200\" height=\"100\" fill=\"none\"/>" named))
    (t/is (= {aid "x" bid' "x_2"} (asvg/svg-layer-ids {aid {:name "x"} bid' {:name "x"}} [aid bid'])))
    (t/is (= {aid "a_b_c"} (asvg/svg-layer-ids {aid {:name "a b<c"}} [aid])))
    (let [[a b c] (repeatedly 3 uuid/next)]
      (t/is (= {a "Card" b "Card_2" c "Card_3"}
               (asvg/svg-layer-ids {a {:name "Card"} b {:name "Card_2"} c {:name "Card"}} [a b c]))
            "unlike any id before it"))
    (t/is (= {aid "Größe_a_b_c_"} (asvg/svg-layer-ids {aid {:name "Größe a’b—c…"}} [aid]))
          "letters of any script, no punctuation an XML name can not hold")
    (t/is (= {aid "_1x"} (asvg/svg-layer-ids {aid {:name "1x"}} [aid])) "no digit first")))

(t/deftest timeline->svg-lays-the-picture-of-the-board-over-its-box
  ;; A board's shadow widens its picture past it: drawn into the board,
  ;; the picture would be squashed.
  (let [board (cts/setup-shape {:type :frame :x 100 :y 50 :width 200 :height 100})
        bid   (:id board)
        tl    (cta/make-timeline {:board-id bid :duration 1000})
        svg   #(asvg/timeline->svg tl {bid board} {bid %})]
    (t/is (str/includes? (svg {:href "data:image/png;base64,AAA" :x -8 :y -4 :width 220 :height 130})
                         "x=\"-8\" y=\"-4\" width=\"220\" height=\"130\""))
    (t/is (str/includes? (svg {:href "data:image/png;base64,AAA"}) "x=\"0\" y=\"0\" width=\"200\" height=\"100\"")
          "the board, without a box")))

(t/deftest timeline->svg-draws-the-vectors-of-its-layers
  (let [board (cts/setup-shape {:type :frame :x 100 :y 50 :width 200 :height 100})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 110 :y 60 :width 20 :height 20})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 1}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        images {bid {:markup "<rect class=\"board\"/>"}
                sid {:markup "<rect class=\"layer\"/>"}}
        svg   (asvg/timeline->svg tl objects images {:fonts "@font-face { font-family: X; }"})]
    (t/is (not (re-find #"<image" svg)) "no pictures")
    (t/is (re-find #"<g transform=\"translate\(-100 -50\)\" fill=\"none\"><rect class=\"board\"/></g>" svg)
          "the board where it is in the SVG, drawn where it is on the page")
    (t/is (re-find (re-pattern (str "<g class=\"" (acss/shape-css-class sid) "\"><g transform=\"translate\\(-100 -50\\)\" fill=\"none\"><rect class=\"layer\"/>"))
                   svg)
          "a layer in the group its CSS plays")
    (t/is (re-find #"<style><!\[CDATA\[[^<]*@font-face \{ font-family: X; \}" svg) "the fonts of its texts")))

(t/deftest an-svg-is-xml-whatever-the-names
  ;; An SVG is XML: a name with `&` or `<`, or one that ends a CSS
  ;; comment, breaks no file.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 100 :height 100})
        shape   (cts/setup-shape {:type :rect :name "Q&A <x> */ b { color: red }" :x 10 :y 10 :width 20 :height 20
                                  :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        [bid sid] (map :id [board shape])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :x :value 10})
                    (cta/add-keyframe sid {:time 1000 :property :x :value 50}))
        svg     (asvg/timeline->svg tl objects {bid {:markup "<rect/>"} sid {:markup "<rect/>"}}
                                    {:fonts "@font-face { font-family: 'R&D Sans'; }"})
        style   (second (re-find #"<style><!\[CDATA\[([\s\S]*)\]\]></style>" svg))]
    (t/is (some? style) "its CSS as character data")
    (t/is (str/includes? style "/* Q&A <x> * / b { color: red } */") "a name that ends no comment")
    (t/is (str/includes? style "'R&D Sans'"))
    #?(:clj
       (t/is (some? (.parse (.newDocumentBuilder (javax.xml.parsers.DocumentBuilderFactory/newInstance))
                            (java.io.ByteArrayInputStream. (.getBytes ^String svg "UTF-8"))))
             "well-formed"))))

(t/deftest an-svg-plays-fills-strokes-corners-and-trim-on-its-vectors
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20 :r1 2 :r2 2 :r3 2 :r4 2
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]
                                :strokes [{:stroke-color "#00ff00" :stroke-opacity 1 :stroke-width 2
                                           :stroke-style :solid :stroke-alignment :inner}]})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#ff0000"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#0000ff"})
                  (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 2})
                  (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 6})
                  (cta/add-keyframe sid {:time 0 :property :trim-end :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :trim-end :value 1})
                  (as-> tl (reduce (fn [tl r]
                                     (-> tl
                                         (cta/add-keyframe sid {:time 0 :property r :value 2})
                                         (cta/add-keyframe sid {:time 1000 :property r :value 10})))
                                   tl
                                   [:r1 :r2 :r3 :r4])))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        css   (asvg/svg-appearance-css tl objects)]
    (t/is (re-find (re-pattern (str "\\[id=\"fills-" sid "\"\\] > :not\\(defs\\) \\{")) css) "its fill")
    (t/is (re-find #"0% \{ fill: #ff0000;" css))
    (t/is (re-find #"100% \{ fill: #0000ff;" css))
    (t/is (re-find (re-pattern (str "\\.strokes\\[id\\$=\"-" sid "\"\\] > :nth-child\\(1\\)\\.inner-stroke-shape")) css)
          "its inner stroke")
    (t/is (re-find #"stroke-width: 12;" css) "twice as wide, cut to the outline")
    (t/is (re-find #"stroke-dasharray: 0 1; stroke-dashoffset: 0;" css) "its trim, as a dash")
    (t/is (re-find #"stroke-dasharray: 1 0;" css))
    (t/is (re-find #"rx: 10px; ry: 10px;" css) "its corners, alike")
    (t/is (aexp/svg-even-corners? shape (get-in tl [:tracks sid])))
    (t/is (not (aexp/svg-even-corners? (assoc shape :r2 0) (get-in tl [:tracks sid]))) "uneven at rest")))

(t/deftest an-svg-plays-the-strokes-of-a-text-on-its-glyphs
  ;; The SVG renderer strokes its glyphs in a group by line or run: their
  ;; colour and width play there; its trim stays, a `text` takes no
  ;; length of its path.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        text  (cts/setup-shape {:type :text :x 10 :y 10 :width 100 :height 30
                                :strokes [{:stroke-color "#ff0000" :stroke-opacity 1 :stroke-width 2
                                           :stroke-style :solid :stroke-alignment :center}]})
        [bid tid] (map :id [board text])
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe tid {:time 0 :property :stroke-color :index 0 :value "#ff0000"})
                  (cta/add-keyframe tid {:time 1000 :property :stroke-color :index 0 :value "#00ff00"})
                  (cta/add-keyframe tid {:time 0 :property :stroke-width :index 0 :value 2})
                  (cta/add-keyframe tid {:time 1000 :property :stroke-width :index 0 :value 6})
                  (cta/add-keyframe tid {:time 0 :property :trim-end :value 0})
                  (cta/add-keyframe tid {:time 1000 :property :trim-end :value 1}))
        css   (asvg/svg-appearance-css tl {bid (assoc board :shapes [tid])
                                           tid (assoc text :parent-id bid :frame-id bid)})]
    (t/is (re-find (re-pattern (str "\\.strokes\\[id\\$=\"-" tid "\"\\] > :nth-child\\(1\\)\\.stroke-shape > :not\\(defs\\)"))
                   css)
          "in each group of its strokes")
    (t/is (re-find #"100% \{ stroke: #00ff00; stroke-width: 6; \}" css))
    (t/is (not (str/includes? css "stroke-dasharray")) "not its trim")))

(defn- occurrences
  "How many times `part` is in `text`."
  [text part]
  (loop [from 0 n 0]
    (if-let [at (str/index-of text part from)]
      (recur (+ at (count part)) (inc n))
      n)))

(defn- shadow-svg
  "The SVG of a rectangle with a drop and an inner shadow, the vectors of
  `markup`, playing `keyframes` (on the rectangle) as `settings` say."
  [keyframes & {:keys [settings markup] :or {markup "<rect class=\"me\"></rect>"}}]
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                :shadow [{:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 8
                                          :spread 0 :hidden false :color {:color "#000000" :opacity 0.5}}
                                         {:id (uuid/next) :style :inner-shadow :offset-x 0 :offset-y 0 :blur 4
                                          :spread 0 :hidden false :color {:color "#ff0000" :opacity 1}}]})
        sid   (:id shape)
        tl    (reduce #(cta/add-keyframe %1 sid %2)
                      (cta/make-timeline (merge {:board-id bid :duration 1000} settings))
                      keyframes)
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}]
    {:sid sid
     :track (get-in tl [:tracks sid])
     :shape shape
     :svg (asvg/timeline->svg tl objects {sid {:markup markup}})}))

(defn- turn-css
  "The CSS of a rectangle playing `keyframes`, in an SVG with `svg?`."
  [keyframes svg?]
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid     (:id board)
        shape   (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20})
        sid     (:id shape)
        tl      (reduce #(cta/add-keyframe %1 sid %2)
                        (cta/make-timeline {:board-id bid :duration 2000})
                        keyframes)
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}]
    (if svg?
      (asvg/timeline->svg tl objects {sid {:markup "<rect></rect>"}})
      (acss/timeline->css tl objects))))

(t/deftest an-svg-eases-each-property-by-its-own-curve
  (let [turn [{:time 0 :property :rotation :value 0 :easing :ease-in-out}
              {:time 2000 :property :rotation :value 180}]]
    (t/testing "a turn eased through a keyframe of the place, taken as it goes"
      (let [svg (turn-css (into turn [{:time 0 :property :x :value 0 :easing :linear}
                                      {:time 1000 :property :x :value 100}])
                          true)]
        (t/is (< 30 (occurrences svg "% {")) "30 a second where one timing can not ease both")
        (t/is (str/includes? svg "50% { transform: translate(90px, 0px) rotate(90deg)")
              "half way at half the time")
        (t/is (str/includes? svg "75% { transform: translate(90px, 0px) rotate(156.837deg)")
              "eased in and out, more than three quarters at three quarters")))
    (t/testing "both on one curve, as it is"
      (let [svg (turn-css (into turn [{:time 0 :property :x :value 0 :easing :ease-in-out}
                                      {:time 2000 :property :x :value 100}])
                          true)]
        (t/is (= 2 (occurrences svg "% {")))
        (t/is (str/includes? svg "animation-timing-function: ease-in-out;"))))
    (t/testing "the code of a page, a stop by keyframe"
      (t/is (= 3 (occurrences (turn-css (into turn [{:time 0 :property :x :value 0 :easing :linear}
                                                    {:time 1000 :property :x :value 100}])
                                        false)
                              "% {"))))))

(t/deftest an-svg-plays-shadows-by-smil
  (let [{:keys [sid svg shape track]}
        (shadow-svg [{:time 0 :property :shadow-offset-y :index 0 :value 4 :easing :ease}
                     {:time 1000 :property :shadow-offset-y :index 0 :value 20}
                     {:time 0 :property :shadow-spread :index 1 :value 0}
                     {:time 1000 :property :shadow-spread :index 1 :value 6}])]
    (t/is (asvg/svg-filter-shadows? shape))
    (t/is (str/includes? svg (str "<g class=\"penpot-smil-" sid "\" filter=\"url(#penpot-effects-" sid
                                  ")\"><g transform=\"translate(0 0)\"><g transform=\"translate(0 0)\" "
                                  "fill=\"none\"><rect class=\"me\"></rect></g></g></g>"))
          "its vectors in a filter of its shadows")
    (t/is (str/includes? svg (str "<filter id=\"penpot-effects-" sid "\""))
          "which plays them")
    (t/is (str/includes? svg (str "<animate attributeName=\"dy\" dur=\"1000ms\" fill=\"freeze\" calcMode=\"spline\" "
                                  "keyTimes=\"0;1\" keySplines=\"0.25 0.1 0.25 1\" values=\"4;20\"/>"))
          "its drop shadow moving down as it eases")
    (t/is (str/includes? svg (str "<feMorphology in=\"a0\" operator=\"erode\" radius=\"0\"><animate "
                                  "attributeName=\"radius\""))
          "its inner shadow spreading, the first the renderer draws")
    (t/is (str/includes? svg "values=\"0;6\"/></feMorphology>"))
    (t/is (str/includes? svg "<feComposite in2=\"a0\" operator=\"arithmetic\" k2=\"-1\" k3=\"1\"/>")
          "inside the shape")
    (t/is (= 1 (occurrences svg "<feMorphology")) "no spread of the drop shadow, which has none")
    (t/is (str/includes? svg (str ".penpot-smil-" sid " { filter: url(#penpot-effects-rest-" sid "); }"))
          "at rest with reduced motion")
    (t/is (str/includes? svg (str "<filter id=\"penpot-effects-rest-" sid "\""))
          "a filter of its shadows as they are")
    (t/is (not (str/includes? svg "drop-shadow(")) "no CSS shadows")
    (t/is (not (str/includes? svg (str "penpot-anim-" sid))) "nor CSS animation, its group plays nothing")))

(t/deftest an-svg-shadows-as-soft-as-the-canvas
  (let [{:keys [sid svg shape track]} (shadow-svg [{:time 0 :property :opacity :value 1}])]
    (t/is (asvg/svg-filter-shadows? shape) "shadows that do not play too")
    (t/is (str/includes? svg (str "<filter id=\"penpot-effects-" sid "\"")))
    (t/is (str/includes? svg "<feGaussianBlur stdDeviation=\"5.119\"/>") "the drop shadow of 8: 1/√3 of it and 0.5")
    (t/is (str/includes? svg "<feGaussianBlur stdDeviation=\"2.809\"/>") "the inner one of 4")
    (t/is (not (asvg/svg-filter-shadows? (update shape :shadow (partial mapv #(assoc % :hidden true)))))
          "none of hidden ones")))

(t/deftest an-svg-blurs-as-the-canvas
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        group   (cts/setup-shape {:type :group :x 10 :y 10 :width 60 :height 40})
        inside  (cts/setup-shape {:type :rect :x 20 :y 20 :width 20 :height 20})
        [bid gid iid] (map :id [board group inside])
        objects {bid (assoc board :shapes [gid])
                 gid (assoc group :parent-id bid :frame-id bid :shapes [iid]
                            :blur {:id (uuid/next) :type :layer-blur :value 8 :hidden false})
                 iid (assoc inside :parent-id gid :frame-id bid)}
        images  {gid {:markup "<g class=\"group\"></g>"} iid {:markup "<rect class=\"inside\"></rect>"}}
        moving  (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe gid {:time 0 :property :opacity :value 1})
                    (cta/add-keyframe iid {:time 0 :property :x :value 20})
                    (cta/add-keyframe iid {:time 1000 :property :x :value 60}))]
    (t/testing "a blur as it is, as strong as on the canvas, over what the layer holds"
      (let [svg (asvg/timeline->svg moving objects images)]
        (t/is (asvg/svg-filter-blur? (get objects gid) nil))
        (t/is (str/includes? svg (str "<filter id=\"penpot-effects-" gid "\"")))
        (t/is (str/includes? svg "<feGaussianBlur stdDeviation=\"5.119\"/>") "1/√3 of 8, and 0.5")
        (t/is (re-find (re-pattern (str "filter=\"url\\(#penpot-effects-" gid "\\)\">.*class=\"group\".*"
                                        "class=\"" (acss/shape-css-class iid) "\".*class=\"inside\""))
                       svg)
              "the layer in it blurred with it")
        (t/is (not (str/includes? svg "blur(")) "no CSS blur")))
    (t/testing "a blur that plays, by SMIL"
      (let [tl  (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe gid {:time 0 :property :blur :value 8})
                    (cta/add-keyframe gid {:time 1000 :property :blur :value 0}))
            svg (asvg/timeline->svg tl objects images)]
        (t/is (str/includes? svg "<feGaussianBlur stdDeviation=\"5.119\"><animate attributeName=\"stdDeviation\""))
        (t/is (str/includes? svg ";0\"/></feGaussianBlur>") "none at the end")
        (t/is (not (str/includes? svg (str "penpot-anim-" gid))) "its group plays nothing")))
    (t/testing "no filter of a hidden blur"
      (t/is (not (asvg/svg-filter-blur? (assoc-in (get objects gid) [:blur :hidden] true) nil))))))

(t/deftest smil-plays-holds-springs-spreads-and-ping-pongs
  (t/testing "a hold keeps its value to the end of its stretch"
    (let [{:keys [svg]} (shadow-svg [{:time 0 :property :shadow-offset-x :index 0 :value 4 :interpolation :step}
                                     {:time 1000 :property :shadow-offset-x :index 0 :value 12}])]
      (t/is (str/includes? svg "attributeName=\"dx\" dur=\"1000ms\" fill=\"freeze\" calcMode=\"spline\" keyTimes=\"0;0.9995;1\""))
      (t/is (str/includes? svg "values=\"4;4;12\""))))
  (t/testing "a spring, which keySplines can not curve, as samples"
    (let [{:keys [svg]} (shadow-svg [{:time 0 :property :shadow-blur :index 0 :value 0
                                      :easing {:type :spring :stiffness 300 :damping 10 :mass 1}}
                                     {:time 1000 :property :shadow-blur :index 0 :value 20}])
          [_ times] (re-find #"attributeName=\"stdDeviation\"[^>]*keyTimes=\"([^\"]*)\"" svg)]
      (t/is (some? times))
      (t/is (<= 30 (count (str/split times #";"))) "30 a second")))
  (t/testing "a spread from in to out, on both"
    (let [{:keys [svg]} (shadow-svg [{:time 0 :property :shadow-spread :index 0 :value -4}
                                     {:time 1000 :property :shadow-spread :index 0 :value 4}])]
      (t/is (str/includes? svg "operator=\"dilate\""))
      (t/is (str/includes? svg "operator=\"erode\""))))
  (t/testing "ping-pong, forth and back, each stretch back by its curve reversed"
    (let [{:keys [svg]} (shadow-svg [{:time 0 :property :shadow-offset-y :index 0 :value 4 :easing :ease}
                                     {:time 1000 :property :shadow-offset-y :index 0 :value 20}]
                                    :settings {:playback :ping-pong})]
      (t/is (str/includes? svg (str "<animate attributeName=\"dy\" dur=\"2000ms\" repeatCount=\"indefinite\" "
                                    "calcMode=\"spline\" keyTimes=\"0;0.5;1\" "
                                    "keySplines=\"0.25 0.1 0.25 1;0.75 0 0.75 0.9\" values=\"4;20;4\"/>")))))
  (t/testing "no SMIL of hidden shadows"
    (let [{:keys [shape track]} (shadow-svg [{:time 0 :property :shadow-offset-y :index 0 :value 4}])]
      (t/is (not (asvg/svg-filter-shadows? (update shape :shadow (partial mapv #(assoc % :hidden true)))))))))

(t/deftest an-svg-plays-corners-not-alike-by-smil
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100 :r1 0 :r2 0 :r3 0 :r4 0})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20 :r1 0 :r2 0 :r3 0 :r4 0})
        child (cts/setup-shape {:type :rect :x 20 :y 20 :width 10 :height 10})
        sid   (:id shape)
        cid   (:id child)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :r1 :value 0 :easing :ease-in-out})
                  (cta/add-keyframe sid {:time 1000 :property :r1 :value 10})
                  (cta/add-keyframe cid {:time 0 :property :x :value 20}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid :shapes [cid])
                 cid (assoc child :parent-id sid :frame-id bid)}
        markup  "<path d=\"M10,10 h40\" data-penpot-outline=\"\" fill=\"red\"></path><path d=\"M0,0\"></path>"
        svg     (asvg/timeline->svg tl objects {sid {:markup markup} cid {:markup "<rect></rect>"}})]
    (t/is (asvg/svg-smil-corners? shape (get-in tl [:tracks sid])))
    (t/is (not (asvg/svg-smil-corners? (assoc shape :type :circle) (get-in tl [:tracks sid]))))
    (t/is (str/includes? svg "<path d=\"M10,10 h40\" fill=\"red\"><animate attributeName=\"d\" dur=\"1000ms\"")
          "on the elements of its outline")
    (t/is (str/includes? svg "<path d=\"M0,0\"></path>") "but not the others")
    (t/is (str/includes? svg "keySplines=\"0.42 0 0.58 1\"") "as it eases")
    (t/is (str/includes? svg (str "values=\"M10,10L50,10C50,10 50,10 50,10L50,30C50,30 50,30 50,30L10,30"
                                  "C10,30 10,30 10,30L10,10C10,10 10,10 10,10Z;"
                                  "M20,10L50,10"))
          "of lines and curves, from square to a round top left corner")
    (t/is (str/includes? svg "C10,14.477 14.477,10 20,10Z\"/>") "a quarter of a circle")
    (t/is (str/includes? svg (str "<g class=\"penpot-smil-rest-" sid "\" display=\"none\">"))
          "beside them, a copy at rest")
    (t/is (str/includes? svg (str "  .penpot-smil-anim-" sid " { display: none; }"))
          "which shows with reduced motion, as SMIL does not heed it")
    (t/is (str/includes? svg (str "  .penpot-smil-rest-" sid " { display: inline; }")))))

(t/deftest the-copy-at-rest-of-vectors-draws-beside-them
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        card  (cts/setup-shape {:type :frame :x 10 :y 10 :width 100 :height 60 :r1 0 :r2 0 :r3 0 :r4 0})
        dot   (cts/setup-shape {:type :rect :x 20 :y 20 :width 10 :height 10})
        [bid cid did] (map :id [board card dot])
        objects {bid (assoc board :shapes [cid])
                 cid (assoc card :parent-id bid :frame-id bid :shapes [did])
                 did (assoc dot :parent-id cid :frame-id cid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe cid {:time 0 :property :r1 :value 0})
                    (cta/add-keyframe cid {:time 1000 :property :r1 :value 20})
                    (cta/add-keyframe did {:time 0 :property :x :value 20}))
        markup  (str "<g id=\"g1\"><path d=\"M0\" data-penpot-outline=\"\" clip-path=\"url(#c1)\"></path>"
                     "<clipPath id=\"c1\"></clipPath><use href=\"#c1\"></use></g>")
        svg     (asvg/timeline->svg tl objects {cid {:markup markup} did {:markup "<rect></rect>"}})]
    (t/is (str/includes? svg (str "<g id=\"g1-rest\"><path d=\"M0\" clip-path=\"url(#c1-rest)\"></path>"
                                  "<clipPath id=\"c1-rest\"></clipPath><use href=\"#c1-rest\"></use></g>"))
          "its ids and what refers to them its own, without the marks of its outline")
    (t/testing "the clip of the board, at rest with reduced motion"
      (t/is (str/includes? svg (str "<clipPath id=\"penpot-clip-rest-" cid "\">")))
      (t/is (str/includes? svg (str "<g class=\"penpot-clipped-" cid "\" clip-path=\"url(#penpot-clip-" cid ")\">")))
      (t/is (str/includes? svg (str "  .penpot-clipped-" cid " { clip-path: url(#penpot-clip-rest-" cid "); }"))))))

(t/deftest timeline->svg-nests-child-layers
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        a     (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 40})
        c     (cts/setup-shape {:type :rect :x 12 :y 12 :width 8 :height 8})
        bid   (:id board)
        aid   (:id a)
        cid   (:id c)
        tl    (-> (cta/make-timeline {:board-id bid :duration 500})
                  (cta/add-keyframe aid {:time 0 :property :x :value 10})
                  (cta/add-keyframe cid {:time 0 :property :x :value 12}))
        objects {bid (assoc board :shapes [aid])
                 aid (assoc a :parent-id bid :frame-id bid :shapes [cid])
                 cid (assoc c :parent-id aid :frame-id bid)}
        images {aid {:href "data:image/png;base64,AAA" :x 10 :y 10 :width 40 :height 40}
                cid {:href "data:image/png;base64,BBB" :x 12 :y 12 :width 8 :height 8}}
        svg   (asvg/timeline->svg tl objects images)
        parent-class (acss/shape-css-class aid)
        child-class  (acss/shape-css-class cid)]
    (t/is (re-find (re-pattern (str parent-class "\".*" child-class)) svg))
    (t/is (re-find #"x=\"12\" y=\"12\"" svg) "where it is in the SVG")))

(t/deftest timeline->svg-nests-and-clips-layers
  ;; A layer inside a board that is none follows the layer holding that
  ;; board, and both boards keep it to their outlines.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 200})
        card    (cts/setup-shape {:type :frame :x 10 :y 10 :width 100 :height 100})
        holder  (cts/setup-shape {:type :frame :x 20 :y 20 :width 50 :height 50})
        dot     (cts/setup-shape {:type :rect :x 30 :y 30 :width 10 :height 10})
        [bid cid hid did] (map :id [board card holder dot])
        objects {bid (assoc board :shapes [cid])
                 cid (assoc card :parent-id bid :frame-id bid :shapes [hid])
                 hid (assoc holder :parent-id cid :frame-id cid :shapes [did])
                 did (assoc dot :parent-id hid :frame-id hid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 500})
                    (cta/add-keyframe cid {:time 0 :property :opacity :value 0})
                    (cta/add-keyframe did {:time 0 :property :x :value 30}))
        svg     (asvg/timeline->svg tl objects {})
        clip    #(str "clip-path=\"url\\(#penpot-clip-" % "\\)\"")]
    (t/is (re-find (re-pattern (str (acss/shape-css-class cid) "\".*" (clip cid) ".*" (clip hid)
                                    ".*" (acss/shape-css-class did)))
                   svg))
    (t/is (re-find (re-pattern (str "<clipPath id=\"penpot-clip-" cid "\">")) svg))
    (t/is (re-find (re-pattern (str "<clipPath id=\"penpot-clip-" hid "\">")) svg))
    (t/is (re-find #"x=\"30\" y=\"30\"" svg))))

(t/deftest timeline->svg-turns-layers-around-their-pivot
  ;; A share of an SVG transform-origin is of the whole drawing.
  (let [board   (cts/setup-shape {:type :frame :x 50 :y 50 :width 200 :height 200})
        shape   (cts/setup-shape {:type :rect :x 100 :y 100 :width 40 :height 20})
        [bid sid] (map :id [board shape])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 500})
                    (cta/add-keyframe sid {:time 0 :property :rotation :value 0})
                    (cta/add-keyframe sid {:time 500 :property :rotation :value 90}))]
    (t/is (re-find #"transform-origin: 70px 60px;" (asvg/timeline->svg tl objects {})))
    (t/is (re-find #"transform-origin: 50% 50%;" (acss/timeline->css tl objects)) "unlike CSS")))

(t/deftest the-pictures-of-turned-layers-sit-where-they-are
  ;; A rect of 100 x 50 at 100,100 turned a quarter, its pivot on its top
  ;; left corner before it turns: its picture is 50 x 100 at 125,75 and
  ;; its pivot, turned with it, at 175,75.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape   (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 50
                                      :fills [{:fill-image {:id (uuid/next) :width 10 :height 10
                                                            :mtype "image/png"}}]})
                    (assoc :rotation 90))
        [bid sid] (map :id [board shape])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :rotation :value 90})
                    (cta/add-keyframe sid {:time 1000 :property :rotation :value 180})
                    (cta/set-track-origin sid 0 0))
        box     {:x 125 :y 75 :width 50 :height 100}]
    (t/testing "SVG: the image on its box, turning around the turned pivot"
      (let [svg (asvg/timeline->svg tl objects {sid (assoc box :href "data:,")})]
        (t/is (re-find #"x=\"125\" y=\"75\" width=\"50\" height=\"100\"" svg))
        (t/is (re-find #"transform-origin: 175px 75px;" svg))))
    (t/testing "Lottie: an image layer turns only as much as the animation turns it"
      (let [L     (alottie/timeline->lottie tl objects {sid {:id "img_0" :w 50 :h 100 :x 125 :y 75
                                                             :p "data:," :e 1}})
            layer (first (:layers L))
            close (fn [a b] (every? true? (map mth/close? a b)))]
        (t/is (= 2 (:ty layer)))
        (t/is (close [50 0] (take 2 (get-in layer [:ks :a :k]))) "anchored on the pivot of the picture")
        (t/is (close [175 75] [(get-in layer [:ks :p :x :k]) (get-in layer [:ks :p :y :k])]))
        (t/is (close [0] (get-in layer [:ks :r :k 0 :s])) "from its own turn")))))

(t/deftest timeline->svg-paints-the-layers-of-a-layout-as-it-does
  ;; A flex board paints its first layer on top: in SVG, last.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100
                                  :layout :flex :layout-flex-dir :column})
        one     (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40})
        two     (cts/setup-shape {:type :rect :x 0 :y 40 :width 40 :height 40})
        bid     (:id board)
        objects {bid (assoc board :shapes [(:id one) (:id two)])
                 (:id one) (assoc one :parent-id bid :frame-id bid)
                 (:id two) (assoc two :parent-id bid :frame-id bid)}
        tl      (reduce #(cta/add-keyframe %1 (:id %2) {:time 0 :property :opacity :value 1})
                        (cta/make-timeline {:board-id bid :duration 500})
                        [one two])
        svg     (asvg/timeline->svg tl objects {})
        drawn   (fn [shape] (str/index-of svg (str "class=\"" (acss/shape-css-class (:id shape)) "\"")))]
    (t/is (< (drawn two) (drawn one)))))

(defn- svg-board-with
  "A board of 200 x 100 at 100,50 with `shapes` in it, as objects."
  [board & shapes]
  (let [bid (:id board)]
    (into {bid (assoc board :shapes (mapv :id shapes))}
          (map (fn [shape] [(:id shape) (assoc shape :parent-id bid :frame-id bid)]))
          shapes)))

(t/deftest an-svg-plays-sizes-on-the-vectors-that-can-take-them
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect   (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20 :r1 4 :r2 4 :r3 4 :r4 4
                                 :fills [{:fill-color "#ff0000" :fill-opacity 1}]
                                 :strokes [{:stroke-color "#00ff00" :stroke-opacity 1 :stroke-width 2
                                            :stroke-style :solid :stroke-alignment :inner}]})
        sid    (:id rect)
        track  {:keyframes [{:time 0 :property :width :value 40} {:time 1000 :property :width :value 80}]}
        grow   #(-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                    (cta/add-keyframe (:id %) {:time 0 :property :width :value 40})
                    (cta/add-keyframe (:id %) {:time 1000 :property :width :value 80}))]
    (t/testing "which shapes"
      (t/is (aexp/svg-sized? rect track))
      (t/is (aexp/svg-sized? (assoc rect :type :circle :r1 0 :r2 0 :r3 0 :r4 0) track))
      (t/is (not (aexp/svg-sized? rect {:keyframes [{:time 0 :property :scale-x :value 2}]})) "a scale stays one")
      (t/is (not (aexp/svg-sized? (assoc rect :type :path) track)))
      (t/is (not (aexp/svg-sized? (assoc rect :rotation 30) track)) "turned")
      (t/is (not (aexp/svg-sized? (assoc rect :r2 0) track)) "uneven corners")
      (t/is (not (aexp/svg-sized? (update-in rect [:fills 0] assoc :fill-color-gradient {:type :linear}) track)))
      (t/is (not (aexp/svg-sized? (update rect :fills conj {:fill-color "#000000"}) track)) "two fills")
      (t/is (not (aexp/svg-sized? (assoc-in rect [:strokes 0 :stroke-alignment] :outer) track))
            "an outer stroke, whose mask is bounded"))
    (t/testing "a rectangle: its box, around its pivot, on all that draws its outline"
      (let [svg (asvg/timeline->svg (grow rect) (svg-board-with board rect) {})]
        (t/is (re-find #"100% \{ x: -10px; y: 10px; width: 80px; height: 20px; \}" svg) "grown from its middle")
        (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of its group")
        (doseq [element [(str "[id=\"fills-" sid "\"] > :not(defs)")
                         (str ".strokes[id$=\"-" sid "\"] > :nth-child(1).inner-stroke-shape > :not(defs)")
                         (str ".strokes[id$=\"-" sid "\"] > :nth-child(1).inner-stroke-shape > defs > clipPath > *")]]
          (t/is (str/includes? svg (str element " {\n  animation: penpot-svg-" sid "-0 ")) element))))
    (t/testing "an ellipse"
      (let [ellipse (cts/setup-shape {:type :circle :x 10 :y 10 :width 40 :height 20
                                      :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
            svg     (asvg/timeline->svg (grow ellipse) (svg-board-with board ellipse) {})]
        (t/is (re-find #"100% \{ cx: 30px; cy: 20px; rx: 40px; ry: 10px; \}" svg))))
    (t/testing "a path stretches, as before"
      (let [svg (asvg/timeline->svg (grow rect) (svg-board-with board (assoc rect :rotation 30)) {})]
        (t/is (re-find #"scale\(2, 1\)" svg))))))

(t/deftest an-svg-plays-sizes-where-lottie-can-not
  ;; On its elements, as the canvas resizes it, where Lottie stretches it:
  ;; its fills over its box as it plays, the masks of its outer strokes
  ;; over all it covers, a turned ellipse in its own space.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect    (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20 :r1 0 :r2 0 :r3 0 :r4 0
                                  :fills [{:fill-color "#ffffff" :fill-opacity 0.5}
                                          {:fill-color "#ff0000" :fill-opacity 1}]})
        sid     (:id rect)
        track   {:keyframes [{:time 0 :property :width :value 40} {:time 1000 :property :width :value 80}]}
        grow    #(-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                     (cta/add-keyframe (:id %) {:time 0 :property :width :value 40 :easing :linear})
                     (cta/add-keyframe (:id %) {:time 1000 :property :width :value 80}))
        outer   (assoc rect
                       :fills [{:fill-color "#ff0000" :fill-opacity 1}]
                       :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 3
                                  :stroke-style :solid :stroke-alignment :outer}])
        ellipse (-> (cts/setup-shape {:type :circle :x 100 :y 100 :width 100 :height 40
                                      :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
                    (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 150 120) 30)))]
    (t/testing "which shapes"
      (t/is (aexp/svg-box-sized? rect track) "two fills")
      (t/is (not (alottie/lottie-sized? rect track)) "which Lottie stretches")
      (t/is (aexp/svg-box-sized? (assoc rect :fills [{:fill-color-gradient {:type :linear}}]) track) "a gradient")
      (t/is (aexp/svg-box-sized? outer track) "an outer stroke")
      (t/is (aexp/svg-box-sized? ellipse track) "a turned ellipse")
      (t/is (not (aexp/svg-box-sized? (assoc rect :fills [{:fill-image {:id (uuid/next) :width 10 :height 10}}]) track))
            "not an image, which keeps the size it rests at")
      (t/is (not (aexp/svg-box-sized? (gsh/transform-shape ellipse (ctm/resize (ctm/empty) (gpt/point -1 1) (gpt/point 150 120)))
                                      track))
            "nor a flipped ellipse")
      (t/is (not (aexp/svg-box-sized? (assoc rect :r2 4) track)) "nor uneven corners, which its outline plays")
      (t/is (not (aexp/svg-box-sized? (assoc rect :fills [{:fill-color "#ff0000" :fill-opacity 1}]) track))
            "nor what `svg-sized?` takes"))
    (t/testing "two fills: their pattern over the box of what they fill, which grows"
      (let [markup (str "<g id=\"shape-" sid "\"><defs><pattern patternUnits=\"userSpaceOnUse\" x=\"10\" y=\"10\""
                        " width=\"40\" height=\"20\" id=\"fill-0-render-1\"><g><rect width=\"40\" height=\"20\""
                        " style=\"fill:#ff0000\"></rect><rect width=\"40\" height=\"20\" style=\"fill:#ffffff\"></rect>"
                        "</g></pattern></defs><g class=\"fills\" id=\"fills-" sid "\"><rect x=\"10\" y=\"10\" width=\"40\""
                        " height=\"20\" fill=\"url(#fill-0-render-1)\"></rect></g></g>")
            svg    (asvg/timeline->svg (grow rect) (svg-board-with board rect) {sid {:markup markup}})]
        (t/is (str/includes? svg (str "<pattern patternUnits=\"objectBoundingBox\" patternContentUnits=\"objectBoundingBox\""
                                      " x=\"0\" y=\"0\" width=\"1\" height=\"1\" id=\"fill-0-render-1\">")))
        (t/is (= 2 (occurrences svg "<rect width=\"1\" height=\"1\" style=")) "each fill over all of it")
        (t/is (re-find #"100% \{ x: -10px; y: 10px; width: 80px; height: 20px; \}" svg) "its box grows from its middle")
        (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of its group")))
    (t/testing "an outer stroke: its mask over all its box covers as it plays, and around"
      (let [oid    (:id outer)
            markup (str "<g id=\"shape-" oid "\"><g class=\"fills\" id=\"fills-" oid "\"><rect x=\"10\" y=\"10\""
                        " width=\"40\" height=\"20\" style=\"fill:#ff0000\"></rect></g><g id=\"strokes-r-" oid "\""
                        " class=\"strokes\"><g class=\"outer-stroke-shape\"><defs><mask id=\"outer-stroke-render-2-" oid
                        "-0\" x=\"7\" y=\"7\" width=\"46\" height=\"26\" maskUnits=\"userSpaceOnUse\"></mask></defs>"
                        "</g></g></g>")
            svg    (asvg/timeline->svg (grow outer) (svg-board-with board outer) {oid {:markup markup}})]
        ;; from -10 to 70 as it grows, its stroke 3 wide, a miter 4 times
        (t/is (str/includes? svg (str "<mask id=\"outer-stroke-render-2-" oid "-0\" x=\"-22\" y=\"-2\""
                                      " width=\"104\" height=\"44\" maskUnits=\"userSpaceOnUse\">")))))
    (t/testing "a turned ellipse: its box in its own space, which its element turns"
      (let [eid (:id ellipse)
            tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                    (cta/add-keyframe eid {:time 0 :property :width :value 100 :easing :linear})
                    (cta/add-keyframe eid {:time 1000 :property :width :value 200}))
            svg (asvg/timeline->svg tl (svg-board-with board ellipse) {eid {:markup "<ellipse></ellipse>"}})]
        (t/is (re-find #"100% \{ cx: 150px; cy: 120px; rx: 100px; ry: 20px; \}" svg))
        (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of its group")))))

(defn- group-of
  "A group of `shapes` in `board`, as objects: `[objects group]`."
  [board & shapes]
  (let [bid   (:id board)
        gid   (uuid/next)
        rect  (gsh/shapes->rect shapes)
        group (cts/setup-shape {:id gid :type :group :x (:x rect) :y (:y rect)
                                :width (:width rect) :height (:height rect)
                                :shapes (mapv :id shapes)})]
    [(into {bid (assoc board :shapes [gid])
            gid (assoc group :parent-id bid :frame-id bid)}
           (map (fn [shape] [(:id shape) (assoc shape :parent-id gid :frame-id bid)]))
           shapes)
     group]))

(t/deftest an-svg-resizes-a-group-on-its-layers
  ;; As the canvas resizes them with it, around its pivot: their strokes
  ;; and corners stay, where a scale of the group stretches them.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect   #(cts/setup-shape {:type :rect :x %1 :y 10 :width 40 :height 20 :r1 4 :r2 4 :r3 4 :r4 4
                                  :fills [{:fill-color "#ff0000" :fill-opacity 1}]
                                  :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2
                                             :stroke-style :solid :stroke-alignment :inner}]})
        a      (rect 0)
        b      (rect 60)
        [objects group] (group-of board a b)
        gid    (:id group)
        grow   (fn [objects]
                 (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                     (cta/add-keyframe gid {:time 0 :property :width :value 100 :easing :ease-out})
                     (cta/add-keyframe gid {:time 1000 :property :width :value 200})
                     (cta/resolve-animations objects)))
        tl     (aexp/expand-group-sizes (grow objects) objects)
        kfs    (fn [id] (mapv (juxt :time (comp double :value) :easing) (get-in tl [:tracks id :keyframes])))]
    (t/testing "its layers take its size, scaled to theirs, around its pivot"
      (t/is (= #{gid} (aexp/sized-groups tl)))
      (t/is (= [[0 40.0 :ease-out] [1000 80.0 nil]] (kfs (:id a))) "the same keyframes and easings")
      (t/is (= [[0 40.0 :ease-out] [1000 80.0 nil]] (kfs (:id b))))
      (t/is (= {:x 1.25 :y 0.5} (get-in tl [:tracks (:id a) :origin])) "the middle of the group, past its box")
      (t/is (= {:x -0.25 :y 0.5} (get-in tl [:tracks (:id b) :origin])))
      (t/is (= 2 (count (get-in tl [:tracks gid :keyframes]))) "the group keeps its own, a layer still")
      (t/is (= tl (aexp/expand-group-sizes tl objects)) "once only"))
    (t/testing "where it can not, it stretches as before"
      (let [moved (-> (grow objects)
                      (assoc-in [:tracks (:id a)] {:shape-id (:id a)
                                                   :keyframes [{:id (uuid/next) :time 0 :property :x :value 0}
                                                               {:id (uuid/next) :time 1000 :property :x :value 20}]}))]
        (t/is (empty? (aexp/sized-groups (aexp/expand-group-sizes moved objects)))
              "a layer that moves on its own"))
      (let [turned (update objects (:id b) gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 80 20) 30))]
        (t/is (empty? (aexp/sized-groups (aexp/expand-group-sizes (grow turned) turned)))
              "a turned layer, which the canvas skews"))
      (let [masked (assoc-in objects [gid :masked-group] true)]
        (t/is (empty? (aexp/sized-groups (aexp/expand-group-sizes (grow masked) masked)))
              "a masked group")))
    (t/testing "the SVG: its layers resize, the group scales not"
      (let [svg (asvg/timeline->svg (grow objects) objects
                                    {(:id a) {:markup "<rect></rect>"} (:id b) {:markup "<rect></rect>"}
                                     gid {:markup "<g></g>"}})]
        (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of the group")
        (t/is (re-find #"100% \{ x: -50px; y: 10px; width: 80px; height: 20px; \}" svg) "the first, from the middle of the group")
        (t/is (re-find #"100% \{ x: 70px; y: 10px; width: 80px; height: 20px; \}" svg) "the second")))))

(t/deftest a-group-stretches-while-a-layer-of-it-splits
  ;; A text turning word by word turns around its own pivot: the group
  ;; keeps stretching, before its splits play whole (they are left on it)
  ;; and after (they turn it), as the exports play them.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        text  (cts/setup-shape {:type :text :x 0 :y 0 :width 100 :height 20
                                :content {:type "root"
                                          :children [{:type "paragraph-set"
                                                      :children [{:type "paragraph"
                                                                  :children [{:text "Hi there"}]}]}]}})
        rect  (cts/setup-shape {:type :rect :x 120 :y 0 :width 40 :height 20
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        [objects group] (group-of board text rect)
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-keyframe (:id group) {:time 0 :property :width :value 160})
                  (cta/add-keyframe (:id group) {:time 1000 :property :width :value 320})
                  (cta/add-animation (:id text) {:type :rotate :split :word}))]
    (t/is (empty? (aexp/sized-groups (aexp/expand-group-sizes tl objects)))
          "its splits left on it")
    (t/is (empty? (aexp/sized-groups (aexp/expand-group-sizes (cta/flatten-splits tl) objects)))
          "played whole: it turns")))

(t/deftest an-svg-resizes-the-groups-in-a-group
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect  (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 20
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        [inner-objects inner] (group-of board rect)
        [objects outer] (group-of board inner)
        objects (merge inner-objects objects
                       {(:id inner) (assoc inner :parent-id (:id outer) :frame-id (:id board))})
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-keyframe (:id outer) {:time 0 :property :height :value 20})
                  (cta/add-keyframe (:id outer) {:time 1000 :property :height :value 60})
                  (aexp/expand-group-sizes objects))]
    (t/is (= #{(:id outer) (:id inner)} (aexp/sized-groups tl)))
    (t/is (= [20.0 60.0] (mapv (comp double :value) (get-in tl [:tracks (:id rect) :keyframes]))))))

(t/deftest an-svg-plays-all-the-animations-of-an-element
  ;; A rule of its own of each would drop the others.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect  (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        sid   (:id rect)
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#ff0000"})
                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#0000ff"})
                  (as-> tl (reduce #(cta/add-keyframe %1 sid {:time 1000 :property %2 :value 8})
                                   tl [:r1 :r2 :r3 :r4])))
        css   (asvg/svg-appearance-css tl (svg-board-with board rect))
        fill  (str "[id=\"fills-" sid "\"] > :not(defs)")]
    (t/is (str/includes? css (str fill " {\n  animation: penpot-svg-" sid "-0 1000ms linear 1 both, penpot-svg-"
                                  sid "-1 1000ms linear 1 both;\n}")))
    (t/is (= 1 (occurrences css (str fill " {\n  animation:"))) "one rule")
    (t/is (re-find #"@media \(prefers-reduced-motion: reduce\)" css) "at rest with reduced motion")))

(t/deftest the-layers-in-a-board-follow-its-size
  ;; A board of 100 wide grows to 140 from its middle: a layer kept to its
  ;; left moves 20 to the left, one kept to its right 20 to the right, one
  ;; kept to its middle stays.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        card   (cts/setup-shape {:type :frame :x 100 :y 100 :width 100 :height 50})
        left   (assoc (cts/setup-shape {:type :rect :x 110 :y 110 :width 10 :height 10})
                      :constraints-h :left :constraints-v :top)
        right  (assoc (cts/setup-shape {:type :rect :x 180 :y 110 :width 10 :height 10})
                      :constraints-h :right :constraints-v :top)
        middle (assoc (cts/setup-shape {:type :rect :x 145 :y 110 :width 10 :height 10})
                      :constraints-h :center :constraints-v :top)
        [bid cid lid rid mid] (map :id [board card left right middle])
        objects {bid (assoc board :shapes [cid])
                 cid (assoc card :parent-id bid :frame-id bid :shapes [lid rid mid])
                 lid (assoc left :parent-id cid :frame-id cid)
                 rid (assoc right :parent-id cid :frame-id cid)
                 mid (assoc middle :parent-id cid :frame-id cid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe cid {:time 0 :property :width :value 100})
                    (cta/add-keyframe cid {:time 1000 :property :width :value 140}))
        svg     (asvg/timeline->svg tl objects {} {:propagate cgm/set-objects-modifiers})
        follow  #(str "penpot-follow-" %)]
    (t/is (= [cid lid rid mid] (aexp/export-layer-ids objects (cta/resolve-animations tl objects)))
          "what is in it, layers, though it stays")
    (t/is (re-find (re-pattern (str "@keyframes " (follow lid) " \\{\n  0% \\{ transform: matrix\\(1, 0, 0, 1, 0, 0\\);[^\n]*\n"
                                    "  100% \\{ transform: matrix\\(1, 0, 0, 1, -20, 0\\);"))
                   svg))
    (t/is (re-find (re-pattern (str "@keyframes " (follow rid) " \\{[^}]*\\}\n  100% \\{ transform: matrix\\(1, 0, 0, 1, 20, 0\\);"))
                   svg))
    (t/is (not (str/includes? svg (follow mid))) "one that stays has no group")
    (t/is (re-find (re-pattern (str "class=\"" (acss/shape-css-class cid) "\".*<g class=\"" (follow lid)
                                    "\"><g class=\"" (acss/shape-css-class lid) "\""))
                   svg)
          "its group in the board's")
    (t/is (re-find (re-pattern (str "<clipPath id=\"penpot-clip-" cid "\"><rect transform=\"translate\\(0 0\\)\" "
                                    "x=\"100\" y=\"100\" width=\"100\" height=\"50\" rx=\"0\" ry=\"0\"/>"))
                   svg)
          "its clip, which grows with it")
    (t/is (str/includes? svg (str "[id=\"penpot-clip-" cid "\"] > rect {\n  animation:")))
    (t/testing "without a way to know how they move, they keep their place"
      (t/is (not (str/includes? (asvg/timeline->svg tl objects {}) (follow lid)))))))

(t/deftest an-svg-plays-the-animation-of-its-board
  (let [board  (cts/setup-shape {:type :frame :x 100 :y 50 :width 200 :height 100 :opacity 0.5})
        shape  (cts/setup-shape {:type :rect :x 110 :y 60 :width 20 :height 20})
        [bid sid] (map :id [board shape])
        objects (svg-board-with board shape)
        images  {bid {:markup "<rect class=\"board\"/>"} sid {:markup "<rect class=\"layer\"/>"}}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe bid {:time 0 :property :x :value 100})
                    (cta/add-keyframe bid {:time 1000 :property :x :value 140})
                    (cta/add-keyframe sid {:time 0 :property :opacity :value 1}))
        svg     (asvg/timeline->svg tl objects images)]
    (t/is (re-find (re-pattern (str "<g class=\"" (acss/shape-css-class bid) "\" opacity=\"0.5\">"
                                    "<g><g transform=\"translate\\(-100 -50\\)\" fill=\"none\"><rect class=\"board\"/></g></g>"
                                    "<g clip-path=\"url\\(#penpot-clip-" bid "\\)\"><g class=\"" (acss/shape-css-class sid) "\""))
                   svg)
          "the board and its layers, clipped by it, in a group of its opacity")
    (t/is (re-find #"translate\(40px, 0px\)" svg) "which its animation moves")
    (t/is (re-find #"transform-origin: 100px 50px;" svg) "around its middle")
    (t/testing "a board that does not play keeps none"
      (let [svg (asvg/timeline->svg (cta/make-timeline {:board-id bid :duration 1000})
                                    (assoc-in objects [bid :opacity] 1) images)]
        (t/is (not (str/includes? svg (str "class=\"" (acss/shape-css-class bid) "\""))))))))

(t/deftest track-origin-defaults-to-center
  (t/is (= {:x 0.5 :y 0.5} (cta/track-origin nil)))
  (t/is (= {:x 0.5 :y 0.5} (cta/track-origin {:keyframes []})))
  (t/is (= {:x 0.0 :y 1.0} (cta/track-origin {:origin {:x 0 :y 1}}))))

(t/deftest set-track-origin-clamps-and-drops-default
  (let [sid (uuid/next)
        tl  (cta/set-track-origin (mk-timeline) sid -0.2 1.4)]
    (t/is (= {:x 0.0 :y 1.0} (cta/track-origin (cta/get-track tl sid))))
    (t/is (cta/valid-timeline? tl))
    (let [tl2 (cta/set-track-origin tl sid 0.5 0.5)]
      (t/is (nil? (:origin (cta/get-track tl2 sid))))
      (t/is (= {:x 0.5 :y 0.5} (cta/track-origin (cta/get-track tl2 sid)))))))

(t/deftest track-origin-defaults-to-the-tilt-origin
  (let [shape {:tilt-origin {:x 0 :y 0.5}}]
    (t/is (= {:x 0.0 :y 0.5} (cta/track-origin nil shape))
          "a layer turned about a point of its own in 3D plays about it too")
    (t/is (= {:x 1.0 :y 1.0} (cta/track-origin {:origin {:x 1 :y 1}} shape))
          "unless its animation has a pivot of its own")
    (t/is (= {:x 0.5 :y 0.5} (cta/track-origin nil {})) "the middle without either")))

(t/deftest set-track-origin-drops-the-tilt-origin-and-keeps-the-middle
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40})
        shape (assoc shape :tilt-origin {:x 0 :y 0.5})
        sid   (:id shape)
        tl    (cta/set-track-origin (mk-timeline) sid 0 0.5 shape)]
    (t/is (nil? (:origin (cta/get-track tl sid))) "the pivot it has anyway is none")
    (let [tl (cta/set-track-origin tl sid 0.5 0.5 shape)]
      (t/is (= {:x 0.5 :y 0.5} (:origin (cta/get-track tl sid)))
            "the middle, which is not its pivot without one, is kept")
      (t/is (= {:x 0.5 :y 0.5} (cta/track-origin (cta/get-track tl sid) shape))))))

(t/deftest an-animation-turns-about-the-tilt-origin
  (let [shape (-> (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 40})
                  (assoc :tilt-origin {:x 0 :y 0.5}))
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :rotate-y :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :rotate-y :value -80})
                  (cta/add-keyframe sid {:time 0 :property :rotation :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :rotation :value 90}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        props (into {} (map (juxt :property :value)) (:structure-parent mods))
        turned (gsh/transform-shape shape mods)]
    (t/is (= {:x 0.0 :y 0.5 :rest-x 0 :rest-y 0} (:tilt-pivot props))
          "a door that opens on its left edge")
    (t/is (mth/close? 0.0 (double (:x (grc/rect->center (:selrect turned)))) 0.01)
          "and turns on it in the plane too: its middle goes round its left one")
    (t/is (= {:x 0.0 :y 0.5} (cta/track-origin (cta/get-track tl sid) shape)))
    (t/testing "the CSS turns it there"
      (t/is (re-find #"transform-origin: 0% 50%;" (acss/timeline->css tl {sid shape}))))))

(t/deftest scale-from-top-left-keeps-position
  (let [shape (cts/setup-shape {:type :rect :x 10 :y 20 :width 100 :height 40})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/set-track-origin sid 0 0)
                  (cta/add-keyframe sid {:time 0 :property :scale-x :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :scale-x :value 2}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        shape' (gsh/transform-shape shape mods)]
    (t/is (mth/close? 10.0 (double (-> shape' :selrect :x)) 0.01))
    (t/is (mth/close? 200.0 (double (-> shape' :selrect :width)) 0.01))))

(t/deftest scale-from-center-shifts-position
  (let [shape (cts/setup-shape {:type :rect :x 10 :y 20 :width 100 :height 40})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :scale-x :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :scale-x :value 2}))
        mods  (get-in (ctaf/timeline->modif-tree tl {sid shape} 1000) [sid :modifiers])
        shape' (gsh/transform-shape shape mods)]
    (t/is (mth/close? -40.0 (double (-> shape' :selrect :x)) 0.01))
    (t/is (mth/close? 200.0 (double (-> shape' :selrect :width)) 0.01))))

(t/deftest timeline->css-writes-transform-origin
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/set-track-origin sid 0 1)
                  (cta/add-keyframe sid {:time 0 :property :scale-x :value 1})
                  (cta/add-keyframe sid {:time 1000 :property :scale-x :value 2}))
        css   (acss/timeline->css tl {sid shape})]
    (t/is (re-find #"transform-origin: 0% 100%;" css))))

(t/deftest timeline->lottie-anchor-follows-origin
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 800 :height 600})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 200 :height 100})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :name "Anim" :duration 1000})
                  (cta/set-track-origin sid 0 0)
                  (cta/add-keyframe sid {:time 0 :property :x :value 100}))
        L     (alottie/timeline->lottie tl {bid board sid shape})
        ks    (:ks (first (:layers L)))]
    (t/is (= [100.0 100.0 0] (get-in ks [:a :k])))))

;; PRESET ANIMATIONS

(defn- close?
  [expected actual]
  (mth/close? (double expected) (double actual) 0.001))

(defn- board-and-rect
  "A board at 100,100 with a rect at 50,100 inside it."
  []
  (let [board (cts/setup-shape {:type :frame :x 100 :y 100 :width 800 :height 600})
        rect  (cts/setup-shape {:type :rect :x 150 :y 200 :width 100 :height 50})
        bid   (:id board)]
    {:board board
     :rect rect
     :objects {bid board
               (:id rect) (assoc rect :frame-id bid :parent-id bid)}}))

(defn- values-at
  [timeline objects time]
  (cta/values-at (cta/resolve-animations timeline objects) time))

(defn- close-all?
  "Whether the numbers of `actual` are close to those of `expected`,
  nested alike."
  [expected actual]
  (and (= (count expected) (count actual))
       (every? true? (map (fn [e a]
                            (if (sequential? e) (close-all? e a) (close? e a)))
                          expected actual))))

(defn- lottie-of
  "The Lottie document of `shape` in `board`, with the keyframes `kfs`
  (an opacity one without any: a layer is an animated shape)."
  [board shape kfs & [assets]]
  (let [bid (:id board)
        sid (:id shape)
        tl  (reduce #(cta/add-keyframe %1 sid %2)
                    (cta/make-timeline {:board-id bid :duration 1000})
                    (or (seq kfs) [{:time 0 :property :opacity :value 1}]))]
    (alottie/timeline->lottie tl {bid (assoc board :shapes [sid])
                                  sid (assoc shape :parent-id bid :frame-id bid)}
                              assets)))

(defn- lottie-item
  [items ty]
  (d/seek #(= ty (:ty %)) items))

(defn- lottie-layer-names
  "The names of the layers of the Lottie document `L`, those of its
  precomps too."
  [L]
  (into (mapv :nm (:layers L)) (mapcat #(map :nm (:layers %))) (:assets L)))

(t/deftest exports-leave-hidden-layers-out
  ;; as the source of offset lines beside its lines: the canvas draws it not
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bid     (:id board)
        line    #(cts/setup-shape {:type :path :name %1 :content (path/from-string %2)
                                   :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2}]})
        shown   (line "shown" "M 0 10 L 100 10")
        hidden  (assoc (line "hidden" "M 0 20 L 100 20") :hidden true)
        inside  (line "inside" "M 0 30 L 100 30")
        group   (assoc (cts/setup-shape {:type :group :name "hidden group" :x 0 :y 30 :width 100 :height 1}) :hidden true)
        gid     (:id group)
        objects {bid (assoc board :shapes [(:id shown) (:id hidden) gid])
                 (:id shown) (assoc shown :parent-id bid :frame-id bid)
                 (:id hidden) (assoc hidden :parent-id bid :frame-id bid)
                 gid (assoc group :parent-id bid :frame-id bid :shapes [(:id inside)])
                 (:id inside) (assoc inside :parent-id gid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe (:id shown) {:time 0 :property :trim-end :value 0})
                    (cta/add-keyframe (:id shown) {:time 1000 :property :trim-end :value 1})
                    (cta/add-keyframe (:id inside) {:time 0 :property :opacity :value 1})
                    (cta/add-keyframe (:id inside) {:time 0 :property :stroke-color :index 0 :value "#ff0000"})
                    (cta/add-keyframe (:id inside) {:time 1000 :property :stroke-color :index 0 :value "#0000ff"}))]
    (t/is (= [(:id shown)] (aexp/export-layer-ids objects tl)))
    (let [svg (asvg/timeline->svg tl objects {} {})]
      (t/is (re-find (re-pattern (str "(?:id|class)=\"[^\"]*" (:id shown))) svg))
      (t/is (not-any? #(str/includes? svg (str %)) [(:id hidden) gid (:id inside)])
            "SVG: neither elements nor rules of them"))
    (doseq [assets [nil {}]]
      (t/is (= ["shown"] (filterv #{"shown" "hidden" "inside" "hidden group"}
                                  (lottie-layer-names (alottie/timeline->lottie tl objects assets))))
            (if (nil? assets) "its animated shapes as layers" "the layers of an export")))))

(t/deftest lottie-draws-a-rect-as-vectors
  (let [board (cts/setup-shape {:type :frame :x 100 :y 100 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 150 :y 200 :width 100 :height 50
                                :r1 8 :r2 8 :r3 8 :r4 8
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]
                                :strokes [{:stroke-color "#0000ff" :stroke-opacity 1
                                           :stroke-width 2 :stroke-style :dashed}]})
        L     (lottie-of board shape [{:time 0 :property :width :value 100}
                                      {:time 1000 :property :width :value 200}])
        items (get-in L [:layers 0 :shapes 0 :it])
        rc    (lottie-item items "rc")]
    (t/is (= ["rc" "st" "fl" "tr"] (mapv :ty items)) "the stroke over the fill")
    (t/testing "the size follows the width around its middle, as the canvas resizes it, in the board"
      (t/is (close-all? [[100 50] [200 50]] (mapv :s (get-in rc [:s :k]))))
      (t/is (close-all? [100 125] (get-in rc [:p :k])) "its middle stays"))
    (t/is (close? 8 (get-in rc [:r :k])))
    (t/is (= "d" (get-in (lottie-item items "st") [:d 0 :n])) "dashed")
    (t/is (close-all? [1 0 0 1] (get-in (lottie-item items "fl") [:c :k])))
    (t/testing "with an image of it, still vectors"
      (let [L (lottie-of board shape [] {(:id shape) {:id "img_0" :w 100 :h 50 :p "data:," :e 1}})]
        (t/is (= 4 (get-in L [:layers 0 :ty])))))))

(t/deftest lottie-plays-sizes-as-the-canvas
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bar   (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 10
                                :fills [{:fill-color "#00ff00" :fill-opacity 1}]})
        [bid sid] (map :id [board bar])
        objects {bid (assoc board :shapes [sid])
                 sid (assoc bar :parent-id bid :frame-id bid)}
        grow    (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :width :value 100})
                    (cta/add-keyframe sid {:time 1000 :property :width :value 200}))]
    (t/testing "a bar kept to its left grows to the right"
      (let [L  (alottie/timeline->lottie (assoc-in grow [:tracks sid :origin] {:x 0 :y 0.5}) objects)
            rc (lottie-item (get-in L [:layers 0 :shapes 0 :it]) "rc")]
        (t/is (close-all? [[100 10] [200 10]] (mapv :s (get-in rc [:s :k]))))
        (t/is (close-all? [[150 105] [200 105]] (mapv :s (get-in rc [:p :k]))))
        (t/is (close-all? [100 100 100] (get-in L [:layers 0 :ks :s :k])) "its layer as it is")))
    (t/testing "a turned one stretches, as an SVG"
      (let [L     (alottie/timeline->lottie grow (update objects sid assoc :rotation 30))
            layer (get-in L [:layers 0])]
        (t/is (not (alottie/lottie-sized? (assoc bar :rotation 30) (get-in grow [:tracks sid]))))
        (t/is (close-all? [[100 100 100] [200 100 100]] (mapv :s (get-in layer [:ks :s :k]))))
        (t/is (close-all? [100 10] (get-in (lottie-item (get-in layer [:shapes 0 :it]) "rc") [:s :k]))
              "its outline as it is")))))

(t/deftest lottie-resizes-a-group-on-its-layers
  ;; As an SVG does (see `an-svg-resizes-a-group-on-its-layers`): its
  ;; rectangles resize, around its middle, its layer scales not.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        rect   #(cts/setup-shape {:type :rect :x %1 :y 10 :width 40 :height 20
                                  :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        [objects group] (group-of board (rect 0) (rect 60))
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/add-keyframe (:id group) {:time 0 :property :width :value 100 :easing :linear})
                   (cta/add-keyframe (:id group) {:time 1000 :property :width :value 200}))
        L      (alottie/timeline->lottie tl objects)
        layers (into (vec (:layers L)) (mapcat :layers) (:assets L))
        ;; the rectangles that resize, not the one of the board
        rcs    (->> layers
                    (keep #(some-> (get-in % [:shapes 0 :it]) (lottie-item "rc")))
                    (filter #(= 1 (get-in % [:s :a]))))]
    (t/is (= 2 (count rcs)) "a layer each")
    (t/is (every? #(close-all? [[40 20] [80 20]] (mapv :s (get-in % [:s :k]))) rcs) "each its size")
    (t/is (= #{[-10 20] [110 20]} (into #{} (map #(mapv mth/round (:s (last (get-in % [:p :k]))))) rcs))
          "around the middle of the group, 50: -50..30 and 70..150")
    (t/is (not-any? #(= 1 (get-in % [:ks :s :a])) layers) "no layer stretches")))

(t/deftest lottie-eases-scale-x-and-y-each-by-its-curve
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 100 :height 50})
        scale (fn [ease-y]
                (get-in (lottie-of board shape [{:time 0 :property :scale-x :value 1 :easing :ease-in}
                                                {:time 1000 :property :scale-x :value 2}
                                                {:time 0 :property :scale-y :value 1 :easing ease-y}
                                                {:time 1000 :property :scale-y :value 2}])
                        [:layers 0 :ks :s :k]))]
    (t/is (< 30 (count (scale :linear))) "taken as they go, 30 a second")
    (t/is (= 2 (count (scale :ease-in))) "one curve eases both")
    (t/is (close-all? [0.42 0] [(get-in (first (scale :ease-in)) [:o :x 0]) (get-in (first (scale :ease-in)) [:o :y 0])]))))

(t/deftest the-lottie-layers-in-a-board-follow-its-size
  ;; As `the-layers-in-a-board-follow-its-size`: a board 100 wide grows to
  ;; 140 from its middle.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        card   (cts/setup-shape {:type :frame :x 100 :y 100 :width 100 :height 50})
        left   (assoc (cts/setup-shape {:type :rect :x 110 :y 110 :width 10 :height 10})
                      :name "Left" :constraints-h :left :constraints-v :top)
        right  (assoc (cts/setup-shape {:type :rect :x 180 :y 110 :width 10 :height 10})
                      :name "Right" :constraints-h :right :constraints-v :top)
        middle (assoc (cts/setup-shape {:type :rect :x 145 :y 110 :width 10 :height 10})
                      :name "Middle" :constraints-h :center :constraints-v :top)
        [bid cid lid rid mid] (map :id [board card left right middle])
        objects {bid (assoc board :shapes [cid])
                 cid (assoc card :parent-id bid :frame-id bid :shapes [lid rid mid])
                 lid (assoc left :parent-id cid :frame-id cid)
                 rid (assoc right :parent-id cid :frame-id cid)
                 mid (assoc middle :parent-id cid :frame-id cid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe cid {:time 0 :property :width :value 100})
                    (cta/add-keyframe cid {:time 1000 :property :width :value 140}))
        L       (alottie/timeline->lottie tl objects nil {:propagate cgm/set-objects-modifiers})
        holder  (get-in L [:layers 0])
        comp    (some #(when (= (:refId holder) (:id %)) %) (:assets L))
        named   (fn [shape] (d/seek #(= (:name shape) (:nm %)) (:layers comp)))
        null-of (fn [layer] (d/seek #(= (:parent layer) (:ind %)) (:layers comp)))]
    (t/is (= [cid lid rid mid] (aexp/export-layer-ids objects (cta/resolve-animations tl objects)))
          "what is in it, layers, though it stays")
    (t/is (= 0 (:ty holder)) "a precomp")
    (t/is (close-all? [100 100 100] (get-in holder [:ks :s :k])) "which does not stretch")
    (t/is (close-all? [100 80] (mapv #(get-in % [:s 0 :v 7 0]) (get-in holder [:masksProperties 0 :pt :k])))
          "its clip grows with it")
    (t/is (= 3 (:ty (null-of (named left)))) "a layer that moves, a child of a null layer")
    (t/is (close-all? [[0 0 0] [-20 0 0]] (mapv :s (get-in (null-of (named left)) [:ks :p :k]))))
    (t/is (close-all? [[0 0 0] [20 0 0]] (mapv :s (get-in (null-of (named right)) [:ks :p :k]))))
    (t/is (nil? (:parent (named middle))) "one that stays, none")
    (t/is (= 6 (count (:layers comp))) "three layers, two nulls and the board's own")
    (t/testing "without a way to know how they move, they keep their place"
      (let [L    (alottie/timeline->lottie tl objects)
            comp (some #(when (= (:refId (first (:layers L))) (:id %)) %) (:assets L))]
        (t/is (not-any? #(= 3 (:ty %)) (:layers comp)))))))

(defn- in-board
  "`objects` of `board` and `shapes` inside it, in stacking order (the
  last on top), and `children` (`{parent-id [shape ...]}`) inside them."
  [board shapes & [children]]
  (let [bid    (:id board)
        inside (fn [objects parent-id shapes]
                 (reduce (fn [objects shape]
                           (assoc objects (:id shape) (assoc shape :parent-id parent-id :frame-id bid)))
                         (assoc-in objects [parent-id :shapes] (mapv :id shapes))
                         shapes))]
    (reduce-kv inside
               (inside {bid board} bid shapes)
               (or children {}))))

(defn- lottie-with
  "The Lottie document of the board of `objects`, with an opacity
  keyframe of each of `animated`."
  [board objects animated]
  (let [tl (reduce #(cta/add-keyframe %1 (:id %2) {:time 0 :property :opacity :value 1})
                   (cta/make-timeline {:board-id (:id board) :duration 1000})
                   animated)]
    (alottie/timeline->lottie tl objects)))

(t/deftest lottie-lists-the-top-most-layer-first
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bottom (cts/setup-shape {:type :rect :name "bottom" :x 0 :y 0 :width 40 :height 40})
        top    (cts/setup-shape {:type :rect :name "top" :x 20 :y 20 :width 40 :height 40})
        L      (lottie-with board (in-board board [bottom top]) [bottom top])]
    (t/is (= ["top" "bottom" "Board"] (mapv :nm (:layers L))) "the board's own at the bottom")))

(t/deftest lottie-lists-the-layers-of-a-layout-as-it-paints-them
  ;; A flex or grid board paints its first layer on top, a reversed flex
  ;; its last, and a z-index goes before either.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300
                                :layout :flex :layout-flex-dir :column})
        one   (cts/setup-shape {:type :rect :name "one" :x 0 :y 0 :width 40 :height 40})
        two   (cts/setup-shape {:type :rect :name "two" :x 0 :y 40 :width 40 :height 40})
        names (fn [board one two]
                (mapv :nm (:layers (lottie-with board (in-board board [one two]) [one two]))))]
    (t/is (= ["one" "two" "Board"] (names board one two)))
    (t/is (= ["one" "two" "Board"] (names (assoc board :layout :grid) one two)))
    (t/is (= ["two" "one" "Board"] (names (assoc board :layout-flex-dir :column-reverse) one two)))
    (t/is (= ["two" "one" "Board"] (names board one (assoc two :layout-item-z-index 1))))))

(t/deftest lottie-draws-the-layers-of-a-layout-in-its-layer-as-it-paints-them
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        flex    (cts/setup-shape {:type :frame :name "flex" :x 20 :y 20 :width 100 :height 100
                                  :layout :flex :layout-flex-dir :row
                                  :fills [{:fill-color "#eeeeee" :fill-opacity 1}]})
        one     (cts/setup-shape {:type :rect :name "one" :x 20 :y 20 :width 40 :height 40
                                  :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        two     (cts/setup-shape {:type :rect :name "two" :x 40 :y 40 :width 40 :height 40
                                  :fills [{:fill-color "#0000ff" :fill-opacity 1}]})
        objects (in-board board [flex] {(:id flex) [one two]})
        layer   (first (:layers (lottie-with board objects [flex])))]
    (t/is (= ["one" "two" "shape"] (mapv :nm (:shapes layer))))))

(t/deftest lottie-draws-a-group-with-its-layers
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        group   (cts/setup-shape {:type :group :name "G" :x 10 :y 10 :width 100 :height 50})
        a       (cts/setup-shape {:type :rect :name "a" :x 10 :y 10 :width 40 :height 50
                                  :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        b       (cts/setup-shape {:type :circle :name "b" :x 60 :y 10 :width 50 :height 50 :opacity 0.5
                                  :fills [{:fill-color "#0000ff" :fill-opacity 1}]})
        objects (in-board board [group] {(:id group) [a b]})
        layer   (first (:layers (lottie-with board objects [group])))
        [top bottom] (:shapes layer)]
    (t/is (= ["G" "Board"] (mapv :nm (:layers (lottie-with board objects [group])))) "its layers draw in it")
    (t/is (= ["b" "a"] [(:nm top) (:nm bottom)]) "the top-most first")
    (t/is (close? 50 (get-in (peek (:it top)) [:o :k])) "with their opacity")
    (t/is (= "sh" (get-in top [:it 0 :it 0 :ty])) "as paths")
    (t/is (close-all? [0 0 1 1] (get-in top [:it 0 :it 1 :c :k])))))

(t/deftest lottie-keeps-a-board-to-its-outline
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        inner   (cts/setup-shape {:type :frame :name "inner" :x 20 :y 20 :width 100 :height 100
                                  :fills [{:fill-color "#eeeeee" :fill-opacity 1}]})
        child   (cts/setup-shape {:type :rect :name "child" :x 80 :y 80 :width 100 :height 100
                                  :fills [{:fill-color "#000000" :fill-opacity 1}]})
        objects (in-board board [inner] {(:id inner) [child]})
        layer   (first (:layers (lottie-with board objects [inner])))]
    (t/is (true? (:hasMask layer)))
    (t/is (close-all? [[20 20] [120 20] [120 120] [20 120]]
                      (get-in layer [:masksProperties 0 :pt :k :v])))
    (t/is (true? (get-in layer [:masksProperties 0 :pt :k :c])) "back on its start, it closes")
    (t/is (= ["child" "shape"] (mapv :nm (:shapes layer))) "its layers over its own shape")))

(t/deftest lottie-draws-the-board-at-the-bottom
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300
                                  :fills [{:fill-color "#336699" :fill-opacity 1}]})
        shape   (cts/setup-shape {:type :rect :name "shape" :x 10 :y 10 :width 40 :height 40})
        layers  (fn [board] (:layers (lottie-with board (in-board board [shape]) [shape])))
        bottom  (peek (layers board))
        fill    (lottie-item (get-in bottom [:shapes 0 :it]) "fl")]
    (t/is (= ["shape" "Board"] (mapv :nm (layers board))))
    (t/is (close-all? [0.2 0.4 0.6 1] (get-in fill [:c :k])))
    (t/is (nil? (:hasMask bottom)) "the composition clips it already")
    (t/testing "but not its fill when it is not to be exported"
      (t/is (= ["shape"] (mapv :nm (layers (assoc board :hide-fill-on-export true))))))
    (t/testing "nor when it draws nothing"
      (t/is (= ["shape"] (mapv :nm (layers (assoc board :fills []))))))))

(t/deftest lottie-puts-the-layers-inside-a-layer-in-a-precomp
  ;; so they move, fade and are clipped with it
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300 :fills []})
        card    (cts/setup-shape {:type :frame :name "card" :x 20 :y 20 :width 100 :height 100
                                  :opacity 0.5
                                  :fills [{:fill-color "#eeeeee" :fill-opacity 1}]})
        moving  (cts/setup-shape {:type :rect :name "moving" :x 30 :y 30 :width 20 :height 20})
        still   (cts/setup-shape {:type :rect :name "still" :x 60 :y 60 :width 20 :height 20
                                  :fills [{:fill-color "#000000" :fill-opacity 1}]})
        objects (in-board board [card] {(:id card) [still moving]})
        tl      (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                    (cta/add-keyframe (:id card) {:time 0 :property :y :value 60})
                    (cta/add-keyframe (:id card) {:time 1000 :property :y :value 20})
                    (cta/add-keyframe (:id moving) {:time 0 :property :x :value 30})
                    (cta/add-keyframe (:id moving) {:time 1000 :property :x :value 60}))
        L       (alottie/timeline->lottie tl objects)
        [layer] (:layers L)
        comp    (d/seek #(= (:refId layer) (:id %)) (:assets L))
        [top content] (:layers comp)]
    (t/is (= 1 (count (:layers L))))
    (t/is (= 0 (:ty layer)) "a precomp")
    (t/is (= 1 (get-in layer [:ks :p :y :a])) "that moves with the card")
    (t/is (close? 50 (get-in layer [:ks :o :k])) "fades with it")
    (t/is (true? (:hasMask layer)) "and keeps to it")
    (t/is (= ["moving" "card"] [(:nm top) (:nm content)]) "the card itself at the bottom")
    (t/is (= 1 (get-in top [:ks :p :x :a])))
    (t/is (= 0 (get-in content [:ks :p :y :a])) "which the precomp moves")
    (t/is (close? 100 (get-in content [:ks :o :k])))
    (t/is (nil? (:hasMask content)))
    (t/is (= ["still" "shape"] (mapv :nm (:shapes content))) "with what is no layer")))

(t/deftest lottie-turns-a-precomp-only-as-its-animation-does
  ;; What a precomp holds is drawn as it is, turned: a board turned 30°
  ;; and the square in it stay at 30°, kept to the board as it is.
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300 :fills []})
        card    (cts/setup-shape {:type :frame :name "card" :x 100 :y 100 :width 100 :height 60
                                  :fills [{:fill-color "#3355ff" :fill-opacity 1}]})
        square  (cts/setup-shape {:type :rect :name "square" :x 110 :y 110 :width 20 :height 20})
        center  (gsh/shape->center card)
        turn    #(gsh/transform-shape % (ctm/rotation-modifiers % center 30))
        card    (turn card)
        objects (in-board board [card] {(:id card) [(turn square)]})
        L       (lottie-with board objects [card square])
        [layer] (:layers L)
        comp    (d/seek #(= (:refId layer) (:id %)) (:assets L))
        [top content] (:layers comp)
        corners #(into #{} (map (fn [[x y]] [(mth/round x) (mth/round y)])) %)]
    (t/is (= 0 (:ty layer)) "a precomp")
    (t/is (close? 0 (get-in layer [:ks :r :k])) "that turns them no more")
    (t/is (close-all? [(:x center) (:y center)] (take 2 (get-in layer [:ks :a :k])))
          "around its pivot as it is")
    (t/is (close? 30 (get-in content [:ks :r :k])) "the card drawn turned")
    (t/is (close? 30 (get-in top [:ks :r :k])) "and the square in it")
    (t/is (= (corners (map (juxt :x :y) (:points card)))
             (corners (get-in layer [:masksProperties 0 :pt :k :v])))
          "kept to the card as it is")))

(t/deftest lottie-leaves-out-hidden-strokes-and-blur
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300 :fills []})
        shape   (cts/setup-shape {:type :rect :name "box" :x 10 :y 10 :width 50 :height 40
                                  :fills [{:fill-color "#00ff00" :fill-opacity 1}]
                                  :strokes [{:stroke-color "#ffffff" :stroke-opacity 1 :stroke-width 6
                                             :stroke-style :solid :stroke-alignment :center :hidden true}
                                            {:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2
                                             :stroke-style :solid :stroke-alignment :center}]
                                  :blur {:id (uuid/next) :type :layer-blur :value 8 :hidden true}})
        sid     (:id shape)
        objects (in-board board [shape])
        tl      (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :stroke-width :index 1 :value 2})
                    (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 1 :value 4}))
        [layer] (:layers (alottie/timeline->lottie tl objects))
        strokes (filterv #(= "st" (:ty %)) (get-in layer [:shapes 0 :it]))]
    (t/is (= ["stroke 1"] (mapv :nm strokes)) "the stroke shown")
    (t/is (= 1 (get-in strokes [0 :w :a])) "with the keyframes of its index")
    (t/is (nil? (:ef layer)) "no blur")
    (t/testing "a blur shown, as After Effects and lottie-web take it"
      (let [[layer] (:layers (alottie/timeline->lottie tl (assoc-in objects [sid :blur :hidden] false)))
            [blur]  (:ef layer)]
        (t/is (= ["Blurriness" "Blur Dimensions" "Repeat Edge Pixels"] (mapv :nm (:ef blur))))
        ;; render-wasm blurs by a standard deviation of 1/√3 of it plus 0.5,
        ;; lottie-web by 0.3 of the blurriness
        (t/is (close? (/ (+ (/ 8 (mth/sqrt 3)) 0.5) 0.3) (get-in blur [:ef 0 :v :k])))
        (t/is (close? 8 (alottie/lottie-blur-value (alottie/lottie-blurriness 8))))
        (t/is (zero? (alottie/lottie-blurriness 0)))))))

(t/deftest lottie-without-pictures-has-the-layers-it-would-have-with
  ;; a still sibling with a blur, which the board cannot draw, is a layer
  ;; of its own, as when the export has pictures
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        moving  (cts/setup-shape {:type :rect :name "moving" :x 10 :y 10 :width 20 :height 20})
        blurred (cts/setup-shape {:type :rect :name "blurred" :x 60 :y 10 :width 20 :height 20
                                  :fills [{:fill-color "#ff00ff" :fill-opacity 1}]
                                  :blur {:id (uuid/next) :type :layer-blur :value 4 :hidden false}})
        objects (in-board board [moving blurred])
        tl      (cta/add-keyframe (cta/make-timeline {:board-id (:id board) :duration 1000})
                                  (:id moving) {:time 0 :property :opacity :value 1})
        names   #(set (map :nm (:layers (alottie/timeline->lottie tl objects %))))]
    (t/is (contains? (names {}) "blurred") "all vectors")
    (t/is (not (contains? (names nil) "blurred")) "without assets, the animated ones only")))

(t/deftest a-scale-scales-what-a-board-holds
  ;; as the scale tool does and the exports play it: a board scaled to half
  ;; around its middle (150,150) halves the layer in it; a width resizes it,
  ;; the layer kept by its constraints
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        card    (cts/setup-shape {:type :frame :x 100 :y 100 :width 100 :height 100})
        dot     (assoc (cts/setup-shape {:type :rect :x 110 :y 110 :width 20 :height 20})
                       :constraints-h :left :constraints-v :top)
        [cid did] (map :id [card dot])
        objects (in-board board [card] {cid [dot]})
        posed   (fn [tl]
                  (let [tree (cgm/set-objects-modifiers (ctaf/timeline->modif-tree tl objects 0) objects)]
                    (:selrect (gsh/transform-shape (get objects did) (get-in tree [did :modifiers])))))
        tl      (cta/make-timeline {:board-id (:id board) :duration 1000})
        scaled  (posed (-> tl
                           (cta/add-keyframe cid {:time 0 :property :scale-x :value 0.5})
                           (cta/add-keyframe cid {:time 0 :property :scale-y :value 0.5})))
        resized (posed (cta/add-keyframe tl cid {:time 0 :property :width :value 50}))]
    (t/is (close-all? [130 130 10 10] ((juxt :x :y :width :height) scaled)) "scaled with it")
    (t/is (close-all? [135 110 20 20] ((juxt :x :y :width :height) resized))
          "kept to its left edge, as it is")
    (t/is (some #(= :scale-content (:type %))
                (:structure-child (get-in (ctaf/timeline->modif-tree
                                           (-> tl
                                               (cta/add-keyframe cid {:time 0 :property :scale-x :value 0.5})
                                               (cta/add-keyframe cid {:time 0 :property :scale-y :value 0.5}))
                                           objects 0)
                                          [cid :modifiers])))
          "its strokes, shadows and text too")))

(t/deftest lottie-nests-precomps
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300 :fills []})
        outer   (cts/setup-shape {:type :frame :name "outer" :x 0 :y 0 :width 200 :height 200})
        inner   (cts/setup-shape {:type :frame :name "inner" :x 10 :y 10 :width 100 :height 100})
        leaf    (cts/setup-shape {:type :rect :name "leaf" :x 20 :y 20 :width 10 :height 10})
        objects (in-board board [outer] {(:id outer) [inner] (:id inner) [leaf]})
        L       (lottie-with board objects [outer inner leaf])
        comps   (into {} (comp (filter :layers) (map (juxt :id identity))) (:assets L))
        refs    (fn refs [layers]
                  (mapcat #(when-let [ref (:refId %)]
                             (cons ref (refs (:layers (get comps ref)))))
                          layers))]
    (t/is (= 2 (count comps)))
    (t/is (= 2 (count (refs (:layers L)))))
    (t/is (every? #(contains? comps %) (refs (:layers L))) "each one there")))

(t/deftest lottie-clips-the-layers-of-a-board-that-is-no-layer
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300 :fills []})
        frame   (cts/setup-shape {:type :frame :name "frame" :x 20 :y 20 :width 100 :height 100})
        moving  (cts/setup-shape {:type :rect :name "moving" :x 30 :y 30 :width 20 :height 20})
        objects (in-board board [frame] {(:id frame) [moving]})
        [layer] (:layers (lottie-with board objects [moving]))]
    (t/is (= 0 (:ty layer)))
    (t/is (true? (:hasMask layer)))
    (t/is (= 0 (get-in layer [:ks :o :a])) "it does not move")
    (t/testing "unless it shows its content"
      (let [objects (assoc-in objects [(:id frame) :show-content] true)]
        (t/is (= ["moving" "Board"] (mapv :nm (:layers (lottie-with board objects [moving]))))
              "the frame drawn with the board")))))

(t/deftest lottie-layer-keeps-its-opacity
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 40 :opacity 0.25})
        L     (lottie-of board shape [{:time 0 :property :x :value 10}
                                      {:time 1000 :property :x :value 50}])]
    (t/is (close? 25 (get-in L [:layers 0 :ks :o :k])))))

(t/deftest lottie-draws-drop-shadows-as-effects
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shadow {:id (uuid/next) :style :drop-shadow :offset-x 0 :offset-y 4 :blur 6 :spread 0
                :hidden false :color {:color "#000000" :opacity 0.5}}
        shape  (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40 :shadow [shadow]
                                 :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        layer  (first (:layers (lottie-with board (in-board board [shape]) [shape])))
        ef     (first (:ef layer))
        value  #(get-in (d/seek (fn [e] (= % (:nm e))) (:ef ef)) [:v :k])]
    (t/is (= 25 (:ty ef)))
    (t/is (close? 180 (value "Direction")) "down")
    (t/is (close? 4 (value "Distance")))
    (t/is (close? (* 4 (aexp/blur-sigma 6)) (value "Softness")) "as soft as on the canvas, in lottie-web")
    (t/is (close? 127.5 (value "Opacity")))
    (t/testing "in a region lottie-web does not cut it to, around the box of the shape"
      ;; as far as it reaches: 4 down, 3 sigma of its blur, 2 more
      (let [reach (+ 4 2 (* 3 (aexp/blur-sigma 6)))
            pct   #(d/parse-double (subs % 0 (dec (count %))))]
        (t/is (close? (- (* 100 (/ reach 40))) (pct (get-in ef [:fs :y]))))
        (t/is (close? (+ 100 (* 200 (/ reach 40))) (pct (get-in ef [:fs :height]))))
        (t/is (close? (- (* 100 (/ (+ 2 (* 3 (aexp/blur-sigma 6))) 40))) (pct (get-in ef [:fs :x])))
              "less across")))
    (t/testing "an inner shadow draws vectors, on a group too"
      (let [inner   (assoc shadow :style :inner-shadow)
            group   (cts/setup-shape {:type :group :x 0 :y 0 :width 40 :height 40 :shadow [inner]})
            objects (-> (in-board board [group])
                        (update (:id group) assoc :shapes [(:id shape)])
                        (assoc (:id shape) (assoc shape :shadow [] :parent-id (:id group) :frame-id (:id board))))]
        (t/is (alottie/lottie-vector-layer? (in-board board [(assoc shape :shadow [inner])]) #{(:id shape)} (:id shape)))
        (t/is (alottie/lottie-vector-layer? objects #{(:id group)} (:id group)))))))

(t/deftest lottie-plays-corners-not-alike-as-a-path
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 80 :height 40 :r1 0 :r2 0 :r3 0 :r4 0
                                :fills [{:fill-color "#00ff00" :fill-opacity 1}]})
        L     (lottie-of board shape [{:time 0 :property :r1 :value 0 :easing :ease-in-out}
                                      {:time 1000 :property :r1 :value 20}])
        items (get-in L [:layers 0 :shapes 0 :it])
        sh    (lottie-item items "sh")]
    (t/is (nil? (lottie-item items "rc")) "no rectangle of one radius")
    (t/is (= 1 (get-in sh [:ks :a])))
    (t/is (close-all? [100 100] (get-in sh [:ks :k 0 :s 0 :v 0])) "square at first")
    (t/is (close-all? [120 100] (get-in sh [:ks :k 1 :s 0 :v 0])) "its top left corner round at last")
    (t/is (close-all? [180 100] (get-in sh [:ks :k 1 :s 0 :v 1])) "but the top right one")
    (t/is (close? 0.42 (get-in sh [:ks :k 0 :o :x 0])) "as it eases")))

(t/deftest lottie-casts-inner-and-spread-shadows-as-layers
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        drop   {:id (uuid/next) :style :drop-shadow :offset-x 0 :offset-y 4 :blur 6 :spread 3
                :hidden false :color {:color "#000000" :opacity 0.5}}
        inner  {:id (uuid/next) :style :inner-shadow :offset-x 2 :offset-y 0 :blur 4 :spread 0
                :hidden false :color {:color "#ff0000" :opacity 1}}
        shape  (cts/setup-shape {:type :rect :x 100 :y 100 :width 40 :height 40 :shadow [drop inner]
                                 :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        L      (lottie-of board shape [{:time 0 :property :x :value 100}
                                       {:time 1000 :property :x :value 140}])
        layer  (first (:layers L))
        comp   (some #(when (= (:refId layer) (:id %)) %) (:assets L))
        [matte cast content dropped] (:layers comp)
        group  #(get-in % [:shapes 0])
        item   (fn [layer ty] (d/seek #(= ty (:ty %)) (tree-seq :it :it (group layer))))]
    (t/is (alottie/lottie-shadow-layers? shape nil))
    (t/is (= 0 (:ty layer)) "a precomp that moves it")
    (t/is (= 1 (get-in L [:layers 0 :ks :p :x :a])))
    (t/is (= [4 4 4 4] (mapv :ty (:layers comp))))
    (t/testing "its inner shadow, over it, kept inside by a matte of its outline"
      (t/is (= 1 (:td matte)))
      (t/is (= 1 (:tt cast)))
      (t/is (= 2 (:r (item cast "fl"))) "what is outside its outline")
      (t/is (close-all? [2 0] (get-in (group cast) [:it (dec (count (:it (group cast)))) :p :k])) "moved by its offset")
      (t/is (close? (alottie/lottie-blurriness 4) (get-in cast [:ef 0 :ef 0 :v :k])) "blurred as on the canvas"))
    (t/testing "its drawing, then its drop shadow under it, grown by its spread"
      (t/is (nil? (:ef content)) "no effects of its own")
      (t/is (close? 6 (:k (:w (item dropped "st")))) "twice its spread")
      (t/is (close-all? [0 0 0 0.5] (mapv #(* % 1.0) (conj (vec (take 3 (get-in (item dropped "fl") [:c :k]))) 0.5))))
      (t/is (close? 100 (get-in (item dropped "fl") [:o :k])) "opaque, where its spread overlaps it")
      (t/is (close? 50 (get-in dropped [:ks :o :k])) "the layer of its opacity"))))

(t/deftest a-lottie-drop-shadow-spreads-in
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        drop   {:id (uuid/next) :style :drop-shadow :offset-x 0 :offset-y 4 :blur 6 :spread -4
                :hidden false :color {:color "#000000" :opacity 0.5}}
        shape  (cts/setup-shape {:type :rect :x 100 :y 100 :width 40 :height 40 :shadow [drop]
                                 :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        L      (lottie-of board shape [{:time 0 :property :x :value 100}
                                       {:time 1000 :property :x :value 140}])
        comp   #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        layers (:layers (comp (:refId (first (:layers L)))))
        shadow (peek layers)
        [cut silhouette] (:layers (comp (:refId shadow)))
        band   (d/seek #(= "st" (:ty %)) (tree-seq :it :it (get-in cut [:shapes 0])))]
    (t/is (alottie/lottie-shadow-layers? shape nil) "a spread in")
    (t/is (= 0 (:ty shadow)) "a precomp of its shadow")
    (t/is (= [400 300] [(:w shadow) (:h shadow)]) "as large as the board")
    (t/is (= "Gaussian Blur" (get-in shadow [:ef 0 :nm])) "which it blurs once cut")
    (t/is (= [1 2] [(:td cut) (:tt silhouette)]) "its silhouette cut by an inverted matte")
    (t/is (close? 8 (get-in band [:w :k])) "of the band its spread takes off")
    (t/is (nil? (:ef silhouette)))))

(t/deftest lottie-casts-the-inner-shadows-of-a-group-inside-what-it-holds
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        inner   {:id (uuid/next) :style :inner-shadow :offset-x 3 :offset-y 0 :blur 4 :spread 0
                 :hidden false :color {:color "#ff0000" :opacity 1}}
        group   (cts/setup-shape {:type :group :x 100 :y 100 :width 40 :height 40 :shadow [inner]})
        rect    (cts/setup-shape {:type :rect :x 100 :y 100 :width 40 :height 40
                                  :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        [bid gid rid] (map :id [board group rect])
        objects {bid (assoc board :shapes [gid])
                 gid (assoc group :parent-id bid :frame-id bid :shapes [rid])
                 rid (assoc rect :parent-id gid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe gid {:time 0 :property :x :value 100})
                    (cta/add-keyframe gid {:time 1000 :property :x :value 140}))
        L       (alottie/timeline->lottie tl objects)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        layer   (first (:layers L))
        [inside shadow content] (:layers (comp (:refId layer)))
        [moved colour] (:layers (comp (:refId shadow)))]
    (t/is (= (str "fx_" gid) (:refId layer)) "a precomp of its effects")
    (t/is (= [(str "comp_" gid) 1] [(:refId inside) (:td inside)]) "a matte of what it holds")
    (t/is (= 1 (:tt shadow)) "keeps its shadow inside")
    (t/is (= "Gaussian Blur" (get-in shadow [:ef 0 :nm])))
    (t/is (= (str "comp_" gid) (:refId content)) "over what it holds")
    (t/is (= [(str "comp_" gid) 1] [(:refId moved) (:td moved)]))
    (t/is (close-all? [3 0 0] (get-in moved [:ks :p :k])) "moved by its offset")
    (t/is (= 2 (:tt colour)) "the colour of the shadow where it is not")))

(defn- masked-reveal
  "A board holding a masked group: a circle masks a bar and a dot."
  []
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        group (cts/setup-shape {:type :group :name "Reveal" :x 100 :y 100 :width 100 :height 100
                                :masked-group true})
        mask  (cts/setup-shape {:type :circle :name "Mask" :x 100 :y 100 :width 100 :height 100
                                :fills [{:fill-color "#ffffff" :fill-opacity 1}]
                                :shadow [{:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 4
                                          :spread 0 :hidden false :color {:color "#000000" :opacity 1}}]})
        bar   (cts/setup-shape {:type :rect :name "Bar" :x 100 :y 130 :width 100 :height 40
                                :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
        dot   (cts/setup-shape {:type :rect :name "Dot" :x 140 :y 140 :width 20 :height 20
                                :fills [{:fill-color "#0000ff" :fill-opacity 1}]})
        [bid gid mid rid did] (map :id [board group mask bar dot])]
    {:bid bid :gid gid :mid mid :rid rid :did did
     :objects {bid (assoc board :shapes [gid])
               gid (assoc group :parent-id bid :frame-id bid :shapes [mid rid did])
               mid (assoc mask :parent-id gid :frame-id bid)
               rid (assoc bar :parent-id gid :frame-id bid)
               did (assoc dot :parent-id gid :frame-id bid)}}))

(t/deftest lottie-keeps-what-a-masked-group-holds-to-its-mask
  ;; A layer that moves in a masked group stays masked, as on the canvas.
  (let [{:keys [bid gid mid rid did objects]} (masked-reveal)
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe rid {:time 0 :property :x :value 0})
                    (cta/add-keyframe rid {:time 1000 :property :x :value 200}))
        L       (alottie/timeline->lottie tl objects)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        layer   (first (:layers L))
        [matte content & more] (:layers (comp (:refId layer)))]
    (t/is (= #{gid mid rid did} (set (aexp/export-layer-ids objects tl))) "what it holds are layers")
    (t/is (= (str "comp_" gid) (:refId layer)) "a precomp of the group")
    (t/is (= ["Mask" 1] [(:nm matte) (:td matte)]) "its mask an alpha matte")
    (t/is (nil? (:ef matte)) "without its shadow")
    (t/is (= [(str "masked_" gid) 1] [(:refId content) (:tt content)]) "over the rest")
    (t/is (empty? more))
    (t/is (= ["Dot" "Bar"] (mapv :nm (:layers (comp (str "masked_" gid))))) "the top-most first")))

(t/deftest an-svg-keeps-what-a-masked-group-holds-to-its-mask
  ;; As Lottie does: its mask an alpha mask over the layers it holds.
  (let [{:keys [bid gid rid objects]} (masked-reveal)
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe rid {:time 0 :property :x :value 0})
                    (cta/add-keyframe rid {:time 1000 :property :x :value 200}))
        ids     (aexp/export-layer-ids objects tl)
        images  (into {}
                      (map (fn [id] [id {:markup (str "<rect class=\"" (get-in objects [id :name] "board") "\"/>")}]))
                      (cons bid ids))
        svg     (asvg/timeline->svg tl objects images)
        mask    (second (re-find (re-pattern (str "<mask id=\"penpot-mask-" gid "\"[^>]*>([\\s\\S]*?)</mask>")) svg))
        content (subs svg (str/index-of svg (str "<g mask=\"url(#penpot-mask-" gid ")\">")))]
    (t/is (= 4 (count ids)) "the group and what it holds are layers")
    (t/is (re-find #"mask-type=\"alpha\"" svg) "an alpha mask")
    (t/is (str/includes? mask "class=\"Mask\"") "of its mask")
    (t/is (not (str/includes? mask "filter=")) "without its shadow")
    (t/is (and (str/includes? content "class=\"Bar\"") (str/includes? content "class=\"Dot\""))
          "over the others")
    (t/is (not (str/includes? content "class=\"Mask\"")) "its mask no shape of its own")
    (t/is (not (str/includes? svg "class=\"Reveal\"")) "the group drawn by what it holds")))

(t/deftest the-exports-keep-the-mask-mode-of-a-masked-group
  ;; as the track mattes of After Effects: by alpha or luma, inverted or not
  (let [{:keys [bid gid rid objects]} (masked-reveal)
        tl     (-> (cta/make-timeline {:board-id bid :duration 1000})
                   (cta/add-keyframe rid {:time 0 :property :x :value 0})
                   (cta/add-keyframe rid {:time 1000 :property :x :value 200}))
        ids    (aexp/export-layer-ids objects tl)
        images (into {}
                     (map (fn [id] [id {:markup (str "<rect class=\"" (get-in objects [id :name] "board") "\"/>")}]))
                     (cons bid ids))]
    (doseq [[mode tt type filter?] [[:alpha 1 "alpha" false]
                                    [:alpha-inverted 2 "luminance" true]
                                    [:luma 3 "luminance" false]
                                    [:luma-inverted 4 "luminance" true]]]
      (let [objects (assoc-in objects [gid :mask-mode] mode)
            L       (alottie/timeline->lottie tl objects)
            comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
            [_ content] (:layers (comp (:refId (first (:layers L)))))
            svg     (asvg/timeline->svg tl objects images)
            mask    (second (re-find (re-pattern (str "<mask id=\"penpot-mask-" gid "\"[^>]*>([\\s\\S]*?)</mask>")) svg))]
        (t/is (= tt (:tt content)) (str "the track matte of " mode))
        (t/is (str/includes? svg (str "mask-type=\"" type "\"")) (str "the SVG mask of " mode))
        (t/is (= filter? (str/includes? mask "fill=\"white\"")) (str "a white region under " mode))
        ;; in sRGB, where the mask reads its luminance, as the canvas
        ;; inverts it: in linearRGB a mid grey would keep 90%, not 50%
        (t/is (= filter? (str/includes? svg (str "id=\"penpot-mask-" gid "-filter\""
                                                 " color-interpolation-filters=\"sRGB\"")))
              (str "the filter of " mode))))))

(t/deftest a-masked-group-holding-a-hidden-layer-stays-vectors
  ;; the hidden layer draws nothing: no layer of the export, no picture
  (let [{:keys [bid gid rid did objects]} (masked-reveal)
        shadow  {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 4
                 :spread 0 :hidden false :color {:color "#000000" :opacity 1}}
        objects (-> objects
                    (assoc-in [did :hidden] true)
                    (assoc-in [gid :shadow] [shadow]))
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe rid {:time 0 :property :x :value 0})
                    (cta/add-keyframe rid {:time 1000 :property :x :value 200}))
        ids     (set (aexp/export-layer-ids objects tl))
        layer   (first (:layers (alottie/timeline->lottie tl objects {})))]
    (t/is (not (contains? ids did)))
    (t/is (alottie/lottie-vector-layer? objects ids gid))
    (t/is (= ["Drop Shadow"] (mapv :nm (:ef layer))) "its shadow kept")))

(t/deftest lottie-draws-a-masked-group-as-vectors
  ;; Not an image any more: its own animation plays on it.
  (let [{:keys [bid gid objects]} (masked-reveal)
        tl  (-> (cta/make-timeline {:board-id bid :duration 1000})
                (cta/add-keyframe gid {:time 0 :property :opacity :value 0})
                (cta/add-keyframe gid {:time 1000 :property :opacity :value 1}))
        ids (set (aexp/export-layer-ids objects tl))
        L   (alottie/timeline->lottie tl objects)
        layer (first (:layers L))]
    (t/is (alottie/lottie-vector-layer? objects ids gid))
    (t/is (= [0 (str "comp_" gid)] [(:ty layer) (:refId layer)]))
    (t/is (= 1 (get-in layer [:ks :o :a])) "it fades")))

(defn- shadowed-group
  "A board holding a group with `shadow` (and the attributes `attrs`),
  which moves, holding a white rectangle with a stroke 2 wide."
  [shadow & {:as attrs}]
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        group (cts/setup-shape (merge {:type :group :name "Group" :x 100 :y 100 :width 40 :height 40
                                       :shadow [shadow]}
                                      attrs))
        rect  (cts/setup-shape {:type :rect :name "Rect" :x 100 :y 100 :width 40 :height 40
                                :fills [{:fill-color "#ffffff" :fill-opacity 1}]
                                :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2
                                           :stroke-style :solid :stroke-alignment :center}]})
        [bid gid rid] (map :id [board group rect])
        objects {bid (assoc board :shapes [gid])
                 gid (assoc group :parent-id bid :frame-id bid :shapes [rid])
                 rid (assoc rect :parent-id gid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe gid {:time 0 :property :x :value 100})
                    (cta/add-keyframe gid {:time 1000 :property :x :value 140}))]
    {:gid gid :L (alottie/timeline->lottie tl objects)}))

(defn- lottie-items-of
  "The items of `shapes` (Lottie shape items), groups opened."
  [shapes]
  (mapcat #(if (= "gr" (:ty %)) (lottie-items-of (:it %)) [%]) shapes))

(t/deftest lottie-spreads-the-drop-shadow-of-a-group
  ;; As the canvas grows each shape in it: its silhouette, in layers of
  ;; its own under it.
  (let [shadow  {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 6 :spread 4
                 :hidden false :color {:color "#ff0000" :opacity 0.5}}
        {:keys [gid L]} (shadowed-group shadow)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        [layer cast] (:layers L)
        [moved] (:layers (comp (:refId cast)))
        [sil]   (:layers (comp (:refId moved)))
        items   (lottie-items-of (:shapes sil))
        fill    (d/seek #(= "fl" (:ty %)) items)
        strokes (filter #(= "st" (:ty %)) items)]
    (t/is (not-any? #(= 25 (:ty %)) (:ef layer)) "no drop shadow effect, which does not spread")
    (t/is (= [(str "drop_" gid "_0") (:ks layer)] [(:refId cast) (:ks cast)]) "moving with it")
    (t/is (= "Gaussian Blur" (get-in cast [:ef 0 :nm])))
    (t/is (close-all? [4 4 0] (get-in moved [:ks :p :k])) "moved by its offset")
    (t/is (close? 50 (get-in moved [:ks :o :k])) "as opaque as it is")
    (t/is (close-all? [1 0 0 1] (get-in fill [:c :k])) "in its colour")
    (t/is (close? 100 (get-in fill [:o :k])))
    (t/is (= [10.0] (mapv #(get-in % [:w :k]) strokes))
          "grown by its stroke and spread, its own stroke no more")))

(t/deftest lottie-fades-a-group-with-the-shadows-it-spreads
  ;; As the canvas: its shadows do not show through it.
  (let [shadow  {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 6 :spread 4
                 :hidden false :color {:color "#000000" :opacity 1}}
        {:keys [gid L]} (shadowed-group shadow :opacity 0.5)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        [faded & more] (:layers L)
        [layer cast]   (:layers (comp (:refId faded)))]
    (t/is (= (str "faded_" gid) (:refId faded)) "both in a precomp")
    (t/is (close? 50 (get-in faded [:ks :o :k])) "which fades them together")
    (t/is (= ["Board"] (mapv :nm more)) "over the board")
    (t/is (= ["Group" (str "drop_" gid "_0")] [(:nm layer) (:refId cast)]) "the group over its shadow")
    (t/is (every? #(close? 100 (get-in % [:ks :o :k])) [layer cast]) "opaque in it")
    (t/testing "an opaque one keeps its layers as they are"
      (let [{:keys [gid L]} (shadowed-group shadow)
            [layer cast] (:layers L)]
        (t/is (= ["Group" (str "drop_" gid "_0")] [(:nm layer) (:refId cast)]))))))

(t/deftest lottie-spreads-a-group-in-as-it-erodes
  (let [shadow  {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 6 :spread -3
                 :hidden false :color {:color "#000000" :opacity 1}}
        {:keys [L]} (shadowed-group shadow)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        [_ cast] (:layers L)
        [moved] (:layers (comp (:refId cast)))
        [main cut sil] (:layers (comp (:refId moved)))
        band    (d/seek #(= "st" (:ty %)) (lottie-items-of (:shapes cut)))]
    (t/is (empty? (:shapes main)) "what it erodes is no more there")
    (t/is (= [1 2] [(:td cut) (:tt sil)]) "an inverted matte of the band it takes off")
    (t/is (close? 4 (get-in band [:w :k])) "as far as it reaches in past its stroke")
    (t/is (not-any? #(= "st" (:ty %)) (lottie-items-of (:shapes sil))) "filled only")))

(t/deftest lottie-spreads-a-masked-group-past-its-mask
  ;; As the canvas spreads what its mask keeps: the matte grows too.
  (let [{:keys [bid gid objects]} (masked-reveal)
        shadow  {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 6 :spread 5
                 :hidden false :color {:color "#000000" :opacity 1}}
        objects (assoc-in objects [gid :shadow] [shadow])
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe gid {:time 0 :property :x :value 100})
                    (cta/add-keyframe gid {:time 1000 :property :x :value 140}))
        L       (alottie/timeline->lottie tl objects)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        [_ cast] (:layers L)
        [moved] (:layers (comp (:refId cast)))
        [matte content] (:layers (comp (:refId moved)))
        grown   (d/seek #(= "st" (:ty %)) (lottie-items-of (:shapes matte)))]
    (t/is (= ["Mask" 1] [(:nm matte) (:td matte)]) "its mask still a matte")
    (t/is (close? 10 (get-in grown [:w :k])) "grown by the spread")
    (t/is (= [(str "sil_" gid "_0_masked_" gid) 1] [(:refId content) (:tt content)])
          "over the silhouette of what it holds")))

(t/deftest lottie-spreads-the-inner-shadow-of-a-group
  (let [shadow  {:id (uuid/next) :style :inner-shadow :offset-x 4 :offset-y 0 :blur 2 :spread 3
                 :hidden false :color {:color "#000000" :opacity 1}}
        {:keys [gid L]} (shadowed-group shadow)
        comp    #(some (fn [c] (when (= % (:id c)) c)) (:assets L))
        layer   (first (:layers L))
        [_ shade] (:layers (comp (:refId layer)))
        [moved _] (:layers (comp (:refId shade)))
        [_ cut]  (:layers (comp (:refId moved)))]
    (t/is (= (str "fx_" gid) (:refId layer)))
    (t/is (str/starts-with? (:refId moved) "sil_") "cut by its silhouette")
    (t/is (= 1 (:td cut)) "shrunk by its spread")))

(defn- inner-shadow-card
  "A board holding a card board with an inner shadow and a fill, which
  moves, holding a rectangle that stays."
  []
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        card  (cts/setup-shape {:type :frame :x 100 :y 100 :width 160 :height 100
                                :fills [{:fill-color "#34c759" :fill-opacity 1}]
                                :shadow [{:id (uuid/next) :style :inner-shadow :offset-x 0 :offset-y 8 :blur 10
                                          :spread 0 :hidden false :color {:color "#003300" :opacity 0.9}}]})
        kid   (cts/setup-shape {:type :rect :x 110 :y 110 :width 40 :height 40
                                :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        [bid cid kid-id] (map :id [board card kid])]
    {:bid bid :cid cid :kid kid-id
     :objects {bid (assoc board :shapes [cid])
               cid (assoc card :parent-id bid :frame-id bid :shapes [kid-id])
               kid-id (assoc kid :parent-id cid :frame-id cid)}
     :tl (-> (cta/make-timeline {:board-id bid :duration 1000})
             (cta/add-keyframe cid {:time 0 :property :x :value 100})
             (cta/add-keyframe cid {:time 1000 :property :x :value 140}))}))

(t/deftest a-board-casts-its-inner-shadow-under-what-it-holds
  ;; As the canvas does: inside its fills, under the layers in it.
  (let [{:keys [bid cid kid objects tl]} (inner-shadow-card)]
    (t/is (= [cid kid] (aexp/export-layer-ids objects (cta/resolve-animations tl objects)))
          "what it holds a layer, though it stays")
    (t/testing "Lottie"
      (let [L      (alottie/timeline->lottie tl objects)
            layer  (first (:layers L))
            comp   (some #(when (= (:refId layer) (:id %)) %) (:assets L))]
        (t/is (= (str "comp_" cid) (:refId layer)))
        (t/is (= ["Rectangle" 1 1] (mapv #(or (:td %) (:tt %) (:nm %)) (take 3 (:layers comp))))
              "what it holds, then the matte of its outline and its shadow")
        (t/is (= 4 (count (:layers comp))) "over its drawing")))
    (t/testing "SVG"
      (let [svg (asvg/timeline->svg tl objects {bid {:markup "<rect class=\"board\"></rect>"}
                                                cid {:markup "<rect class=\"card\"></rect>"}
                                                kid {:markup "<rect class=\"kid\"></rect>"}})]
        (t/is (str/includes? svg (str "<g class=\"penpot-smil-inner-" cid "\" filter=\"url(#penpot-inner-" cid
                                      ")\"><rect class=\"card\"></rect></g>"))
              "its shadow on its vectors")
        (t/is (re-find (re-pattern (str "penpot-inner-" cid "\\)\">.*</g></g>.*class=\"kid\"")) svg)
              "under what it holds")
        (t/is (not (str/includes? svg (str "penpot-effects-" cid))) "none around them")))))

(t/deftest a-lottie-drop-shadow-moves-straight
  ;; Its effect has a direction and a distance, which turn around the
  ;; layer as they tween.
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shadow {:id (uuid/next) :style :drop-shadow :offset-x -4 :offset-y 4 :blur 0 :spread 0
                :hidden false :color {:color "#000000" :opacity 1}}
        shape  (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40 :shadow [shadow]
                                 :fills [{:fill-color "#ffffff" :fill-opacity 1}]})
        L      (lottie-of board shape [{:time 0 :property :shadow-offset-x :index 0 :value -4}
                                       {:time 1000 :property :shadow-offset-x :index 0 :value 4}])
        ef     (first (:ef (first (:layers L))))
        dirs   (mapv #(get-in % [:s 0]) (get-in (d/seek #(= "Direction" (:nm %)) (:ef ef)) [:v :k]))]
    (t/is (< 2 (count dirs)) "taken as it goes")
    (t/is (close? 225 (mod (first dirs) 360)) "down left")
    (t/is (close? 135 (mod (peek dirs) 360)) "down right")
    (t/is (every? (fn [[a b]] (< (abs (- b a)) 10)) (partition 2 1 dirs)) "the short way, through down")))

(t/deftest lottie-writes-one-keyframe-as-a-value
  ;; players draw no layer with an animated value of one keyframe
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 20
                                :fills [{:fill-color "#000000" :fill-opacity 1}]})
        layer (get-in (lottie-of board shape [{:time 200 :property :opacity :value 0.5}
                                              {:time 200 :property :fill-color :index 0 :value "#ff0000"}
                                              {:time 200 :property :width :value 80}])
                      [:layers 0])
        items (get-in layer [:shapes 0 :it])]
    (t/is (= {:a 0 :k 50.0} (get-in layer [:ks :o])))
    (t/is (= 0 (get-in (lottie-item items "fl") [:c :a])))
    (t/is (close-all? [1 0 0 1] (get-in (lottie-item items "fl") [:c :k])))
    (t/is (close-all? [80 20] (get-in (lottie-item items "rc") [:s :k])))))

(t/deftest lottie-draws-an-ellipse
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :circle :x 0 :y 0 :width 40 :height 20
                                :fills [{:fill-color "#00ff00" :fill-opacity 0.5}]})
        items (get-in (lottie-of board shape []) [:layers 0 :shapes 0 :it])
        el    (lottie-item items "el")]
    (t/is (= ["el" "fl" "tr"] (mapv :ty items)))
    (t/is (close-all? [40 20] (get-in el [:s :k])))
    (t/is (close-all? [20 10] (get-in el [:p :k])))
    (t/is (close? 50 (get-in (lottie-item items "fl") [:o :k])))))

(def ^:private test-path
  [{:command :move-to :params {:x 110 :y 110}}
   {:command :line-to :params {:x 150 :y 110}}
   {:command :curve-to :params {:x 150 :y 150 :c1x 160 :c1y 120 :c2x 160 :c2y 140}}
   {:command :line-to :params {:x 110 :y 110}}
   {:command :close-path :params {}}])

(defn- path-shape
  [attrs]
  (cts/setup-shape (merge {:type :path
                           :content (path/content test-path)
                           :fills [{:fill-color "#000000" :fill-opacity 1}]}
                          attrs)))

(t/deftest lottie-draws-a-path-by-its-vertices
  (let [board (cts/setup-shape {:type :frame :x 100 :y 100 :width 400 :height 300})
        shape (path-shape {})
        items (get-in (lottie-of board shape []) [:layers 0 :shapes 0 :it])
        k     (get-in (lottie-item items "sh") [:ks :k])]
    (t/is (true? (:c k)))
    (t/testing "in the board, the way back to the first vertex joining it"
      (t/is (close-all? [[10 10] [50 10] [50 50]] (:v k))))
    (t/testing "the tangents of the curve, from their vertex"
      (t/is (close-all? [[0 0] [10 10] [0 0]] (:o k)))
      (t/is (close-all? [[0 0] [0 0] [10 -10]] (:i k))))))

(t/deftest lottie-draws-a-path-before-it-turns
  (let [board   (cts/setup-shape {:type :frame :x 100 :y 100 :width 400 :height 300})
        shape    (path-shape {})
        turned   (gsh/transform-shape shape (ctm/rotation-modifiers shape (gsh/shape->center shape) 90))
        vertices #(get-in (lottie-of board % []) [:layers 0 :shapes 0 :it 0 :ks :k :v])]
    (t/is (close? 90 (:rotation turned)))
    ;; the layer turns it
    (t/is (close-all? (vertices shape) (vertices turned)))))

(t/deftest lottie-trims-the-strokes-only
  (let [board  (cts/setup-shape {:type :frame :x 100 :y 100 :width 400 :height 300})
        shape  (path-shape {:strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 4}]})
        groups (get-in (lottie-of board shape [{:time 0 :property :trim-end :value 0}
                                               {:time 1000 :property :trim-end :value 1}])
                       [:layers 0 :shapes])
        [strokes fills] groups]
    (t/is (= ["strokes" "fills"] (mapv :nm groups)))
    (t/is (= ["sh" "tm" "st" "tr"] (mapv :ty (:it strokes))))
    (t/is (= ["sh" "fl" "tr"] (mapv :ty (:it fills))))
    (t/is (close-all? [[0] [100]] (mapv :s (get-in (lottie-item (:it strokes) "tm") [:e :k]))))))

(t/deftest an-outline-of-several-subpaths-is-trimmed-along-them-all
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        two   (cts/setup-shape {:type :path :content (path/from-string "M 0 0 L 30 0 M 0 10 L 10 10")
                                :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 4}]})
        one   (cts/setup-shape {:type :path :content (path/from-string "M 0 0 L 30 0")})
        kfs   [{:time 0 :property :trim-end :value 0} {:time 1000 :property :trim-end :value 1}]
        trim  #(lottie-item (get-in (lottie-of board % kfs) [:layers 0 :shapes 0 :it]) "tm")]
    (t/is (= [[0.0 0.75] [0.75 0.25]] (aexp/trim-pieces two)) "where each begins and how much of them it is")
    (t/is (nil? (aexp/trim-pieces one)))
    (t/is (= 2 (:m (trim two))) "Lottie: one after another")
    (t/is (= 1 (:m (trim (assoc one :strokes (:strokes two))))) "one by itself, as before")
    (t/testing "without fills, no group of them"
      (t/is (= ["strokes"] (mapv :nm (get-in (lottie-of board (assoc two :fills []) kfs) [:layers 0 :shapes])))))
    (t/testing "SVG: a rule of each piece, its dash from where it begins"
      (let [bid (:id board)
            sid (:id two)
            tl  (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :trim-end :value 0.5}))
            css (asvg/svg-appearance-css tl {bid (assoc board :shapes [sid])
                                             sid (assoc two :parent-id bid :frame-id bid)})]
        (t/is (str/includes? css ".stroke-shape > :not(defs) {") "the whole, for an element not split")
        (t/is (str/includes? css ".stroke-shape > :not(defs).trim-piece-0 {"))
        (t/is (str/includes? css ".stroke-shape > :not(defs).trim-piece-1 {"))
        (t/is (re-find #"stroke-dasharray: 0.5 0.5; stroke-dashoffset: 0.75;" css) "the second, 0.75 along")))))

(t/deftest a-boolean-is-trimmed-as-its-outline
  ;; its subpaths, not its box: along them all in both exports
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        bool  (-> (cts/setup-shape {:type :path :content (path/from-string "M 0 0 L 30 0 L 30 30 Z M 40 0 L 50 0 L 50 10 Z")
                                    :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 4}]})
                  (assoc :type :bool :bool-type :union :shapes []))
        bid   (:id board)
        sid   (:id bool)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :trim-end :value 0.5}))
        objs  {bid (assoc board :shapes [sid]) sid (assoc bool :parent-id bid :frame-id bid)}
        trim  (lottie-item (get-in (alottie/timeline->lottie tl objs) [:layers 0 :shapes 0 :it]) "tm")
        share (map second (aexp/trim-pieces bool))]
    (t/is (= 2 (count share)))
    (t/is (every? true? (map #(mth/close? %1 %2 1e-9) share [0.75 0.25])))
    (t/is (mth/close? (* 40 (+ 2 (mth/sqrt 2))) (gtl/outline-length bool) 1e-6) "its outline, not its box")
    (t/is (= 2 (:m trim)) "Lottie: one after another")
    (t/is (str/includes? (asvg/svg-appearance-css tl objs) ".trim-piece-1 {") "SVG: by pieces")))

(t/deftest an-outline-playing-by-smil-is-trimmed-whole
  ;; a morphing path keeps its element whole: no rules of pieces
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :path :content (path/from-string "M 0 0 L 30 0 M 0 10 L 10 10")
                                :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 4}]})
        bid   (:id board)
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :trim-end :value 0.5})
                  (cta/add-keyframe sid {:time 0 :property :content :value (path/from-string "M 0 0 L 30 0 M 0 10 L 10 10")})
                  (cta/add-keyframe sid {:time 1000 :property :content :value (path/from-string "M 0 0 L 40 0 M 0 10 L 20 10")}))
        objs  {bid (assoc board :shapes [sid]) sid (assoc shape :parent-id bid :frame-id bid)}
        track (get-in tl [:tracks sid])]
    (t/is (asvg/smil-outline? shape track))
    (t/is (nil? (asvg/trim-pieces-of shape track)))
    (t/is (not (str/includes? (asvg/svg-appearance-css tl objs) "trim-piece")))))

(t/deftest lottie-draws-a-gradient
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 50
                                :fills [{:fill-opacity 1
                                         :fill-color-gradient
                                         {:type :linear :start-x 0 :start-y 0.5 :end-x 1 :end-y 0.5 :width 1
                                          :stops [{:color "#000000" :offset 0}
                                                  {:color "#ffffff" :opacity 0.5 :offset 1}]}}]})
        gf    (lottie-item (get-in (lottie-of board shape []) [:layers 0 :shapes 0 :it]) "gf")]
    (t/is (= 1 (:t gf)))
    (t/is (close-all? [0 25] (get-in gf [:s :k])))
    (t/is (close-all? [100 25] (get-in gf [:e :k])))
    (t/is (= 2 (get-in gf [:g :p])))
    (t/is (close-all? [0 0 0 0 1 1 1 1 0 1 1 0.5] (get-in gf [:g :k :k])))))

(t/deftest make-animation-takes-type-defaults
  (let [animation (cta/make-animation {:type :move :start -5 :duration 0 :easing nil})]
    (t/is (= :in (:direction animation)))
    ;; it may start before the start of the timeline
    (t/is (= [-5 1] [(:start animation) (:duration animation)]))
    (t/is (= [0 40] [(:offset-x animation) (:offset-y animation)]))
    (t/is (not (contains? animation :easing)))
    (t/is (uuid? (:id animation)))))

(t/deftest add-animation-grows-duration
  (let [sid (uuid/next)
        tl  (cta/add-animation (mk-timeline) sid {:type :fade :start 900 :duration 400})]
    (t/is (= 1300 (:duration tl)))
    (t/is (cta/valid-timeline? tl))
    (t/is (= [900 1300] (cta/keyframes-range tl [sid])))))

(t/deftest animations-keep-their-track
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-animation sid {:type :fade}))
        aid (:id (first (get-in tl [:tracks sid :animations])))
        kid (:id (first (get-in tl [:tracks sid :keyframes])))]
    (t/testing "without keyframes"
      (t/is (some? (cta/get-track (cta/remove-keyframe tl sid kid) sid)))
      (t/is (some? (cta/get-track (cta/remove-property tl sid :x) sid))))
    (t/testing "removing the animation keeps the keyframes"
      (let [tl2 (cta/remove-animation tl sid aid)]
        (t/is (= 1 (count (get-in tl2 [:tracks sid :keyframes]))))
        (t/is (not (contains? (cta/get-track tl2 sid) :animations)))))
    (t/testing "removing both drops the track"
      (t/is (nil? (-> tl
                      (cta/remove-animation sid aid)
                      (cta/remove-keyframe sid kid)
                      (cta/get-track sid)))))))

(t/deftest update-animation-keeps-it-valid
  (let [sid (uuid/next)
        tl  (cta/add-animation (mk-timeline) sid {:type :fade})
        aid (:id (first (get-in tl [:tracks sid :animations])))
        tl2 (cta/update-animation tl sid aid #(assoc % :start 800 :duration 600 :direction :out))
        animation (cta/get-animation tl2 sid aid)]
    (t/is (= [800 600 :out] [(:start animation) (:duration animation) (:direction animation)]))
    (t/is (= (:duration tl) (:duration tl2)) "the duration stays, the animation goes past the end")
    (t/is (cta/valid-timeline? tl2))))

(t/deftest fade-in-hides-until-it-starts
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-animation sid {:type :fade :start 200 :duration 400}))
        at  #(get-in (values-at tl objects %) [sid :opacity])]
    (t/is (not (contains? (cta/get-track (cta/resolve-animations tl objects) sid) :animations)))
    (t/is (close? 0 (at 0)))
    (t/is (close? 0 (at 200)))
    (t/is (< 0 (at 400) 1))
    (t/is (close? 1 (at 600)))
    (t/is (close? 1 (at 1000)))))

(t/deftest fade-out-ends-hidden
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-animation sid {:type :fade :direction :out :start 600 :duration 400}))
        at  #(get-in (values-at tl objects %) [sid :opacity])]
    (t/is (close? 1 (at 0)))
    (t/is (close? 1 (at 600)))
    (t/is (close? 0 (at 1000)))))

(t/deftest move-in-starts-offset-from-its-place
  (let [{:keys [board rect objects]} (board-and-rect)
        sid   (:id rect)
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-animation sid {:type :move :offset-x -30 :offset-y 40 :duration 500}))
        start (get (values-at tl objects 0) sid)
        end   (get (values-at tl objects 500) sid)]
    (t/is (close? 20 (:x start)))
    (t/is (close? 140 (:y start)))
    (t/is (close? 50 (:x end)))
    (t/is (close? 100 (:y end)))))

(t/deftest animation-takes-over-keyframes-in-its-span
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 0.5})
                (cta/add-keyframe sid {:time 300 :property :opacity :value 0.2})
                (cta/add-keyframe sid {:time 1000 :property :opacity :value 0.8})
                (cta/add-animation sid {:type :fade :start 200 :duration 400}))
        kfs (->> (get-in (cta/resolve-animations tl objects) [:tracks sid :keyframes])
                 (filterv #(= :opacity (:property %))))]
    (t/is (= [0 200 600 1000] (mapv :time kfs)))
    (t/is (close? 0 (:value (nth kfs 1))))
    ;; the value the keyframes give where the fade ends
    (t/is (close? (+ 0.2 (* 0.6 (/ 300 700))) (:value (nth kfs 2))))))

(t/deftest retime-moves-animations
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-animation sid {:type :fade :start 100 :duration 200}))
        tl2 (cta/retime-keyframes tl [sid] [0 300] [500 800])
        animation (first (get-in tl2 [:tracks sid :animations]))]
    (t/is (= [600 200] [(:start animation) (:duration animation)]))))

(t/deftest animations-reach-the-preview-and-the-exports
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-animation sid {:type :fade :duration 400}))]
    (t/is (some? (get-in (ctaf/timeline->modif-tree tl objects 0) [sid :modifiers])))
    (t/is (re-find #"opacity" (acss/timeline->css tl objects)))))

(t/deftest modifiers-give-the-shape-at-a-time
  ;; The design tab shows the shape at the playhead this way.
  (let [{:keys [board rect objects]} (board-and-rect)
        sid    (:id rect)
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/add-keyframe sid {:time 0 :property :rotation :value 0})
                   (cta/add-keyframe sid {:time 1000 :property :rotation :value 90})
                   (cta/add-keyframe sid {:time 0 :property :x :value 50})
                   (cta/add-keyframe sid {:time 1000 :property :x :value 150})
                   (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                   (cta/add-keyframe sid {:time 1000 :property :opacity :value 0.5}))
        at     (fn [time]
                 (gsh/transform-shape rect (get-in (ctaf/timeline->modif-tree tl objects time)
                                                   [sid :modifiers])))
        rotated (assoc rect :rotation 30)
        shape0  (gsh/transform-shape rotated (get-in (ctaf/timeline->modif-tree tl (assoc objects sid rotated) 0)
                                                     [sid :modifiers]))]
    (t/is (close? 45 (:rotation (at 500))))
    (t/is (close? 0.75 (:opacity (at 500))))
    (t/is (close? 0 (:rotation shape0)))
    ;; its box is where the keyframes put it, and it turns around its own
    ;; center (not around the place it moved from)
    (t/is (close? 150 (-> (at 0) :selrect :x)))
    (t/is (close? 250 (-> (at 1000) :selrect :x)))
    (let [bounds (-> (at 1000) :points grc/points->rect)]
      (t/is (close? 300 (+ (:x bounds) (/ (:width bounds) 2))))
      (t/is (close? 50 (:width bounds))))))

(t/deftest animations-keep-their-order
  (let [sid  (uuid/next)
        tl   (-> (mk-timeline)
                 (cta/add-animation sid {:type :fade :start 0})
                 (cta/add-animation sid {:type :scale :direction :out :start 600}))
        fade (first (get-in tl [:tracks sid :animations]))
        tl2  (cta/update-animation tl sid (:id fade) #(assoc % :start 800))]
    (t/is (= [:fade :scale] (mapv :type (get-in tl2 [:tracks sid :animations]))))
    (t/is (= 800 (:start (cta/get-animation tl2 sid (:id fade)))))))

;; HIDDEN AND LOCKED ROWS

(t/deftest hidden-rows-are-left-out
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-keyframe sid {:time 0 :property :rotation :value 0})
                (cta/add-keyframe sid {:time 1000 :property :rotation :value 90})
                (cta/add-animation sid {:type :fade :duration 400}))
        aid (:id (first (get-in tl [:tracks sid :animations])))
        at  #(get (values-at %1 objects %2) sid)]
    (t/is (re-find #"rotate\(90deg\)" (acss/timeline->css tl objects)))

    (t/testing "a hidden property"
      (let [tl2 (cta/toggle-slot-flag tl sid :hidden :rotation)]
        (t/is (cta/slot-flag? tl2 sid :hidden :rotation))
        (t/is (cta/valid-timeline? tl2))
        (t/is (not (contains? (at tl2 500) :rotation)))
        (t/is (close? 0 (:opacity (at tl2 0))))
        ;; still there to show and edit
        (t/is (= 2 (count (cta/property-keyframes tl2 sid :rotation))))
        (t/is (not (re-find #"rotate\(90deg\)" (acss/timeline->css tl2 objects))))))

    (t/testing "a hidden animation"
      (let [tl2 (cta/toggle-animation-flag tl sid aid :hidden)]
        (t/is (:hidden (cta/get-animation tl2 sid aid)))
        (t/is (cta/valid-timeline? tl2))
        (t/is (not (contains? (at tl2 0) :opacity)))
        (t/is (close? 45 (:rotation (at tl2 500))))
        (t/is (:hidden (-> tl2
                           (cta/update-animation sid aid #(assoc % :start 100))
                           (cta/get-animation sid aid))))))

    (t/testing "nothing left to play once all of it is hidden"
      (let [tl2 (-> tl
                    (cta/toggle-slot-flag sid :hidden :rotation)
                    (cta/toggle-animation-flag sid aid :hidden))]
        (t/is (nil? (cta/get-track (cta/resolve-animations tl2 objects) sid)))
        (t/is (empty? (ctaf/timeline->modif-tree tl2 objects 500)))))

    (t/testing "shown again"
      (t/is (= tl (-> tl
                      (cta/toggle-slot-flag sid :hidden :rotation)
                      (cta/toggle-slot-flag sid :hidden :rotation))))
      (t/is (= tl (-> tl
                      (cta/toggle-animation-flag sid aid :hidden)
                      (cta/toggle-animation-flag sid aid :hidden)))))))

(t/deftest hidden-fill-slot
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#000000"})
                (cta/add-keyframe sid {:time 0 :property :fill-color :index 1 :value "#ffffff"})
                (cta/toggle-slot-flag sid :hidden :fill-color 1))
        values (get (cta/values-at (cta/resolve-animations tl {}) 0) sid)]
    (t/is (cta/valid-timeline? tl))
    (t/is (cta/slot-flag? tl sid :hidden :fill-color 1))
    (t/is (not (cta/slot-flag? tl sid :hidden :fill-color 0)))
    (t/is (= {0 "#000000"} (:fill-color values)))))

(t/deftest locked-rows-are-kept-from-edits
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 500 :property :x :value 100})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                (cta/add-animation sid {:type :fade :start 600 :duration 200}))
        aid (:id (first (get-in tl [:tracks sid :animations])))
        kid (:id (first (cta/property-keyframes tl sid :x)))
        tl  (-> tl
                (cta/toggle-slot-flag sid :locked :x)
                (cta/toggle-animation-flag sid aid :locked))]
    (t/is (cta/valid-timeline? tl))

    (t/testing "its keyframes"
      (t/is (= tl (cta/add-keyframe tl sid {:time 200 :property :x :value 5})))
      (t/is (= tl (cta/update-keyframe tl sid kid #(assoc % :time 100))))
      (t/is (= tl (cta/remove-keyframe tl sid kid)))
      (t/is (= tl (cta/remove-property tl sid :x)))
      (t/is (= tl (cta/toggle-loop tl sid :x))))

    (t/testing "its animation"
      (t/is (= tl (cta/update-animation tl sid aid #(assoc % :start 0))))
      (t/is (= tl (cta/remove-animation tl sid aid)))
      (t/is (not (cta/removable-animation? tl sid aid)) "what the menus count by")
      (t/is (not (cta/removable-animation? tl sid (uuid/next))) "nor one that is not there")
      (t/is (cta/removable-animation? (cta/toggle-animation-flag tl sid aid :locked) sid aid)
            "unlocked, it goes"))

    (t/testing "moving the layer leaves them in place"
      (let [tl2 (cta/retime-keyframes tl [sid] [0 800] [100 900])]
        (t/is (= [0 500] (mapv :time (cta/property-keyframes tl2 sid :x))))
        (t/is (= [100] (mapv :time (cta/property-keyframes tl2 sid :opacity))))
        (t/is (= 600 (:start (cta/get-animation tl2 sid aid))))))

    (t/testing "deleting the keyframes of the layer keeps them"
      (let [tl2 (cta/remove-track tl sid)]
        (t/is (= [:x :x] (mapv :property (get-in tl2 [:tracks sid :keyframes]))))
        (t/is (= [aid] (mapv :id (get-in tl2 [:tracks sid :animations]))))
        (t/is (cta/slot-flag? tl2 sid :locked :x))
        (t/is (cta/valid-timeline? tl2))))

    (t/testing "pasting skips them"
      (let [kfs   (into (cta/property-keyframes tl sid :x)
                        (cta/property-keyframes tl sid :opacity))
            track {:shape-id  sid
                   :keyframes (mapv #(-> % (dissoc :id) (update :time + 300)) kfs)
                   :loops     #{:x}}
            tl2   (:timeline (cta/paste-track tl sid track :merge))]
        (t/is (= [0 500] (mapv :time (cta/property-keyframes tl2 sid :x))))
        (t/is (= [0 300] (mapv :time (cta/property-keyframes tl2 sid :opacity))))
        (t/is (not (cta/looping? tl2 sid :x)))))

    (t/testing "unlocked, they can be edited again"
      (let [tl2 (-> tl
                    (cta/toggle-slot-flag sid :locked :x)
                    (cta/toggle-animation-flag sid aid :locked))]
        (t/is (empty? (cta/property-keyframes (cta/remove-property tl2 sid :x) sid :x)))
        (t/is (nil? (cta/get-animation (cta/remove-animation tl2 sid aid) sid aid)))))))

(t/deftest keyframes-added-between-keep-the-animation
  (let [sid    (uuid/next)
        tl     (-> (mk-timeline)
                   (cta/add-keyframe sid {:time 0 :property :x :value 0})
                   (cta/add-keyframe sid {:time 1000 :property :x :value 100})
                   (cta/add-keyframe sid {:time 0 :property :y :value 0 :interpolation :step})
                   (cta/add-keyframe sid {:time 1000 :property :y :value 100}))
        values #(get-in (cta/values-at %1 %2) [sid %3])
        add    (fn [tl property time]
                 (cta/add-keyframe tl sid (merge {:time time
                                                  :property property
                                                  :value (values tl time property)}
                                                 (cta/split-timing tl sid property nil time))))]
    (t/is (= {:easing :ease} (cta/split-timing tl sid :x nil 0)))
    (t/testing "a linear segment stays linear"
      (let [tl2 (add tl :x 500)]
        (t/is (= [0 500 1000] (mapv :time (cta/property-keyframes tl2 sid :x))))
        (doseq [t [250 500 750]]
          (t/is (close? (values tl t :x) (values tl2 t :x)) (str "t=" t)))))
    (t/testing "a hold stays a hold"
      (let [tl2 (add tl :y 500)]
        (t/is (= :step (:interpolation (second (cta/property-keyframes tl2 sid :y)))))
        (doseq [t [250 750 999]]
          (t/is (= 0 (values tl2 t :y)) (str "t=" t)))))))

(t/deftest removing-the-last-keyframe-drops-the-flags
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
                (cta/toggle-loop sid :x)
                (cta/toggle-slot-flag sid :hidden :x))
        kid (:id (first (cta/property-keyframes tl sid :x)))
        tl2 (cta/remove-keyframe tl sid kid)]
    (t/is (not (cta/looping? tl2 sid :x)))
    (t/is (nil? (get-in tl2 [:tracks sid :hidden])))
    ;; so a new keyframe starts a new row
    (t/is (not (-> tl2
                   (cta/add-keyframe sid {:time 0 :property :x :value 5})
                   (cta/slot-flag? sid :hidden :x))))))

;; EASING: SPRINGS AND HOLDS

(defn- spring-preset
  [id]
  (:easing (d/seek #(= id (:id %)) cta/spring-presets)))

(defn- progress-samples
  [easing]
  (mapv #(cta/easing-progress easing (/ % 100)) (range 101)))

(t/deftest springs-start-and-settle
  (doseq [{:keys [id easing]} cta/spring-presets]
    (t/is (close? 0 (cta/easing-progress easing 0)) (name id))
    (t/is (close? 1 (cta/easing-progress easing 1)) (name id))
    (t/is (< (mth/abs (- 1 (cta/easing-progress easing 0.95))) 0.02) (name id))))

(t/deftest bouncy-overshoots-and-slow-does-not
  (let [bouncy (progress-samples (spring-preset :bouncy))
        slow   (progress-samples (spring-preset :slow))]
    (t/is (> (reduce max bouncy) 1.1))
    (t/is (<= (reduce max slow) 1.0001))
    (t/is (apply <= slow))))

(t/deftest spring-easing-validates
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing (spring-preset :gentle)})
                (cta/add-keyframe sid {:time 1000 :property :x :value 100}))]
    (t/is (cta/valid-timeline? tl))
    (t/is (not (cta/valid-timeline?
                (assoc-in tl [:tracks sid :keyframes 0 :easing] {:type :wobble}))))
    (t/testing "the spring drives the value between the keyframes"
      (t/is (> (get-in (cta/values-at tl 300) [sid :x]) 30)))))

(t/deftest back-curves-leave-the-unit-range
  (let [curve (fn [id] (:easing (d/seek #(= id (:id %)) cta/bezier-presets)))]
    (t/is (neg? (reduce min (progress-samples (curve :ease-in-back)))))
    (t/is (> (reduce max (progress-samples (curve :ease-out-back))) 1))))

(t/deftest css-writes-springs-and-holds
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 40})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing (spring-preset :quick)})
                  (cta/add-keyframe sid {:time 500 :property :x :value 50 :interpolation :step})
                  (cta/add-keyframe sid {:time 1000 :property :x :value 100}))
        css   (acss/timeline->css tl {sid shape})]
    (t/is (re-find #"animation-timing-function: linear\(0 0%, " css))
    (t/is (re-find #"animation-timing-function: steps\(1, end\)" css))))

(t/deftest lottie-unrolls-springs
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 800 :height 600})
        bid   (:id board)
        shape (cts/setup-shape {:type :rect :x 100 :y 100 :width 200 :height 100})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 0 :easing (spring-preset :bouncy)})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 1}))
        kfs   (get-in (cta/expand-springs tl) [:tracks sid :keyframes])]
    (t/is (> (count kfs) 2))
    (t/is (not-any? #(= :spring (:type (:easing %))) kfs))
    (t/is (= [0 1000] [(:time (first kfs)) (:time (last kfs))]))
    (t/is (map? (alottie/timeline->lottie tl {bid board sid shape})))))

(t/deftest spring-bounce-round-trips
  (let [gentle (spring-preset :gentle)
        figma  (cta/spring-with-bounce gentle 0.75)]
    (t/is (close? 0.25 (cta/spring-bounce gentle)))
    (t/is (close? 0.75 (cta/spring-bounce figma)))
    (t/testing "a bounce of 0.75 overshoots about 44% early on, like Figma's"
      (let [[t peak] (cta/spring-peak figma)]
        (t/is (< 0.1 t 0.13))
        (t/is (close? 1.444 peak))
        (t/is (close? peak (cta/easing-progress figma t)))))
    (t/testing "dragging the overshoot sideways finds the bounce back"
      (t/is (close? 0.75 (cta/bounce-for-peak (first (cta/spring-peak figma)))))
      (t/is (close? 0.97 (cta/bounce-for-peak 0)))
      (t/is (close? 0 (cta/bounce-for-peak 1)))
      (t/is (> (cta/bounce-for-peak 0.1) (cta/bounce-for-peak 0.5))))
    (t/is (nil? (cta/spring-peak (spring-preset :slow))))))

(t/deftest springs-bounce-up-to-figmas-maximum
  (let [spring (cta/spring-with-bounce (spring-preset :gentle) 1.0)]
    (t/is (close? 0.97 (cta/spring-bounce spring)))
    (t/testing "it swings many times, so it is followed with many points"
      (t/is (> (cta/spring-samples spring 40) 400)))
    (t/is (close? 1 (cta/easing-progress spring 1)))
    (t/is (< (mth/abs (- 1 (cta/easing-progress spring 0.99))) 0.01))))

(t/deftest timeline-survives-json
  ;; Files are exported and imported as JSON (binfile v3).
  (let [sid      (uuid/next)
        spring   {:type :spring :stiffness 300 :damping 20 :mass 1}
        timeline (-> (cta/make-timeline {:board-id (uuid/next) :playback :ping-pong})
                     (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing spring})
                     (cta/add-keyframe sid {:time 500 :property :x :value 10
                                            :easing {:type :bezier :curve [0.1 0.2 0.3 1.4]}})
                     (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#ff0000"
                                            :interpolation :step})
                     (cta/add-keyframe sid {:time 0 :property :opacity :value 1 :easing :ease-in})
                     (cta/add-animation sid {:type :move :offset-x 10 :easing cta/overshoot-easing})
                     (cta/add-animation sid {:type :fade :split :char :spread 0.3 :order :random})
                     (cta/toggle-loop sid :x)
                     (cta/toggle-slot-flag sid :hidden :fill-color 0)
                     (cta/toggle-slot-flag sid :locked :opacity)
                     (cta/set-track-origin sid 0 1)
                     (assoc :export {:format :mp4 :audio false})
                     (ctau/add-audio-clip {:audio-id (uuid/next) :name "beat.mp3" :source-duration 4000
                                           :start 100 :offset 250 :duration 1500 :lane 1 :volume 0.8
                                           :fade-in 50 :fade-out 300 :muted true :locked true}))
        encode   (sm/encoder cta/schema:timeline (sm/json-transformer))
        decode   (sm/decoder cta/schema:timeline (sm/json-transformer))]
    (t/is (cta/valid-timeline? timeline))
    (t/is (= timeline (-> timeline encode json-roundtrip decode)))))

;; ANIMATION STYLE USES

(defn- style-use
  "A use, from 100 ms, of a style of a fade in (0-300 ms), an overshooting
  scale in (100-500 ms) and a move out to the right (200-400 ms), with
  `params` over it."
  [& {:as params}]
  (cta/make-animation
   (merge {:type :style
           :style-ref-id (uuid/next)
           :style-ref-file (uuid/next)
           :name "Pop"
           :start 100
           :entries [{:type :fade :start 0 :duration 300}
                     {:type :scale :start 100 :duration 400 :easing cta/overshoot-easing}
                     {:type :move :direction :out :start 200 :duration 200 :offset-x 30 :offset-y 0}]}
          params)))

(defn- style-presets
  "The presets `style-use` stands for, written out: from `start`, `k`
  times as long."
  [start k]
  [{:type :fade :start start :duration (* k 300)}
   {:type :scale :start (+ start (* k 100)) :duration (* k 400) :easing cta/overshoot-easing}
   {:type :move :direction :out :start (+ start (* k 200)) :duration (* k 200)
    :offset-x 30 :offset-y 0}])

(defn- styled-and-written-out
  "Two timelines of `rect` (of `board`) moving right in a second, one with
  `use` and one with `presets` in its place."
  [board rect use presets]
  (let [sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-keyframe sid {:time 0 :property :x :value 50})
                (cta/add-keyframe sid {:time 1000 :property :x :value 150}))]
    [(cta/add-animation tl sid use)
     (reduce #(cta/add-animation %1 sid %2) tl presets)]))

(t/deftest a-style-use-plays-as-the-presets-it-stands-for
  (let [{:keys [board rect objects]} (board-and-rect)
        sid     (:id rect)
        objects (assoc-in objects [(:id board) :shapes] [sid])

        [styled written] (styled-and-written-out board rect (style-use) (style-presets 100 1))]
    (t/is (cta/valid-timeline? styled))
    (t/is (= (:duration written) (:duration styled)))
    (t/is (= [] (filterv #(not= (values-at written objects %) (values-at styled objects %))
                         (range 0 (inc (:duration styled)) 10)))
          "the times it plays otherwise")
    (doseq [time [0 150 250 350 450 550 1000]]
      (t/is (= (ctaf/timeline->modif-tree written objects time)
               (ctaf/timeline->modif-tree styled objects time))
            (str "t=" time)))
    (t/is (= (acss/timeline->css written objects) (acss/timeline->css styled objects)))
    (t/is (= (asvg/timeline->svg written objects {}) (asvg/timeline->svg styled objects {})))
    (t/is (= (mapv :ks (:layers (alottie/timeline->lottie written objects nil)))
             (mapv :ks (:layers (alottie/timeline->lottie styled objects nil)))))))

(t/deftest a-style-use-stretches-its-entries-to-its-duration
  (let [{:keys [board rect objects]} (board-and-rect)
        sid  (:id rect)
        use  (style-use :duration 1000)
        play #(get (values-at (cta/add-animation (cta/make-timeline {:board-id (:id board)}) sid %)
                              objects %2)
                   sid)]
    (t/is (= [[100 600] [300 800] [500 400]] (mapv (juxt :start :duration) (cta/expand-style use))))
    ;; twice as long, it shows at 100 + 2t what it shows at 100 + t
    (doseq [t (range 0 501 10)]
      (let [once  (play (assoc use :duration 500) (+ 100 t))
            twice (play use (+ 100 (* 2 t)))]
        (t/is (= (set (keys once)) (set (keys twice))))
        (t/is (every? #(close? (get once %) (get twice %)) (keys once)) (str "t=" t))))))

(t/deftest expanding-a-style-use-keeps-the-ids-of-its-entries
  (let [use (style-use)
        id  (uuid/next)]
    (t/is (= (cta/expand-style use) (cta/expand-style use)))
    (t/is (= (mapv :id (:entries use)) (mapv :id (cta/expand-style use))))
    (t/is (every? uuid? (map :id (:entries use))))
    (t/is (= {:id id :type :fade :direction :in :start 0 :duration 400 :amount 0}
             (cta/make-style-entry {:id id :type :fade :hidden true :locked true}))
          "an entry keeps its id and has no flags")))

(t/deftest track-animations-expand-the-uses-in-place
  (let [hidden  (cta/make-animation {:type :rotate :hidden true})
        use     (style-use)
        visible (cta/make-animation {:type :fade :direction :out :start 700})
        ids     #(mapv :id (cta/track-animations {:animations %}))]
    (t/is (= (conj (mapv :id (:entries use)) (:id visible))
             (ids [hidden use visible])))
    (t/is (= [] (ids [(assoc use :hidden true)])))
    (t/is (= [] (ids nil)))))

(t/deftest hidden-and-locked-style-uses
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                (cta/add-animation sid (style-use)))
        uid (:id (first (get-in tl [:tracks sid :animations])))]
    (t/testing "a hidden one plays nothing"
      (let [tl (cta/toggle-animation-flag tl sid uid :hidden)]
        (t/is (cta/valid-timeline? tl))
        (t/is (nil? (get (values-at tl objects 300) sid)))
        (t/is (not (re-find #"opacity" (acss/timeline->css tl objects))))))
    (t/testing "a locked one is kept from edits"
      (let [tl (cta/toggle-animation-flag tl sid uid :locked)]
        (t/is (= [uid] (mapv :id (get-in (cta/remove-track tl sid) [:tracks sid :animations]))))
        (t/is (= tl (cta/retime-keyframes tl [sid] [0 1000] [500 1500])))
        (t/is (= tl (cta/update-animation tl sid uid #(assoc % :start 0))))
        (t/is (= tl (cta/remove-animation tl sid uid)))))))

(t/deftest a-style-use-keeps-its-style-through-edits
  (let [sid  (uuid/next)
        use  (style-use)
        tl   (cta/add-animation (mk-timeline) sid use)
        kept #(select-keys % [:style-ref-id :style-ref-file :name :entries])]
    (t/testing "an update"
      (let [tl2  (cta/update-animation tl sid (:id use) #(assoc % :start 300 :duration 1000))
            use2 (cta/get-animation tl2 sid (:id use))]
        (t/is (= [300 1000] [(:start use2) (:duration use2)]))
        (t/is (= (kept use) (kept use2)))
        (t/is (cta/valid-timeline? tl2))))
    (t/testing "a retime, as a preset"
      (let [tl2         (-> tl
                            (cta/add-animation sid {:type :fade :start 100 :duration 500})
                            (cta/retime-keyframes [sid] [0 1000] [0 2000]))
            [use2 fade] (get-in tl2 [:tracks sid :animations])]
        (t/is (= [200 1000] [(:start use2) (:duration use2)]))
        (t/is (= [(:start fade) (:duration fade)] [(:start use2) (:duration use2)]))
        (t/is (= (kept use) (kept use2)))))))

(t/deftest a-style-use-survives-json
  (let [sid      (uuid/next)
        timeline (-> (mk-timeline)
                     (cta/add-animation sid {:type :fade})
                     (cta/add-animation sid (style-use :locked true)))
        encode   (sm/encoder cta/schema:timeline (sm/json-transformer))
        decode   (sm/decoder cta/schema:timeline (sm/json-transformer))
        json     (-> timeline encode json-roundtrip)]
    (t/is (cta/valid-timeline? timeline))
    (t/is (= ["fade" "style"] (->> json :tracks vals first :animations (mapv :type))))
    (t/is (= timeline (decode json)))))

(t/deftest an-animation-of-no-known-type-is-not-valid
  (let [sid  (uuid/next)
        fade (cta/make-animation {:type :fade})
        with #(assoc-in (mk-timeline) [:tracks sid] {:shape-id sid :keyframes [] :animations [%]})]
    (doseq [animation [(assoc fade :type 5) (dissoc fade :type) (assoc fade :type "5")
                       (assoc fade :type :style)]]
      (let [tl (with animation)]
        (t/is (not (cta/valid-timeline? tl)) (pr-str (:type animation)))
        (t/is (some? (sm/explain cta/schema:timeline tl)))))))

(t/deftest builtin-styles-are-the-composites-and-the-text-presets
  (t/is (= #{:slide-up :slide-down :slide-left :slide-right :pop :zoom :spin
             :typewriter :rise-words :cascade-lines :pop-letters :flip-letters}
           (set (keys cta/builtin-styles)))))

(defn- arc-timeline
  "A shape moving 100 to the right in a second, arcing 30 up on the way."
  [sid]
  (-> (mk-timeline)
      (cta/add-keyframe sid {:time 0 :property :x :value 0 :easing :linear})
      (cta/add-keyframe sid {:time 1000 :property :x :value 100})
      (cta/add-keyframe sid {:time 0 :property :y :value 0 :easing :linear :path-out -40})
      (cta/add-keyframe sid {:time 1000 :property :y :value 0 :path-in -40})))

(t/deftest motion-path-curves-the-position
  (let [sid (uuid/next)
        tl  (arc-timeline sid)
        at  #(get (cta/values-at tl %) sid)]
    (t/is (cta/valid-timeline? tl))
    (t/is (close? 50 (:x (at 500))))
    (t/is (close? -30 (:y (at 500))))
    (t/is (close? 0 (:y (at 0))))
    (t/is (close? 0 (:y (at 1000))))
    (t/testing "a hold does not follow the path"
      (let [tl (cta/update-keyframe tl sid (:id (first (cta/property-keyframes tl sid :y)))
                                    #(assoc % :interpolation :step))]
        (t/is (close? 0 (:y (get (cta/values-at tl 500) sid))))))))

(t/deftest motion-path-exports-as-steps
  (let [sid      (uuid/next)
        tl       (arc-timeline sid)
        expanded (cta/expand-paths tl)
        ys       (cta/property-keyframes expanded sid :y)]
    (t/is (< 20 (count ys)))
    (t/is (not-any? #(or (:path-in %) (:path-out %)) ys))
    (t/is (cta/valid-timeline? expanded))
    (doseq [t [100 250 500 750 900]]
      (t/is (mth/close? (double (get-in (cta/values-at tl t) [sid :y]))
                        (double (get-in (cta/values-at expanded t) [sid :y]))
                        1.0)
            (str "t=" t)))
    (t/testing "straight segments stay as they are"
      (t/is (= 2 (count (cta/property-keyframes expanded sid :x)))))))

(t/deftest path-trim-reaches-the-shape
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :trim-end :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :trim-end :value 1}))
        at    #(gsh/transform-shape shape (get-in (ctaf/timeline->modif-tree tl {sid shape} %)
                                                  [sid :modifiers]))]
    (t/is (cta/valid-timeline? tl))
    (t/is (close? 0.5 (:trim-end (at 500))))
    ;; the others at their rest, so the whole trim is known
    (t/is (= 0 (:trim-start (at 500))))
    (t/is (= 0 (:trim-offset (at 500))))))

(t/deftest appearance-changes-leave-geometry-and-layout-out
  (let [shape     (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid       (:id shape)
        tl        (-> (mk-timeline)
                      (cta/add-keyframe sid {:time 0 :property :trim-end :value 0})
                      (cta/add-keyframe sid {:time 1000 :property :trim-end :value 1})
                      (cta/add-keyframe sid {:time 0 :property :rotation :value 0})
                      (cta/add-keyframe sid {:time 1000 :property :rotation :value 90}))
        ;; with an edit of the layout at the same time
        modifiers (-> (get-in (ctaf/timeline->modif-tree tl {sid shape} 500) [sid :modifiers])
                      (ctm/change-property :layout-item-h-sizing :fix))
        changes   (cta/appearance-changes modifiers)
        objects   (cta/apply-appearance-modifiers {sid shape} {sid {:modifiers modifiers}})]
    (t/is (= #{:trim-start :trim-end :trim-offset} (set (keys changes))))
    (t/is (close? 0.5 (:trim-end changes)))
    (t/is (close? 0.5 (get-in objects [sid :trim-end])))
    ;; the rotation takes the transform path
    (t/is (= (:rotation shape) (get-in objects [sid :rotation])))
    (t/is (nil? (get-in objects [sid :layout-item-h-sizing])))
    (t/is (nil? (cta/appearance-changes (ctm/move (ctm/empty) (gpt/point 10 0)))))))

(t/deftest playback-mode-defaults-to-once
  (t/is (= :once (cta/playback-mode (mk-timeline)))))

(t/deftest playback-mode-reads-timelines-saved-with-loop
  (t/is (= :loop (cta/playback-mode (assoc (mk-timeline) :loop true))))
  (t/is (= :once (cta/playback-mode (assoc (mk-timeline) :loop false)))))

(t/deftest playback-mode-is-stored-on-the-timeline
  (let [tl (cta/make-timeline {:board-id (uuid/next) :playback :ping-pong})]
    (t/is (= :ping-pong (cta/playback-mode tl)))
    (t/is (cta/valid-timeline? tl))))

(t/deftest playback-time-stops-at-the-end-when-played-once
  (let [tl (mk-timeline)]
    (t/is (= 400 (cta/playback-time tl 400)))
    (t/is (= 1000 (cta/playback-time tl 1300)))
    (t/is (not (cta/playback-ended? tl 1000)))
    (t/is (cta/playback-ended? tl 1001))))

(t/deftest playback-time-wraps-when-looping
  (let [tl (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :loop})]
    (t/is (= 400 (cta/playback-time tl 400)))
    (t/is (= 300 (cta/playback-time tl 1300)))
    (t/is (not (cta/playback-ended? tl 5000)))))

(t/deftest playback-time-goes-back-and-forth-in-ping-pong
  (let [tl (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :ping-pong})]
    (t/is (= 400 (cta/playback-time tl 400)))
    (t/is (= 1000 (cta/playback-time tl 1000)))
    (t/is (= 700 (cta/playback-time tl 1300)))
    (t/is (= 0 (cta/playback-time tl 2000)))
    (t/is (= 400 (cta/playback-time tl 2400)))
    (t/is (not (cta/playback-ended? tl 5000)))))

(t/deftest advance-playback-follows-the-timeline-as-it-is
  (let [tl   (mk-timeline)
        step #(cta/advance-playback %1 %2 %3 16)]
    (t/testing "played once, it stops at the end"
      (t/is (= {:time 416 :direction 1} (step tl 400 1)))
      (t/is (= {:time 1000 :direction 1 :ended? true} (step tl 990 1))))
    (t/testing "a longer duration set while playing plays on"
      (t/is (= {:time 1006 :direction 1} (step (assoc tl :duration 2000) 990 1))))
    (t/testing "looping, it wraps at the duration it has now"
      (t/is (= {:time 6 :direction 1} (step (assoc tl :playback :loop) 990 1)))
      (t/is (= {:time 206 :direction 1} (step (assoc tl :playback :loop :duration 500) 690 1))))
    (t/testing "in ping-pong, it turns at both ends"
      (let [tl (assoc tl :playback :ping-pong)]
        (t/is (= {:time 994 :direction -1} (step tl 990 1)))
        (t/is (= {:time 484 :direction -1} (step tl 500 -1)))
        (t/is (= {:time 6 :direction 1} (step tl 10 -1)))))
    (t/testing "going back when ping-pong is turned off, it plays forward"
      (t/is (= {:time 516 :direction 1} (step (assoc tl :playback :loop) 500 -1))))))

(t/deftest cycle-duration-doubles-in-ping-pong
  (t/is (= 1000 (cta/cycle-duration (mk-timeline))))
  (t/is (= 1000 (cta/cycle-duration (assoc (mk-timeline) :playback :loop))))
  (t/is (= 2000 (cta/cycle-duration (assoc (mk-timeline) :playback :ping-pong)))))

(defn- fade-timeline
  [shape playback]
  (let [sid (:id shape)]
    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback playback})
        (cta/add-keyframe sid {:time 0 :property :opacity :value 1})
        (cta/add-keyframe sid {:time 1000 :property :opacity :value 0}))))

(t/deftest timeline->css-plays-once
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})
        css   (acss/timeline->css (fade-timeline shape :once) {(:id shape) shape})]
    ;; keeping the last frame
    (t/is (re-find #"linear 1 both;" css))
    (t/testing "no shape, no CSS"
      (t/is (= "" (acss/timeline->css (fade-timeline shape :once) {}))))))

(t/deftest timeline->css-alternates-in-ping-pong
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})
        css   (acss/timeline->css (fade-timeline shape :ping-pong) {(:id shape) shape})]
    (t/is (re-find #"linear infinite alternate;" css))))

(t/deftest expand-ping-pong-plays-the-timeline-backwards-after-it
  (let [sid (uuid/next)
        tl  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :ping-pong})
                (cta/add-keyframe sid {:time 200 :property :x :value 0 :easing :ease-in})
                (cta/add-keyframe sid {:time 700 :property :x :value 100
                                       :easing {:type :bezier :curve [0.34 1.56 0.64 1.0]}})
                (cta/add-keyframe sid {:time 900 :property :x :value 50}))
        ex  (cta/expand-ping-pong tl)
        x   (fn [timeline t] (get-in (cta/values-at timeline t) [sid :x]))]
    (t/is (= 2000 (:duration ex)))
    (t/is (cta/valid-timeline? ex))
    (t/testing "the first half plays as before"
      (doseq [t [0 100 200 350 500 700 800 900 1000]]
        (t/is (close? (x tl t) (x ex t)) (str "at " t))))
    (t/testing "the second half plays it backwards, easings mirrored"
      (doseq [t [0 100 200 350 500 700 800 900 1000]]
        (t/is (close? (x tl t) (x ex (- 2000 t))) (str "mirrored at " t))))))

(t/deftest expand-ping-pong-mirrors-a-step
  (let [sid (uuid/next)
        tl  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :ping-pong})
                (cta/add-keyframe sid {:time 0 :property :opacity :value 1 :interpolation :step})
                (cta/add-keyframe sid {:time 500 :property :opacity :value 0}))
        ex  (cta/expand-ping-pong tl)
        op  (fn [t] (get-in (cta/values-at ex t) [sid :opacity]))]
    (t/is (close? 1 (op 499)))
    (t/is (close? 0 (op 500)))
    (t/is (close? 0 (op 1500)))
    (t/is (close? 1 (op 1501)))
    (t/is (close? 1 (op 2000)))))

(t/deftest expand-ping-pong-leaves-other-modes-alone
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})]
    (doseq [playback [:once :loop]]
      (let [tl (fade-timeline shape playback)]
        (t/is (= tl (cta/expand-ping-pong tl)))))))

(t/deftest timeline->lottie-bakes-ping-pong
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 100 :height 100})
        shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})
        tl    (assoc (fade-timeline shape :ping-pong) :board-id (:id board))
        L     (alottie/timeline->lottie tl {(:id board) board (:id shape) shape})]
    (t/is (= 120.0 (:op L)))                        ; 2000ms @ 60fps
    (t/is (= [[100.0] [0.0] [100.0]]
             (mapv :s (get-in L [:layers 0 :ks :o :k]))))))

(t/deftest ping-pong-frames-play-back-without-repeating-the-ends
  (t/testing "a loop goes back to the first frame by itself"
    (t/is (= [:a :b :c :d :c :b] (cta/ping-pong-frames [:a :b :c :d] true))))
  (t/testing "played once, it ends on the first frame"
    (t/is (= [:a :b :c :d :c :b :a] (cta/ping-pong-frames [:a :b :c :d] false))))
  (t/is (= [:a] (cta/ping-pong-frames [:a] true)))
  (t/is (= [:a :b] (cta/ping-pong-frames [:a :b] true)))
  (t/is (= [:a :b :a] (cta/ping-pong-frames [:a :b] false))))

(defn- moved
  "`objects` with the shapes of `ids` moved by `dx`, `dy`."
  [objects ids dx dy]
  (reduce #(update %1 %2 gsh/transform-shape (ctm/move-modifiers (gpt/point dx dy)))
          objects
          ids))

(defn- turned
  "`objects` with the shape `id` turned by `angle` around its center."
  [objects id angle]
  (let [shape (get objects id)]
    (update objects id gsh/transform-shape
            (ctm/rotation-modifiers shape (gsh/shape->center shape) angle))))

(defn- edit-timeline
  "A timeline of the board of `board-and-rect` with keyframes of `property`
  of its rect at 0 and 1000."
  [{:keys [board rect]} property from to]
  (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
      (cta/add-keyframe (:id rect) {:time 0 :property property :value from})
      (cta/add-keyframe (:id rect) {:time 1000 :property property :value to})))

(defn- recorded
  [timeline shape-id property time]
  (:value (d/seek #(= time (:time %)) (cta/property-keyframes timeline shape-id property))))

(t/deftest record-edit-adds-the-change-to-the-value-shown
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (edit-timeline scene :x 0 200)
        shown (get-in (values-at tl objects 500) [rid :x])
        tl'   (cta/record-edit tl objects (moved objects [rid] 30 40) 500)]
    (t/is (close? (+ shown 30) (recorded tl' rid :x 500)))
    ;; y is not animated: the move stays on the shape
    (t/is (empty? (cta/property-keyframes tl' rid :y)))
    (t/is (cta/valid-timeline? tl'))))

(t/deftest record-edit-turns-the-short-way
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (edit-timeline scene :rotation 0 90)
        shown (get-in (values-at tl objects 500) [rid :rotation])
        ;; the shape keeps its rotation within 0-360: -20 turns 0 into 340
        after (turned objects rid -20)]
    (t/is (close? 340 (get-in after [rid :rotation])))
    (t/is (close? (- shown 20) (recorded (cta/record-edit tl objects after 500) rid :rotation 500)))))

(t/deftest record-edit-adds-a-tilt-to-the-value-shown
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (edit-timeline scene :rotate-y 0 300)
        shown (get-in (values-at tl objects 500) [rid :rotate-y])
        tl'   (cta/record-edit tl objects (assoc-in objects [rid :rotate-y] 30) 500)]
    ;; no turn the short way round: a tilt is not kept within 0-360
    (t/is (close? (+ shown 30) (recorded tl' rid :rotate-y 500)))
    (t/testing "an edit of another row of a flat layer records no tilt"
      (let [tl  (edit-timeline scene :x 0 200)
            tl' (cta/record-edit tl objects (moved objects [rid] 30 0) 500)]
        (t/is (empty? (cta/property-keyframes tl' rid :rotate-y)))))))

(t/deftest record-edit-takes-opacity-as-it-ends-up
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid (:id rect)
        tl  (edit-timeline scene :opacity 0 1)
        tl' (cta/record-edit tl objects (assoc-in objects [rid :opacity] 0.3) 500)]
    (t/is (close? 0.3 (recorded tl' rid :opacity 500)))))

(t/deftest record-edit-leaves-hidden-and-locked-rows
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (edit-timeline scene :x 0 200)
        after (moved objects [rid] 30 0)]
    (t/is (nil? (recorded (cta/record-edit (cta/toggle-slot-flag tl rid :hidden :x nil) objects after 500) rid :x 500)))
    (t/is (nil? (recorded (cta/record-edit (cta/toggle-slot-flag tl rid :locked :x nil) objects after 500) rid :x 500)))))

(t/deftest edit-keyframes-are-what-record-edit-adds
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (-> (edit-timeline scene :x 0 200)
                  (cta/add-keyframe rid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe rid {:time 1000 :property :opacity :value 0}))
        after (-> (moved objects [rid] 30 0)
                  (assoc-in [rid :opacity] 0.3))
        kfs   (cta/edit-keyframes tl objects after 500)]
    (t/is (= #{:x :opacity} (into #{} (map :property) kfs)))
    (t/is (every? #(= rid (:shape-id %)) kfs))
    ;; the same keyframes, each with an id of its own
    (let [without-ids (fn [tl] (mapv #(dissoc % :id) (get-in tl [:tracks rid :keyframes])))]
      (t/is (= (without-ids (cta/record-edit tl objects after 500))
               (without-ids (cta/add-edit-keyframes tl kfs 500)))))
    (t/testing "a property the edit leaves alone sets nothing"
      (t/is (= [:opacity] (mapv :property (cta/edit-keyframes tl objects (assoc-in objects [rid :opacity] 0.3) 500))))
      (t/is (empty? (cta/edit-keyframes tl objects objects 500))))
    (t/testing "hidden and locked rows set nothing"
      (t/is (= [:opacity] (mapv :property (cta/edit-keyframes (cta/toggle-slot-flag tl rid :locked :x nil)
                                                              objects after 500)))))))

(t/deftest an-edit-builds-on-the-values-of-another-timeline-shown
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (edit-timeline scene :x 0 200)
        ;; shown: a change not kept yet put x at 150 at 500
        shown (cta/add-keyframe tl rid {:time 500 :property :x :value 150})
        after (moved objects [rid] 30 0)]
    (t/is (close? 180 (:value (first (cta/edit-keyframes tl shown objects after 500)))))
    (t/testing "the timing comes from the timeline itself"
      (t/is (= :ease (:easing (first (cta/edit-keyframes tl shown objects after 500))))))))

(t/deftest split-edit-keeps-apart-the-keyframes-already-there
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid   (:id rect)
        tl    (-> (edit-timeline scene :x 0 200)
                  (cta/add-keyframe rid {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe rid {:time 1000 :property :opacity :value 0}))
        after (-> (moved objects [rid] 30 0)
                  (assoc-in [rid :opacity] 0.3))]
    (t/testing "between keyframes, all go apart"
      (let [{:keys [update pending]} (cta/split-edit tl (cta/edit-keyframes tl objects after 500) 500)]
        (t/is (empty? update))
        (t/is (= #{:x :opacity} (into #{} (map :property) pending)))))
    (t/testing "on a keyframe of one of them, that one changes it"
      (let [tl (cta/add-keyframe tl rid {:time 500 :property :x :value 90})
            {:keys [update pending]} (cta/split-edit tl (cta/edit-keyframes tl objects after 500) 500)]
        (t/is (= [:x] (mapv :property update)))
        (t/is (= [:opacity] (mapv :property pending)))))))

(t/deftest record-edit-of-the-board-leaves-its-layers
  (let [{:keys [board rect objects] :as scene} (board-and-rect)
        rid (:id rect)
        tl  (edit-timeline scene :x 0 200)
        ;; the board moves and takes the rect along
        tl' (cta/record-edit tl objects (moved objects [(:id board) rid] 30 0) 500)]
    (t/is (= tl tl'))))

(t/deftest record-edit-records-an-animated-fill
  (let [{:keys [rect objects]} (board-and-rect)
        rid     (:id rect)
        objects (assoc-in objects [rid :fills] [{:fill-color "#000000" :fill-opacity 1}])
        tl      (-> (cta/make-timeline {:board-id (:parent-id (get objects rid)) :duration 1000})
                    (cta/add-keyframe rid {:time 0 :property :fill-color :index 0 :value "#000000"})
                    (cta/add-keyframe rid {:time 1000 :property :fill-color :index 0 :value "#ffffff"}))
        after   (assoc-in objects [rid :fills 0 :fill-color] "#ff0000")
        tl'     (cta/record-edit tl objects after 500)]
    (t/is (= "#ff0000" (:value (d/seek #(= 500 (:time %))
                                       (cta/property-keyframes tl' rid :fill-color 0)))))))

(defn- times-and-values
  [timeline shape-id property & [index]]
  (mapv (juxt :time :value) (cta/property-keyframes timeline shape-id property index)))

(defn- keyframes-are?
  "Whether `kfs` (`[time value]` pairs) are at `times` with `values`."
  [kfs times values]
  (and (= times (mapv first kfs))
       (every? true? (map close? values (map second kfs)))))

(t/deftest record-unanimated-plays-the-change
  (let [{:keys [board rect objects]} (board-and-rect)
        rid   (:id rect)
        tl    (cta/make-timeline {:board-id (:id board) :duration 1000})
        ;; the rect is at 50 in the board
        after (moved objects [rid] 30 0)
        tl'   (cta/record-unanimated tl objects after [rid] 500)]
    (t/testing "the value before at the start, the new one at the time"
      (t/is (keyframes-are? (times-and-values tl' rid :x) [0 500] [50 80]))
      (t/is (cta/valid-timeline? tl')))
    (t/testing "what does not change records nothing"
      (t/is (empty? (cta/property-keyframes tl' rid :y))))
    (t/testing "at the start, only the new value"
      (t/is (keyframes-are? (times-and-values (cta/record-unanimated tl objects after [rid] 0) rid :x)
                            [0] [80])))
    (t/testing "only the shapes given"
      (t/is (= tl (cta/record-unanimated tl objects after [] 500))))))

(t/deftest record-value-plays-the-change
  (let [{:keys [board rect]} (board-and-rect)
        rid (:id rect)
        tl  (cta/make-timeline {:board-id (:id board) :duration 1000})]
    (t/testing "the value before at the start, the new one at the time"
      (let [tl' (cta/record-value tl rid :width nil 100 200 500)]
        (t/is (keyframes-are? (times-and-values tl' rid :width) [0 500] [100 200]))
        (t/is (cta/valid-timeline? tl'))))
    (t/testing "at the start, only the new value"
      (t/is (keyframes-are? (times-and-values (cta/record-value tl rid :width nil 100 200 0) rid :width)
                            [0] [200])))
    (t/testing "a slot of a paint layer"
      (t/is (= [[0 "#000000"] [500 "#ff0000"]]
               (times-and-values (cta/record-value tl rid :fill-color 0 "#000000" "#ff0000" 500)
                                 rid :fill-color 0))))))

(t/deftest shift-position-rows-moves-the-path
  (let [{:keys [rect] :as scene} (board-and-rect)
        rid (:id rect)
        tl  (-> (edit-timeline scene :x 0 200)
                (cta/add-keyframe rid {:time 0 :property :y :value 10})
                (cta/add-keyframe rid {:time 1000 :property :y :value 20})
                (cta/add-keyframe rid {:time 0 :property :rotation :value 0})
                (cta/add-keyframe rid {:time 1000 :property :rotation :value 90}))]
    (t/testing "every X and Y keyframe by as much"
      (let [tl' (cta/shift-position-rows tl rid -50 30)]
        (t/is (keyframes-are? (times-and-values tl' rid :x) [0 1000] [-50 150]))
        (t/is (keyframes-are? (times-and-values tl' rid :y) [0 1000] [40 50]))
        (t/is (= (cta/property-keyframes tl rid :rotation) (cta/property-keyframes tl' rid :rotation)))
        (t/is (cta/valid-timeline? tl'))))
    (t/testing "locked and hidden rows stay"
      (let [tl' (-> tl
                    (cta/toggle-slot-flag rid :locked :x nil)
                    (cta/toggle-slot-flag rid :hidden :y nil)
                    (cta/shift-position-rows rid -50 30))]
        (t/is (keyframes-are? (times-and-values tl' rid :x) [0 1000] [0 200]))
        (t/is (keyframes-are? (times-and-values tl' rid :y) [0 1000] [10 20]))))
    (t/testing "nothing to move"
      (t/is (= tl (cta/shift-position-rows tl rid 0 0)))
      (t/is (= tl (cta/shift-position-rows tl (uuid/next) 10 10))))))

(t/deftest record-unanimated-skips-what-it-is-told
  (let [{:keys [board rect objects]} (board-and-rect)
        rid (:id rect)
        tl  (cta/make-timeline {:board-id (:id board) :duration 1000})
        tl' (cta/record-unanimated tl objects (moved objects [rid] 30 40) [rid] 500 {:skip #{:x}})]
    (t/is (empty? (cta/property-keyframes tl' rid :x)))
    (t/is (keyframes-are? (times-and-values tl' rid :y) [0 500] [100 140]))))

(t/deftest position-change-counts-as-the-keyframes-do
  (let [{:keys [board rect objects]} (board-and-rect)
        rid (:id rect)
        tl  (cta/make-timeline {:board-id (:id board) :duration 1000})]
    (t/is (= [30.0 -20.0] (mapv double (cta/position-change tl objects (moved objects [rid] 30 -20) rid))))
    (t/testing "moving the board with it, nothing"
      (t/is (= [0.0 0.0] (mapv double (cta/position-change tl objects (moved objects [rid (:id board)] 30 -20) rid)))))
    (t/is (nil? (cta/position-change tl objects objects (uuid/next))))))

(t/deftest record-unanimated-leaves-the-animated-properties
  (let [{:keys [rect objects] :as scene} (board-and-rect)
        rid (:id rect)
        tl  (edit-timeline scene :x 0 200)
        ;; the rect is at 100 in the board
        tl' (cta/record-unanimated tl objects (moved objects [rid] 30 40) [rid] 500)]
    (t/is (= (cta/property-keyframes tl rid :x) (cta/property-keyframes tl' rid :x)))
    (t/is (keyframes-are? (times-and-values tl' rid :y) [0 500] [100 140]))))

(t/deftest record-unanimated-takes-opacity-and-turns
  (let [{:keys [board rect objects]} (board-and-rect)
        rid (:id rect)
        tl  (cta/make-timeline {:board-id (:id board) :duration 1000})]
    (t/is (keyframes-are? (times-and-values (cta/record-unanimated tl objects (assoc-in objects [rid :opacity] 0.3) [rid] 500)
                                            rid :opacity)
                          [0 500] [1 0.3]))
    (t/testing "the short way"
      (t/is (keyframes-are? (times-and-values (cta/record-unanimated tl objects (turned objects rid -20) [rid] 500)
                                              rid :rotation)
                            [0 500] [0 -20])))))

(t/deftest record-unanimated-records-a-fill-not-one-added
  (let [{:keys [board rect objects]} (board-and-rect)
        rid     (:id rect)
        objects (assoc-in objects [rid :fills] [{:fill-color "#000000" :fill-opacity 1}])
        tl      (cta/make-timeline {:board-id (:id board) :duration 1000})
        colors  #(times-and-values % rid :fill-color 0)]
    (t/is (= [[0 "#000000"] [500 "#ff0000"]]
             (colors (cta/record-unanimated tl objects (assoc-in objects [rid :fills 0 :fill-color] "#ff0000") [rid] 500))))
    (t/testing "a fill added on top moves the others down, no color changes"
      (t/is (= tl (cta/record-unanimated tl objects
                                         (update-in objects [rid :fills] #(into [{:fill-color "#ff0000" :fill-opacity 1}] %))
                                         [rid] 500))))))

(t/deftest record-unanimated-records-the-fill-of-a-path-without-its-outline
  (let [board    (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape    (assoc (cts/setup-shape {:type :path :content (path/from-plain [{:command :move-to :params {:x 20 :y 30}}
                                                                                 {:command :line-to :params {:x 60 :y 30}}
                                                                                 {:command :line-to :params {:x 20 :y 70}}
                                                                                 {:command :close-path :params {}}])})
                        :fills [{:fill-color "#000000" :fill-opacity 1}])
        [bid id] (map :id [board shape])
        objects  {bid (assoc board :shapes [id]) id (assoc shape :parent-id bid :frame-id bid)}
        tl       (cta/make-timeline {:board-id bid :duration 1000})
        calls    (atom 0)
        recorded #?(:clj (with-redefs [ctao/outline-change (fn [& _] (swap! calls inc) :none)]
                           (cta/record-unanimated tl objects (assoc-in objects [id :fills 0 :fill-color] "#ff0000") [id] 500))
                    :cljs (cta/record-unanimated tl objects (assoc-in objects [id :fills 0 :fill-color] "#ff0000") [id] 500))]
    (t/is (= [[0 "#000000"] [500 "#ff0000"]] (times-and-values recorded id :fill-color 0)))
    #?(:clj (t/is (zero? @calls) "its outline is not compared when it did not change"))))

(t/deftest record-unanimated-leaves-a-rectangle-turned-into-a-path
  ;; with REC on, Convert to path records no keyframe: the outline it
  ;; gets is not a change of one
  (let [{:keys [board rect objects]} (board-and-rect)
        rid   (:id rect)
        tl    (cta/make-timeline {:board-id (:id board) :duration 1000})
        after (update objects rid path/convert-to-path objects)]
    (t/is (= :path (get-in after [rid :type])))
    (t/is (= tl (cta/record-unanimated tl objects after [rid] 500)))))

(t/deftest record-unanimated-leaves-an-edited-path
  (let [{:keys [board rect objects]} (board-and-rect)
        rid   (:id rect)
        tl    (cta/make-timeline {:board-id (:id board) :duration 1000})
        after (-> (moved objects [rid] 30 0)
                  (assoc-in [rid :content] [:edited]))]
    (t/is (= tl (cta/record-unanimated tl objects after [rid] 500)))))

(t/deftest markers-name-moments
  (let [tl      (-> (mk-timeline)
                    (cta/add-marker {:time 600 :name "outro"})
                    (cta/add-marker {:time 200 :name "intro"})
                    (cta/add-marker {:time 1500}))
        [a b _] (:markers tl)
        names   #(mapv :name (:markers %))]
    (t/is (= ["intro" "outro" "Marker 3"] (names tl)) "in time order, named by their number")
    (t/is (= 1500 (:duration tl)) "the duration grows to hold them")
    (t/is (cta/valid-timeline? tl))
    (t/testing "moving one keeps them in order, none before the start"
      (t/is (= ["outro" "intro" "Marker 3"] (names (cta/update-marker tl (:id a) #(assoc % :time 900)))))
      (t/is (= 0 (-> (cta/update-marker tl (:id b) #(assoc % :time -50)) :markers first :time))))
    (t/testing "the playhead jumps between them"
      (t/is (= "outro" (:name (cta/marker-after tl 200))))
      (t/is (= "intro" (:name (cta/marker-before tl 600))))
      (t/is (nil? (cta/marker-before tl 200))))
    (t/testing "drags snap to them, but for the one dragged"
      (t/is (contains? (cta/snap-times tl) 600))
      (t/is (not (contains? (cta/snap-times tl :marker-ids #{(:id b)}) 600))))
    (t/testing "they go away"
      (t/is (not (contains? (reduce #(cta/remove-marker %1 (:id %2)) tl (:markers tl)) :markers))))))

(t/deftest lottie-plays-the-markers-by-name
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 40 :height 20})
        bid   (:id board)
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000 :playback :ping-pong})
                  (cta/add-keyframe sid {:time 0 :property :opacity :value 0})
                  (cta/add-keyframe sid {:time 1000 :property :opacity :value 1})
                  (cta/add-marker {:time 500 :name "loop"})
                  (cta/add-marker {:time 0 :name "intro"}))
        L     (alottie/timeline->lottie tl {bid board sid shape})]
    ;; each up to the next, the last to the end and not past it on the way back
    (t/is (= ["intro" "loop"] (mapv :cm (:markers L))))
    (t/is (close-all? [[0 30] [30 30]] (mapv (juxt :tm :dr) (:markers L))))
    (t/testing "no markers, none in the document"
      (t/is (not (contains? (alottie/timeline->lottie (dissoc tl :markers) {bid board sid shape}) :markers))))))

(t/deftest shift-keyframes-moves-them-together
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 100 :property :x :value 0})
                (cta/add-keyframe sid {:time 400 :property :x :value 10})
                (cta/add-keyframe sid {:time 700 :property :y :value 0}))
        ids (mapv (fn [{:keys [id]}] {:shape-id sid :keyframe-id id})
                  (take 2 (get-in tl [:tracks sid :keyframes])))
        times #(mapv :time (get-in % [:tracks sid :keyframes]))]
    (t/is (= [150 450 700] (times (cta/shift-keyframes tl ids 50))))
    (t/testing "they go before the start, where they do not play"
      (t/is (= [-150 150 700] (times (cta/shift-keyframes tl ids -250)))))
    (t/testing "the duration stays: they go past the end"
      (let [tl' (cta/shift-keyframes tl ids 1000)]
        (t/is (= 1000 (:duration tl')))
        (t/is (= [700 1100 1400] (sort (times tl'))))
        (t/is (cta/valid-timeline? tl'))))
    (t/testing "one landing on another of its property takes its place"
      (let [kfs  #(mapv (juxt :time :property :value) (get-in % [:tracks sid :keyframes]))
            y-id (-> tl (get-in [:tracks sid :keyframes]) last :id)]
        (t/is (= [[400 :x 0] [700 :y 0]] (kfs (cta/shift-keyframes tl (take 1 ids) 300))))
        (t/is (= [[100 :x 0] [400 :x 10] [400 :y 0]]
                 (kfs (cta/shift-keyframes tl [{:shape-id sid :keyframe-id y-id}] -300))))))
    (t/testing "a locked one stays"
      (let [tl (cta/toggle-slot-flag tl sid :locked :x nil)]
        (t/is (= tl (cta/shift-keyframes tl ids 50)))))))

(t/deftest snap-times-leave-out-what-is-dragged
  (let [sid (uuid/next)
        tl  (-> (mk-timeline)
                (cta/add-keyframe sid {:time 100 :property :x :value 0})
                (cta/add-keyframe sid {:time 400 :property :x :value 10})
                (cta/add-animation sid {:type :fade :start 500 :duration 200}))
        kf  (-> tl (get-in [:tracks sid :keyframes]) first :id)
        an  (-> tl (get-in [:tracks sid :animations]) first :id)]
    (t/is (= [0 100 400 500 700 1000] (vec (cta/snap-times tl))))
    (t/is (= [0 400 1000] (vec (cta/snap-times tl :keyframe-ids #{kf} :animation-ids #{an}))))
    (t/testing "without the end, when the end is dragged"
      (t/is (= [0 100 400 500 700] (vec (cta/snap-times tl :end? false)))))
    (t/testing "the nearest within the threshold"
      (t/is (= 400 (cta/snap-time (cta/snap-times tl) 395 10)))
      (t/is (= 500 (cta/snap-time (cta/snap-times tl) 460 45)))
      (t/is (nil? (cta/snap-time (cta/snap-times tl) 250 10))))))

;; AUDIO CLIPS

(defn- audio-clip
  "A clip of a 4 s file from `start` on the timeline, playing `duration` ms
  of it from `offset`, with `params` over it."
  [& {:as params}]
  (ctau/make-audio-clip (merge {:audio-id (uuid/next) :name "beat.mp3" :source-duration 4000
                                :start 0 :offset 0 :duration 1000}
                               params)))

(defn- with-clips
  [timeline & clips]
  (reduce ctau/add-audio-clip timeline clips))

(defn- plan
  "The parts of the `audio-plan` of `timeline` as `[at offset length]`."
  [timeline elapsed span]
  (mapv (juxt :at :offset :length) (cta/audio-plan timeline elapsed span)))

(t/deftest a-timeline-with-audio-clips-validates
  (let [tl (with-clips (mk-timeline) (audio-clip :start 200 :volume 0.5 :fade-in 100))
        id (-> tl :audio-clips keys first)]
    (t/is (cta/valid-timeline? tl))
    (t/is (cta/valid-timeline? (assoc tl :export {:format :webm :audio false})))
    (t/is (cta/valid-timeline? (assoc-in tl [:audio-clips id :start] -300))
          "a clip may start before the start of the timeline")
    (doseq [[k v] [[:audio-id nil] [:offset -1] [:fade-out -1] [:duration 9]
                   [:volume 4.5] [:lane -1] [:source-duration (inc ctau/max-audio-duration)]
                   [:speed 0.1] [:speed 5]]]
      (t/is (not (cta/valid-timeline? (assoc-in tl [:audio-clips id k] v))) (str k " " v)))))

(t/deftest a-timeline-with-only-clips-is-not-empty
  (t/is (cta/timeline-empty? (mk-timeline)))
  (t/is (not (cta/timeline-empty? (with-clips (mk-timeline) (audio-clip)))))
  (t/is (not (cta/timeline-empty? (cta/add-keyframe (mk-timeline) (uuid/next) {:time 0 :property :x :value 0})))))

(t/deftest the-audio-plan-plays-what-sounds-ahead
  (let [a  (audio-clip :start 200 :duration 300)
        ;; longer than what is left of the timeline
        b  (audio-clip :start 600 :offset 1000 :duration 2000)
        tl (with-clips (mk-timeline) a b)]
    (t/is (= [[200 0 300] [600 1000 400]] (plan tl 0 1000)) "cut at the end of the timeline")
    (t/is (= [(:id a) (:id b)] (mapv :clip-id (cta/audio-plan tl 0 1000))))
    (t/is (= [(:audio-id a) (:audio-id b)] (mapv :audio-id (cta/audio-plan tl 0 1000))))
    (t/is (= [[0 100 200] [300 1000 400]] (plan tl 300 1000)) "a clip from part-way")
    (t/is (= [[0 0 100]] (plan tl 200 100)) "only the span")
    (t/is (= [] (plan tl 1000 1000)) "played once, nothing after the end")
    (t/testing "muted clips do not sound"
      (t/is (= [[200 0 300]] (plan (ctau/set-audio-clip-muted tl (:id b) true) 0 1000))))))

(t/deftest the-audio-plan-repeats-the-clips-of-a-loop
  (let [tl (-> (mk-timeline)
               (assoc :playback :loop)
               (with-clips (audio-clip :start 200 :duration 300)))]
    (t/is (= [[200 0 300] [1200 0 300] [2200 0 300]] (plan tl 0 3000)))
    (t/is (= [[0 100 200] [900 0 300]] (plan tl 2300 1500)) "from within a cycle")))

(t/deftest the-way-back-of-ping-pong-is-silent
  (let [tl (-> (mk-timeline)
               (assoc :playback :ping-pong)
               (with-clips (audio-clip :start 200 :duration 300)))]
    (t/is (= [[200 0 300] [2200 0 300]] (plan tl 0 4000)))
    (t/is (= [] (plan tl 1000 1000)) "the way back")
    (t/is (= [[200 0 300]] (plan tl 2000 1000)) "forward again")))

(t/deftest the-audio-plan-reads-a-fast-clip-faster
  (let [tl (with-clips (mk-timeline) (audio-clip :offset 500 :duration 1000 :speed 2))]
    (t/is (= [{:at 0 :offset 500 :length 1000 :speed 2}]
             (mapv #(select-keys % [:at :offset :length :speed]) (cta/audio-plan tl 0 1000)))
          "a second of the timeline plays two of the file")
    (t/is (= [[0 1100 700]] (plan tl 300 1000)) "from part-way, twice as far into the file")
    (t/is (= [1] (mapv :speed (cta/audio-plan (with-clips (mk-timeline) (audio-clip)) 0 1000))))))

(t/deftest the-audio-plan-gives-the-gain-of-each-part
  (let [tl (with-clips (mk-timeline) (audio-clip :duration 1000 :volume 0.5 :fade-in 200))]
    (t/is (= [[0 0.0] [200 0.5] [1000 0.5]] (:points (first (cta/audio-plan tl 0 1000)))))
    (t/is (= [[0 0.25] [100 0.5] [500 0.5]] (:points (first (cta/audio-plan tl 100 500))))
          "from within its fade in")))

(t/deftest the-audio-plan-carries-the-effects-of-a-clip
  (let [echo {:time 300 :feedback 0.4 :mix 0.35}
        tl   (with-clips (assoc (mk-timeline) :playback :loop)
               (audio-clip :start 0 :duration 300 :pan 0.5 :echo echo)
               (audio-clip :start 500 :duration 300))]
    (t/is (= [{:pan 0.5 :echo echo} nil {:pan 0.5 :echo echo} nil]
             (mapv :effects (cta/audio-plan tl 0 2000)))
          "on each cycle; none for a clip without")
    (t/is (not-any? #(contains? % :effects) (rest (cta/audio-plan tl 0 1000)))
          "no key for a clip without")))

(t/deftest snap-times-take-the-edges-of-the-clips
  (let [a  (audio-clip :start 200 :duration 300)
        b  (audio-clip :start 600 :duration 100)
        tl (with-clips (mk-timeline) a b)]
    (t/is (= [0 200 500 600 700 1000] (vec (cta/snap-times tl))))
    (t/is (= [0 600 700 1000] (vec (cta/snap-times tl :clip-ids #{(:id a)}))) "but of the dragged ones")))

(t/deftest loop-track-repeats-a-track-every-period
  (let [id     (uuid/next)
        track  (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                   (cta/add-keyframe id {:time 200 :property :x :value 0 :easing :linear})
                   (cta/add-keyframe id {:time 600 :property :x :value 100})
                   (cta/get-track id))
        looped (cta/loop-track track 1000)
        tl     (-> (cta/make-timeline {:board-id (uuid/next) :duration 3000})
                   (assoc-in [:tracks id] looped))]
    (t/is (= #{:x} (:loops looped)))
    ;; closed at the start and at the end of the period by the values
    ;; held there
    (t/is (= [0 200 600 1000] (mapv :time (:keyframes looped))))
    (t/is (= [0 0 100 100] (mapv :value (:keyframes looped))))
    ;; 1400 ms is 400 ms into the second round
    (t/is (mth/close? 50 (get-in (cta/values-at tl 1400) [id :x])))
    (let [longer (update track :keyframes conj
                         (cta/make-keyframe {:time 1500 :property :x :value 300}))]
      (t/is (= 1000 (:time (last (:keyframes (cta/loop-track longer 1000)))))
            "cut at the period"))))

;; RETARGETING: the animation of a layer onto another one

(defn- pose-values
  [pose]
  ((juxt :x :y :width :height :rotation) pose))

(defn- pose
  [x y width height rotation]
  {:x x :y y :width width :height height :rotation rotation})

(defn- track-with
  "The track, of a new shape, of the keyframes `[property time value
  extra]`."
  [& keyframes]
  (let [id (uuid/next)]
    (-> (reduce (fn [timeline [property time value extra]]
                  (cta/add-keyframe timeline id (merge {:time time :property property :value value}
                                                       extra)))
                (mk-timeline)
                keyframes)
        (cta/get-track id))))

(defn- values-of
  "The values of the keyframes of `property` of `track`, by time."
  ([track property]
   (values-of track property nil))
  ([track property index]
   (->> (:keyframes track)
        (filter #(cta/same-slot? % property index))
        (sort-by :time)
        (mapv :value))))

(def ^:private styled-rect
  (cts/setup-shape
   {:type :rect :x 0 :y 0 :width 100 :height 50
    :fills [{:fill-color "#000000" :fill-opacity 1}]
    :strokes [{:stroke-color "#111111" :stroke-opacity 1 :stroke-width 1}]
    :shadow [{:id (uuid/next) :style :drop-shadow
              :offset-x 0 :offset-y 0 :blur 0 :spread 0
              :hidden false
              :color {:color "#000000" :opacity 1}}]
    :blur {:id (uuid/next) :type :layer-blur :value 0 :hidden false}}))

(t/deftest rest-pose-is-where-a-shape-rests-in-its-board
  (let [{:keys [board rect objects]} (board-and-rect)
        timeline (cta/make-timeline {:board-id (:id board)})]
    (t/is (close-all? [50 100 100 50 0]
                      (pose-values (cta/rest-pose timeline objects (:id rect)))))
    (t/testing "a board rests where it is on the canvas"
      (t/is (close-all? [100 100 800 600 0]
                        (pose-values (cta/rest-pose timeline objects (:id board))))))
    (t/testing "with its rotation"
      (let [objects (turned objects (:id rect) 30)]
        (t/is (close? 30 (:rotation (cta/rest-pose timeline objects (:id rect)))))))))

(t/deftest retarget-track-moves-positions-to-the-target
  (let [track  (track-with [:x 0 50] [:x 1000 150] [:y 0 20] [:y 1000 120])
        result (cta/retarget-track track (pose 50 20 100 50 0)
                                   styled-rect (pose 300 70 100 50 0))]
    (t/is (close-all? [300 400] (values-of (:track result) :x)))
    (t/is (close-all? [70 170] (values-of (:track result) :y)))
    (t/is (= 0 (:skipped result)))
    (t/is (= (:id styled-rect) (get-in result [:track :shape-id])))))

(t/deftest retarget-track-turns-rotation-from-the-target-rotation
  (let [track  (track-with [:rotation 0 0] [:rotation 1000 90])
        result (cta/retarget-track track (pose 0 0 100 50 0) styled-rect (pose 0 0 100 50 45))]
    (t/is (close-all? [45 135] (values-of (:track result) :rotation)))))

(t/deftest retarget-track-scales-sizes-to-the-target
  (let [track (track-with [:width 0 100] [:width 1000 200] [:height 0 50] [:height 1000 25])]
    (t/is (close-all? [50 100]
                      (values-of (:track (cta/retarget-track track (pose 0 0 100 50 0)
                                                             styled-rect (pose 0 0 50 100 0)))
                                 :width)))
    (t/is (close-all? [100 50]
                      (values-of (:track (cta/retarget-track track (pose 0 0 100 50 0)
                                                             styled-rect (pose 0 0 50 100 0)))
                                 :height)))
    (t/testing "a source without width keeps the values"
      (t/is (close-all? [100 200]
                        (values-of (:track (cta/retarget-track track (pose 0 0 0 0 0)
                                                               styled-rect (pose 0 0 50 100 0)))
                                   :width))))))

(t/deftest retarget-track-keeps-factors-and-looks
  (let [track  (track-with [:scale-x 0 0.5] [:scale-x 1000 1]
                           [:opacity 0 0] [:opacity 1000 1]
                           [:r1 0 0] [:r1 1000 12]
                           [:fill-color 0 "#000000" {:index 0}] [:fill-color 1000 "#ff0000" {:index 0}])
        result (cta/retarget-track track (pose 0 0 100 50 0) styled-rect (pose 300 70 50 25 45))]
    (t/is (close-all? [0.5 1] (values-of (:track result) :scale-x)))
    (t/is (close-all? [0 1] (values-of (:track result) :opacity)))
    (t/is (close-all? [0 12] (values-of (:track result) :r1)))
    (t/is (= ["#000000" "#ff0000"] (values-of (:track result) :fill-color 0)))))

(t/deftest retarget-track-keeps-exact-values
  (let [track  (track-with [:x 0 50] [:rotation 0 10] [:width 0 100])
        result (cta/retarget-track track (pose 50 0 100 50 0) styled-rect (pose 300 70 50 25 45)
                                   :exact? true)]
    (t/is (close-all? [50] (values-of (:track result) :x)))
    (t/is (close-all? [10] (values-of (:track result) :rotation)))
    (t/is (close-all? [100] (values-of (:track result) :width)))))

(t/deftest retarget-track-leaves-out-what-the-target-cannot-show
  (let [track (track-with [:x 0 0] [:x 1000 10]
                          [:fill-color 0 "#000000" {:index 1}]
                          [:fill-color 1000 "#ffffff" {:index 1}]
                          [:r1 0 0]
                          [:blur 0 4]
                          [:trim-end 0 0.5])
        from  (pose 0 0 100 50 0)]
    (t/testing "a fill slot the target does not have"
      (let [result (cta/retarget-track track from styled-rect from)]
        (t/is (= [] (values-of (:track result) :fill-color 1)))
        (t/is (= 2 (:skipped result)))))
    (t/testing "radius on an ellipse, blur and trim on a shape without them"
      (let [ellipse (cts/setup-shape {:type :circle :x 0 :y 0 :width 100 :height 50})
            result  (cta/retarget-track track from ellipse from)]
        (t/is (= #{:x} (into #{} (map :property) (get-in result [:track :keyframes]))))
        (t/is (= 5 (:skipped result)))))
    (t/testing "a fill that is a gradient takes no colour"
      (let [gradient (assoc styled-rect :fills [{:fill-color-gradient {:type :linear}}
                                                {:fill-color "#000000"}])
            fill-0   (track-with [:fill-color 0 "#ff0000" {:index 0}] [:fill-color 0 "#ff0000" {:index 1}])
            result   (cta/retarget-track fill-0 from gradient from)]
        (t/is (= [1] (mapv :index (get-in result [:track :keyframes]))))
        (t/is (= 1 (:skipped result)))))
    (t/testing "a text keeps its position, size, rotation and opacity"
      (let [text   (cts/setup-shape {:type :text :x 0 :y 0 :width 100 :height 20})
            moving (track-with [:x 0 0] [:y 0 0] [:width 0 100] [:height 0 20]
                               [:rotation 0 0] [:opacity 0 1])
            result (cta/retarget-track moving from text from)]
        (t/is (= #{:x :y :width :height :rotation :opacity}
                 (into #{} (map :property) (get-in result [:track :keyframes]))))
        (t/is (= 0 (:skipped result)))))))

(t/deftest retarget-track-makes-a-new-unlocked-track
  (let [id       (uuid/next)
        timeline (-> (mk-timeline)
                     (cta/add-keyframe id {:time 0 :property :x :value 0})
                     (cta/add-keyframe id {:time 500 :property :x :value 10})
                     (cta/add-keyframe id {:time 0 :property :opacity :value 1})
                     (cta/add-animation id {:type :fade :start 0 :duration 300})
                     (cta/toggle-loop id :x)
                     (cta/toggle-slot-flag id :hidden :opacity)
                     (cta/set-track-origin id 0 1)
                     (cta/toggle-slot-flag id :locked :x))
        track    (cta/get-track timeline id)
        result   (:track (cta/retarget-track track (pose 0 0 100 50 0) styled-rect (pose 0 0 100 50 0)))
        old-ids  (into #{} (map :id) (concat (:keyframes track) (:animations track)))]
    (t/is (= #{:x} (:loops result)))
    (t/is (nil? (:hidden result)))
    (t/is (nil? (:locked result)))
    (t/is (= {:x 0.0 :y 1.0} (:origin result)))
    (t/is (= 1 (count (:animations result))))
    (t/is (not-any? old-ids (map :id (concat (:keyframes result) (:animations result)))))
    (t/is (sm/validate cta/schema:track result))))

(t/deftest keyframe-value-fits-its-property
  (t/is (cta/keyframe-value-fits? {:property :x :value 10}))
  (t/is (cta/keyframe-value-fits? {:property :fill-color :value "#ff00ff"}))
  (t/is (not (cta/keyframe-value-fits? {:property :x :value "#ffffff"})))
  (t/is (not (cta/keyframe-value-fits? {:property :fill-color :value 3}))))

;; TEXT SPLITS

(defn- text-content
  "Text content of `paragraphs`, one leaf each."
  [& paragraphs]
  {:type "root"
   :children [{:type "paragraph-set"
               :children (mapv (fn [text] {:type "paragraph" :children [{:text text}]})
                               paragraphs)}]})

(defn- board-and-text
  "A board at 100,100 with a text of `paragraphs` at 50,100 inside it."
  [& paragraphs]
  (let [board (cts/setup-shape {:type :frame :x 100 :y 100 :width 800 :height 600})
        text  (-> (cts/setup-shape {:type :text :x 150 :y 200 :width 300 :height 40})
                  (assoc :content (apply text-content paragraphs)))
        bid   (:id board)]
    {:board board
     :text text
     :objects {bid (assoc board :shapes [(:id text)])
               (:id text) (assoc text :frame-id bid :parent-id bid)}}))

(defn- text-timeline
  "A timeline of `board` with `animations` on the shape `sid`."
  [board sid & animations]
  (reduce #(cta/add-animation %1 sid %2)
          (cta/make-timeline {:board-id (:id board) :duration 2000})
          animations))

(defn- text-units-at
  "The `:text-units` the animation of `timeline` gives `sid` at `time`,
  `::none` without."
  [timeline objects sid time]
  (-> (ctaf/timeline->modif-tree timeline objects time)
      (get-in [sid :modifiers])
      (cta/appearance-changes)
      (get :text-units ::none)))

(defn- ranges
  [entries]
  (mapv (juxt :paragraph :start :end) entries))

(t/deftest a-split-animation-keeps-its-settings
  (let [sid       (uuid/next)
        tl        (cta/add-animation (mk-timeline) sid {:type :fade :split :word})
        aid       (:id (first (get-in tl [:tracks sid :animations])))
        animation (cta/get-animation tl sid aid)
        settings  #(select-keys % [:split :spread :order :seed])]
    (t/is (= {:split :word :spread 0.5 :order :forward} (settings animation))
          "half spread and in reading order by default")
    (t/is (cta/valid-timeline? tl))
    (t/is (= animation (cta/make-animation animation)))
    (t/is (= {:split :word :spread 0.2 :order :edges}
             (settings (-> tl
                           (cta/update-animation sid aid #(assoc % :duration 900 :spread 0.2 :order :edges))
                           (cta/get-animation sid aid)))))))

(t/deftest split-settings-are-made-valid
  (t/is (= 1 (:spread (cta/make-animation {:type :fade :split :char :spread 3}))))
  (t/is (= 0 (:spread (cta/make-animation {:type :fade :split :char :spread -1}))))
  (t/is (= {} (select-keys (cta/make-animation {:type :fade :split :letter :spread 1 :order :edges})
                           [:split :spread :order :seed]))
        "no split settings without a known split")
  (t/is (not (sm/validate cta/schema:preset-animation
                          (assoc (cta/make-animation {:type :fade}) :split :letter))))
  (let [animation (cta/make-animation {:type :fade :split :word :order :random})]
    (t/is (int? (:seed animation)) "a random order gets a seed")
    (t/is (= (:seed animation) (:seed (cta/make-animation animation))) "and keeps it")
    (t/is (sm/validate cta/schema:preset-animation animation))))

(t/deftest a-split-fade-in-holds-its-units-until-they-start
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid (:id text)
        tl  (text-timeline board sid {:type :fade :split :word :start 100 :duration 1000})
        at  #(text-units-at tl objects sid %)]
    (t/is (= [[0 0 2] [0 3 6] [0 7 12]] (ranges (at 0))))
    (t/is (every? #(and (= :word (:kind %)) (zero? (:opacity %))) (at 0))
          "an entrance holds its effect, as on a layer")
    (t/is (apply > (map :opacity (at 400))) "the units start one after the other")
    (t/is (= [] (at 1100)) "at rest once it ends, and there")
    (t/is (= [] (at 1600)))))

(t/deftest a-spread-1-fade-ends-at-rest
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid (:id text)
        tl  (text-timeline board sid {:type :fade :split :word :spread 1 :start 100 :duration 1000})]
    (t/is (= [[0 7 12]] (ranges (text-units-at tl objects sid 1050))) "the last unit plays last")
    (t/is (= [] (text-units-at tl objects sid 1100)))))

(t/deftest split-animations-stay-on-the-track-of-a-text
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid   (:id text)
        track #(cta/get-track (cta/resolve-animations % objects) sid)]
    (t/testing "a whole move gives keyframes, a split fade none"
      (let [resolved (track (text-timeline board sid {:type :fade :split :word} {:type :move}))]
        (t/is (= #{:x :y} (into #{} (map :property) (:keyframes resolved))))
        (t/is (= [[:fade :word]] (mapv (juxt :type :split) (:animations resolved))))))
    (t/testing "a text with split animations only keeps its track"
      (let [resolved (track (text-timeline board sid {:type :fade :split :word}))]
        (t/is (= [] (:keyframes resolved)))
        (t/is (= 1 (count (:animations resolved))))))))

(t/deftest a-flip-turns-the-units-of-a-text-over-one-by-one
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid (:id text)
        tl  (text-timeline board sid {:type :flip-x :split :word :start 0 :duration 400 :spread 1
                                      :easing :linear})
        at  #(mapv (comp (partial mapv mth/round) (juxt :start :rotate-x :rotate-y :dx :rotation))
                   (text-units-at tl objects sid %))]
    (t/is (= [[0 90 0 0 0] [3 90 0 0 0]] (at 0)) "both edge on before they turn")
    (t/is (= [[0 45 0 0 0] [3 90 0 0 0]] (at 100)) "the first turns, the second waits")
    (t/is (= [[3 45 0 0 0]] (at 300)) "the first rests, the second turns")
    (t/is (= [] (at 400)))
    (t/is (= [:rotate-x] (->> (cta/unit-timelines (cta/resolve-animations tl objects) objects)
                              vals first :timeline :tracks vals
                              (mapcat :keyframes) (map :property) distinct))
          "the exports play the turn of each unit")))

(t/deftest a-split-animation-plays-whole-on-a-layer-that-is-no-text
  (let [{:keys [board rect objects]} (board-and-rect)
        sid   (:id rect)
        fade  {:type :fade :start 200 :duration 400}
        split (text-timeline board sid (assoc fade :split :word))
        whole (text-timeline board sid fade)
        times [0 300 500 700]]
    (t/is (= (mapv #(values-at whole objects %) times)
             (mapv #(values-at split objects %) times)))
    (t/is (not (contains? (cta/get-track (cta/resolve-animations split objects) sid) :animations)))
    (t/is (= ::none (text-units-at split objects sid 300)))))

(t/deftest a-hidden-split-animation-plays-nothing
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid (:id text)
        tl  (text-timeline board sid {:type :fade :split :word})
        aid (:id (first (get-in tl [:tracks sid :animations])))
        tl  (cta/toggle-animation-flag tl sid aid :hidden)]
    (t/is (= ::none (text-units-at tl objects sid 0)))
    (t/is (= {} (cta/text-unit-entries tl objects 0)))
    (t/is (nil? (cta/get-track (cta/resolve-animations tl objects) sid)))))

(t/deftest split-animations-of-a-unit-play-together
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid     (:id text)
        tl      (text-timeline board sid
                               {:type :fade :split :word :start 100}
                               {:type :move :split :word :start 100 :offset-x 0 :offset-y 30})
        entries (text-units-at tl objects sid 0)]
    (t/is (= [[0 0 2] [0 3 6]] (ranges entries)) "one entry a word")
    (t/is (every? #(and (zero? (:opacity %)) (== 30 (:dy %)) (zero? (:dx %))) entries))))

(t/deftest a-text-plays-one-kind-of-units
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid      (:id text)
        tl       (text-timeline board sid
                                {:type :fade :split :word :start 100}
                                {:type :move :split :char :start 100})
        entries  (text-units-at tl objects sid 0)
        resolved (cta/get-track (cta/resolve-animations tl objects) sid)]
    (t/is (= [[0 0 2] [0 3 6]] (ranges entries)) "by words, the first kind")
    (t/is (every? #(zero? (:dy %)) entries) "the move by characters plays whole")
    (t/is (= #{:x :y} (into #{} (map :property) (:keyframes resolved))))
    (t/is (= [:word] (mapv :split (:animations resolved))))))

(t/deftest a-text-past-the-live-cap-plays-its-splits-whole
  (let [{:keys [board text objects]} (board-and-text (apply str (repeat (inc tu/live-unit-cap) "a")))
        sid      (:id text)
        tl       (text-timeline board sid {:type :fade :split :char})
        resolved (cta/get-track (cta/resolve-animations tl objects) sid)]
    (t/is (= ::none (text-units-at tl objects sid 0)))
    (t/is (= #{:opacity} (into #{} (map :property) (:keyframes resolved))))
    (t/is (not (contains? resolved :animations)))))

(t/deftest lines-come-from-the-position-data
  (let [{:keys [board text objects]} (board-and-text "Hi you" "there")
        sid  (:id text)
        tl   (text-timeline board sid {:type :fade :split :line :start 100})
        rest {:dx 0 :dy 0 :rotation 0 :scale-x 1 :scale-y 1 :opacity 0 :blur 0 :rotate-x 0 :rotate-y 0}]
    (t/is (= [(merge {:kind :line :index 0 :line-count 1} rest)]
             (text-units-at tl objects sid 0))
          "without position data, the text is one line")
    (let [line    (fn [y text] {:x 150 :y y :width 100 :height 20 :text text :fills []})
          objects (assoc-in objects [sid :position-data] [(line 220 "Hi you") (line 240 "there")])]
      (t/is (= [(merge {:kind :line :index 0 :line-count 2} rest)
                (merge {:kind :line :index 1 :line-count 2} rest)]
               (text-units-at tl objects sid 0))))))

(t/deftest a-split-entry-of-a-style-use-plays-as-the-split-preset
  (let [entry {:type :fade :split :word :spread 0.8 :start 0 :duration 600}
        use   (cta/make-animation {:type :style :style-ref-id (uuid/next) :style-ref-file (uuid/next)
                                   :name "Words" :start 100 :entries [entry]})
        times [0 150 300 500 700 1000]]
    (t/testing "on a text, by its units"
      (let [{:keys [board text objects]} (board-and-text "Hi you there")
            sid    (:id text)
            styled (text-timeline board sid use)
            plain  (text-timeline board sid (assoc entry :start 100))]
        (t/is (seq (get (cta/text-unit-entries styled objects 300) sid)))
        (t/is (= (mapv #(cta/text-unit-entries plain objects %) times)
                 (mapv #(cta/text-unit-entries styled objects %) times)))))
    (t/testing "on a rectangle, whole, the use keeping all its entries"
      (let [{:keys [board rect objects]} (board-and-rect)
            sid    (:id rect)
            styled (text-timeline board sid use)
            whole  (text-timeline board sid (-> entry (dissoc :split :spread) (assoc :start 100)))]
        (t/is (= (:entries use) (get-in styled [:tracks sid :animations 0 :entries])))
        (t/is (= (mapv #(values-at whole objects %) times)
                 (mapv #(values-at styled objects %) times)))))))

(t/deftest appearance-changes-hold-the-units-of-a-text
  (t/is (= {:text-units []} (cta/appearance-changes (ctm/change-property nil :text-units [])))))

(t/deftest text-presets-split-their-animations
  (doseq [preset [:typewriter :rise-words :cascade-lines :pop-letters :flip-letters]
          :let [animations (mapv cta/make-animation (get cta/builtin-styles preset))]]
    (t/is (seq animations) (name preset))
    (t/is (every? #(and (:split %) (sm/validate cta/schema:preset-animation %)) animations)
          (name preset))))

(defn- markup-of
  "The CSS, SVG and Lottie exports of `timeline`."
  [timeline objects]
  [(acss/timeline->css timeline objects)
   (asvg/timeline->svg timeline objects {})
   (alottie/timeline->lottie timeline objects nil)])

(t/deftest markup-exports-play-split-animations-whole
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid  (:id text)
        fade {:type :fade :start 100 :duration 600}
        use  #(cta/make-animation {:type :style :style-ref-id (uuid/next) :style-ref-file (uuid/next)
                                   :name "Words" :start 100 :entries [%]})]
    (t/testing "a preset"
      (let [split (text-timeline board sid (assoc fade :split :word))]
        (t/is (cta/split-animations? split objects))
        (t/is (= (markup-of (text-timeline board sid fade) objects) (markup-of split objects)))))
    (t/testing "an entry of a style use"
      (let [split (text-timeline board sid (use (assoc fade :split :word :start 0)))]
        (t/is (cta/split-animations? split objects))
        (t/is (= (markup-of (text-timeline board sid (use (assoc fade :start 0))) objects)
                 (markup-of split objects)))
        (t/is (str/includes? (first (markup-of split objects)) "opacity") "the text is not static")))
    (t/testing "none on a layer that is no text"
      (let [{:keys [board rect objects]} (board-and-rect)]
        (t/is (not (cta/split-animations? (text-timeline board (:id rect) (assoc fade :split :word))
                                          objects)))))))

(t/deftest flatten-splits-leaves-no-split-keys
  (let [sid       (uuid/next)
        tl        (-> (mk-timeline)
                      (cta/add-animation sid {:type :fade :split :char :order :random})
                      (cta/add-animation sid {:type :style :style-ref-id (uuid/next) :style-ref-file (uuid/next)
                                              :entries [{:type :move :split :line :spread 1}]}))
        flattened (cta/flatten-splits tl)
        keys-of   (fn [animation] (into #{} (keys animation)))]
    (t/is (not-any? #(some (keys-of %) [:split :spread :order :seed])
                    (concat (get-in flattened [:tracks sid :animations])
                            (get-in flattened [:tracks sid :animations 1 :entries]))))
    (t/is (cta/valid-timeline? flattened))))

(t/deftest retarget-track-keeps-split-presets-on-a-text-only
  (let [track  {:shape-id (uuid/next)
                :keyframes []
                :animations [(cta/make-animation {:type :fade :split :word})
                             (cta/make-animation {:type :move})]}
        from   (pose 0 0 100 50 0)
        text   (cts/setup-shape {:type :text :x 0 :y 0 :width 100 :height 50})
        onto   #(cta/retarget-track track from % from)]
    (t/testing "onto a rectangle the move goes, the split fade not"
      (let [{:keys [track skipped]} (onto styled-rect)]
        (t/is (= [:move] (mapv :type (:animations track))))
        (t/is (= 1 skipped))))
    (t/testing "onto a text both go"
      (let [{:keys [track skipped]} (onto text)]
        (t/is (= [[:fade :word] [:move nil]] (mapv (juxt :type :split) (:animations track))))
        (t/is (= 0 skipped))))))

(t/deftest a-text-changes-its-kind-of-units-on-all-its-splits
  (let [[fade move scale locked]
        [(cta/make-animation {:type :fade :split :word})
         (cta/make-animation {:type :move :split :word})
         (cta/make-animation {:type :scale})
         (cta/make-animation {:type :rotate :split :word :locked true})]
        animations [fade move scale locked]
        kinds      #(mapv :split %)]
    (t/is (= [:char :char nil :word] (kinds (cta/with-split-kind animations (:id fade) :char cta/make-animation)))
          "the others that split follow, the whole one and the locked one stay")
    (t/is (= [nil :word nil :word] (kinds (cta/with-split-kind animations (:id fade) nil cta/make-animation)))
          "back to the whole layer, only that one")
    (t/is (= [:line :line :line :word] (kinds (cta/with-split-kind animations (:id scale) :line cta/make-animation))))
    (t/is (not-any? #(contains? % :hidden) (cta/with-split-kind animations (:id fade) :char cta/make-style-entry))
          "entries stay entries")))

(t/deftest the-text-presets-are-the-ones-that-split
  (t/is (= #{:typewriter :rise-words :cascade-lines :pop-letters :flip-letters} cta/text-styles)))

(t/deftest units-follow-a-text-edited-while-it-plays
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid  (:id text)
        tl   (text-timeline board sid {:type :fade :split :word :start 0 :duration 1000})
        at   #(get (cta/text-unit-entries tl (assoc-in objects [sid :content] (apply text-content %&)) 300) sid)]
    (t/is (= 3 (count (at "Hi you there"))))
    (t/is (= 1 (count (at "Hi"))) "fewer units")
    (t/is (= 5 (count (at "Hi you there and on"))) "more units")
    (t/is (= [] (at "")) "none")
    (t/is (= 3 (count (at "Hi you there"))) "and back")))

(t/deftest a-text-at-the-live-cap-still-plays-its-units
  (let [{:keys [board text objects]} (board-and-text (apply str (repeat tu/live-unit-cap "a")))
        sid (:id text)
        tl  (text-timeline board sid {:type :fade :split :char :start 100})]
    (t/is (= tu/live-unit-cap (count (text-units-at tl objects sid 0))))))

;; BLUR

(defn- blur-at
  [timeline objects sid time]
  (-> (ctaf/timeline->modif-tree timeline objects time)
      (get-in [sid :modifiers])
      (cta/appearance-changes)
      (get :blur ::none)))

(t/deftest a-blur-animation-blurs-any-layer
  (let [{:keys [board rect objects]} (board-and-rect)
        sid (:id rect)
        tl  (text-timeline board sid {:type :blur :start 100 :duration 400})]
    (t/is (= 8 (:amount (first (get-in tl [:tracks sid :animations])))) "8 px by default")
    (t/is (= {:type :layer-blur :value 8 :hidden false} (dissoc (blur-at tl objects sid 0) :id))
          "a layer without a blur gets one")
    (t/is (< 0 (:value (blur-at tl objects sid 300)) 8))
    (t/is (nil? (blur-at tl objects sid 500)) "and none once it is sharp")
    (t/testing "a layer with a blur of its own ends at it"
      (let [objects (assoc-in objects [sid :blur] {:id (uuid/next) :type :layer-blur :value 4 :hidden false})]
        (t/is (= 12 (:value (blur-at tl objects sid 0))))
        (t/is (= 4 (:value (blur-at tl objects sid 500))))))
    (t/is (str/includes? (acss/timeline->css tl objects) "filter: blur(") "CSS blurs it")))

(t/deftest the-units-of-a-text-blur
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid (:id text)
        tl  (text-timeline board sid {:type :blur :split :word :start 100 :duration 400 :amount 6})]
    (t/is (= [6 6] (mapv :blur (text-units-at tl objects sid 0))))
    (t/is (= [] (text-units-at tl objects sid 500)))))

;; UNITS FOR THE CODE AND MARKUP EXPORTS

(defn- unit-values
  "`[dx opacity]` of each unit `units` (see `cta/unit-timelines`) of a text
  at `time`."
  [units time]
  (let [values (cta/values-at (:timeline units) time)]
    (mapv #(let [v (get values %)] [(get v :x 0) (get v :opacity 1)]) (:ids units))))

(t/deftest unit-timelines-hold-every-unit-of-a-split-text
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid   (:id text)
        tl    (text-timeline board sid {:type :move :start 100 :duration 600 :offset-x 20 :offset-y 0
                                        :split :word :spread 1 :easing :linear})
        units (get (cta/unit-timelines (cta/resolve-animations tl objects) objects) sid)
        ;; the units off rest at `time`, by where they start in the text
        posed (fn [time]
                (let [entries (text-units-at tl objects sid time)]
                  (into {} (map (juxt :start (juxt :dx :opacity))) (if (= ::none entries) [] entries))))]
    (t/is (= [:word 3] ((juxt :kind :n) units)))
    (t/is (= [[sid 0] [sid 1] [sid 2]] (:ids units)))
    (t/is (= [[0 0] [0 3] [0 7]] (mapv (juxt :paragraph :start) (:bases units)))
          "where they are in the text")
    (doseq [time [100 250 400 550 700]]
      (let [posed (posed time)]
        (t/is (every? true? (map (fn [[x o] base]
                                   (let [[ex eo] (get posed (:start base) [0 1])]
                                     (and (mth/close? x ex) (mth/close? o eo))))
                                 (unit-values units time)
                                 (:bases units)))
              (str "as the units play at " time))))))

(t/deftest a-selective-flatten-keeps-the-kinds-asked-for
  (let [sid (uuid/next)
        tl  (-> (cta/make-timeline {:board-id (uuid/next)})
                (cta/add-animation sid {:type :fade :start 0 :split :word})
                (cta/add-animation sid {:type :move :start 0 :split :line}))
        kinds #(mapv :split (get-in % [:tracks sid :animations]))]
    (t/is (= [nil nil] (kinds (cta/flatten-splits tl))))
    (t/is (= [:word nil] (kinds (cta/flatten-splits tl #{:char :word}))))
    (t/is (= [:word :line] (kinds (cta/flatten-splits tl #{:char :word :line}))))))

(t/deftest the-units-of-a-copy-play-on-its-clock
  (let [{:keys [board text objects]} (board-and-text "Hi you")
        sid   (:id text)
        tl    (-> (text-timeline board sid {:type :fade :start 0 :duration 200 :split :word :spread 1
                                            :easing :linear})
                  (assoc :duration 1200))
        ;; as `with-instance-tracks` leaves the track of a looping copy
        tl    (assoc-in tl [:tracks sid :split-clock] {:duration 400 :playback :loop})
        units (get (cta/unit-timelines (cta/resolve-animations tl objects) objects) sid)]
    (t/is (= 1200 (get-in units [:timeline :duration])) "over the board")
    (t/is (every? (fn [[a b]] (< (abs (- a b)) 0.02))
                  (map vector
                       (flatten (concat (unit-values units 50) (unit-values units 50)))
                       (flatten (concat (unit-values units 450) (unit-values units 850)))))
          "the same every 400 ms (each repeat starting 1 ms after the one before)")))

(t/deftest an-svg-shows-its-units-in-the-plane
  ;; Penpot Motion: an SVG draws no 3D turn of a unit, as of a layer
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid    (:id text)
        tl     (text-timeline board sid {:type :flip-x :start 0 :duration 600 :split :word :spread 1})
        images (into {[sid :rest] {:href "data:," :x 50 :y 100 :width 300 :height 40}}
                     (map (fn [k] [[sid k] {:href "data:," :x (+ 50 (* 60 k)) :y 100 :width 40 :height 20}]))
                     (range 3))
        svg    (asvg/timeline->svg tl objects images)]
    (t/is (= 3 (count (re-seq #"<g class=\"penpot-unit-" svg))))
    (t/is (not (str/includes? svg "rotateX(")))
    (t/is (not (str/includes? svg "perspective(")))))

(t/deftest the-markup-exports-play-the-units-they-have-pictures-of
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid    (:id text)
        tl     (text-timeline board sid {:type :move :start 0 :duration 600 :offset-x 0 :offset-y 20
                                         :split :word :spread 1})
        ;; the board at 100,100: the words in it from 50,100
        images (into {[sid :rest] {:href "data:," :x 50 :y 100 :width 300 :height 40}}
                     (map (fn [k] [[sid k] {:href "data:," :x (+ 50 (* 60 k)) :y 100 :width 40 :height 20}]))
                     (range 3))]
    (t/testing "SVG: a group by unit in the text, its CSS turning it around its middle"
      (let [svg (asvg/timeline->svg tl objects images)]
        (t/is (= 3 (count (re-seq #"<g class=\"penpot-unit-" svg))))
        (t/is (str/includes? svg (str ".penpot-unit-" sid "-1 {")))
        (t/is (str/includes? svg "transform-origin: 130px 110px;") "the middle of the second word")
        (t/is (= 3 (count (re-seq #"@keyframes penpot-unit-" svg))))))
    (t/testing "Lottie: the text a precomp of its units"
      (let [assets (update-vals images #(assoc % :id (str "img_" (:x %)) :w (:width %) :h (:height %) :e 1 :p "data:,"))
            L      (alottie/timeline->lottie tl objects assets)
            layer  (first (:layers L))
            comp   (some #(when (= (:refId layer) (:id %)) %) (:assets L))]
        (t/is (= 0 (:ty layer)) "a precomp")
        (t/is (= 4 (count (:layers comp))) "three words and the rest")
        (t/is (= [2 2 2 2] (mapv :ty (:layers comp))))
        (t/is (= 1 (get-in comp [:layers 0 :ks :p :y :a])) "a word moves")
        (t/is (mth/close? 130 (get-in comp [:layers 0 :ks :p :y :k 0 :s 0]))
              "the first word from 20 px under the middle of its picture")))
    (t/testing "a text with no ink besides its units has no picture of the rest"
      (let [images (dissoc images [sid :rest])
            svg    (asvg/timeline->svg tl objects images)
            assets (update-vals images #(assoc % :id (str "img_" (:x %)) :w (:width %) :h (:height %) :e 1 :p "data:,"))
            L      (alottie/timeline->lottie tl objects assets)
            layer  (first (:layers L))
            comp   (some #(when (= (:refId layer) (:id %)) %) (:assets L))]
        (t/is (= 3 (count (re-seq #"<g class=\"penpot-unit-" svg))))
        (t/is (= 3 (count (re-seq #"<image " svg))) "the words only")
        (t/is (= 3 (count (:layers comp))) "the words only")))
    (t/testing "without pictures, the text plays whole"
      (let [svg (asvg/timeline->svg tl objects {})]
        (t/is (not (str/includes? svg "penpot-unit-")))))
    (t/testing "Lottie: the outlines of the units, each a shape layer turning around the middle of its box"
      (let [content (path/from-plain [{:command :move-to :params {:x 160 :y 200}}
                                      {:command :line-to :params {:x 180 :y 200}}
                                      {:command :line-to :params {:x 180 :y 220}}
                                      {:command :close-path :params {}}])
            red     [{:fill-color "#ff0000" :fill-opacity 1}]
            assets  (into {[sid :rest] {:runs [{:content content :fills red}]}}
                          (map (fn [k] [[sid k] {:runs [{:content content :fills red}]
                                                 :center {:x (+ 170 (* 60 k)) :y 210}}]))
                          (range 3))
            L       (alottie/timeline->lottie tl objects assets)
            layer   (first (:layers L))
            comp    (some #(when (= (:refId layer) (:id %)) %) (:assets L))]
        (t/is (= 0 (:ty layer)) "a precomp")
        (t/is (= [4 4 4 4] (mapv :ty (:layers comp))) "three words and the rest, as vectors")
        (t/is (not-any? :p (:assets L)) "and no pictures")
        (t/is (close-all? [130 110 0] (get-in comp [:layers 1 :ks :a :k])) "the second word around its middle")
        (t/is (= "sh" (get-in comp [:layers 1 :shapes 0 :it 0 :ty])) "its outline")))
    (t/testing "Lottie: a unit blurs as a layer blur of its radius"
      (let [tl     (text-timeline board sid {:type :blur :start 0 :duration 600 :amount 8 :split :word :spread 1})
            square (path/from-plain [{:command :move-to :params {:x 160 :y 200}}
                                     {:command :line-to :params {:x 180 :y 200}}
                                     {:command :close-path :params {}}])
            L      (alottie/timeline->lottie tl objects {[sid 0] {:runs [{:content square :fills []}]
                                                                  :center {:x 170 :y 210}}})
            layer  (first (:layers L))
            unit   (-> (some #(when (= (:refId layer) (:id %)) %) (:assets L)) :layers first)
            blur   (get-in unit [:ef 0 :ef 0 :v])]
        (t/is (= "ADBE Gaussian Blur 2" (get-in unit [:ef 0 :mn])))
        (t/is (= 1 (:a blur)) "playing its keyframes")
        (t/is (mth/close? (alottie/lottie-blurriness 8) (get-in blur [:k 0 :s 0])) "from 8 px")))
    (t/testing "SVG: the vectors of the units, each turning around the middle of its box"
      (let [images {[sid :rest] {:markup "<path class=\"rest\"/>"}
                    [sid 0] {:markup "<path class=\"hi\"/>" :x 70 :y 110 :width 0 :height 0}
                    [sid 1] {:markup "<path class=\"you\"/>" :x 130 :y 110 :width 0 :height 0}}
            svg    (asvg/timeline->svg tl objects images)]
        (t/is (not (str/includes? svg "<image")))
        (t/is (str/includes? svg (str "<g class=\"penpot-unit-" sid "-1\"><g transform=\"translate(-100 -100)\" "
                                      "fill=\"none\"><path class=\"you\"/></g></g>")))
        (t/is (str/includes? svg "<g transform=\"translate(-100 -100)\" fill=\"none\"><path class=\"rest\"/></g>")
              "the rest at rest")
        (t/is (str/includes? svg "transform-origin: 130px 110px;"))
        (t/is (str/includes? (asvg/svg-appearance-css
                              (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                                  (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#ff0000"})
                                  (cta/add-keyframe sid {:time 1000 :property :fill-color :index 0 :value "#0000ff"}))
                              objects)
                             (str "[id=\"fills-" sid "\"] > :not(defs) {"))
              "its fills play on its text or the outlines of its units")))))

(t/deftest an-svg-blurs-the-units-of-a-text-as-the-canvas
  (let [{:keys [board text objects]} (board-and-text "Hi you there")
        sid    (:id text)
        tl     (text-timeline board sid {:type :blur :start 0 :duration 600 :amount 8 :split :word :spread 1})
        images (into {[sid :rest] {:markup "<path class=\"rest\"/>"}}
                     (map (fn [k] [[sid k] {:markup "<path/>" :x (+ 70 (* 60 k)) :y 110 :width 0 :height 0
                                            :box {:x (+ 50 (* 60 k)) :y 100 :width 40 :height 20}}]))
                     (range 3))
        svg    (asvg/timeline->svg tl objects images)]
    (t/is (str/includes? svg (str "<g class=\"" (asvg/unit-css-class sid 1) "\" filter=\"url(#"
                                  (asvg/svg-unit-blur-id sid 1) ")\">"))
          "each unit on a filter of its blur")
    (t/is (str/includes? svg (str "<filter id=\"" (asvg/svg-unit-blur-id sid 1) "\" x=\"")))
    (t/is (str/includes? svg "<feGaussianBlur stdDeviation=\"5.119\"><animate attributeName=\"stdDeviation\""))
    (t/is (not (str/includes? svg "blur(")) "no CSS blur")
    (t/is (str/includes? svg (str "  ." (asvg/unit-css-class sid 1) " { filter: none; }")) "none with reduced motion")))

(t/deftest export-sizes-take-what-people-type
  (t/is (= ["2" "3.5" "0.5" "0.125" "1"]
           (mapv cta/parse-export-size ["2" "3,5" "0.5x" "x0.125" " 1 X "])))
  (t/is (= ["w512" "w512" "h720" "h720" "w1920"]
           (mapv cta/parse-export-size ["512w" "w512" "720H" "h 720" "w1920"])))
  (t/testing "what names no size"
    (t/is (every? nil? (map cta/parse-export-size
                            [nil "" "abc" "0" "0x" "0.0001" "11" "0w" "9000h" "2xx" "-1"])))))

(t/deftest export-sizes-scale-the-board
  (t/is (= 3.5 (cta/export-size-scale "3.5" 400 200)))
  (t/is (= 2.0 (cta/export-size-scale "w800" 400 200)))
  (t/is (= 3.6 (cta/export-size-scale "h720" 400 200)))
  (t/is (= 1.0 (cta/export-size-scale "nonsense" 400 200)) "1 for what names no size")
  (t/is (= ["3.5x" "512w" "720h" "1x"] (mapv cta/export-size-label ["3.5" "w512" "h720" "1"]))))


;; BEFORE THE START

(defn- x-at
  [timeline sid time]
  (get-in (cta/values-at timeline time) [sid :x]))

(t/deftest cut-timeline-plays-as-the-timeline-does
  (let [sid  (uuid/next)
        tl   (fn [from to]
               (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                   (cta/add-keyframe sid (merge {:time -400 :property :x :value 0} from))
                   (cta/add-keyframe sid (merge {:time 600 :property :x :value 100 :easing :ease-in} to))
                   (cta/add-keyframe sid {:time 1500 :property :x :value -50})))]
    (doseq [[label from to] [["linear" {} {}]
                             ["a named curve" {:easing :ease-in-out} {}]
                             ["a curve that overshoots" {:easing {:type :bezier :curve [0.68 -0.6 0.32 1.6]}} {}]
                             ["a motion path" {:easing :ease-out :path-out 80} {:path-in -40}]
                             ["a hold" {:interpolation :step} {}]]]
      (let [tl  (tl from to)
            cut (cta/cut-timeline tl)
            kfs (get-in cut [:tracks sid :keyframes])]
        (t/is (= [0 600 1000] (mapv :time kfs)) (str label ": cut at the start and at the end"))
        (doseq [time (range 0 1001 25)]
          ;; within what the solver of the curves takes (see `cta/cubic-bezier`)
          (t/is (mth/close? (x-at tl sid time) (x-at cut sid time) 0.25)
                (str label " at " time)))))))

(t/deftest cut-timeline-cuts-a-spring-in-steps
  (let [sid (uuid/next)
        tl  (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                (cta/add-keyframe sid {:time -400 :property :x :value 0
                                       :easing {:type :spring :stiffness 170 :damping 26 :mass 1}})
                (cta/add-keyframe sid {:time 600 :property :x :value 100}))
        cut (cta/cut-timeline tl)
        kfs (get-in cut [:tracks sid :keyframes])]
    (t/is (= 0 (:time (first kfs))))
    (t/is (not-any? #(= :spring (:type (:easing %))) kfs) "linear steps")
    (doseq [time (range 0 1001 25)]
      (t/is (mth/close? (x-at tl sid time) (x-at cut sid time) 2) (str "at " time)))))

(t/deftest cut-timeline-keeps-what-a-property-holds
  (let [sid    (uuid/next)
        values (fn [kfs]
                 (let [tl (reduce #(cta/add-keyframe %1 sid %2)
                                  (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                                  kfs)]
                   (mapv (juxt :time :value) (get-in (cta/cut-timeline tl) [:tracks sid :keyframes]))))]
    (t/is (= [[0 100]] (values [{:time -800 :property :x :value 0} {:time -300 :property :x :value 100}]))
          "all before the start: the value it ends with")
    (t/is (= [[0 5]] (values [{:time 1200 :property :x :value 5} {:time 1500 :property :x :value 9}]))
          "all past the end: the value it starts with")
    (t/is (= [[0 0] [500 10]] (values [{:time 0 :property :x :value 0} {:time 500 :property :x :value 10}]))
          "within: as it is")))

(t/deftest timeline->css-starts-where-the-animation-is-at-0
  (let [shape (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                  (cta/add-keyframe sid {:time -500 :property :x :value 0 :easing :ease-in})
                  (cta/add-keyframe sid {:time 500 :property :x :value 100}))
        css   (acss/timeline->css tl {sid shape})
        at-0  (x-at tl sid 0)]
    (t/is (not (re-find #"-[0-9.]+%" css)) "no stop before the start")
    (let [[_ x] (re-find #"\n  0% \{[^}]*translate\(([-0-9.]+)px, 0px\)[^}]*cubic-bezier" css)]
      (t/is (some? x) "the start, eased as the rest of the segment")
      (t/is (mth/close? at-0 (d/parse-double x) 0.01) "where the animation is then"))
    (t/is (re-find #"50% \{[^}]*translate\(100px, 0px\)" css))))

(t/deftest timeline->lottie-starts-at-0
  (let [{:keys [board rect]} (board-and-rect)
        doc   (lottie-of board rect [{:time -500 :property :opacity :value 0 :easing :ease-out}
                                     {:time 500 :property :opacity :value 1}])
        times (->> (tree-seq coll? seq doc)
                   (filter map?)
                   (keep :t)
                   (filter number?))]
    (t/is (seq times))
    (t/is (every? #(>= % 0) times) "no keyframe before the start")))

(t/deftest loop-track-repeats-what-plays
  (let [sid    (uuid/next)
        tl     (-> (cta/make-timeline {:board-id (uuid/next) :duration 1000})
                   (cta/add-keyframe sid {:time -500 :property :x :value 0 :easing :ease-in-out})
                   (cta/add-keyframe sid {:time 500 :property :x :value 100})
                   (cta/add-keyframe sid {:time 900 :property :x :value 40}))
        looped (assoc tl :duration 3000 :tracks {sid (cta/loop-track (get-in tl [:tracks sid]) 1000)})]
    (t/is (every? #(<= 0 (:time %) 1000) (get-in looped [:tracks sid :keyframes])))
    (doseq [time (range 0 1000 50)]
      (t/is (mth/close? (x-at tl sid time) (x-at looped sid time) 0.25) (str "at " time))
      (t/is (mth/close? (x-at tl sid time) (x-at looped sid (+ 1000 time)) 0.25)
            (str "a period later, at " time)))))

(t/deftest a-clip-before-the-start-sounds-from-there
  (let [clip (audio-clip :start -300 :duration 1000)]
    (t/is (= [[0 300 700]] (plan (with-clips (mk-timeline) clip) 0 1000))
          "from the start, 300 ms into its file")
    (t/testing "on each round of a loop, from the start of the round"
      (let [tl (with-clips (assoc (mk-timeline) :playback :loop) clip)]
        (t/is (= [[100 300 200]] (plan tl 900 300)))))))

(t/deftest an-svg-resizes-a-path-on-its-outline
  ;; As the canvas resizes it: its points along its own sides, around its
  ;; pivot, its stroke as wide; not a scale of its group, which would
  ;; widen its stroke too.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        shape (path-shape {:strokes [{:stroke-color "#00ff00" :stroke-opacity 1 :stroke-width 4
                                      :stroke-style :solid :stroke-alignment :center}]})
        sid   (:id shape)
        w     (get-in shape [:selrect :width])
        left  (- (get-in shape [:selrect :x]) (/ w 2))
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :width :value w :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :width :value (* 2 w)}))
        track (get-in tl [:tracks sid])
        svg   (asvg/timeline->svg tl (svg-board-with board shape)
                                  {sid {:markup (str "<path d=\"" (:content shape) "\" data-penpot-outline=\"\" fill=\"#000000\"></path>")}})]
    (t/is (aexp/svg-outline-sized? shape track))
    (t/is (aexp/svg-outline-sized? (assoc shape :fills [{:fill-color-gradient {:type :linear}}]) track)
          "a gradient, laid over its box as it plays")
    (t/is (aexp/svg-outline-sized? (assoc-in shape [:strokes 0 :stroke-alignment] :outer) track)
          "an outer stroke, its mask over all it covers")
    (t/is (not (aexp/svg-outline-sized? (-> shape
                                            (assoc :fills [{:fill-color-gradient {:type :linear}}])
                                            (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 130 130) 30)))
                                        track))
          "not a gradient of a turned path, its pattern turned with it")
    (t/is (not (aexp/svg-outline-sized? (assoc shape :type :circle) track)))
    (t/is (str/includes? svg "<animate attributeName=\"d\"") "on its outline")
    (t/is (str/includes? svg "values=\"M110,110L150,110C160,120,160,140,150,150L110,110Z;")
          "from as it is")
    (t/is (str/includes? svg (str ";M" (acss/fmt left) ",110L")) "to twice as wide, around its middle")
    (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of its group")))

(t/deftest an-svg-resizes-a-turned-rectangle-on-its-outline
  ;; Drawn as a path in its own space, its turn the transform of the path.
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        rect  (assoc (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20 :r1 0 :r2 0 :r3 0 :r4 0
                                       :fills [{:fill-color "#ff0000" :fill-opacity 1}]})
                     :rotation 30)
        sid   (:id rect)
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/add-keyframe sid {:time 0 :property :width :value 40 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :width :value 80}))
        svg   (asvg/timeline->svg tl (svg-board-with board rect)
                                  {sid {:markup "<path d=\"M10,10 h40\" data-penpot-outline=\"\" fill=\"red\"></path>"}})]
    (t/is (not (aexp/svg-sized? rect (get-in tl [:tracks sid]))) "not on its element")
    (t/is (aexp/svg-outline-sized? rect (get-in tl [:tracks sid])))
    (t/is (str/includes? svg ";M-10,10L70,10") "twice as wide, around its middle")
    (t/is (not (re-find #"scale\(2, 1\)" svg)) "not a scale of its group")))


;; FOLLOW

(defn- follow-scene
  "A leader 20 by 20 at 100,100 and a follower 10 by 10 at 200,100, on
  no board (their keyframes count from the canvas)."
  []
  (let [leader   (cts/setup-shape {:type :rect :x 100 :y 100 :width 20 :height 20})
        follower (cts/setup-shape {:type :rect :x 200 :y 100 :width 10 :height 10})]
    {:leader (:id leader) :follower (:id follower)
     :objects {(:id leader) leader (:id follower) follower}}))

(defn- shown-at
  "The shape `id` of `objects` as `timeline` shows it at `time`."
  [timeline objects id time]
  (let [mods (get-in (ctaf/timeline->modif-tree timeline objects time) [id :modifiers])]
    (cond-> (get objects id)
      (some? mods) (-> (gsh/transform-shape mods) (merge (cta/appearance-changes mods))))))

(defn- centre-at
  [timeline objects id time]
  (let [c (grc/rect->center (:selrect (shown-at timeline objects id time)))]
    [(:x c) (:y c)]))

(defn- close-point?
  [[ex ey] [ax ay]]
  (and (mth/close? ex ax 0.01) (mth/close? ey ay 0.01)))

(t/deftest a-follow-reads-with-its-defaults
  (let [{:keys [leader follower]} (follow-scene)
        tl (cta/set-follow (mk-timeline) follower {:leader leader :delay 100})]
    (t/is (= {:leader leader :from :start :position true :rotation true :scale true :tilt true :opacity false :delay 100}
             (cta/follow-of tl follower)))
    (t/is (= {:leader leader :delay 100} (get-in tl [:tracks follower :follow])) "the defaults left out")
    (t/is (cta/valid-timeline? tl))
    (t/is (nil? (cta/follow-of (cta/set-follow tl follower nil) follower)))
    (t/is (not (contains? (:tracks (cta/set-follow tl follower nil)) follower)) "nothing left of its track")))

(t/deftest a-follower-moves-with-its-leader
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :x :value 100})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/set-follow follower {:leader leader}))]
    (t/is (close-point? [205 105] (centre-at tl objects follower 0)))
    (t/is (close-point? [255 105] (centre-at tl objects follower 500)))))

(t/deftest a-follower-follows-from-the-first-frame
  ;; the leader starts 200 left of where it rests: the follower does not
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :x :value -100})
               (cta/add-keyframe leader {:time 1000 :property :x :value 100})
               (cta/set-follow follower {:leader leader}))]
    (t/is (close-point? [205 105] (centre-at tl objects follower 0)) "where it rests")
    (t/is (close-point? [405 105] (centre-at tl objects follower 1000)))))

(t/deftest a-follower-turns-around-its-leader
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :rotation :value 0})
               (cta/add-keyframe leader {:time 1000 :property :rotation :value 90})
               (cta/set-follow follower {:leader leader}))]
    ;; (95, -5) from the pivot of the leader at 110,110, turned 90 degrees
    (t/is (close-point? [115 205] (centre-at tl objects follower 1000)))
    (t/is (mth/close? 90 (:rotation (shown-at tl objects follower 1000)) 0.01))
    (t/testing "without its rotation: only where the pivot goes"
      (let [tl (cta/set-follow tl follower {:leader leader :rotation false})]
        (t/is (close-point? [205 105] (centre-at tl objects follower 1000)))))))

(t/deftest a-follower-scales-around-its-leader
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :scale-x :value 1})
               (cta/add-keyframe leader {:time 1000 :property :scale-x :value 2})
               (cta/add-keyframe leader {:time 0 :property :scale-y :value 1})
               (cta/add-keyframe leader {:time 1000 :property :scale-y :value 2})
               (cta/set-follow follower {:leader leader}))]
    (t/is (close-point? [300 100] (centre-at tl objects follower 1000)))
    (t/is (mth/close? 20 (get-in (shown-at tl objects follower 1000) [:selrect :width]) 0.01))
    (t/testing "without its scale"
      (let [tl (cta/set-follow tl follower {:leader leader :scale false})]
        (t/is (close-point? [205 105] (centre-at tl objects follower 1000)))))))

(t/deftest a-follower-waits-its-delay
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :x :value 100})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/set-follow follower {:leader leader :delay 200}))]
    (t/is (close-point? [235 105] (centre-at tl objects follower 500)) "where the leader was at 300 ms")
    (t/is (close-point? [205 105] (centre-at tl objects follower 100)) "at rest before")))

(t/deftest a-follower-of-a-loop-waits-at-its-end
  ;; before its delay, it shows where the leader was at the end of the
  ;; loop before, so the loop goes on without a jump
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (assoc :playback :loop)
               (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/set-follow follower {:leader leader :delay 200}))]
    (t/is (close-point? [295 105] (centre-at tl objects follower 100)) "where the leader was at 900 ms")
    (t/is (close-point? [205 105] (centre-at (assoc tl :playback :once) objects follower 100))
          "played once, at rest")))

(t/deftest a-follower-takes-the-opacity-of-its-leader
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :opacity :value 1})
               (cta/add-keyframe leader {:time 1000 :property :opacity :value 0.5}))]
    (t/is (mth/close? 1 (:opacity (shown-at (cta/set-follow tl follower {:leader leader}) objects follower 1000) 1))
          "not by default")
    (t/is (mth/close? 0.5 (:opacity (shown-at (cta/set-follow tl follower {:leader leader :opacity true})
                                              objects follower 1000))))))

(t/deftest a-follower-takes-the-tilt-of-its-leader
  (let [{:keys [leader follower objects]} (follow-scene)
        objects (assoc-in objects [follower :rotate-y] 10)
        tl      (-> (mk-timeline)
                    (cta/add-keyframe leader {:time 0 :property :rotate-y :value 0 :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :rotate-y :value 60}))
        tilt    #(:rotate-y (shown-at %1 objects follower %2))]
    (t/is (mth/close? 70 (tilt (cta/set-follow tl follower {:leader leader}) 1000))
          "its own tilt and the change of the leader's")
    (t/is (mth/close? 40 (tilt (cta/set-follow tl follower {:leader leader :delay 500}) 1000))
          "a delay later")
    (t/is (mth/close? 10 (tilt (cta/set-follow tl follower {:leader leader :tilt false}) 1000))
          "not when it takes no tilt")
    (t/testing "baked for the exports"
      (let [baked (ctaf/bake-follows (cta/set-follow tl follower {:leader leader}) objects)]
        (t/is (mth/close? 70 (:value (peek (filterv #(= :rotate-y (:property %))
                                                    (get-in baked [:tracks follower :keyframes]))))))))))

(t/deftest follows-chain-and-cycles-play-none
  (let [{:keys [leader follower objects]} (follow-scene)
        third    (cts/setup-shape {:type :rect :x 300 :y 100 :width 10 :height 10})
        objects  (assoc objects (:id third) third)
        tl       (-> (mk-timeline)
                     (cta/add-keyframe leader {:time 0 :property :x :value 100})
                     (cta/add-keyframe leader {:time 1000 :property :x :value 200})
                     (cta/set-follow follower {:leader leader})
                     (cta/set-follow (:id third) {:leader follower}))]
    (t/is (close-point? [405 105] (centre-at tl objects (:id third) 1000)) "through the follower")
    (let [tl (cta/set-follow tl leader {:leader (:id third)})]
      (t/is (close-point? [205 105] (centre-at tl objects follower 1000)) "a cycle follows nothing")
      (t/is (close-point? [210 110] (centre-at tl objects leader 1000)) "and the leader still moves"))))

(t/deftest a-follow-plays-with-preset-animations-around
  ;; the timeline as it plays (`resolve-animations`) keeps a track that
  ;; only follows
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :x :value 100})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/add-animation leader {:type :fade :start 0 :duration 300})
               (cta/set-follow follower {:leader leader}))]
    (t/is (close-point? [305 105] (centre-at tl objects follower 1000)))))

(defn- plays-alike?
  "Whether `baked` shows the layer `id` of `objects` as `timeline` does
  at each of `times`, within a pixel, a degree and a hundredth."
  [timeline baked objects id times]
  (every? (fn [t]
            (let [a (shown-at timeline objects id t)
                  b (shown-at baked objects id t)
                  [ax ay] (centre-at timeline objects id t)
                  [bx by] (centre-at baked objects id t)]
              (and (mth/close? ax bx 0.5)
                   (mth/close? ay by 0.5)
                   (mth/close? (:rotation a 0) (:rotation b 0) 0.5)
                   (mth/close? (get-in a [:selrect :width]) (get-in b [:selrect :width]) 0.1)
                   (mth/close? (get-in a [:selrect :height]) (get-in b [:selrect :height]) 0.1)
                   (mth/close? (:opacity a 1) (:opacity b 1) 0.01))))
          times))

(defn- baked-property
  [baked id property]
  (filterv #(= property (:property %)) (get-in baked [:tracks id :keyframes])))

(t/deftest a-follow-bakes-into-keyframes-that-play-alike
  (let [{:keys [leader follower objects]} (follow-scene)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe leader {:time 0 :property :rotation :value 0 :easing :ease-in-out})
                  (cta/add-keyframe leader {:time 1000 :property :rotation :value 270})
                  (cta/add-keyframe follower {:time 0 :property :y :value 100})
                  (cta/add-keyframe follower {:time 1000 :property :y :value 140})
                  (cta/set-follow follower {:leader leader :delay 150}))
        baked (ctaf/bake-follows tl objects)]
    (t/is (nil? (get-in baked [:tracks follower :follow])) "no follow left")
    (t/is (cta/valid-timeline? baked))
    (t/is (= (get-in tl [:tracks leader]) (get-in baked [:tracks leader])) "the leader as it was")
    (t/is (plays-alike? tl baked objects follower (range 0 1001 25)))
    (t/is (< 180 (:value (peek (baked-property baked follower :rotation)))) "it turns on past 180")))

(t/deftest a-linear-follow-bakes-to-few-keyframes
  (let [{:keys [leader follower objects]} (follow-scene)
        tl    (-> (mk-timeline)
                  (assoc :duration 10000)
                  (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
                  (cta/add-keyframe leader {:time 10000 :property :x :value 900})
                  (cta/set-follow follower {:leader leader}))
        baked (ctaf/bake-follows tl objects)]
    (t/is (<= (count (baked-property baked follower :x)) 3))
    (t/is (empty? (baked-property baked follower :y)) "nothing that stays where it rests")
    (t/is (empty? (baked-property baked follower :rotation)))
    (t/is (plays-alike? tl baked objects follower [0 2500 5000 9999 10000]))))

(t/deftest a-follow-bakes-its-scale-and-opacity
  (let [{:keys [leader follower objects]} (follow-scene)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe leader {:time 0 :property :scale-x :value 1})
                  (cta/add-keyframe leader {:time 1000 :property :scale-x :value 2})
                  (cta/add-keyframe leader {:time 0 :property :scale-y :value 1})
                  (cta/add-keyframe leader {:time 1000 :property :scale-y :value 2})
                  (cta/add-keyframe leader {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe leader {:time 1000 :property :opacity :value 0.4})
                  (cta/set-follow follower {:leader leader :opacity true}))
        baked (ctaf/bake-follows tl objects)]
    (t/is (seq (baked-property baked follower :scale-x)))
    (t/is (seq (baked-property baked follower :opacity)))
    (t/is (plays-alike? tl baked objects follower (range 0 1001 100)))))

(t/deftest a-chain-of-follows-bakes-through
  (let [{:keys [leader follower objects]} (follow-scene)
        third   (cts/setup-shape {:type :rect :x 300 :y 100 :width 10 :height 10})
        objects (assoc objects (:id third) third)
        tl      (-> (mk-timeline)
                    (cta/add-keyframe leader {:time 0 :property :rotation :value 0})
                    (cta/add-keyframe leader {:time 1000 :property :rotation :value 90})
                    (cta/set-follow follower {:leader leader :delay 100})
                    (cta/set-follow (:id third) {:leader follower :delay 100}))
        baked   (ctaf/bake-follows tl objects)]
    (t/is (plays-alike? tl baked objects (:id third) (range 0 1001 50)))
    (t/is (not-any? :follow (vals (:tracks baked))))))

(t/deftest a-timeline-without-follows-bakes-to-itself
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :x :value 100})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200}))]
    (t/is (identical? tl (ctaf/bake-follows tl objects)))
    (t/testing "a cycle bakes to no follow"
      (let [tl (-> tl
                   (cta/set-follow follower {:leader leader})
                   (cta/set-follow leader {:leader follower}))]
        (t/is (not-any? :follow (vals (:tracks (ctaf/bake-follows tl objects)))))))))

(defn- turned-limb
  "A limb 20 by 100 at 0,0, turned 30 degrees around its middle (10,50):
  its bottom end, the middle of the bottom of its box as it lies, is at
  (10 - 50 sin 30, 50 + 50 cos 30)."
  []
  (-> (cts/setup-shape {:type :rect :x 0 :y 0 :width 20 :height 100})
      (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 10 50) 30))))

(def ^:private limb-end
  [(- 10 (* 50 (mth/sin (mth/radians 30)))) (+ 50 (* 50 (mth/cos (mth/radians 30))))])

(t/deftest the-pivot-of-a-turned-shape-turns-with-it
  (let [limb (turned-limb)
        end  (cta/origin-point limb {:x 0.5 :y 1})]
    (t/is (close-point? limb-end [(:x end) (:y end)]) "on the shape as it lies")
    (t/is (close-point? [10 100] (let [p (cta/box-point limb {:x 0.5 :y 1})] [(:x p) (:y p)]))
          "on its box before it turns")
    (t/is (= (aexp/pivot-offset limb {:x 0.5 :y 1})
             [(- (:x end) (get-in limb [:selrect :x])) (- (:y end) (get-in limb [:selrect :y]))])
          "where the exports turn it")))

(t/deftest a-turned-shape-turns-around-its-pivot-as-it-lies
  (let [limb   (turned-limb)
        sid    (:id limb)
        tl     (-> (mk-timeline)
                   (cta/set-track-origin sid 0.5 1)
                   (cta/add-keyframe sid {:time 0 :property :rotation :value 30})
                   (cta/add-keyframe sid {:time 1000 :property :rotation :value 60}))
        mods   (get-in (ctaf/timeline->modif-tree tl {sid limb} 1000) [sid :modifiers])
        limb'  (gsh/transform-shape limb mods)
        end    (cta/origin-point limb' {:x 0.5 :y 1})]
    (t/is (mth/close? 60.0 (double (:rotation limb')) 0.01))
    (t/is (close-point? limb-end [(:x end) (:y end)]) "its end stays where it was")))

(t/deftest a-layer-follows-a-turned-leader-around-its-pivot
  (let [limb    (turned-limb)
        dot     (cts/setup-shape {:type :rect :x 95 :y 45 :width 10 :height 10})
        objects {(:id limb) limb (:id dot) dot}
        tl      (-> (mk-timeline)
                    (cta/set-track-origin (:id limb) 0.5 1)
                    (cta/add-keyframe (:id limb) {:time 0 :property :rotation :value 30})
                    (cta/add-keyframe (:id limb) {:time 1000 :property :rotation :value 120})
                    (cta/set-follow (:id dot) {:leader (:id limb)}))
        [ex ey] limb-end
        ;; the dot's centre (100,50) turned 90 degrees around the end
        turned  [(- ex (- 50 ey)) (+ ey (- 100 ex))]]
    (t/is (close-point? turned (centre-at tl objects (:id dot) 1000)))))

(defn- popping-leader
  "The follow scene with the leader scaling from half its size to its
  own in 1 s, as the pop preset does, and the follower following it from
  `from`."
  [from]
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :scale-x :value 0.5 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :scale-x :value 1})
               (cta/add-keyframe leader {:time 0 :property :scale-y :value 0.5 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :scale-y :value 1})
               (cta/set-follow follower (cond-> {:leader leader} (some? from) (assoc :from from))))]
    {:tl tl :objects objects :follower follower}))

(t/deftest a-follow-reads-where-it-counts-from
  (let [{:keys [tl follower]} (popping-leader nil)]
    (t/is (= :start (:from (cta/follow-of tl follower))) "the first frame by default")
    (t/is (not (contains? (get-in tl [:tracks follower :follow]) :from)) "left out"))
  (let [{:keys [tl follower]} (popping-leader :rest)]
    (t/is (= :rest (:from (cta/follow-of tl follower))))
    (t/is (cta/valid-timeline? tl))))

(t/deftest a-follower-from-rest-takes-what-its-leader-is-from-rest
  ;; as a layer of a group: at half the size at first, its own at the end
  (let [{:keys [tl objects follower]} (popping-leader :rest)
        width #(get-in (shown-at tl objects follower %) [:selrect :width])]
    (t/is (mth/close? 5 (width 0) 0.01))
    (t/is (close-point? [157.5 107.5] (centre-at tl objects follower 0)) "half way to the leader's pivot")
    (t/is (mth/close? 10 (width 1000) 0.01) "its own size at the end")
    (t/is (close-point? [205 105] (centre-at tl objects follower 1000)) "where it rests"))
  (t/testing "from the first frame it grows on to twice its size"
    (let [{:keys [tl objects follower]} (popping-leader nil)]
      (t/is (mth/close? 10 (get-in (shown-at tl objects follower 0) [:selrect :width]) 0.01))
      (t/is (mth/close? 20 (get-in (shown-at tl objects follower 1000) [:selrect :width]) 0.01)))))

(t/deftest a-follow-from-rest-bakes-alike
  (let [{:keys [tl objects follower]} (popping-leader :rest)
        baked (ctaf/bake-follows tl objects)]
    (t/is (nil? (get-in baked [:tracks follower :follow])))
    (t/is (plays-alike? tl baked objects follower (range 0 1001 50)))))

(t/deftest a-follower-of-a-loop-holds-at-its-end
  ;; the end of a loop is where it is a moment before, not its start
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (assoc :playback :loop)
               (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/set-follow follower {:leader leader}))
        [x1] (centre-at tl objects follower 999)
        [x2] (centre-at tl objects follower 1000)]
    (t/is (mth/close? x1 x2 0.2))
    (t/is (mth/close? 305 x2 0.01))
    (t/testing "the baked loop ends there too"
      (let [baked (ctaf/bake-follows tl objects)]
        (t/is (mth/close? 300 (:value (peek (baked-property baked follower :x))) 0.3))))))

(t/deftest a-stretching-turned-leader-scales-its-follower-evenly
  ;; a leader turned 45 degrees stretches along its own x: that turns
  ;; nothing, and the follower scales by the stretch of the area
  (let [{:keys [follower objects]} (follow-scene)
        leader  (-> (cts/setup-shape {:type :rect :x 100 :y 100 :width 20 :height 20})
                    (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 110 110) 45)))
        objects (assoc objects (:id leader) leader)
        tl      (-> (mk-timeline)
                    (cta/add-keyframe (:id leader) {:time 0 :property :scale-x :value 1 :easing :linear})
                    (cta/add-keyframe (:id leader) {:time 1000 :property :scale-x :value 2})
                    (cta/set-follow follower {:leader (:id leader)}))
        shown   (shown-at tl objects follower 1000)]
    (t/is (mth/close? 0 (:rotation shown 0) 0.01) "no turn")
    (t/is (mth/close? (* 10 (mth/sqrt 2)) (get-in shown [:selrect :width]) 0.01))
    (t/is (mth/close? (* 10 (mth/sqrt 2)) (get-in shown [:selrect :height]) 0.01))))

(t/deftest a-turned-follower-bakes-as-it-plays
  ;; a follower turned 90 degrees and a leader stretching along x: the
  ;; bake scales it as the canvas does, evenly
  (let [{:keys [leader objects]} (follow-scene)
        follower (-> (cts/setup-shape {:type :rect :x 200 :y 100 :width 10 :height 20})
                     (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 205 110) 90)))
        objects  (assoc objects (:id follower) follower)
        tl       (-> (mk-timeline)
                     (cta/add-keyframe leader {:time 0 :property :scale-x :value 1 :easing :linear})
                     (cta/add-keyframe leader {:time 1000 :property :scale-x :value 2})
                     (cta/set-follow (:id follower) {:leader leader}))
        baked    (ctaf/bake-follows tl objects)]
    (t/is (plays-alike? tl baked objects (:id follower) (range 0 1001 100)))))

(t/deftest a-leader-popping-in-from-nothing-is-followed-from-rest
  ;; its first frame holds no change to count from: its follower takes
  ;; it from where it rests, as with `:from :rest`
  (doseq [from [0 0.005]]
    (let [{:keys [leader follower objects]} (follow-scene)
          tl    (-> (mk-timeline)
                    (cta/add-keyframe leader {:time 0 :property :scale-x :value from :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :scale-x :value 1})
                    (cta/add-keyframe leader {:time 0 :property :scale-y :value from :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :scale-y :value 1})
                    (cta/set-follow follower {:leader leader}))
          width #(get-in (shown-at tl objects follower %) [:selrect :width])]
      (t/is (mth/close? 10 (width 1000) 0.01) (str "its own size at the end, from " from))
      (t/is (close-point? [205 105] (centre-at tl objects follower 1000))))))

(t/deftest a-mirroring-leader-turns-its-follower-on
  ;; a leader turning 90 degrees while it flips (scale-x 1 to -1) turns
  ;; its follower to the end, with no jump on the last frame
  (let [{:keys [leader follower objects]} (follow-scene)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe leader {:time 0 :property :rotation :value 0 :easing :linear})
                  (cta/add-keyframe leader {:time 1000 :property :rotation :value 90})
                  (cta/add-keyframe leader {:time 0 :property :scale-x :value 1 :easing :linear})
                  (cta/add-keyframe leader {:time 1000 :property :scale-x :value -1})
                  (cta/set-follow follower {:leader leader}))
        turn  #(:rotation (shown-at tl objects follower %) 0)
        [x1 y1] (centre-at tl objects follower 999)
        [x2 y2] (centre-at tl objects follower 1000)]
    (t/is (mth/close? (turn 999) (turn 1000) 1))
    (t/is (and (mth/close? x1 x2 1) (mth/close? y1 y2 1)))
    ;; at 500 the follower has no size, so no turn to compare
    (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower [0 250 480 520 750 999 1000]))))

(t/deftest a-mirrored-leader-turns-its-follower-from-rest
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (cta/add-keyframe leader {:time 0 :property :scale-x :value -1})
               (cta/add-keyframe leader {:time 1000 :property :scale-x :value -1})
               (cta/add-keyframe leader {:time 0 :property :rotation :value 0 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :rotation :value 90})
               (cta/set-follow follower {:leader leader :from :rest}))]
    (t/is (mth/close? 90 (:rotation (shown-at tl objects follower 1000)) 0.5))
    (t/is (mth/close? 45 (:rotation (shown-at tl objects follower 500)) 0.5))
    (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower [0 500 1000]))))

(t/deftest a-leader-popping-in-along-one-axis-is-followed-at-its-place
  ;; squashed flat along x at first: its scale counts from rest, its
  ;; place and turn from that first frame
  (doseq [[sx sy] [[0.001 1] [1 0.004]]]
    (let [{:keys [leader follower objects]} (follow-scene)
          tl    (-> (mk-timeline)
                    (cta/add-keyframe leader {:time 0 :property :scale-x :value sx :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :scale-x :value 1})
                    (cta/add-keyframe leader {:time 0 :property :scale-y :value sy :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :scale-y :value 1})
                    (cta/set-follow follower {:leader leader}))
          width #(get-in (shown-at tl objects follower %) [:selrect :width])]
      (t/is (mth/close? 10 (width 1000) 0.01) (str "its own size at the end, from " [sx sy]))
      (t/is (close-point? [205 105] (centre-at tl objects follower 1000))))))

(t/deftest a-follow-reads-the-objects-it-plays-with
  ;; the same timeline with the leader resting elsewhere: its first
  ;; frame moves it by another amount, which the follower takes
  (let [{:keys [leader follower objects]} (follow-scene)
        tl      (-> (mk-timeline)
                    (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
                    (cta/add-keyframe leader {:time 1000 :property :x :value 200})
                    (cta/set-follow follower {:leader leader}))
        elsewhere (update objects leader #(gsh/transform-shape % (ctm/move-modifiers (gpt/point -50 0))))]
    (t/is (close-point? [305 105] (centre-at tl objects follower 1000)))
    (t/is (close-point? [305 105] (centre-at tl elsewhere follower 1000))
          "100 on from its first frame, wherever it rests")
    (t/is (close-point? [355 105] (centre-at (cta/set-follow tl follower {:leader leader :from :rest})
                                             elsewhere follower 1000))
          "150 from where it rests")))


(t/deftest playback-goes-back-on-the-way-back-of-ping-pong
  (let [tl (cta/make-timeline {:board-id (uuid/next) :duration 1000 :playback :ping-pong})]
    (t/is (= [false false true true false] (mapv #(cta/playback-back? tl %) [0 1000 1001 1999 2000])))
    (t/is (not (cta/playback-back? (assoc tl :playback :loop) 1500)) "only ping-pong goes back")
    (t/is (cta/playback-back? (assoc tl :clock-speed 2) 600) "on the clock of a copy")))

(defn- back-centre-at
  "`centre-at` on the way back of ping-pong."
  [timeline objects id time]
  (let [mods  (get-in (ctaf/timeline->modif-tree timeline objects time :back? true) [id :modifiers])
        shape (cond-> (get objects id) (some? mods) (gsh/transform-shape mods))
        c     (grc/rect->center (:selrect shape))]
    [(:x c) (:y c)]))

(t/deftest a-follower-of-ping-pong-lags-on-the-way-back-too
  ;; the delay counts in the time played: on the way back the follower
  ;; is where the leader was a moment before, on its way back or there
  (let [{:keys [leader follower objects]} (follow-scene)
        tl (-> (mk-timeline)
               (assoc :playback :ping-pong)
               (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
               (cta/add-keyframe leader {:time 1000 :property :x :value 200})
               (cta/set-follow follower {:leader leader :delay 200}))]
    (t/is (close-point? [235 105] (centre-at tl objects follower 500)) "there: where the leader was at 300 ms")
    (t/is (close-point? [275 105] (back-centre-at tl objects follower 500))
          "back: where it was at 700 ms, on its way back")
    (t/is (close-point? [295 105] (back-centre-at tl objects follower 900))
          "past the turn: where it was at 900 ms, on its way there")
    (t/is (close-point? [215 105] (centre-at tl objects follower 100))
          "there again: where it was at 100 ms, on its way back")
    (t/is (close-point? [285 105] (back-centre-at (assoc tl :playback :loop) objects follower 1000))
          "a loop has no way back: where the leader was at 800 ms")))

(t/deftest a-follow-of-ping-pong-bakes-into-a-loop-there-and-back
  (let [{:keys [leader follower objects]} (follow-scene)
        other (cts/setup-shape {:type :rect :x 300 :y 300 :width 10 :height 10})
        objects (assoc objects (:id other) other)
        tl    (-> (mk-timeline)
                  (assoc :playback :ping-pong)
                  (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :ease-in-out})
                  (cta/add-keyframe leader {:time 1000 :property :x :value 200})
                  (cta/add-animation (:id other) {:type :fade :start 0 :duration 300})
                  (cta/set-follow follower {:leader leader :delay 200}))
        baked (ctaf/bake-follows tl objects)
        shown (fn [id u]
                (if (> u 1000)
                  (back-centre-at tl objects id (- 2000 u))
                  (centre-at tl objects id u)))]
    (t/is (= [:loop 2000] [(cta/playback-mode baked) (:duration baked)]) "there and back as one loop")
    (t/is (cta/valid-timeline? baked))
    (t/is (nil? (get-in baked [:tracks follower :follow])) "no follow left")
    (doseq [u (range 0 2001 50)]
      (let [[ex ey] (shown follower u)
            [bx by] (centre-at baked objects follower u)
            [lx ly] (shown leader u)
            [kx ky] (centre-at baked objects leader u)]
        (t/is (and (mth/close? ex bx 0.5) (mth/close? ey by 0.5)) (str "the follower at " u))
        (t/is (and (mth/close? lx kx 0.5) (mth/close? ly ky 0.5)) (str "the leader at " u))))
    (let [opacity #(:opacity (shown-at %1 objects (:id other) %2) 1)]
      (t/is (< (opacity tl 50) 0.9))
      (t/is (mth/close? (opacity tl 50) (opacity baked 1950) 0.02) "a preset plays back too"))
    (let [still (update-in tl [:tracks follower] dissoc :follow)]
      (t/is (identical? still (ctaf/bake-follows still objects)) "without follows it stays ping-pong"))))

;; --- Following through groups ----------------------------------------------

(defn- carried-scene
  "A board 400 by 300 with a group 60 by 60 at 60,60 holding the leader 20
  by 20 at 100,100 and a rect 10 by 10 at 60,60, the follower 10 by 10 at
  200,100 beside the group, and a timeline of the board."
  []
  (let [board    (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        group    (cts/setup-shape {:type :group :x 60 :y 60 :width 60 :height 60})
        leader   (cts/setup-shape {:type :rect :x 100 :y 100 :width 20 :height 20})
        other    (cts/setup-shape {:type :rect :x 60 :y 60 :width 10 :height 10})
        follower (cts/setup-shape {:type :rect :x 200 :y 100 :width 10 :height 10})]
    {:board (:id board) :group (:id group) :leader (:id leader) :other (:id other) :follower (:id follower)
     :objects (in-board board [group follower] {(:id group) [leader other]})
     :tl (cta/make-timeline {:board-id (:id board) :duration 1000})}))

(defn- moved-x
  "`timeline` with the layer `id` moved `dx` in X through its duration,
  from `x` where it rests."
  [timeline id x dx]
  (-> timeline
      (cta/add-keyframe id {:time 0 :property :x :value x :easing :linear})
      (cta/add-keyframe id {:time 1000 :property :x :value (+ x dx)})))

(t/deftest a-follower-takes-the-motion-of-the-group-of-its-leader
  (let [{:keys [group leader follower objects tl]} (carried-scene)
        tl (-> (moved-x tl group 60 100)
               (cta/set-follow follower {:leader leader}))]
    (t/is (= [group] (ctaf/carriers tl objects leader follower)))
    (t/is (close-point? [205 105] (centre-at tl objects follower 0)))
    (t/is (close-point? [255 105] (centre-at tl objects follower 500)) "as the group carries the leader")
    (t/is (close-point? [305 105] (centre-at tl objects follower 1000)))
    (t/testing "from where it rests"
      (let [tl (cta/set-follow tl follower {:leader leader :from :rest})]
        (t/is (close-point? [305 105] (centre-at tl objects follower 1000)))))
    (t/testing "a delay later"
      (let [tl (cta/set-follow tl follower {:leader leader :delay 200})]
        (t/is (close-point? [235 105] (centre-at tl objects follower 500)) "where the group had it at 300 ms")))
    (t/testing "baked for the exports"
      (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower (range 0 1001 100))))))

(t/deftest a-follower-turns-with-the-group-of-its-leader
  ;; the group turns 90 degrees around its middle, 90,90: the leader's
  ;; pivot, 20,20 from it, goes to 70,110
  (let [{:keys [group leader follower objects tl]} (carried-scene)
        tl (-> tl
               (cta/add-keyframe group {:time 0 :property :rotation :value 0 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :rotation :value 90})
               (cta/set-follow follower {:leader leader}))]
    (t/is (close-point? [75 205] (centre-at tl objects follower 1000)) "around the group's pivot")
    (t/is (mth/close? 90 (:rotation (shown-at tl objects follower 1000)) 0.01))
    (t/testing "without its rotation: only where the leader's pivot goes"
      (let [tl (cta/set-follow tl follower {:leader leader :rotation false})]
        (t/is (close-point? [165 105] (centre-at tl objects follower 1000)))))
    (t/testing "baked for the exports"
      (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower (range 0 1001 100))))))

(t/deftest a-follower-in-the-group-of-its-leader-moves-once
  ;; the group moves it already: it takes only what the leader does in it
  (let [{:keys [board group leader objects tl]} (carried-scene)
        inside  (cts/setup-shape {:type :rect :x 60 :y 100 :width 10 :height 10})
        objects (-> objects
                    (assoc (:id inside) (assoc inside :parent-id group :frame-id board))
                    (update-in [group :shapes] conj (:id inside)))
        tl      (-> (moved-x tl group 60 100)
                    (moved-x leader 100 50)
                    (cta/set-follow (:id inside) {:leader leader}))]
    (t/is (= [] (ctaf/carriers tl objects leader (:id inside))))
    (t/is (close-point? [115 105] (centre-at tl objects (:id inside) 1000)) "its own move, the leader's 50")))

(t/deftest a-follower-in-another-group-takes-the-leader-s-group-only
  (let [{:keys [board group leader follower objects tl]} (carried-scene)
        holder  (assoc (cts/setup-shape {:type :group :x 200 :y 100 :width 10 :height 10})
                       :parent-id board :frame-id board :shapes [follower])
        objects (-> objects
                    (assoc (:id holder) holder)
                    (assoc-in [follower :parent-id] (:id holder))
                    (update-in [board :shapes] (fn [ids] (conj (filterv #(not= follower %) ids) (:id holder)))))
        tl      (-> tl
                    (moved-x group 60 100)
                    (cta/add-keyframe (:id holder) {:time 0 :property :y :value 100 :easing :linear})
                    (cta/add-keyframe (:id holder) {:time 1000 :property :y :value 130})
                    (cta/set-follow follower {:leader leader}))]
    (t/is (= [group] (ctaf/carriers tl objects leader follower)))
    (t/is (close-point? [305 105] (centre-at tl objects follower 1000))
          "the group of the leader; its own group moves it on top, on the canvas")))

(t/deftest a-follower-takes-groups-in-groups
  (let [{:keys [board group leader follower objects tl]} (carried-scene)
        outer   (assoc (cts/setup-shape {:type :group :x 60 :y 60 :width 60 :height 60})
                       :parent-id board :frame-id board :shapes [group])
        objects (-> objects
                    (assoc (:id outer) outer)
                    (assoc-in [group :parent-id] (:id outer))
                    (update-in [board :shapes] (fn [ids] (mapv #(if (= group %) (:id outer) %) ids))))
        tl      (-> (moved-x tl group 60 100)
                    (cta/add-keyframe (:id outer) {:time 0 :property :y :value 60 :easing :linear})
                    (cta/add-keyframe (:id outer) {:time 1000 :property :y :value 110})
                    (cta/set-follow follower {:leader leader}))]
    (t/is (= [group (:id outer)] (ctaf/carriers tl objects leader follower)) "nearest first")
    (t/is (close-point? [305 155] (centre-at tl objects follower 1000)))))

(t/deftest a-follower-fades-and-tilts-with-the-group-of-its-leader
  (let [{:keys [group leader follower objects tl]} (carried-scene)
        tl (-> tl
               (cta/add-keyframe group {:time 0 :property :opacity :value 1 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :opacity :value 0.5})
               (cta/add-keyframe group {:time 0 :property :rotate-x :value 0 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :rotate-x :value 30}))]
    (t/is (mth/close? 0.5 (:opacity (shown-at (cta/set-follow tl follower {:leader leader :opacity true})
                                              objects follower 1000)))
          "as the canvas fades the leader")
    (t/is (mth/close? 1 (:opacity (shown-at (cta/set-follow tl follower {:leader leader}) objects follower 1000) 1))
          "not without its opacity")
    (t/is (mth/close? 30 (:rotate-x (shown-at (cta/set-follow tl follower {:leader leader}) objects follower 1000)))
          "the group's tilt")
    (t/testing "a group that rests faded fades it only as it plays"
      (let [objects (assoc-in objects [group :opacity] 0.8)
            tl      (-> tl
                        (update-in [:tracks group :keyframes] (partial filterv #(not= :opacity (:property %))))
                        (cta/set-follow follower {:leader leader :opacity true}))]
        (t/is (mth/close? 1 (:opacity (shown-at tl objects follower 1000) 1)))))))

(t/deftest a-follow-through-a-group-that-follows-back-plays-none
  ;; the group of the leader follows the follower: neither plays its follow
  (let [{:keys [group leader follower objects tl]} (carried-scene)
        tl (-> (moved-x tl leader 100 50)
               (cta/set-follow follower {:leader leader})
               (cta/set-follow group {:leader follower}))]
    (t/is (empty? (ctaf/followers tl objects)))
    (t/is (close-point? [205 105] (centre-at tl objects follower 1000)) "no follow, and no endless loop")
    (t/is (not (cltl/can-follow? objects (update tl :tracks dissoc follower) follower leader))
          "nor offered")
    (t/is (cltl/can-follow? objects (update tl :tracks dissoc group) follower leader)
          "while the group follows none")))

(defn- box-pivot-at
  "Where the group `id` turns as the canvas shows it at `time`, boxed around
  the layers in it as they play (see `cltl/shown-shapes`)."
  [timeline objects id time]
  (let [shown (get (cltl/shown-shapes {(:board-id timeline) timeline} objects time) id (get objects id))]
    (cta/pivot-point timeline shown)))

(t/deftest a-follower-of-a-group-goes-where-its-layers-take-it
  (let [{:keys [group leader other follower objects tl]} (carried-scene)
        tl (-> (moved-x tl leader 100 100)
               (moved-x other 60 100)
               (cta/set-follow follower {:leader group}))]
    (t/is (= [leader other] (ctaf/inner-layers tl objects group)))
    (t/is (ctaf/carried? tl objects follower group))
    (t/is (close-point? [255 105] (centre-at tl objects follower 500)))
    (t/is (close-point? [305 105] (centre-at tl objects follower 1000)))
    (t/testing "baked for the exports"
      (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower (range 0 1001 100))))))

(t/deftest a-follower-of-a-group-takes-no-growth-of-its-box
  ;; its layers move apart: the box grows around the same middle
  (let [{:keys [group leader other follower objects tl]} (carried-scene)
        tl (-> (moved-x tl leader 100 50)
               (moved-x other 60 -50)
               (cta/set-follow follower {:leader group}))]
    (t/is (close-point? [205 105] (centre-at tl objects follower 1000)))
    (t/is (mth/close? 10 (get-in (shown-at tl objects follower 1000) [:selrect :width]) 0.01) "nor scales")
    (t/testing "with its pivot at its top left corner"
      (let [tl (cta/set-track-origin tl group 0 0)]
        (t/is (close-point? [155 105] (centre-at tl objects follower 1000)) "the corner goes 50 left")))))

(t/deftest a-follower-of-a-turning-group-follows-its-box
  ;; the group turns 90 degrees itself and a layer in it moves: the
  ;; follower goes where the canvas shows the pivot of its box
  (let [{:keys [group leader follower objects tl]} (carried-scene)
        tl (-> (moved-x tl leader 100 100)
               (cta/add-keyframe group {:time 0 :property :rotation :value 0 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :rotation :value 90})
               (cta/set-follow follower {:leader group :rotation false}))
        [x0 y0] (centre-at tl objects follower 0)
        p0      (box-pivot-at tl objects group 0)]
    (doseq [t [250 500 1000]]
      (let [[x y] (centre-at tl objects follower t)
            p     (box-pivot-at tl objects group t)]
        (t/is (close-point? [(- (:x p) (:x p0)) (- (:y p) (:y p0))] [(- x x0) (- y y0)])
              (str "at " t))))
    (t/testing "baked for the exports"
      (t/is (plays-alike? tl (ctaf/bake-follows tl objects) objects follower (range 0 1001 100))))))

(t/deftest a-follower-of-a-masked-group-follows-its-mask
  (let [{:keys [group leader other follower objects tl]} (carried-scene)
        ;; the leader, its first layer, masks it: its box is the mask's
        objects (update objects group merge {:masked-group true :x 100 :y 100 :width 20 :height 20
                                             :selrect (grc/make-rect 100 100 20 20)
                                             :points (grc/rect->points (grc/make-rect 100 100 20 20))})
        tl      (cta/set-follow tl follower {:leader group})]
    (t/is (close-point? [305 105] (centre-at (moved-x tl leader 100 100) objects follower 1000)) "the mask moves")
    (t/is (close-point? [205 105] (centre-at (moved-x tl other 60 100) objects follower 1000)) "another layer")))

(t/deftest a-follower-of-a-group-follows-its-groups-in-it
  (let [{:keys [board group leader follower objects tl]} (carried-scene)
        inner   (assoc (cts/setup-shape {:type :group :x 100 :y 100 :width 20 :height 20})
                       :parent-id group :frame-id board :shapes [leader])
        objects (-> objects
                    (assoc (:id inner) inner)
                    (assoc-in [leader :parent-id] (:id inner))
                    (update-in [group :shapes] (fn [ids] (mapv #(if (= leader %) (:id inner) %) ids))))
        ;; the inner group goes 100 right: the box spans 60 to 220
        tl      (-> (moved-x tl (:id inner) 100 100)
                    (cta/set-follow follower {:leader group}))]
    (t/is (close-point? [255 105] (centre-at tl objects follower 1000)))))

(t/deftest a-follower-of-a-board-or-a-still-group-takes-its-own-animation
  (let [{:keys [board group leader follower objects tl]} (carried-scene)
        card    (assoc (cts/setup-shape {:type :frame :x 250 :y 150 :width 40 :height 40})
                       :parent-id board :frame-id board)
        inside  (assoc (cts/setup-shape {:type :rect :x 260 :y 160 :width 10 :height 10})
                       :parent-id (:id card) :frame-id (:id card))
        objects (-> objects
                    (assoc (:id card) (assoc card :shapes [(:id inside)]) (:id inside) inside)
                    (update-in [board :shapes] conj (:id card)))
        tl      (-> (moved-x tl (:id inside) 260 100)
                    (cta/set-follow follower {:leader (:id card)}))]
    (t/is (nil? (ctaf/inner-layers tl objects (:id card))) "a board keeps its box")
    (t/is (close-point? [205 105] (centre-at tl objects follower 1000)))
    (t/testing "a group whose layers do not play"
      (t/is (= [] (ctaf/inner-layers tl objects group)))
      (t/is (not (ctaf/carried? tl objects follower group)))
      (t/is (not (ctaf/carried? tl objects follower leader))))))

(t/deftest a-follow-of-a-group-a-layer-in-it-follows-back-plays-none
  (let [{:keys [group other follower objects tl]} (carried-scene)
        tl (-> (cta/set-follow tl follower {:leader group})
               (cta/set-follow other {:leader follower}))]
    (t/is (empty? (ctaf/followers tl objects)))
    (t/is (close-point? [205 105] (centre-at tl objects follower 1000)) "no follow, and no endless loop")
    (t/is (not (cltl/can-follow? objects (update tl :tracks dissoc follower) follower group)) "nor offered")))

;; --- Reaching a goal (two-bone IK) -----------------------------------------

(defn- add-arm
  "`scene` (`{:objects :tl}`) with an arm in the board `:board`, labelled
  by `prefix`: an upper arm with its pivot at 100,`y`, a forearm following
  it with its pivot at 200,`elbow-y` and a hand following that with its
  pivot at 300,`y`; their ids under `:<prefix>-upper` and so on."
  [{:keys [board] :as scene} prefix & {:keys [y elbow-y] :or {y 100}}]
  (let [elbow-y (or elbow-y y)
        in      (fn [shape] (assoc shape :parent-id board :frame-id board))
        upper   (in (cts/setup-shape {:type :rect :x 100 :y (- y 5) :width 100 :height 10}))
        fore    (in (cts/setup-shape {:type :rect :x 200 :y (- elbow-y 5) :width 100 :height 10}))
        hand    (in (cts/setup-shape {:type :rect :x 300 :y (- y 10) :width 20 :height 20}))
        k       #(keyword (str prefix "-" %))]
    (-> scene
        (update :objects into (map (juxt :id identity)) [upper fore hand])
        (update-in [:objects board :shapes] into (map :id) [upper fore hand])
        (update :tl #(-> %
                         (cta/set-track-origin (:id upper) 0 0.5)
                         (cta/set-track-origin (:id fore) 0 0.5)
                         (cta/set-track-origin (:id hand) 0 0.5)
                         (cta/set-follow (:id fore) {:leader (:id upper)})
                         (cta/set-follow (:id hand) {:leader (:id fore)})))
        (assoc (k "upper") (:id upper) (k "fore") (:id fore) (k "hand") (:id hand)))))

(defn- add-layer
  "`scene` with a 10 by 10 rect labelled `label` centred on `cx`,`cy`, in
  `parent` (the board by default)."
  [{:keys [board] :as scene} label cx cy & {:keys [parent] :or {parent board}}]
  (let [shape (assoc (cts/setup-shape {:type :rect :x (- cx 5) :y (- cy 5) :width 10 :height 10})
                     :parent-id parent :frame-id board)]
    (-> scene
        (update :objects assoc (:id shape) shape)
        (update-in [:objects parent :shapes] (fnil conj []) (:id shape))
        (assoc label (:id shape)))))

(defn- arm-scene
  "A board 400 by 400 with an arm (see `add-arm`, labelled `arm`) and a
  goal centred on 245,145."
  [& opts]
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 400})]
    (-> {:board (:id board)
         :objects {(:id board) (assoc board :shapes [])}
         :tl (cta/make-timeline {:board-id (:id board) :name "Arm" :duration 1000})}
        (as-> scene (apply add-arm scene "arm" opts))
        (add-layer :goal 245 145))))

(t/deftest an-ik-reads-with-its-defaults
  (let [{:keys [tl goal arm-hand]} (arm-scene)
        hand arm-hand
        tl   (cta/set-ik tl hand {:goal goal})]
    (t/is (= {:goal goal} (get-in tl [:tracks hand :ik])) "the defaults left out")
    (t/is (= {:goal goal :bend :ccw :turn :chain} (cta/ik-of tl hand)))
    (t/is (= {:goal goal :bend :cw :turn :keep}
             (get-in (cta/set-ik tl hand {:goal goal :bend :cw :turn :keep}) [:tracks hand :ik])))
    (t/is (cta/valid-timeline? (cta/set-ik tl hand {:goal goal :bend :cw :turn :goal})))
    (t/is (nil? (cta/ik-of (cta/set-ik tl hand nil) hand)))
    (t/is (some? (get-in (cta/set-follow tl hand nil) [:tracks hand :ik]))
          "a track that reaches stays when it follows no more")
    (t/testing "a guide"
      (let [guided (cta/set-guide tl goal true)]
        (t/is (cta/guide? guided goal))
        (t/is (cta/valid-timeline? guided))
        (t/is (not (contains? (:tracks (cta/set-guide guided goal false)) goal))
              "nothing left of its track")))))

(t/deftest ik-chains-take-two-links-that-follow-at-once
  (let [{:keys [tl objects arm-upper arm-fore arm-hand goal] :as scene}
        (-> (arm-scene)
            (add-layer :away 600 600 :parent uuid/zero)
            (as-> scene (add-layer scene :nested 150 100 :parent (:arm-upper scene))))
        tl     (cta/set-ik tl arm-hand {:goal goal})
        chains #(ctaf/ik-chains % objects)
        none?  #(empty? (chains %))]
    (t/is (= {arm-hand {:a arm-upper :b arm-fore :e arm-hand :goal goal :bend :ccw :turn :chain}} (chains tl)))
    (t/is (none? (cta/set-follow tl arm-hand {:leader arm-fore :delay 50})) "a delay")
    (t/is (none? (cta/set-follow tl arm-fore {:leader arm-upper :rotation false})) "no turn")
    (t/is (none? (cta/set-follow tl arm-fore {:leader arm-upper :position false})) "no move")
    (t/is (none? (cta/set-follow tl arm-fore nil)) "a missing link")
    (t/is (none? (cta/set-ik tl arm-hand {:goal arm-fore})) "a goal in the chain")
    (t/is (none? (cta/set-ik tl arm-hand {:goal (:nested scene)})) "a goal in a link")
    (t/is (none? (cta/set-ik tl arm-hand {:goal (:away scene)})) "a goal off the board")
    (t/is (none? (cta/set-ik tl arm-hand {:goal (:board scene)})) "the board")))

(t/deftest ik-chains-that-loop-or-share-a-link-play-none
  (let [{:keys [tl objects arm-hand arm-fore goal] :as scene}
        (-> (arm-scene)
            (add-arm "two" :y 200)
            (add-layer :x 50 50))
        two    (:two-hand scene)
        chains #(set (keys (ctaf/ik-chains % objects)))]
    (t/is (= #{arm-hand two} (chains (-> tl
                                         (cta/set-ik arm-hand {:goal two})
                                         (cta/set-ik two {:goal goal}))))
          "one hand reaches for the other")
    (t/is (= #{} (chains (-> tl
                             (cta/set-ik arm-hand {:goal two})
                             (cta/set-ik two {:goal arm-hand}))))
          "each reaching for the other")
    (t/is (= #{} (chains (-> tl
                             (cta/set-follow (:x scene) {:leader arm-hand})
                             (cta/set-follow goal {:leader (:x scene)})
                             (cta/set-ik arm-hand {:goal goal}))))
          "a goal that follows the hand, through another")
    (let [{:keys [thumb objects]} (add-layer scene :thumb 300 120)
          tl (-> tl
                 (cta/set-follow thumb {:leader arm-fore})
                 (cta/set-ik arm-hand {:goal goal})
                 (cta/set-ik thumb {:goal (:x scene)}))]
      (t/is (= #{} (set (keys (ctaf/ik-chains tl objects)))) "two chains sharing their links"))))

(t/deftest the-natural-bend-is-the-side-the-arm-is-drawn-bent
  (let [bend (fn [elbow-y]
               (let [{:keys [tl objects arm-hand]} (arm-scene :elbow-y elbow-y)]
                 (ctaf/natural-bend tl objects arm-hand)))]
    (t/is (= :cw (bend 120)) "the elbow below a line pointing right")
    (t/is (= :ccw (bend 80)))
    (t/is (= :ccw (bend 100)) "straight")
    (t/is (= :ccw (bend 100.0001)) "straight but for a rounding")
    (let [{:keys [tl objects arm-fore]} (arm-scene)]
      (t/is (nil? (ctaf/natural-bend tl objects arm-fore)) "one link only"))))

(defn- pivot-at
  "Where the pivot of the layer `id` of `objects` is as `timeline` shows
  it at `time`."
  [timeline objects id time & {:keys [back?]}]
  (let [mods  (get-in (ctaf/timeline->modif-tree timeline objects time :back? back?) [id :modifiers])
        point (cta/origin-point (get objects id) (cta/track-origin (cta/get-track timeline id)))]
    (cond-> point (some? mods) (gpt/transform (ctm/modifiers->transform mods)))))

(defn- point-at
  "Where the point `p` of the layer `id` of `objects` (at rest) is as
  `timeline` shows it at `time`."
  [timeline objects id time p]
  (let [mods (get-in (ctaf/timeline->modif-tree timeline objects time) [id :modifiers])]
    (cond-> p (some? mods) (gpt/transform (ctm/modifiers->transform mods)))))

(defn- near?
  [a b]
  (and (mth/close? (:x a) (:x b) 0.01) (mth/close? (:y a) (:y b) 0.01)))

(defn- side
  "The side of the line from `s` to `g` the elbow `e` is on."
  [s e g]
  (if (neg? (- (* (- (:x e) (:x s)) (- (:y g) (:y s))) (* (- (:y e) (:y s)) (- (:x g) (:x s)))))
    :cw :ccw))

(t/deftest a-hand-reaches-its-goal
  (let [{:keys [tl objects arm-upper arm-fore arm-hand goal]} (arm-scene)
        tl       (-> tl
                     (cta/add-keyframe goal {:time 0 :property :x :value 240 :easing :linear})
                     (cta/add-keyframe goal {:time 1000 :property :x :value 180}))
        reaching (cta/set-ik tl arm-hand {:goal goal})]
    (doseq [t [0 250 500 1000]]
      (let [g (pivot-at reaching objects goal t)
            s (pivot-at reaching objects arm-upper t)
            e (pivot-at reaching objects arm-fore t)
            w (pivot-at reaching objects arm-hand t)]
        (t/is (near? g w) (str "the hand on the goal at " t ": " [g w]))
        (t/is (near? (gpt/point 100 100) s) "the shoulder stays")
        (t/is (mth/close? 100 (gpt/distance s e) 0.01) "the upper arm keeps its length")
        (t/is (mth/close? 100 (gpt/distance e w) 0.01) "so does the forearm")
        (t/is (near? e (point-at reaching objects arm-upper t (gpt/point 200 100)))
              "the elbow at the end of the upper arm")
        (t/is (= :ccw (side s e g)))))
    (t/testing "the other bend mirrors the elbow"
      (let [cw (cta/set-ik tl arm-hand {:goal goal :bend :cw})
            g  (pivot-at cw objects goal 500)
            e  (pivot-at cw objects arm-fore 500)]
        (t/is (near? g (pivot-at cw objects arm-hand 500)))
        (t/is (= :cw (side (gpt/point 100 100) e g)))))))

(t/deftest a-goal-out-of-reach-points-the-arm-at-it
  (let [{:keys [tl objects arm-fore arm-hand far]} (add-layer (arm-scene) :far 380 300)
        tl  (cta/set-ik tl arm-hand {:goal far})
        len (mth/sqrt (+ (* 280 280) (* 200 200)))]
    (t/is (near? (gpt/point (+ 100 (* 200 (/ 280 len))) (+ 100 (* 200 (/ 200 len))))
                 (pivot-at tl objects arm-hand 0)))
    (t/is (near? (gpt/point (+ 100 (* 100 (/ 280 len))) (+ 100 (* 100 (/ 200 len))))
                 (pivot-at tl objects arm-fore 0)))))

(t/deftest a-hand-stays-on-its-goal-as-the-body-moves
  (let [{:keys [tl objects arm-upper arm-hand goal body]} (add-layer (arm-scene) :body 50 100)
        tl (-> tl
               (cta/add-keyframe body {:time 0 :property :x :value 45 :easing :linear})
               (cta/add-keyframe body {:time 1000 :property :x :value 95})
               (cta/set-follow arm-upper {:leader body})
               (cta/set-ik arm-hand {:goal goal}))]
    (t/is (near? (gpt/point 150 100) (pivot-at tl objects arm-upper 1000)) "the shoulder goes with the body")
    (doseq [t [0 500 1000]]
      (t/is (near? (gpt/point 245 145) (pivot-at tl objects arm-hand t)) (str "planted at " t)))))

(t/deftest the-layers-on-a-reaching-hand-go-with-it
  ;; the goal is away from the hand at the first frame: what follows the
  ;; hand counts from where it is without reaching
  (let [{:keys [tl objects arm-hand goal finger]} (add-layer (arm-scene) :finger 330 100)
        tl (-> tl
               (cta/set-follow finger {:leader arm-hand})
               (cta/set-ik arm-hand {:goal goal}))]
    (doseq [t [0 500]]
      (t/is (near? (point-at tl objects arm-hand t (gpt/point 330 100)) (pivot-at tl objects finger t))
            (str "on the hand at " t)))))

(t/deftest the-end-of-a-chain-turns-as-its-ik-says
  (let [{:keys [tl objects arm-fore arm-hand goal]} (arm-scene)
        tl    (cta/add-keyframe tl goal {:time 0 :property :rotation :value 30})
        tip   (fn [turn]
                (let [tl (cta/set-ik tl arm-hand {:goal goal :turn turn})
                      w  (pivot-at tl objects arm-hand 0)]
                  [(gpt/subtract (point-at tl objects arm-hand 0 (gpt/point 310 100)) w)
                   (gpt/subtract w (pivot-at tl objects arm-fore 0))]))
        [chain forearm] (tip :chain)]
    (t/is (near? (gpt/scale (gpt/unit forearm) 10) chain) "along the forearm")
    (t/is (near? (gpt/point 10 0) (first (tip :keep))) "its own angle")
    (t/is (near? (gpt/point (* 10 (mth/cos (mth/radians 30))) 5) (first (tip :goal))) "the goal's turn")))

(t/deftest a-chain-it-cannot-solve-plays-as-it-is
  (let [{:keys [tl objects arm-upper arm-hand shoulder]} (add-layer (arm-scene) :shoulder 100 100)
        finite? #(and (mth/finite? (:x %)) (mth/finite? (:y %)))]
    (let [w (pivot-at (cta/set-ik tl arm-hand {:goal shoulder}) objects arm-hand 0)]
      (t/is (finite? w))
      (t/is (near? (gpt/point 300 100) w) "a goal on the shoulder of an arm of equal links"))
    (let [tl (-> tl (cta/set-track-origin arm-upper 1 0.5) (cta/set-ik arm-hand {:goal shoulder}))
          w  (pivot-at tl objects arm-hand 0)]
      (t/is (finite? w))
      (t/is (near? (gpt/point 300 100) w) "an upper arm turning on the elbow"))))

(t/deftest a-reaching-arm-keeps-its-shoulder-with-presets-around
  (let [{:keys [tl objects arm-upper arm-hand goal]} (arm-scene)
        tl (-> tl
               (cta/add-animation goal {:type :fade :start 0 :duration 300})
               (cta/set-ik arm-hand {:goal goal}))]
    (t/is (near? (gpt/point 100 100) (point-at tl objects arm-upper 500 (gpt/point 100 100))))
    (t/is (near? (gpt/point 245 145) (pivot-at tl objects arm-hand 500)))))

(t/deftest a-hand-reaches-on-the-way-back-of-ping-pong
  (let [{:keys [tl objects arm-hand goal]} (arm-scene)
        tl (-> tl
               (assoc :playback :ping-pong)
               (cta/add-keyframe goal {:time 0 :property :x :value 240 :easing :linear})
               (cta/add-keyframe goal {:time 1000 :property :x :value 180})
               (cta/set-ik arm-hand {:goal goal}))]
    (t/is (near? (pivot-at tl objects goal 300) (pivot-at tl objects arm-hand 300 :back? true)))))

(t/deftest a-reaching-arm-bakes-into-keyframes-that-play-alike
  (let [{:keys [tl objects arm-upper arm-fore arm-hand goal]} (arm-scene)
        tl    (-> tl
                  (cta/add-keyframe goal {:time 0 :property :x :value 240 :easing :linear})
                  (cta/add-keyframe goal {:time 1000 :property :x :value 180})
                  (cta/add-keyframe goal {:time 0 :property :y :value 140 :easing :ease-in-out})
                  (cta/add-keyframe goal {:time 1000 :property :y :value 170})
                  (cta/set-ik arm-hand {:goal goal}))
        alike (fn [tl baked]
                (every? (fn [t]
                          (every? #(let [a (pivot-at tl objects % t)
                                         b (pivot-at baked objects % t)]
                                     (and (mth/close? (:x a) (:x b) 0.5) (mth/close? (:y a) (:y b) 0.5)))
                                  [arm-upper arm-fore arm-hand]))
                        (range 0 1001 25)))
        baked (ctaf/bake-follows tl objects)]
    (t/is (cta/valid-timeline? baked))
    (t/is (nil? (get-in baked [:tracks arm-hand :ik])) "no goal left to reach")
    (t/is (seq (baked-property baked arm-upper :rotation)) "the shoulder turns by keyframes")
    (t/is (alike tl baked))
    (t/testing "a shoulder turning on its centre, with no track"
      (let [tl    (update tl :tracks dissoc arm-upper)
            baked (ctaf/bake-follows tl objects)]
        (t/is (nil? (get-in tl [:tracks arm-upper])))
        (t/is (= arm-upper (get-in baked [:tracks arm-upper :shape-id])))
        (t/is (cta/valid-timeline? baked))
        (t/is (alike tl baked))))))

(t/deftest guides-play-in-no-export
  (let [{:keys [tl arm-hand goal]} (arm-scene)
        tl (-> tl
               (cta/add-keyframe goal {:time 0 :property :x :value 240})
               (cta/set-guide goal true)
               (cta/set-ik arm-hand {:goal goal}))]
    (t/is (not (contains? (:tracks (cta/drop-guides tl)) goal)))
    (t/is (contains? (:tracks (cta/drop-guides tl)) arm-hand))))

(t/deftest a-deleted-goal-is-reached-no-more
  (let [{:keys [tl arm-hand goal]} (arm-scene)
        tl (cta/remove-shapes (cta/set-ik tl arm-hand {:goal goal}) [goal])]
    (t/is (nil? (cta/ik-of tl arm-hand)))
    (t/is (some? (cta/follow-of tl arm-hand)))))

;; --- Lottie parenting ----------------------------------------------------

(defn- lottie-value
  "The value of the 1D Lottie property `prop` at `frame`, its keyframes
  played linearly."
  [prop frame]
  (if (= 0 (:a prop))
    (:k prop)
    (let [kfs   (:k prop)
          [a b] (or (d/seek (fn [[a b]] (<= (:t a) frame (:t b))) (partition 2 1 kfs))
                    [(last kfs) (last kfs)])
          va    (first (:s a))
          vb    (first (:s b))]
      (if (= (:t a) (:t b)) va (+ va (* (- vb va) (/ (- frame (:t a)) (- (:t b) (:t a)))))))))

(defn- lottie-world
  "Where the anchor of `layer` is in the composition at `frame`, through
  the layers it is a child of (none scaling)."
  [layers layer frame]
  (loop [[x y] [(lottie-value (get-in layer [:ks :p :x]) frame) (lottie-value (get-in layer [:ks :p :y]) frame)]
         at    layer]
    (if-let [parent (d/seek #(= (:ind %) (:parent at)) layers)]
      (let [[ax ay] (get-in parent [:ks :a :k])
            r       (mth/radians (lottie-value (get-in parent [:ks :r]) frame))
            px      (lottie-value (get-in parent [:ks :p :x]) frame)
            py      (lottie-value (get-in parent [:ks :p :y]) frame)
            dx      (- x ax)
            dy      (- y ay)]
        (recur [(+ px (- (* (mth/cos r) dx) (* (mth/sin r) dy)))
                (+ py (+ (* (mth/sin r) dx) (* (mth/cos r) dy)))]
               parent))
      (gpt/point x y))))

(defn- lottie-follow-scene
  "A board 400 by 300 with a leader 40 by 40 centred on 100,100 (turned
  `turn` degrees at rest) that turns a quarter and moves 100 right in a
  second, linearly, and a follower 20 by 20 centred on 200,100."
  [& {:keys [turn] :or {turn 0}}]
  (let [board    (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        leader   (cts/setup-shape {:type :rect :x 80 :y 80 :width 40 :height 40 :name "leader"})
        leader   (cond-> leader
                   (not= 0 turn) (gsh/transform-shape (ctm/rotation-modifiers leader (gpt/point 100 100) turn)))
        follower (cts/setup-shape {:type :rect :x 190 :y 90 :width 20 :height 20 :name "follower"})
        lid      (:id leader)
        fid      (:id follower)
        tl       (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                     (cta/add-keyframe lid {:time 0 :property :rotation :value turn :easing :linear})
                     (cta/add-keyframe lid {:time 1000 :property :rotation :value (+ turn 90)})
                     (cta/add-keyframe lid {:time 0 :property :x :value (-> leader :selrect :x) :easing :linear})
                     (cta/add-keyframe lid {:time 1000 :property :x :value (+ 100 (-> leader :selrect :x))}))]
    {:objects {(:id board) board lid leader fid follower}
     :board (:id board) :leader lid :follower fid :tl tl}))

(defn- lottie-layer
  [doc objects id]
  (d/seek #(= (:name (get objects id)) (:nm %)) (:layers doc)))

(t/deftest a-follow-at-once-exports-to-lottie-as-a-child
  (doseq [turn [0 30]]
    (let [{:keys [objects tl leader follower]} (lottie-follow-scene :turn turn)
          tl   (cta/set-follow tl follower {:leader leader})
          doc  (alottie/timeline->lottie tl objects)
          lead (lottie-layer doc objects leader)
          fol  (lottie-layer doc objects follower)]
      (t/is (= (:ind lead) (:parent fol)) (str "turned " turn " at rest"))
      (t/is (= 0 (get-in fol [:ks :r :a])) "it turns with its leader, by no keyframes of its own")
      (doseq [frame [0 15 30 60]]
        (let [canvas (pivot-at tl objects follower (* frame (/ 1000 60)))
              lottie (lottie-world (:layers doc) fol frame)]
          (t/is (and (mth/close? (:x canvas) (:x lottie) 0.01) (mth/close? (:y canvas) (:y lottie) 0.01))
                (str "turned " turn ", frame " frame ": canvas " canvas ", lottie " lottie)))))))

(t/deftest a-chain-of-follows-exports-to-lottie-as-children
  (let [{:keys [objects tl leader follower]} (lottie-follow-scene)
        moon    (cts/setup-shape {:type :rect :x 240 :y 95 :width 10 :height 10 :name "moon"})
        objects (assoc objects (:id moon) moon)
        tl      (-> tl
                    (cta/add-keyframe follower {:time 0 :property :rotation :value 0 :easing :linear})
                    (cta/add-keyframe follower {:time 1000 :property :rotation :value 180})
                    (cta/set-follow follower {:leader leader})
                    (cta/set-follow (:id moon) {:leader follower}))
        doc     (alottie/timeline->lottie tl objects)
        planet  (lottie-layer doc objects follower)
        moon-l  (lottie-layer doc objects (:id moon))]
    (t/is (= (:ind planet) (:parent moon-l)))
    (t/is (= (:ind (lottie-layer doc objects leader)) (:parent planet)))
    (doseq [frame [15 45]]
      (let [canvas (pivot-at tl objects (:id moon) (* frame (/ 1000 60)))
            lottie (lottie-world (:layers doc) moon-l frame)]
        (t/is (and (mth/close? (:x canvas) (:x lottie) 0.01) (mth/close? (:y canvas) (:y lottie) 0.01))
              (str "frame " frame ": canvas " canvas ", lottie " lottie))))))

(t/deftest the-other-follows-export-to-lottie-by-keyframes
  (let [{:keys [objects tl leader follower]} (lottie-follow-scene)
        parent (fn [tl objects] (:parent (lottie-layer (alottie/timeline->lottie tl objects) objects follower)))
        follow #(cta/set-follow tl follower (assoc % :leader leader))]
    (t/is (some? (parent (follow {}) objects)))
    (t/is (nil? (parent (follow {:delay 50}) objects)) "a delay")
    (t/is (nil? (parent (follow {:scale false}) objects)) "a part off")
    (t/is (nil? (parent (follow {:opacity true}) objects)) "its opacity")
    (t/is (nil? (parent (-> (follow {})
                            (cta/add-keyframe leader {:time 0 :property :scale-x :value 1})
                            (cta/add-keyframe leader {:time 1000 :property :scale-x :value 2}))
                        objects))
          "a leader stretching")
    (t/is (nil? (parent (-> (follow {})
                            (cta/add-keyframe leader {:time 0 :property :scale-x :value 1})
                            (cta/add-keyframe leader {:time 1000 :property :scale-x :value -1})
                            (cta/add-keyframe leader {:time 0 :property :scale-y :value 1})
                            (cta/add-keyframe leader {:time 1000 :property :scale-y :value -1}))
                        objects))
          "a leader flipping")
    (t/is (nil? (parent (-> (follow {})
                            (update-in [:tracks leader :keyframes] (partial filterv #(not= :x (:property %))))
                            (cta/add-keyframe leader {:time 0 :property :x :value 100 :easing :linear})
                            (cta/add-keyframe leader {:time 500 :property :x :value 140}))
                        objects))
          "a leader away at its first frame, followed from it")
    (let [{:keys [objects tl leader follower]} (lottie-follow-scene :turn 30)
          tl  (-> tl
                  (cta/add-keyframe follower {:time 0 :property :x :value 190 :easing :linear})
                  (cta/add-keyframe follower {:time 1000 :property :x :value 250})
                  (cta/add-keyframe follower {:time 0 :property :y :value 90 :easing :linear})
                  (cta/add-keyframe follower {:time 500 :property :y :value 120})
                  (cta/set-follow follower {:leader leader}))
          doc (alottie/timeline->lottie tl objects)
          fol (lottie-layer doc objects follower)]
      (t/is (nil? (:parent fol)) "a turned leader, the x and y of its follower at other times")
      (t/is (= 1 (get-in fol [:ks :r :a])) "it turns by keyframes"))))

(defn- lottie-pose-misses
  "The frames, of a few, where the pivot of the layer of `id`, in the
  layers `layers` of a Lottie document of `tl`, is not where the canvas
  shows it, with both; within half a pixel, as the keyframes of a baked
  follow are taken a few times a second."
  [layers tl objects id]
  (let [layer (d/seek #(= (:name (get objects id)) (:nm %)) layers)]
    (into []
          (keep (fn [frame]
                  (let [canvas (pivot-at tl objects id (* frame (/ 1000 60)))
                        lottie (lottie-world layers layer frame)]
                    (when-not (and (mth/close? (:x canvas) (:x lottie) 0.5) (mth/close? (:y canvas) (:y lottie) 0.5))
                      [frame canvas lottie]))))
          [0 15 30 60])))

(t/deftest a-follow-lottie-cannot-play-as-a-child-plays-by-keyframes
  (let [{:keys [objects tl board leader follower]} (lottie-follow-scene)
        tl       (cta/set-follow tl follower {:leader leader})
        stretch  #(-> %
                      (cta/add-keyframe leader {:time 0 :property :scale-x :value 1 :easing :linear})
                      (cta/add-keyframe leader {:time 1000 :property :scale-x :value 2}))
        unparented (fn [tl objects]
                     (let [doc (alottie/timeline->lottie tl objects)]
                       (t/is (nil? (:parent (lottie-layer doc objects follower))) "no parent")
                       (t/is (empty? (lottie-pose-misses (:layers doc) tl objects follower)) "where the canvas shows it")))]
    (t/testing "a leader whose scale-y row is hidden"
      (let [even (-> (stretch tl)
                     (cta/add-keyframe leader {:time 0 :property :scale-y :value 1 :easing :linear})
                     (cta/add-keyframe leader {:time 1000 :property :scale-y :value 2}))]
        (t/is (some? (:parent (lottie-layer (alottie/timeline->lottie even objects) objects follower)))
              "both rows play, it scales evenly")
        (unparented (assoc-in even [:tracks leader :hidden] #{:scale-y}) objects)))
    (t/testing "a leader whose style stretches it"
      (let [style (ctas/make-animation-style
                   {:name "Stretch"
                    :entries [{:type :keys :property :scale-x :start 0 :duration 1000
                               :keyframes [{:time 0 :value 1 :easing :linear} {:time 1000 :value 2}]}]})]
        (unparented (cta/add-animation tl leader (ctas/make-use style (uuid/next) 0)) objects)))
    (t/testing "a helper layer as leader"
      (unparented (cta/set-guide tl leader true) objects))
    (t/testing "a leader inside a group, which is a precomp"
      (let [group   (cts/setup-shape {:type :group :x 60 :y 60 :width 80 :height 80 :name "group"})
            other   (cts/setup-shape {:type :rect :x 60 :y 60 :width 10 :height 10 :name "other"})
            objects (in-board (get objects board) [group (get objects follower)]
                              {(:id group) [(get objects leader) other]})
            tl      (cta/add-keyframe tl (:id group) {:time 0 :property :opacity :value 1})]
        (unparented tl objects)))
    (t/testing "a faded leader whose shadows spread"
      (let [lead    (assoc (cts/setup-shape {:type :frame :x 80 :y 80 :width 40 :height 40 :name "leader"})
                           :id leader :opacity 0.5
                           :shadow [{:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 0
                                     :spread 4 :hidden false :color {:color "#000000" :opacity 0.5}}])
            objects (in-board (get objects board) [lead (get objects follower)])]
        (t/is (some? (d/seek #(= "leader with shadows" (:nm %)) (:layers (alottie/timeline->lottie tl objects))))
              "its layer is in a precomp with those of its shadows")
        (unparented tl objects)))))

(t/deftest a-follower-in-a-board-whose-size-plays-exports-to-lottie-by-keyframes
  ;; it has a parent already, the null that moves it with the board
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        card    (cts/setup-shape {:type :frame :x 100 :y 100 :width 100 :height 50})
        left    (assoc (cts/setup-shape {:type :rect :x 110 :y 110 :width 10 :height 10})
                       :name "Left" :constraints-h :left :constraints-v :top)
        right   (assoc (cts/setup-shape {:type :rect :x 180 :y 110 :width 10 :height 10})
                       :name "Right" :constraints-h :right :constraints-v :top)
        [bid cid lid rid] (map :id [board card left right])
        objects (in-board board [card] {cid [left right]})
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe cid {:time 0 :property :width :value 100})
                    (cta/add-keyframe cid {:time 1000 :property :width :value 140})
                    (cta/add-keyframe lid {:time 0 :property :y :value 110 :easing :linear})
                    (cta/add-keyframe lid {:time 1000 :property :y :value 130})
                    (cta/set-follow rid {:leader lid}))
        L       (alottie/timeline->lottie tl objects nil {:propagate cgm/set-objects-modifiers})
        holder  (get-in L [:layers 0])
        comp    (some #(when (= (:refId holder) (:id %)) %) (:assets L))
        named   (fn [shape] (d/seek #(= (:name shape) (:nm %)) (:layers comp)))
        null    (d/seek #(= (:parent (named right)) (:ind %)) (:layers comp))]
    (t/is (= 3 (:ty null)) "a child of its null, not of its leader")
    (doseq [frame [0 30 60]]
      (t/is (mth/close? (:y (pivot-at tl objects rid (* frame (/ 1000 60))))
                        (lottie-value (get-in (named right) [:ks :p :y]) frame)
                        0.01)
            (str "it moves down with its leader by keyframes, frame " frame)))))

(t/deftest only-a-leader-keeps-its-rest-for-lottie-children
  (let [{:keys [objects tl leader follower]} (lottie-follow-scene)
        layers (:layers (#'alottie/lottie-layers tl objects #{leader follower} nil {} nil #{leader}))
        tagged (fn [id] (d/seek #(= id (::alottie/shape %)) layers))]
    (t/is (some? (::alottie/rest-ks (tagged leader))))
    (t/is (some? (tagged follower)))
    (t/is (not (contains? (tagged follower) ::alottie/rest-ks)))))

(t/deftest a-reaching-chain-exports-to-lottie-by-keyframes
  (let [{:keys [tl objects arm-hand goal board]} (arm-scene)
        tl  (-> tl
                (cta/add-keyframe goal {:time 0 :property :x :value 240 :easing :linear})
                (cta/add-keyframe goal {:time 1000 :property :x :value 180})
                (cta/set-ik arm-hand {:goal goal}))
        doc (alottie/timeline->lottie tl objects)]
    (t/is (not-any? :parent (:layers doc)) "its links play the turns that reach")
    (t/is (some? board))))

(t/deftest an-ik-problem-names-the-rule-the-chain-breaks
  (let [{:keys [tl objects arm-fore arm-hand goal] :as scene} (add-arm (arm-scene) "two" :y 200)
        two     (:two-hand scene)
        problem #(ctaf/ik-problem % objects arm-hand)
        reach   (cta/set-ik tl arm-hand {:goal goal})]
    (t/is (nil? (problem reach)) "it reaches")
    (t/is (nil? (problem tl)) "no goal, no problem")
    (t/is (= :chain (problem (cta/set-follow reach arm-hand {:leader arm-fore :delay 50}))))
    (t/is (= :goal (problem (cta/set-ik tl arm-hand {:goal arm-fore}))))
    (t/is (= :loop (problem (-> tl (cta/set-ik arm-hand {:goal two}) (cta/set-ik two {:goal arm-hand})))))
    (t/is (nil? (problem (-> tl (cta/set-ik arm-hand {:goal two}) (cta/set-ik two {:goal goal}))))
          "one hand reaches for the other")
    (let [{:keys [thumb objects]} (add-layer scene :thumb 300 120)
          tl (-> reach
                 (cta/set-follow thumb {:leader arm-fore})
                 (cta/set-ik thumb {:goal two}))]
      (t/is (= :shared (ctaf/ik-problem tl objects arm-hand))))))

;; OUTLINES

(defn- plain-path
  "Path content of the corners `points` (`[x y]` pairs), closed."
  [points]
  (path/from-plain
   (-> [{:command :move-to :params (zipmap [:x :y] (first points))}]
       (into (map (fn [p] {:command :line-to :params (zipmap [:x :y] p)})) (rest points))
       (conj {:command :close-path :params {}}))))

(defn- path-layer
  "A path of the corners `points`, at rest, turned `rotation` degrees
  around its middle and flipped as `flip` (`:x`, `:y` or both) says."
  [points & {:keys [rotation flip]}]
  (let [shape  (cts/setup-shape {:type :path :content (plain-path points)})
        center (gsh/shape->center shape)
        shape  (cond-> shape
                 (some? rotation)
                 (gsh/transform-shape (ctm/rotation-modifiers shape center rotation)))
        sx     (if (contains? #{:x :both} flip) -1 1)
        sy     (if (contains? #{:y :both} flip) -1 1)]
    (cond-> shape
      (some? flip)
      (gsh/transform-shape (ctm/resize-modifiers (gpt/point sx sy) (gsh/shape->center shape)
                                                 (:transform shape) (:transform-inverse shape))))))

(defn- close-contents?
  [a b tolerance]
  (let [a (vec a) b (vec b)]
    (and (= (count a) (count b))
         (every? true? (map (fn [sa sb]
                              (and (= (:command sa) (:command sb))
                                   (every? (fn [k] (mth/close? (get-in sa [:params k] 0) (get-in sb [:params k] 0) tolerance))
                                           [:x :y :c1x :c1y :c2x :c2y])))
                            a b)))))

(def ^:private triangle [[20 30] [60 30] [20 70]])

(t/deftest an-outline-is-a-keyframe-of-a-path
  (let [sid      (uuid/next)
        outline  (plain-path [[0 0] [40 0] [0 40]])
        tl       (-> (mk-timeline)
                     (cta/add-keyframe sid {:time 0 :property :content :value outline})
                     (cta/add-keyframe sid {:time 500 :property :content :value (plain-path [[0 0] [40 0] [40 40]])})
                     (cta/add-keyframe sid {:time 0 :property :x :value 10})
                     (cta/add-keyframe sid {:time 0 :property :fill-color :index 0 :value "#ff0000"}))
        encode   (sm/encoder cta/schema:timeline (sm/json-transformer))
        decode   (sm/decoder cta/schema:timeline (sm/json-transformer))
        content? #(= :content (:property %))
        on-row   (fn [f] (update-in tl [:tracks sid :keyframes] (partial mapv #(cond-> % (content? %) f))))]
    (t/is (cta/valid-timeline? tl))
    (t/is (= tl (-> tl encode json-roundtrip decode)) "its outline goes as a path string, a colour as a colour")
    (t/is (not (cta/valid-timeline? (on-row #(assoc % :value 5)))) "a number")
    (t/is (not (cta/valid-timeline? (cta/add-keyframe (mk-timeline) sid {:time 0 :property :x :value outline})))
          "an outline on a number")
    (t/is (not (cta/valid-timeline? (on-row #(assoc % :path-in 3)))) "no motion path")
    (t/is (nil? (:path-in (cta/make-keyframe {:property :content :value outline :path-in 3}))))
    (t/is (cta/keyframe-value-fits? {:property :content :value outline}))
    (t/is (not (cta/keyframe-value-fits? {:property :content :value (path/from-plain [{:command :move-to :params {:x 0 :y 0}}])}))
          "an outline that only moves draws nothing")
    (t/is (not (cta/keyframe-value-fits? {:property :content :value 4})))
    (t/is (not (sm/validate cta/schema:keys-entry
                            {:id (uuid/next) :type :keys :property :content :start 0 :duration 100
                             :keyframes [{:time 0 :value 1}]}))
          "no style entry holds an outline")))

(t/deftest only-a-path-shows-an-outline
  (let [kf {:property :content :value (plain-path triangle)}]
    (t/is (cta/fits-keyframe? (path-layer triangle) kf))
    (doseq [type [:rect :circle :bool]]
      (t/is (not (cta/fits-keyframe? (cts/setup-shape {:type type :x 0 :y 0 :width 10 :height 10}) kf))
            (str type)))))

(t/deftest an-outline-is-held-in-the-frame-of-its-path
  (t/is (close-contents? (plain-path [[0 0] [40 0] [0 40]]) (ctao/outline-of (path-layer triangle)) 1e-3)
        "from the top-left of its box")
  (doseq [[label opts] [["at rest" {}]
                        ["turned" {:rotation 30}]
                        ["flipped" {:flip :x}]
                        ["flipped up" {:flip :y}]
                        ["turned and flipped" {:rotation 30 :flip :both}]]]
    (let [shape (apply path-layer triangle (mapcat identity opts))]
      (t/is (close-contents? (:content shape) (ctao/outline->content shape nil (ctao/outline-of shape)) 1e-3)
            (str label ": its own outline draws it where it rests"))
      (t/is (close-contents? (plain-path [[0 0] [40 0] [0 40]]) (ctao/outline-of shape) 1e-3)
            (str label ": the same outline in its own frame"))))
  (let [shape (path-layer triangle)
        half  {:outline-box {:width 20 :height 20}}]
    (t/is (close-contents? (plain-path [[20 30] [100 30] [20 110]])
                           (ctao/outline->content shape half (plain-path [[0 0] [40 0] [0 40]]))
                           1e-3)
          "a row made for a box half as big grows twice")
    (t/is (close-contents? (:content shape) (ctao/outline->content shape half (ctao/outline-value shape half)) 1e-3)
          "its value for that row draws it")
    (t/is (= {:width 40.0 :height 40.0} (update-vals (ctao/outline-box shape) double)))))

(t/deftest an-outline-row-has-a-budget
  (let [big (plain-path (mapv (fn [i] [i (mod i 7)]) (range 4000)))]
    (t/is (ctao/outline-fits? big))
    (t/is (not (ctao/outline-row-fits? (repeat 9 {:property :content :value big}))))
    (t/is (ctao/outline-row-fits? (repeat 8 {:property :content :value big})))))

(t/deftest an-outline-keyframe-keeps-its-fixed-start
  (let [outline (plain-path [[0 0] [40 0] [0 40]])
        kf      (cta/make-keyframe {:property :content :time 0 :value outline :fixed-start true})]
    (t/is (true? (:fixed-start kf)))
    (t/is (sm/validate cta/schema:keyframe kf))
    (t/is (nil? (:fixed-start (cta/make-keyframe {:property :opacity :time 0 :value 1 :fixed-start true})))
          "only an outline has one")))

(t/deftest a-row-takes-an-outline-within-its-budget
  (let [big   (plain-path (mapv (fn [i] [i (mod i 7)]) (range 4000)))
        huge  (plain-path (mapv (fn [i] [i (mod i 7)]) (range 5000)))
        eight (mapv (fn [t] {:property :content :time t :value big}) (range 8))
        none  (constantly false)]
    (t/is (ctao/row-takes? [] none big))
    (t/is (not (ctao/row-takes? [] none huge)) "more than a keyframe holds")
    (t/is (not (ctao/row-takes? eight none big)) "a ninth goes over the row")
    (t/is (ctao/row-takes? eight #(= 0 (:time %)) big) "in place of one, it fits")
    (t/is (not (ctao/row-takes? [] none (path/from-plain [{:command :move-to :params {:x 0 :y 0}}]))) "nothing drawn")))

(t/deftest the-schema-bounds-outlines
  (let [big   (plain-path (mapv (fn [i] [i (mod i 7)]) (range 4000)))
        huge  (plain-path (mapv (fn [i] [i (mod i 7)]) (range 5000)))
        kf    (fn [t v] {:id (uuid/next) :property :content :time t :value v})
        track (fn [n] {:shape-id (uuid/next) :keyframes (mapv #(kf % big) (range n))})]
    (t/is (sm/validate cta/schema:keyframe (kf 0 big)))
    (t/is (not (sm/validate cta/schema:keyframe (kf 0 huge))) "a keyframe holds at most 4096 segments")
    (t/is (sm/validate cta/schema:track (track 8)))
    (t/is (not (sm/validate cta/schema:track (track 9))) "a row at most 32768")))

(t/deftest an-outline-past-the-budget-is-not-set
  (let [shape (path-layer triangle)
        big   (plain-path (mapv (fn [i] [i (mod i 7)]) (range 4000)))
        tl    (reduce #(cta/set-outline-at %1 shape %2 big) (mk-timeline) [0 100 200 300 400 500 600 700])]
    (t/is (= 8 (count (get-in tl [:tracks (:id shape) :keyframes]))))
    (t/is (identical? tl (cta/set-outline-at tl shape 800 big)) "a ninth would go over the row")
    (t/is (not (identical? tl (cta/set-outline-at tl shape 700 (plain-path [[0 0] [10 0] [0 10]]))))
          "one in place of one there fits")))

(t/deftest a-full-cache-of-rows-gives-up-one-for-a-new-row
  (let [keep-row #'ctao/keep-row
        full     (into {} (map (fn [i] [[i nil] {:values i}])) (range 4))
        added    (keep-row full [9 nil] {:values 9} 4)]
    (t/is (= 4 (count added)))
    (t/is (contains? added [9 nil]))
    (t/is (= 3 (count (filter #(contains? added [% nil]) (range 4)))) "the others but one kept")
    (t/is (= {:values 10} (get (keep-row full [2 nil] {:values 10} 4) [2 nil])) "a row kept, in its place")
    (t/is (= 4 (count (keep-row full [2 nil] {:values 10} 4))))))

(t/deftest matched-rows-are-kept-with-their-fixed-starts
  (let [k      [(uuid/next) nil]
        values [(plain-path [[0 0] [100 0] [0 100]]) (plain-path [[100 100] [0 100] [0 0] [100 0]])]
        auto   (ctao/matched-outlines k values [false false])
        fixed  (ctao/matched-outlines k values [false true])]
    (t/is (= (str (second (morph/match values [false true]))) (str (second fixed)))
          "a fixed start matches anew, not as the row kept")
    (t/is (not= (str (second auto)) (str (second fixed))))))

(t/deftest matched-rows-are-kept-by-row
  ;; more rows than the old cache held, each matched once: a second pass
  ;; gives the very same outlines back
  (let [tri    (plain-path [[0 0] [40 0] [0 40]])
        rows   (mapv (fn [i] [[(uuid/next) nil] [tri (plain-path [[0 0] [40 0] [40 (+ 40 i)] [0 40]])]]) (range 300))
        once   (mapv (fn [[k v]] (ctao/matched-outlines k v)) rows)
        again  (mapv (fn [[k v]] (ctao/matched-outlines k v)) rows)]
    (t/is (every? true? (map identical? once again)))
    (t/is (every? true? (map (fn [[k _] m] (identical? m (ctao/matched-outlines k m))) rows once))
          "the matched ones as they are")))

(defn- unique-polygon
  "A closed polygon of `n` corners on a circle around a random middle, so
  that no earlier match of the same outlines is kept."
  [n r]
  (let [cx (+ 100 (rand)) cy 100]
    (plain-path (mapv (fn [i] (let [a (mth/radians (* i (/ 360 n)))]
                                [(+ cx (* r (mth/cos a))) (+ cy (* r (mth/sin a)))]))
                      (range n)))))

(defn- outline-row
  [tl sid]
  (mapv :value (filter #(= :content (:property %)) (get-in tl [:tracks sid :keyframes]))))

(t/deftest outlines-morph-into-each-other
  (let [sid    (uuid/next)
        a      (unique-polygon 4 50)
        b      (unique-polygon 10 50)
        tl     (-> (mk-timeline)
                   (cta/add-keyframe sid {:time 0 :property :content :value a :easing :linear})
                   (cta/add-keyframe sid {:time 1000 :property :content :value b}))
        at     #(get-in (cta/values-at tl %) [sid :content])
        [a' b'] (morph/match [a b])]
    (t/is (morph/same-structure? (at 500) b') "between them, of their matched structure")
    (t/is (= (vec (path/lerp a' b' 0.5)) (vec (at 500))))
    (t/is (= (vec a') (vec (at 0))))
    (t/is (= (vec b') (vec (at 1000))))
    (let [near (at 999)]
      (t/is (every? true? (map (fn [p q] (every? #(mth/close? (get-in p [:params %] 0) (get-in q [:params %] 0) 0.5) [:x :y]))
                               (vec near) (vec b')))
            "no jump at a keyframe"))))

(t/deftest a-row-of-outlines-matches-once
  (let [sid   (uuid/next)
        calls (atom 0)
        match morph/match
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :content :value (unique-polygon 3 40)})
                  (cta/add-keyframe sid {:time 1000 :property :content :value (unique-polygon 6 40)})
                  (cta/add-animation sid {:type :fade :start 0 :duration 500}))]
    ;; counted on the JVM: in JS the callers of `morph/match`, which has
    ;; two arities, call one of them directly, past any redefinition
    ;; (`matched-rows-are-kept-by-row` checks the cache on both)
    #?(:clj
       (do (with-redefs [morph/match (fn [values & more] (swap! calls inc) (apply match values more))]
             (cta/values-at (cta/resolve-animations tl {sid {:id sid}}) 300)
             (cta/values-at (cta/resolve-animations tl {sid {:id sid}}) 600))
           (t/is (= 1 @calls) "rows built anew each time match once"))
       :cljs
       (let [values [(unique-polygon 3 40) (unique-polygon 6 40)]]
         (t/is (identical? (ctao/matched-outlines [sid nil] values) (ctao/matched-outlines [sid nil] values))
               "a row matches once")))))

(t/deftest the-exports-keep-the-structure-of-outlines
  (let [sid      (uuid/next)
        tl       (-> (mk-timeline)
                     (assoc :playback :ping-pong)
                     (cta/add-keyframe sid {:time 0 :property :content :value (unique-polygon 3 40)
                                            :easing {:type :spring :stiffness 300 :damping 10 :mass 1}})
                     (cta/add-keyframe sid {:time 600 :property :content :value (unique-polygon 7 40)
                                            :interpolation :step})
                     (cta/add-keyframe sid {:time 900 :property :content :value (unique-polygon 5 40)})
                     (cta/toggle-loop sid :content))
        expanded (-> tl
                     (cta/resolve-animations {})
                     (cta/expand-loops)
                     (cta/expand-springs)
                     (cta/cut-timeline)
                     (cta/expand-ping-pong))
        row      (outline-row expanded sid)]
    (t/is (< 3 (count row)) "a spring, loops and the way back as keyframes")
    (t/is (every? #(morph/same-structure? (first row) %) row) "all of one structure")
    (t/is (every? (fn [content] (every? (fn [s] (every? #(mth/finite? (get-in s [:params %] 0)) [:x :y])) (vec content))) row))))

(defn- morph-scene
  "A board with the path `triangle` at rest (box 40 by 40 at 20, 30, with
  radii for the scale of corners on the JVM) whose outline goes, in a
  second, to a flat triangle across the top of its box; `f` adds keyframes."
  [f]
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape   (assoc (path-layer triangle) :r1 0 :r2 0 :r3 0 :r4 0)
        [bid id] (map :id [board shape])
        objects {bid (assoc board :shapes [id])
                 id  (assoc shape :parent-id bid :frame-id bid)}
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe id {:time 0 :property :content :value (ctao/outline-of shape) :easing :linear})
                    (cta/add-keyframe id {:time 1000 :property :content :value (plain-path [[0 0] [40 0] [40 20]])})
                    (assoc-in [:tracks id :outline-box] (ctao/outline-box shape))
                    (f id))]
    {:objects objects :tl tl :id id :bid bid}))

(defn- corner-points
  "The points of the segments of `content` that draw, as `[x y]` rounded
  to 0.01."
  [content]
  (into #{} (keep #(when (#{:line-to :curve-to :move-to} (:command %))
                     [(/ (mth/round (* 100 (get-in % [:params :x]))) 100.0)
                      (/ (mth/round (* 100 (get-in % [:params :y]))) 100.0)]))
        (vec content)))

(t/deftest an-outline-plays-where-its-path-rests
  (let [{:keys [objects tl id]} (morph-scene (fn [tl _] tl))
        op (fn [time]
             (some #(when (= :content (:property %)) (:value %))
                   (get-in (ctaf/timeline->modif-tree tl objects time) [id :modifiers :structure-parent])))]
    (t/is (contains? (corner-points (op 1000)) [60.0 50.0]) "the flat triangle in the box of the path")
    (t/is (= (corner-points (op 1000)) (corner-points (ctao/outline->content (get objects id) (get-in tl [:tracks id])
                                                                             (plain-path [[0 0] [40 0] [40 20]])))))
    (t/is (some? (op 500)))))

(t/deftest an-outline-moves-and-turns-with-its-path
  (let [{:keys [objects tl id bid]}
        (morph-scene (fn [tl id]
                       (-> tl
                           (cta/add-keyframe id {:time 0 :property :x :value 20 :easing :linear})
                           (cta/add-keyframe id {:time 1000 :property :x :value 120}))))
        shown (get (cltl/shown-shapes {bid tl} objects 1000) id)]
    (t/is (= #{[120.0 30.0] [160.0 30.0] [160.0 50.0]} (corner-points (:content shown)))
          "the flat triangle, moved 100 to the right")
    (t/is (mth/close? 20 (get-in shown [:selrect :height]) 0.01) "its box fits the outline"))
  (let [{:keys [objects tl id bid]}
        (morph-scene (fn [tl id]
                       (-> tl
                           (cta/add-keyframe id {:time 0 :property :rotation :value 0 :easing :linear})
                           (cta/add-keyframe id {:time 1000 :property :rotation :value 90}))))
        shown (get (cltl/shown-shapes {bid tl} objects 1000) id)
        turn  (fn [[x y]] (let [p (gpt/rotate (gpt/point x y) (gpt/point 40 50) 90)]
                            [(/ (mth/round (* 100 (:x p))) 100.0) (/ (mth/round (* 100 (:y p))) 100.0)]))]
    (t/is (= (into #{} (map turn) #{[20.0 30.0] [60.0 30.0] [60.0 50.0]}) (corner-points (:content shown)))
          "turned a quarter around the middle of the path at rest")))

(t/deftest an-outline-scales-with-its-path
  (let [{:keys [objects tl id bid]}
        (morph-scene (fn [tl id]
                       (-> tl
                           (cta/add-keyframe id {:time 0 :property :width :value 40 :easing :linear})
                           (cta/add-keyframe id {:time 1000 :property :width :value 80})
                           (cta/add-keyframe id {:time 0 :property :height :value 40 :easing :linear})
                           (cta/add-keyframe id {:time 1000 :property :height :value 80}))))
        shown (get (cltl/shown-shapes {bid tl} objects 1000) id)]
    (t/is (= #{[0.0 10.0] [80.0 10.0] [80.0 50.0]} (corner-points (:content shown)))
          "the flat triangle twice as big, around the middle of the path at rest")))

(defn- outline-size
  "The width and height of the box of `content`."
  [content]
  (let [ps (corner-points content)]
    [(- (apply max (map first ps)) (apply min (map first ps)))
     (- (apply max (map second ps)) (apply min (map second ps)))]))

(t/deftest an-outline-pastes-onto-paths-only
  (let [src     (path-layer triangle)
        dst     (path-layer [[100 100] [180 100] [100 180]])
        rect    (cts/setup-shape {:type :rect :x 0 :y 0 :width 10 :height 10})
        flat    (plain-path [[0 0] [40 0] [40 20]])
        tl      (-> (mk-timeline)
                    (cta/add-keyframe (:id src) {:time 0 :property :content :value flat})
                    (ctao/ensure-outline-box src))
        track   (get-in tl [:tracks (:id src)])
        pose    {:x 0 :y 0 :width 40 :height 40 :rotation 0}
        shown   (fn [{:keys [track]} target]
                  (let [pasted (get-in (:timeline (cta/paste-track (mk-timeline) (:id target) track :merge))
                                       [:tracks (:id target)])]
                    (ctao/outline->content target pasted (:value (first (:keyframes pasted))))))]
    (t/is (= {:width 40.0 :height 40.0} (update-vals (:outline-box track) double)))
    (t/is (= [80.0 40.0] (outline-size (shown (cta/retarget-track track pose dst pose) dst)))
          "scaled to a path twice as big")
    (t/is (= [40.0 20.0] (outline-size (shown (cta/retarget-track track pose dst pose :exact? true) dst)))
          "or as big as it was")
    (t/is (= 1 (:skipped (cta/retarget-track track pose rect pose))) "a rectangle takes none")
    (let [own    (-> (mk-timeline)
                     (cta/add-keyframe (:id dst) {:time 500 :property :content :value (plain-path [[0 0] [80 0] [0 80]])})
                     (ctao/ensure-outline-box dst))
          pasted (:timeline (cta/paste-track own (:id dst) (:track (cta/retarget-track track pose dst pose)) :merge))
          row    (get-in pasted [:tracks (:id dst)])
          kf     (d/seek #(= 0 (:time %)) (:keyframes row))]
      (t/is (= [80.0 40.0] (outline-size (ctao/outline->content dst row (:value kf))))
            "into the box of the row it joins"))))

(t/deftest recording-a-path-tells-moves-from-reshapes
  (let [board    (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 300})
        shape    (assoc (path-layer triangle) :r1 0 :r2 0 :r3 0 :r4 0)
        [bid id] (map :id [board shape])
        shape    (assoc shape :parent-id bid :frame-id bid)
        objects  #(hash-map bid (assoc board :shapes [id]) id %)
        moved    (gsh/transform-shape shape (ctm/move-modifiers 30 0))
        turned   (gsh/transform-shape shape (ctm/rotation-modifiers shape (gsh/shape->center shape) 45))
        resized  (gsh/transform-shape shape (ctm/resize-modifiers (gpt/point 2 2) (gpt/point 20 30)))
        reshaped (path/update-geometry shape (plain-path [[20 30] [60 30] [40 70]]))
        recorded (fn [after]
                   (->> (cta/record-unanimated (cta/make-timeline {:board-id bid :duration 1000})
                                               (objects shape) (objects after) [id] 500)
                        :tracks vals (mapcat :keyframes) (map :property) set))]
    (t/is (= :none (ctao/outline-change shape moved)))
    (t/is (= :none (ctao/outline-change shape turned)))
    (t/is (= :none (ctao/outline-change turned (gsh/transform-shape turned (ctm/rotation-modifiers turned (gsh/shape->center turned) -45))))
          "turned back, the noise of the floats aside")
    (t/is (= :resize (ctao/outline-change shape resized)))
    (t/is (= :reshape (ctao/outline-change shape reshaped)))
    (t/is (= #{:x} (recorded moved)) "with REC, a move records where it went")
    (t/is (= #{:rotation} (recorded turned)))
    (t/is (= #{:width :height} (recorded resized)))
    (t/is (empty? (recorded reshaped)) "a reshape records nothing")))

(t/deftest an-outline-is-set-at-a-time
  (let [shape (path-layer triangle)
        id    (:id shape)
        flat  (plain-path [[0 0] [40 0] [40 20]])
        tl    (cta/set-outline-at (mk-timeline) shape 500 flat)
        row   #(get-in % [:tracks id])]
    (t/is (= [500] (mapv :time (:keyframes (row tl)))))
    (t/is (= (ctao/outline-box shape) (:outline-box (row tl))) "a new row made for its box")
    (let [again (cta/set-outline-at tl shape 500 (ctao/outline-of shape))]
      (t/is (= 1 (count (:keyframes (row again)))) "the one there changes")
      (t/is (= (str (ctao/outline-of shape)) (str (:value (first (:keyframes (row again))))))))))

(t/deftest an-svg-morphs-a-path-on-its-outline
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        shape (assoc (path-layer triangle) :fills [{:fill-color "#000000" :fill-opacity 1}])
        sid   (:id shape)
        tl    (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                  (cta/set-outline-at shape 0 (ctao/outline-of shape))
                  (cta/set-outline-at shape 1000 (plain-path [[0 0] [40 0] [40 20] [0 20]])))
        track (get-in tl [:tracks sid])
        svg   (asvg/timeline->svg tl (svg-board-with board shape)
                                  {sid {:markup (str "<path d=\"" (:content shape) "\" data-penpot-outline=\"\" fill=\"#000000\"></path>")}})
        values (some->> (re-find #"attributeName=\"d\"[^>]*values=\"([^\"]*)\"" svg) second (#(str/split % #";")))]
    (t/is (asvg/svg-smil-morph? shape track))
    (t/is (not (asvg/svg-smil-morph? (assoc shape :type :rect) track)))
    (t/is (seq values) "on its outline")
    (t/is (apply = (map #(apply str (re-seq #"[MLCZ]" %)) values)) "every value of one structure")
    (t/is (str/includes? (first values) "M20,30") "from the triangle")
    (t/is (str/includes? (last values) "60,50") "to the flat box")))

(defn- region
  "The `[x y width height]` of the element `tag` with the id `id` in
  `svg`."
  [svg tag id]
  (some->> (re-find (re-pattern (str "<" tag " id=\"" id "\" x=\"([^\"]*)\" y=\"([^\"]*)\" width=\"([^\"]*)\" height=\"([^\"]*)\""))
                    svg)
           rest
           (mapv d/parse-double)))

(t/deftest an-svg-morph-keeps-its-effects-and-strokes-around-it
  ;; a 40 by 40 triangle at 20, 30 whose outline grows to 300 wide
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 100})
        shape  (assoc (path-layer triangle) :fills [{:fill-color "#000000" :fill-opacity 1}])
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/set-outline-at shape 0 (ctao/outline-of shape))
                   (cta/set-outline-at shape 1000 (plain-path [[0 0] [300 0] [0 40]])))
        markup (str "<path d=\"" (:content shape) "\" data-penpot-outline=\"\" fill=\"#000000\"></path>")
        holds? (fn [[x y w h] x0 x1]
                 (and (<= x x0) (>= (+ x w) x1) (<= y 30) (>= (+ y h) 70)))]
    (t/testing "a drop shadow: its filter holds the shadow of the whole morph"
      (let [shadowed (assoc shape :shadow [{:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 4 :spread 0
                                            :hidden false :color {:color "#000000" :opacity 0.5}}])
            svg      (asvg/timeline->svg tl (svg-board-with board shadowed) {sid {:markup markup}})
            box      (region svg "filter" (str "penpot-effects-" sid))]
        (t/is (some? box))
        (t/is (holds? box 20 324) (str "from the triangle to past the grown one: " box))))
    (t/testing "a layer blur: as far around it"
      (let [blurred (assoc shape :blur {:id (uuid/next) :type :layer-blur :value 6 :hidden false})
            svg     (asvg/timeline->svg tl (svg-board-with board blurred) {sid {:markup markup}})
            box     (region svg "filter" (str "penpot-effects-" sid))]
        (t/is (some? box))
        (t/is (holds? box 14 326) (str "with the blur around it: " box))))
    (t/testing "an outer stroke: its mask over the whole morph"
      (let [stroked (assoc shape :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2 :stroke-style :solid :stroke-alignment :outer}])
            mask-id (str "outer-stroke-render-2-" sid "-0")
            markup  (str "<g id=\"shape-" sid "\"><g class=\"fills\" id=\"fills-" sid "\">" markup "</g>"
                         "<g id=\"strokes-r-" sid "\" class=\"strokes\"><g class=\"outer-stroke-shape\"><defs>"
                         "<mask id=\"" mask-id "\" x=\"17\" y=\"27\" width=\"46\" height=\"46\" maskUnits=\"userSpaceOnUse\">"
                         "</mask></defs></g></g></g>")
            svg     (asvg/timeline->svg tl (svg-board-with board stroked) {sid {:markup markup}})
            box     (region svg "mask" mask-id)]
        (t/is (holds? box 20 320) (str "from the triangle to the grown one: " box))))))

(t/deftest an-svg-morph-keeps-its-fills-at-rest
  ;; two fills: their pattern stays over the box at rest, as the canvas
  ;; draws them while the outline plays (it is a box that sizes that
  ;; takes its pattern along)
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 100})
        shape  (path-layer triangle)
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/set-outline-at shape 0 (ctao/outline-of shape))
                   (cta/set-outline-at shape 1000 (plain-path [[0 0] [300 0] [0 40]])))
        markup (str "<g id=\"shape-" sid "\"><defs><pattern patternUnits=\"userSpaceOnUse\" x=\"20\" y=\"30\""
                    " width=\"40\" height=\"40\" id=\"fill-0-render-1\"><g><rect width=\"40\" height=\"40\""
                    " style=\"fill:#ff0000\"></rect><rect width=\"40\" height=\"40\" style=\"fill:#ffffff\"></rect>"
                    "</g></pattern></defs><g class=\"fills\" id=\"fills-" sid "\"><path d=\"" (:content shape)
                    "\" data-penpot-outline=\"\" fill=\"url(#fill-0-render-1)\"></path></g></g>")
        svg    (asvg/timeline->svg tl (svg-board-with board shape) {sid {:markup markup}})]
    (t/is (str/includes? svg "patternUnits=\"userSpaceOnUse\" x=\"20\" y=\"30\""))
    (t/is (not (str/includes? svg "objectBoundingBox")))))

(t/deftest a-turned-svg-morph-keeps-its-shadow-around-it
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 400})
        shape  (-> (path-layer triangle :rotation 30)
                   (assoc :fills [{:fill-color "#000000" :fill-opacity 1}]
                          :shadow [{:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 4 :spread 0
                                    :hidden false :color {:color "#000000" :opacity 0.5}}]))
        sid    (:id shape)
        wide   (plain-path [[0 0] [300 0] [0 40]])
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/set-outline-at shape 0 (ctao/outline-of shape))
                   (cta/set-outline-at shape 1000 wide))
        drawn  (path/calc-selrect (ctao/outline->content shape (get-in tl [:tracks sid]) wide))
        markup (str "<path d=\"" (:content shape) "\" data-penpot-outline=\"\" fill=\"#000000\"></path>")
        svg    (asvg/timeline->svg tl (svg-board-with board shape) {sid {:markup markup}})
        [x y w h] (region svg "filter" (str "penpot-effects-" sid))]
    (t/is (some? x))
    (t/is (and (<= x (:x drawn)) (<= y (:y drawn))
               (>= (+ x w) (+ (:x drawn) (:width drawn))) (>= (+ y h) (+ (:y drawn) (:height drawn))))
          (str "the turned outline at 1 s, " drawn ", within " [x y w h]))))

(t/deftest lottie-morphs-a-path-by-its-vertices
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        shape  (assoc (path-layer triangle) :fills [{:fill-color "#000000" :fill-opacity 1}])
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id (:id board) :duration 1000})
                   (cta/set-outline-at shape 0 (ctao/outline-of shape))
                   (cta/set-outline-at shape 1000 (plain-path [[0 0] [40 0] [40 20] [0 20]])))
        doc    (alottie/timeline->lottie tl (svg-board-with board shape))
        sh     (filter #(= "sh" (:ty %)) (lottie-items-of (get-in doc [:layers 0 :shapes])))
        frames (get-in (first sh) [:ks :k])]
    (t/is (= 1 (count sh)) "one subpath")
    (t/is (= 1 (get-in (first sh) [:ks :a])) "that plays")
    (t/is (apply = (map #(count (:v (first (:s %)))) frames)) "as many vertices at every keyframe")
    (t/is (= [20.0 30.0] (mapv double (first (:v (first (:s (first frames))))))) "from the triangle")
    (t/is (some #(= [60.0 50.0] (mapv double %)) (:v (first (:s (last frames))))) "to the flat box")))

;; PROPERTY LINKS (Penpot Motion)

(defn- car-and-wheel
  "A board at 100,100 with a car at 50,100 and a wheel inside it, the
  car moving 100 to the right over a second."
  []
  (let [board (cts/setup-shape {:type :frame :x 100 :y 100 :width 800 :height 600})
        car   (cts/setup-shape {:type :rect :x 150 :y 200 :width 100 :height 50})
        wheel (cts/setup-shape {:type :circle :x 160 :y 240 :width 20 :height 20 :rotation 10})
        bid   (:id board)
        tl    (-> (cta/make-timeline {:board-id bid :duration 1000})
                  (cta/add-keyframe (:id car) {:time 0 :property :x :value 50 :easing :ease-in})
                  (cta/add-keyframe (:id car) {:time 1000 :property :x :value 150}))]
    {:car (:id car)
     :wheel (:id wheel)
     :timeline tl
     :objects {bid (assoc board :shapes [(:id car) (:id wheel)])
               (:id car) (assoc car :frame-id bid :parent-id bid)
               (:id wheel) (assoc wheel :frame-id bid :parent-id bid)}}))

(t/deftest a-link-with-a-range-maps-its-source
  ;; a slider (the car) from x 50 to 150 turns a needle (the wheel) from 0
  ;; to 270 degrees
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        tl     (-> timeline
                   (cta/remove-property car :x nil)
                   (cta/add-keyframe car {:time 0 :property :x :value 0 :easing :linear})
                   (cta/add-keyframe car {:time 1000 :property :x :value 200}))
        ranged (fn [& {:as extra}]
                 (cta/set-link tl wheel (merge {:property :rotation :source car :source-property :x
                                                :input [50 150] :output [0 270]}
                                               extra)))
        rot    #(get-in (values-at %1 objects %2) [wheel :rotation])
        near?  (fn [expected actual] (mth/close? (double expected) (double actual) 0.6))]
    (t/is (cta/valid-timeline? (ranged)))
    (t/is (= [:property :source :source-property :input :output]
             (keys (first (get-in (ranged) [:tracks wheel :links]))))
          "a clamp and a linear curve as absence")
    (t/testing "from the start of its output to its end through its input, kept within"
      (t/is (every? true? (map near? [0 0 135 270 270] (map #(rot (ranged) %) [0 250 500 750 1000])))))
    (t/testing "past its input, on a straight line"
      (t/is (every? true? (map near? [-135 405] (map #(rot (ranged :clamp false) %) [0 1000])))))
    (t/testing "along a curve"
      (t/is (near? (* 270 (cta/easing-progress :ease-in 0.5)) (rot (ranged :easing :ease-in) 500))))
    (t/testing "along a bezier or a spring, as a keyframe eases"
      (let [bezier {:type :bezier :curve [0.34 1.56 0.64 1.0]}
            spring {:type :spring :stiffness 600 :damping 15 :mass 1}]
        (t/is (cta/valid-timeline? (ranged :easing bezier)))
        (t/is (cta/valid-timeline? (ranged :easing spring)))
        (t/is (near? (* 270 (cta/easing-progress bezier 0.5)) (rot (ranged :easing bezier) 500)))
        ;; at a moment it samples (a sixtieth of a second apart)
        (t/is (near? (* 270 (cta/easing-progress spring 0.5)) (rot (ranged :easing spring) 500)))
        (t/is (> (reduce max (map #(rot (ranged :easing spring) %) (range 250 751 10))) 275)
              "a spring swings past the end of its output")
        (t/is (not (cta/valid-timeline? (ranged :easing :bounce))) "not a curve a keyframe knows")))
    (t/testing "a delay plays it later"
      (t/is (near? (rot (ranged) 400) (rot (ranged :delay 100) 500))))
    (t/testing "a range takes both ends"
      (t/is (nil? (:input (cta/link-of (cta/set-link tl wheel {:property :rotation :source car :source-property :x
                                                               :input [0 1]})
                                       wheel :rotation)))))))

(t/deftest a-linked-property-plays-its-source
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        tl  (cta/set-link timeline wheel {:property :rotation :source car :source-property :x :factor 3.6})
        rot #(get-in (values-at %1 objects %2) [wheel :rotation])
        x   #(get-in (values-at timeline objects %) [car :x])]
    (t/is (= [{:property :rotation :source car :source-property :x :factor 3.6 :offset 0 :delay 0
               :clamp true :easing :linear}]
             (cta/links-of tl wheel)))
    (t/is (cta/valid-timeline? tl))
    (t/testing "rest + factor × (source − its rest), eased as the source is"
      (t/is (close-all? [10 370] [(rot tl 0) (rot tl 1000)]))
      (t/is (close? (+ 10 (* 3.6 (- (x 400) 50))) (rot tl 400))))
    (t/testing "a delay plays it later"
      (let [late (cta/set-link tl wheel (assoc (cta/link-of tl wheel :rotation) :delay 200))]
        (t/is (close? (rot tl 400) (rot late 600)))
        (t/is (= [:property :source :source-property :factor :delay]
                 (keys (first (get-in late [:tracks wheel :links]))))
              "only what differs from the defaults is stored")))
    (t/testing "an offset, also from a source that stands still"
      (let [still (cta/set-link timeline wheel {:property :opacity :source car :source-property :rotation :offset -0.5})]
        (t/is (close? 0.5 (get-in (values-at still objects 300) [wheel :opacity])))))
    (t/testing "it loops where its source loops"
      (let [looped (cta/toggle-slot-flag tl car :loops :x nil)]
        (t/is (contains? (get-in (cta/resolve-animations looped objects) [:tracks wheel :loops]) :rotation))))
    (t/testing "a chain links through, a cycle links nothing"
      (let [chain (cta/set-link tl car {:property :y :source wheel :source-property :rotation :factor 0.5})]
        (t/is (close? (+ 100 (* 0.5 (- (rot tl 1000) 10))) (get-in (values-at chain objects 1000) [car :y]))))
      (let [cycle (-> timeline
                      (cta/set-link wheel {:property :rotation :source car :source-property :y})
                      (cta/set-link car {:property :y :source wheel :source-property :rotation}))]
        (t/is (close? 10 (get-in (values-at cycle objects 1000) [wheel :rotation] 10)))))
    (t/testing "removing the link, or its source, unlinks"
      (t/is (nil? (get-in (cta/remove-link tl wheel :rotation) [:tracks wheel])) "nothing left of the track")
      (t/is (empty? (cta/links-of (cta/remove-shapes tl [car]) wheel))))))

(t/deftest the-properties-a-link-plays
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        tl (cta/set-link timeline wheel {:property :rotation :source car :source-property :x})]
    (t/is (= #{[wheel :rotation]} (cta/played-link-slots tl objects)))
    (t/is (= #{} (cta/played-link-slots tl (dissoc objects car))) "its source gone, its own keyframes play")
    (t/is (= #{} (cta/played-link-slots (cta/set-link tl car {:property :x :source wheel :source-property :rotation})
                                        objects))
          "linked in a cycle, neither")))

(t/deftest a-follower-of-a-carried-leader-exports-to-lottie-by-keyframes
  ;; the layer of its leader would not pass on what the groups do
  (let [{:keys [group leader other follower objects tl]} (carried-scene)
        objects (-> objects
                    (assoc-in [group :name] "group")
                    (assoc-in [leader :name] "leader")
                    (assoc-in [other :name] "other")
                    (assoc-in [follower :name] "follower"))
        check   (fn [tl what]
                  (let [doc (alottie/timeline->lottie tl objects)
                        fol (lottie-layer doc objects follower)]
                    (t/is (nil? (:parent fol)) what)
                    (t/is (empty? (lottie-pose-misses (:layers doc) tl objects follower)) (str what ", where the canvas shows it"))))]
    (check (-> (moved-x tl group 60 100) (cta/set-follow follower {:leader leader}))
           "a leader its group carries")
    (check (-> (moved-x tl leader 100 100) (moved-x other 60 100) (cta/set-follow follower {:leader group}))
           "a group whose layers play")))

(t/deftest a-link-follows-the-curve-of-its-source
  ;; the car swerves along a motion path: its x leaves its first keyframe
  ;; with a handle 300 out
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        curved (-> timeline
                   (cta/remove-property car :x nil)
                   (cta/add-keyframe car {:time 0 :property :x :value 0 :easing :linear :path-out 300})
                   (cta/add-keyframe car {:time 1000 :property :x :value 100}))
        x      #(get-in (values-at curved objects %) [car :x])]
    (t/is (> (x 250) 100) "past its end, along the curve")
    (doseq [factor [1 2]]
      (let [tl  (cta/set-link curved wheel {:property :rotation :source car :source-property :x :factor factor})
            rot #(get-in (values-at tl objects %) [wheel :rotation])]
        (doseq [t [250 500 750]]
          (t/is (close? (+ 10 (* factor (- (x t) 50))) (rot t))
                (str "rest + factor × (source − its rest), factor " factor " at " t " ms")))))))

(t/deftest half-a-range-links-as-no-range
  ;; data that did not go through `set-link`: an input without an output
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        tl     (assoc-in timeline [:tracks wheel :links]
                         [{:property :rotation :source car :source-property :x :factor 3.6 :input [0 1]}])
        looped (cta/toggle-slot-flag tl car :loops :x nil)]
    (t/is (close? (+ 10 (* 3.6 (- (get-in (values-at tl objects 400) [car :x]) 50)))
                  (get-in (values-at tl objects 400) [wheel :rotation]))
          "it maps by its factor")
    (t/is (contains? (get-in (cta/resolve-animations looped objects) [:tracks wheel :loops]) :rotation)
          "and loops where its source loops")))

#?(:cljs
   (t/deftest a-timeline-resolves-once-while-it-and-its-objects-stay
     (let [{:keys [car wheel timeline objects]} (car-and-wheel)
           tl   (cta/set-link timeline wheel {:property :rotation :source car :source-property :x :factor 3.6})
           once (cta/resolve-animations tl objects)]
       (t/is (identical? once (cta/resolve-animations tl objects)) "every frame reads the same")
       (t/is (not (identical? once (cta/resolve-animations tl (assoc-in objects [car :name] "Car"))))
             "other objects resolve it anew")
       (t/is (not (identical? once (cta/resolve-animations (assoc tl :duration 2000) objects)))
             "and so does another timeline"))))

;; WIGGLES (Penpot Motion)

(defn- shaken
  "The values of `property` of `id` in `timeline` over `objects` at each
  of `times`."
  [timeline objects id property times]
  (let [resolved (cta/resolve-animations timeline objects)]
    (mapv #(get-in (cta/values-at resolved %) [id property]) times)))

(t/deftest a-wiggle-is-stored-with-its-seed-and-without-defaults
  (let [{:keys [wheel timeline]} (car-and-wheel)
        tl (cta/set-wiggle timeline wheel {:property :rotation :frequency 2 :amplitude 10
                                           :octaves 1 :start 0 :fade 0})]
    (t/is (cta/valid-timeline? tl))
    (t/is (= #{:property :frequency :amplitude :seed}
             (set (keys (first (get-in tl [:tracks wheel :wiggles])))))
          "a new seed; one octave, a start and a fade of 0 as absence")
    (t/is (= {:property :rotation :frequency 2 :amplitude 10 :octaves 1 :start 0 :fade 0
              :seed (:seed (cta/wiggle-of tl wheel :rotation))}
             (cta/wiggle-of tl wheel :rotation)))
    (t/testing "setting it again keeps one wiggle of the property, and its seed"
      (let [again (cta/set-wiggle tl wheel (assoc (cta/wiggle-of tl wheel :rotation) :amplitude 20))]
        (t/is (= 1 (count (cta/wiggles-of again wheel))))
        (t/is (= (:seed (cta/wiggle-of tl wheel :rotation)) (:seed (cta/wiggle-of again wheel :rotation))))))
    (t/testing "removing it leaves no track of a layer with nothing else"
      (t/is (nil? (get-in (cta/remove-wiggle tl wheel :rotation) [:tracks wheel]))))
    (t/testing "within its limits"
      (t/is (cta/valid-wiggle? {:property :x :frequency cta/max-wiggle-frequency
                                :amplitude cta/max-wiggle-amplitude :seed 1}))
      (t/is (cta/valid-wiggle? {:property :x :frequency cta/min-wiggle-frequency :amplitude 0 :seed 1}))
      (t/is (not (cta/valid-wiggle? {:property :x :frequency 0.005 :amplitude 1 :seed 1})))
      (t/is (not (cta/valid-wiggle? {:property :x :frequency 1 :amplitude 100001 :seed 1})))
      (t/is (not (cta/valid-wiggle? {:property :x :frequency 1 :amplitude 1 :seed 1 :start 3000000000})))
      (t/is (= 2000000000 (:start (cta/wiggle-of (cta/set-wiggle timeline wheel {:property :x :frequency 1 :amplitude 1
                                                                                 :start 2000000000.4})
                                                 wheel :x)))
            "a time rounded, whole"))))

(t/deftest the-rows-a-wiggle-shakes
  (let [{:keys [wheel timeline]} (car-and-wheel)
        tl (-> timeline
               (cta/set-wiggle wheel {:property :position :frequency 2 :amplitude 10})
               (cta/set-wiggle wheel {:property :scale :frequency 2 :amplitude 0.1})
               (cta/set-wiggle wheel {:property :rotation :frequency 2 :amplitude 10}))]
    (t/is (= #{:x :y :scale-x :scale-y :rotation} (cta/wiggled-slots (cta/get-track tl wheel)))
          "the position shakes x and y, the scale both scales")
    (t/is (= #{} (cta/wiggled-slots nil)) "no track: none")))

(t/deftest a-wiggle-may-shake-a-span-of-the-timeline
  (t/is (not (cta/limited-wiggle? {:property :x})) "all of it")
  (t/is (not (cta/limited-wiggle? {:property :x :start 0})))
  (t/is (cta/limited-wiggle? {:property :x :start 300}) "from a start")
  (t/is (cta/limited-wiggle? {:property :x :end 800}) "to an end")
  (t/is (cta/limited-wiggle? {:property :x :start 0 :end 800})))

(t/deftest a-new-wiggle-takes-the-place-of-those-that-shake-its-rows
  (let [{:keys [wheel timeline]} (car-and-wheel)
        with  (fn [tl & wiggles]
                (reduce #(cta/set-wiggle %1 wheel %2) tl wiggles))
        props #(mapv (juxt :property :seed) (cta/wiggles-of % wheel))
        x     {:property :x :frequency 2 :amplitude 10 :seed 1}
        pos   {:property :position :frequency 2 :amplitude 10 :seed 2}
        rot   {:property :rotation :frequency 2 :amplitude 10 :seed 3}]
    (t/is (= [[:position 2] [:rotation 3]] (props (with timeline x rot pos)))
          "the position in the place of x: x shakes once")
    (t/is (= [[:x 1] [:rotation 3]] (props (with timeline pos rot x)))
          "x in the place of the position: y shakes no more")
    (t/is (= [[:rotation 3] [:position 2]] (props (with timeline rot pos)))
          "nothing in its way: last")
    (t/testing "a wiggle changed in place keeps its place and seed"
      (let [tl (with timeline x rot)]
        (t/is (= [[:x 1] [:rotation 3]] (props (cta/set-wiggle tl wheel (assoc x :amplitude 20)))))
        (t/is (= [[:y 1] [:rotation 3]] (props (cta/set-wiggle tl wheel (assoc x :property :y) :replaced :x))))))
    (t/testing "an old pair heals on the next edit"
      (let [pair (assoc-in timeline [:tracks wheel] {:shape-id wheel :keyframes [] :wiggles [x pos]})]
        (t/is (= [[:x 1]] (props (cta/set-wiggle pair wheel (assoc x :amplitude 5)))))))))

(t/deftest a-pasted-wiggle-takes-the-place-of-those-that-shake-its-rows
  (let [{:keys [wheel timeline]} (car-and-wheel)
        target (cta/set-wiggle timeline wheel {:property :x :frequency 2 :amplitude 10 :seed 1})
        track  {:wiggles [{:property :position :frequency 3 :amplitude 5 :seed 2}]}
        props  #(mapv :property (cta/wiggles-of (:timeline %) wheel))]
    (t/is (= [:position] (props (cta/paste-track target wheel track :replace))))
    (t/is (= [:position] (props (cta/paste-track target wheel track :merge))) "a merge too")))

(t/deftest a-new-wiggle-shakes-a-free-property
  (let [{:keys [wheel timeline]} (car-and-wheel)
        with   (fn [& properties]
                 (reduce #(cta/set-wiggle %1 wheel {:property %2 :frequency 2 :amplitude 10})
                         timeline properties))
        target #(cta/duplicate-wiggle-target %1 wheel %2)]
    (t/testing "free: none of its rows shakes"
      (t/is (= cta/wiggle-properties (cta/free-wiggle-properties timeline wheel)) "nothing shakes: all")
      (t/is (not-any? #{:position :x} (cta/free-wiggle-properties (with :x) wheel))
            "x shakes: neither x nor the position")
      (t/is (not-any? #{:x :y :position} (cta/free-wiggle-properties (with :position) wheel))
            "the position shakes x and y")
      (t/is (some #{:x} (cta/free-wiggle-properties (with :position) wheel :except :position))
            "but the position itself may shake x instead"))
    (t/testing "a duplicate: the same unit first"
      (t/is (= :y (target (with :x) :x)) "x: y, not the position")
      (t/is (= :width (target (with :position :scale) :position)) "neither x nor y")
      (t/is (= :scale-y (target (with :position :scale-x) :scale-x)) "not the scale")
      (t/is (= :rotate-x (target (with :rotation) :rotation)) "an angle")
      (t/is (= :position (target (with :opacity :rotation :rotate-x :rotate-y) :rotation))
            "no angle free: the first free one")
      (t/is (nil? (target (apply with (remove #{:x :y :scale-x :scale-y} cta/wiggle-properties)) :position))
            "none free: none"))
    (t/is (= [:length :angle :share :share]
             (map cta/wiggle-unit-kind [:x :rotate-y :scale :opacity])))))

(t/deftest an-animated-property-has-keyframes-or-a-wiggle
  ;; what the keyframe diamond of the Design tab shows
  (let [board (uuid/next)
        dot   (uuid/next)
        tl    (-> (cta/make-timeline {:board-id board :duration 1000})
                  (cta/add-keyframe dot {:time 0 :property :opacity :value 1})
                  (cta/add-keyframe dot {:time 0 :property :fill-color :index 0 :value "#ff0000"})
                  (cta/set-wiggle dot {:property :position :frequency 2 :amplitude 10}))
        animated? #(cta/animated-property? tl dot %1 %2)]
    (t/is (animated? :opacity nil) "with keyframes")
    (t/is (not (animated? :rotation nil)) "without")
    (t/is (animated? :x nil) "the wiggle of the position shakes x")
    (t/is (animated? :y nil) "and y")
    (t/is (not (animated? :x 0)) "not an indexed slot")
    (t/is (animated? :fill-color 0) "the keyframes of a fill")
    (t/is (not (animated? :fill-color 1)) "not those of another fill")
    (t/is (not (cta/animated-property? tl (uuid/next) :opacity nil)) "another layer")))

(t/deftest a-wiggle-shakes-what-a-property-plays
  (let [{:keys [car wheel timeline objects]} (car-and-wheel)
        wiggle {:property :rotation :frequency 4 :amplitude 10 :seed 42}
        tl     (cta/set-wiggle timeline wheel wiggle)
        times  (range 0 1001 10)
        rot    (shaken tl objects wheel :rotation times)]
    (t/testing "within its amplitude of where it rests (10 degrees), and moving"
      (t/is (every? #(<= 0 % 20.0001) rot))
      (t/is (< 2 (- (reduce max rot) (reduce min rot)))))
    (t/testing "the same each time for its seed, another way for another"
      (t/is (= rot (shaken (cta/set-wiggle timeline wheel wiggle) objects wheel :rotation times)))
      (t/is (not= rot (shaken (cta/set-wiggle timeline wheel (assoc wiggle :seed 43)) objects wheel :rotation times))))
    (t/testing "on top of the keyframes of a moving layer"
      (let [moving (cta/set-wiggle timeline car {:property :x :frequency 3 :amplitude 5 :seed 7})
            plain  (shaken timeline objects car :x times)
            shook  (shaken moving objects car :x times)]
        (t/is (every? #(<= (mth/abs %) 5.0001) (map - shook plain)))
        (t/is (some #(> (mth/abs %) 1) (map - shook plain)))))
    (t/testing "an opacity stays within 0 and 1"
      (let [faded (cta/set-wiggle timeline wheel {:property :opacity :frequency 5 :amplitude 0.8 :seed 3})]
        (t/is (every? #(<= 0 % 1) (shaken faded objects wheel :opacity times)))))
    (t/testing "a position shakes x and y each its own way, a scale both together"
      (let [moved  (cta/set-wiggle timeline wheel {:property :position :frequency 3 :amplitude 8 :seed 9})
            scaled (cta/set-wiggle timeline wheel {:property :scale :frequency 3 :amplitude 0.2 :seed 9})
            xs     (shaken moved objects wheel :x times)
            ys     (shaken moved objects wheel :y times)]
        (t/is (not= (map #(- % (first xs)) xs) (map #(- % (first ys)) ys)))
        ;; not along one line: how far y is from x changes, by whole pixels
        (t/is (< 4 (count (into #{} (map #(mth/round (- %2 %1)) xs ys)))))
        (t/is (= (shaken scaled objects wheel :scale-x times) (shaken scaled objects wheel :scale-y times)))))))

(t/deftest a-wiggle-shakes-within-its-span
  (let [{:keys [car timeline objects]} (car-and-wheel)
        tl     (cta/set-wiggle timeline car {:property :x :frequency 4 :amplitude 6 :seed 11
                                             :start 300 :end 700 :fade 100})
        plain  (fn [t] (first (shaken timeline objects car :x [t])))
        shook  (fn [t] (first (shaken tl objects car :x [t])))]
    (t/testing "the eased keyframes play as they were outside its span"
      (doseq [t [0 100 250 300 700 800 1000]]
        (t/is (mth/close? (plain t) (shook t) 0.01) (str "at " t))))
    (t/testing "and it shakes in it, growing over its fade"
      (t/is (some #(> (mth/abs (- (shook %) (plain %))) 0.5) (range 400 601 10)))
      (t/is (< (mth/abs (- (shook 310) (plain 310))) (* 6 0.11))))
    (t/testing "a span outside the timeline shakes nothing"
      (t/is (= (cta/resolve-animations timeline objects)
               (update (cta/resolve-animations (cta/set-wiggle timeline car {:property :x :frequency 4 :amplitude 6
                                                                             :seed 11 :start 2000})
                                               objects)
                       :tracks update car dissoc :wiggles))))))

(t/deftest a-wiggle-over-a-whole-loop-does-not-jump
  (let [{:keys [wheel timeline objects]} (car-and-wheel)
        looping (assoc timeline :playback :loop)
        tl      (cta/set-wiggle looping wheel {:property :rotation :frequency 3.3 :amplitude 10 :seed 5})
        [a b]   (shaken tl objects wheel :rotation [0 1000])]
    (t/is (mth/close? a b 0.001) "the same at the end as at the start")
    (t/is (> (mth/abs (- a 10)) 0.001) "and shaking from the start")))

(t/deftest a-wiggle-unrolls-a-looping-row
  (let [{:keys [car timeline objects]} (car-and-wheel)
        tl       (-> timeline
                     (cta/remove-property car :x nil)
                     (cta/add-keyframe car {:time 0 :property :x :value 50 :easing :linear})
                     (cta/add-keyframe car {:time 250 :property :x :value 150})
                     (cta/toggle-slot-flag car :loops :x nil)
                     (assoc :duration 1000))
        shook    (cta/set-wiggle tl car {:property :x :frequency 2 :amplitude 4 :seed 2 :start 600 :end 900})
        resolved (cta/resolve-animations shook objects)
        plain    (fn [t] (get-in (cta/values-at (cta/resolve-animations tl objects) t) [car :x]))]
    (t/is (not (contains? (get-in resolved [:tracks car :loops] #{}) :x)) "it loops no more")
    ;; each repeat 1 ms after the one before, as the exports unroll it
    (t/is (mth/close? (plain 400) (get-in (cta/values-at resolved 400) [car :x]) 0.5)
          "and plays its repeats where it does not shake")))

(t/deftest the-exports-play-a-wiggle
  (let [{:keys [wheel timeline objects]} (car-and-wheel)
        tl     (cta/set-wiggle timeline wheel {:property :rotation :frequency 4 :amplitude 10 :seed 42})
        lottie (alottie/timeline->lottie tl objects)
        layer  (d/seek #(= 1 (get-in % [:ks :r :a])) (:layers lottie))
        css    (acss/timeline->css tl objects)]
    (t/is (some? layer) "a layer of the Lottie turns")
    (t/is (< 8 (count (get-in layer [:ks :r :k]))) "through the shakes of the wiggle")
    (t/is (str/includes? css "rotate") "and so does the CSS")))

(t/deftest a-pasted-track-brings-its-wiggles
  (let [{:keys [car wheel timeline]} (car-and-wheel)
        wiggle {:property :rotation :frequency 3 :amplitude 12 :seed 21}
        track  (get-in (cta/set-wiggle timeline wheel wiggle) [:tracks wheel])
        pasted (:timeline (cta/paste-track (cta/set-wiggle timeline car (assoc wiggle :amplitude 1))
                                           car (assoc track :shape-id car) :merge))]
    (t/is (= [(merge {:octaves 1 :start 0 :fade 0} wiggle)] (cta/wiggles-of pasted car))
          "in place of the wiggle of the same property")))

(t/deftest a-wiggle-shakes-once-however-often-resolved
  ;; the exports resolve a resolved timeline again
  (let [{:keys [wheel timeline objects]} (car-and-wheel)
        tl    (cta/set-wiggle timeline wheel {:property :rotation :frequency 4 :amplitude 10 :seed 42})
        once  (cta/resolve-animations tl objects)
        twice (cta/resolve-animations once objects)]
    (t/is (nil? (get-in once [:tracks wheel :wiggles])))
    (t/is (= (map #(get-in (cta/values-at once %) [wheel :rotation]) (range 0 1001 50))
             (map #(get-in (cta/values-at twice %) [wheel :rotation]) (range 0 1001 50))))))

;; LAYERS RIDING A PATH (Penpot Motion)

(defn- road-and-car
  "A board at 0,0 with a road along y 300 from x 100 to 500, a ring (a
  circle of radius 100 round 400,300) and a car of 40 × 20 at 50,50
  riding the road, its progress from 0 to 1 over a second, evenly."
  []
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 800 :height 600})
        road    (cts/setup-shape {:type :path :content (path/from-string "M 100 300 L 500 300")})
        ring    (cts/setup-shape {:type :circle :x 300 :y 200 :width 200 :height 200})
        car     (cts/setup-shape {:type :rect :x 50 :y 50 :width 40 :height 20})
        trailer (cts/setup-shape {:type :rect :x 0 :y 50 :width 30 :height 20})
        bid     (:id board)
        shapes  [road ring car trailer]
        objects (into {bid (assoc board :shapes (mapv :id shapes))}
                      (map (fn [s] [(:id s) (assoc s :frame-id bid :parent-id bid)]))
                      shapes)
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/set-path-follow (:id car) {:path (:id road)})
                    (cta/add-keyframe (:id car) {:time 0 :property :path-progress :value 0 :easing :linear})
                    (cta/add-keyframe (:id car) {:time 1000 :property :path-progress :value 1}))]
    {:car (:id car) :road (:id road) :ring (:id ring) :trailer (:id trailer) :board bid
     :timeline tl :objects objects}))

(defn- heading
  "Which way the layer `id` of `objects` points as `timeline` shows it at
  `time`: the angle of its x axis, degrees within 0 to 360."
  [timeline objects id time]
  (let [o (point-at timeline objects id time (gpt/point 0 0))
        x (point-at timeline objects id time (gpt/point 1 0))]
    (mod (mth/degrees (mth/atan2 (- (:y x) (:y o)) (- (:x x) (:x o)))) 360)))

(t/deftest a-path-follow-is-stored-without-defaults
  (let [{:keys [car road trailer timeline]} (road-and-car)]
    (t/is (cta/valid-timeline? timeline))
    (t/is (= {:path road} (get-in timeline [:tracks car :path-follow])))
    (t/is (= {:path road :orient false :turn 0 :progress 0} (cta/path-follow-of timeline car)))
    (t/testing "a layer follows a leader or rides a path, not both"
      (t/is (nil? (get-in (cta/set-follow timeline car {:leader trailer}) [:tracks car :path-follow])))
      (t/is (nil? (get-in (-> timeline
                              (cta/set-follow trailer {:leader car})
                              (cta/set-path-follow trailer {:path road}))
                          [:tracks trailer :follow]))))
    (t/testing "riding none drops the keyframes of its progress, and the track left empty"
      (t/is (nil? (get-in (cta/set-path-follow timeline car nil) [:tracks car]))))
    (t/testing "the path removed, it rides none"
      (t/is (nil? (cta/path-follow-of (cta/remove-shapes timeline [road]) car))))))

(t/deftest a-layer-rides-its-path
  (let [{:keys [car road timeline objects]} (road-and-car)]
    (t/is (near? (gpt/point 100 300) (pivot-at timeline objects car 0)))
    (t/is (near? (gpt/point 300 300) (pivot-at timeline objects car 500)))
    (t/is (near? (gpt/point 500 300) (pivot-at timeline objects car 1000)))
    (t/testing "its own position keyframes do not play"
      (let [moving (-> timeline
                       (cta/add-keyframe car {:time 0 :property :x :value 0})
                       (cta/add-keyframe car {:time 1000 :property :x :value 300}))]
        (t/is (near? (gpt/point 300 300) (pivot-at moving objects car 500)))))
    (t/testing "an open path holds its ends"
      ;; at rest, without the keyframes of its progress
      (let [still (cta/set-path-follow timeline car nil)]
        (t/is (near? (gpt/point 500 300)
                     (pivot-at (cta/set-path-follow still car {:path road :progress 1.5}) objects car 500)))
        (t/is (near? (gpt/point 100 300)
                     (pivot-at (cta/set-path-follow still car {:path road :progress -0.5}) objects car 500)))))))

(t/deftest a-layer-turns-along-its-path
  (let [{:keys [car ring timeline objects]} (road-and-car)
        tl   (cta/set-path-follow timeline car {:path ring :orient true})
        walk (gpw/walker (get objects ring))]
    (doseq [[t share] [[0 0] [250 0.25] [600 0.6]]]
      (let [{:keys [point angle]} ((:at walk) share)]
        (t/is (near? point (pivot-at tl objects car t)) (str "on the ring at " t))
        (t/is (mth/close? (mod angle 360) (heading tl objects car t) 0.5) (str "along it at " t))))
    (t/testing "a turn of its own on top"
      (let [turned (cta/set-path-follow timeline car {:path ring :orient true :turn 90})]
        (t/is (mth/close? (mod (+ 90 (:angle ((:at walk) 0.25))) 360) (heading turned objects car 250) 0.5))))
    (t/testing "past the end of a closed outline, round again"
      (let [laps (-> tl
                     (cta/remove-property car :path-progress nil)
                     (cta/add-keyframe car {:time 0 :property :path-progress :value 1.25}))]
        (t/is (near? (:point ((:at walk) 0.25)) (pivot-at laps objects car 0)))))))

(t/deftest a-layer-rides-its-path-as-it-moves
  (let [{:keys [car road timeline objects]} (road-and-car)
        tl (-> timeline
               (cta/remove-property car :path-progress nil)
               (cta/set-path-follow car {:path road :progress 0.5})
               (cta/add-keyframe road {:time 0 :property :x :value 100 :easing :linear})
               (cta/add-keyframe road {:time 1000 :property :x :value 200}))]
    (t/is (near? (gpt/point 300 300) (pivot-at tl objects car 0)))
    (t/is (near? (gpt/point 400 300) (pivot-at tl objects car 1000)))))

(defn- in-group
  "`objects` with the layer `id` of the board `board` put in a new group
  with the box `x`,`y`,`w`,`h`, where it was among the layers of its
  parent; `[objects group-id]`."
  [objects board id x y w h]
  (let [parent (get-in objects [id :parent-id])
        group  (assoc (cts/setup-shape {:type :group :x x :y y :width w :height h})
                      :parent-id parent :frame-id board :shapes [id])]
    [(-> objects
         (assoc (:id group) group)
         (assoc-in [id :parent-id] (:id group))
         (update-in [parent :shapes] (fn [ids] (mapv #(if (= id %) (:id group) %) ids))))
     (:id group)]))

(t/deftest a-layer-rides-its-path-as-its-group-moves-it
  (let [{:keys [board car road timeline objects]} (road-and-car)
        [objects group] (in-group objects board road 100 290 400 20)
        tl (-> timeline
               (cta/add-keyframe group {:time 0 :property :y :value 290 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :y :value 390}))]
    (t/is (near? (gpt/point 300 350) (pivot-at tl objects car 500)) "halfway along the road, the road 50 down")
    (t/is (near? (gpt/point 500 400) (pivot-at tl objects car 1000)))
    (t/testing "baked for the exports"
      (let [baked (ctaf/bake-follows tl objects)]
        (doseq [t [0 330 700 1000]]
          (t/is (< (gpt/distance (pivot-at tl objects car t) (pivot-at baked objects car t)) 0.6)
                (str "where it rides, at " t)))))
    (t/testing "in the same group as its path, the group moves it already"
      (let [objects (-> objects
                        (update-in [board :shapes] (partial filterv #(not= car %)))
                        (update-in [group :shapes] conj car)
                        (assoc-in [car :parent-id] group))]
        (t/is (near? (gpt/point 500 300) (pivot-at tl objects car 1000)) "by its own modifiers")))))

(t/deftest a-hand-reaches-a-goal-its-group-moves
  (let [{:keys [board tl objects arm-hand goal]} (arm-scene)
        [objects group] (in-group objects board goal 240 140 10 10)
        tl (-> tl
               (cta/add-keyframe group {:time 0 :property :x :value 240 :easing :linear})
               (cta/add-keyframe group {:time 1000 :property :x :value 280})
               (cta/set-ik arm-hand {:goal goal}))]
    (doseq [[t x] [[0 245] [500 265] [1000 285]]]
      (t/is (near? (gpt/point x 145) (pivot-at tl objects arm-hand t)) (str "on the goal at " t)))
    (t/testing "a group goal whose layers move"
      (let [tl (-> tl
                   (update :tracks dissoc group)
                   (cta/add-keyframe goal {:time 0 :property :x :value 240 :easing :linear})
                   (cta/add-keyframe goal {:time 1000 :property :x :value 280})
                   (cta/set-ik arm-hand {:goal group}))]
        (t/is (near? (gpt/point 285 145) (pivot-at tl objects arm-hand 1000)) "on the pivot of its box")))
    (t/testing "baked for the exports"
      (let [baked (ctaf/bake-follows tl objects)]
        (doseq [t [0 330 700 1000]]
          (t/is (< (gpt/distance (pivot-at tl objects arm-hand t) (pivot-at baked objects arm-hand t)) 0.6)
                (str "where it reaches, at " t)))))
    (t/testing "a group following the hand it holds the goal of"
      (let [tl (-> tl
                   (update :tracks dissoc group)
                   (cta/set-follow group {:leader arm-hand}))]
        (t/is (= :loop (ctaf/ik-problem tl objects arm-hand)))
        (t/is (some? (ctaf/timeline->modif-tree tl objects 500)) "plays, with no endless loop")))))

(t/deftest a-layer-follows-one-riding-a-path
  (let [{:keys [car trailer timeline objects]} (road-and-car)
        tl    (cta/set-follow timeline trailer {:leader car})
        moved (gpt/subtract (pivot-at tl objects trailer 1000) (pivot-at tl objects trailer 0))]
    (t/is (near? (gpt/point 400 0) moved) "along with it")))

(t/deftest a-path-ridden-bakes-into-keyframes
  (let [{:keys [car ring timeline objects]} (road-and-car)
        tl    (cta/set-path-follow timeline car {:path ring :orient true})
        baked (ctaf/bake-follows tl objects)
        track (get-in baked [:tracks car])]
    (t/is (nil? (:path-follow track)))
    (t/is (not-any? #(= :path-progress (:property %)) (:keyframes track)))
    (t/is (some #(= :rotation (:property %)) (:keyframes track)))
    (doseq [t [0 330 700 1000]]
      (let [live  (pivot-at tl objects car t)
            again (pivot-at baked objects car t)]
        (t/is (< (gpt/distance live again) 0.6) (str "where it rides, at " t))))))

(t/deftest a-rider-shakes-around-its-path
  (let [{:keys [car trailer timeline objects]} (road-and-car)
        tl    (cta/set-wiggle timeline car {:property :position :frequency 4 :amplitude 10 :seed 5})
        times (range 0 1001 25)
        off   (mapv #(gpt/subtract (pivot-at tl objects car %) (pivot-at timeline objects car %)) times)]
    (t/testing "a wiggle of its position shakes it around the road, within its amplitude"
      (t/is (every? #(and (<= (mth/abs (:x %)) 10.001) (<= (mth/abs (:y %)) 10.001)) off))
      (t/is (some #(> (mth/abs (:x %)) 1) off) "along")
      (t/is (some #(> (mth/abs (:y %)) 1) off) "and across"))
    (t/testing "the exports play it as the canvas"
      (let [baked (ctaf/bake-follows tl objects)]
        (doseq [t [0 250 500 750 1000]]
          (t/is (< (gpt/distance (pivot-at tl objects car t) (pivot-at baked objects car t)) 0.6)
                (str "at " t)))))
    (t/testing "growing moves it not off the road"
      (let [grown (-> timeline
                      (cta/add-keyframe car {:time 0 :property :width :value 40})
                      (cta/add-keyframe car {:time 1000 :property :width :value 120}))]
        (doseq [t [0 500 1000]]
          (t/is (near? (pivot-at timeline objects car t) (pivot-at grown objects car t)) (str "at " t)))))
    (t/testing "a link sets no place for it"
      (let [moving (-> timeline
                       (cta/add-keyframe trailer {:time 0 :property :x :value 0})
                       (cta/add-keyframe trailer {:time 1000 :property :x :value 200}))
            linked (assoc-in moving [:tracks car :links] [{:property :x :source trailer :source-property :x}
                                                          {:property :rotation :source trailer
                                                           :source-property :x}])]
        (t/is (near? (pivot-at moving objects car 500) (pivot-at linked objects car 500)))
        (t/is (= [:rotation]
                 (mapv :property (cta/links-of (cta/set-path-follow (cta/set-path-follow linked car nil) car
                                                                    {:path (:path (cta/path-follow-of linked car))})
                                               car)))
              "and goes as it starts riding; a link of another property stays")))))

(t/deftest what-a-layer-can-ride
  (let [{:keys [car road ring board timeline objects]} (road-and-car)
        text  (cts/setup-shape {:type :text :x 0 :y 0 :width 10 :height 10})
        objs  (assoc objects (:id text) (assoc text :frame-id board :parent-id board))]
    (t/is (cltl/can-ride-path? objs timeline car road))
    (t/is (cltl/can-ride-path? objs timeline car ring))
    (t/is (not (cltl/can-ride-path? objs timeline car car)) "not itself")
    (t/is (not (cltl/can-ride-path? objs timeline car board)) "not its board")
    (t/is (not (cltl/can-ride-path? objs timeline car (:id text))) "nor a shape without an outline")
    (t/is (not (cltl/can-ride-path? objs (cta/set-path-follow timeline road {:path car}) car road))
          "nor a path riding it")
    (t/is (= #{road ring} (into #{} (filter #{road ring}) (cltl/ride-paths objs timeline car))))))

(t/deftest properties-that-go-together-share-an-area
  (t/is (every? #(keyword? (cta/property-area %)) cta/animatable-properties)
        "every animatable property has one")
  (t/is (= #{:geometry} (into #{} (map cta/property-area)
                              [:x :y :width :height :rotation :scale-x :scale-y
                               :rotate-x :rotate-y :translate-z :path-progress :content]))
        "what moves, turns and sizes a layer about its pivot")
  (t/is (= #{:light} (into #{} (map cta/property-area) [:light-angle :light-height :light-ambient])))
  (t/is (= #{:camera} (into #{} (map cta/property-area) [:perspective :perspective-x :perspective-y])))
  (t/is (= [:fill :fill :stroke :stroke :stroke :trim :radius :shadow]
           (mapv cta/property-area [:fill-color :fill-opacity :stroke-color :stroke-opacity
                                    :stroke-width :trim-end :r3 :shadow-blur])))
  (t/is (= [:opacity :blur :background-blur :unknown]
           (mapv cta/property-area [:opacity :blur :background-blur :unknown]))
        "the others are areas of their own"))

(t/deftest a-dashed-stroke-plays-its-dash-gap-and-offset
  ;; a dashed square, its dashes growing and marching along it
  (let [stroke  {:stroke-color "#000000" :stroke-opacity 1 :stroke-width 2 :stroke-style :dashed
                 :stroke-alignment :center :stroke-dash 4 :stroke-gap 4}
        shape   (assoc (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 100}) :strokes [stroke])
        sid     (:id shape)
        tl      (-> (mk-timeline)
                    (assoc :duration 1000)
                    (cta/add-keyframe sid {:time 0 :property :stroke-dash :index 0 :value 4 :easing :linear})
                    (cta/add-keyframe sid {:time 1000 :property :stroke-dash :index 0 :value 12})
                    (cta/add-keyframe sid {:time 0 :property :stroke-dash-offset :index 0 :value 0 :easing :linear})
                    (cta/add-keyframe sid {:time 1000 :property :stroke-dash-offset :index 0 :value 40}))
        at      (fn [t] (-> (ctaf/timeline->modif-tree tl {sid shape} t)
                            (get-in [sid :modifiers])
                            (cta/appearance-changes)
                            (get-in [:strokes 0])))]
    (t/testing "its dash and offset, mixed"
      (t/is (close? 8 (:stroke-dash (at 500))))
      (t/is (close? 20 (:stroke-dash-offset (at 500))))
      (t/is (= 4 (:stroke-gap (at 500))) "the gap as it is"))
    (t/testing "a dashed stroke takes them, others do not"
      (t/is (true? (cta/fits-keyframe? shape {:property :stroke-gap :index 0})))
      (t/is (false? (cta/fits-keyframe? (assoc-in shape [:strokes 0 :stroke-style] :solid)
                                        {:property :stroke-gap :index 0})))
      (t/is (= [:stroke-color :stroke-opacity :stroke-width :stroke-dash :stroke-gap :stroke-dash-offset]
               (:properties (d/seek #(= :stroke (:group %)) (cta/appearance-slots shape))))))
    (t/testing "the dash and gap a stroke without them draws"
      (t/is (= [12 12] (ctap/stroke-dash {:stroke-style :dashed :stroke-width 2}))))
    (t/is (= [:stroke :stroke :stroke] (mapv cta/property-area [:stroke-dash :stroke-gap :stroke-dash-offset])))))

(t/deftest gradients-play-in-svg-and-lottie
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid    (:id board)
        from   (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                 {:color "#0000ff" :opacity 1 :offset 1}])
        to     (linear-gradient [{:color "#0000ff" :opacity 1 :offset 0}
                                 {:color "#00ff00" :opacity 0.5 :offset 0.5}
                                 {:color "#ff0000" :opacity 1 :offset 1}]
                                :end-x 0 :end-y 1)
        shape  (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                 :fills [{:fill-color-gradient from :fill-opacity 1}]})
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id bid :duration 1000})
                   (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 0 :value from})
                   (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 0 :value to}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        markup (str "<g id=\"shape-" sid "\"><defs>"
                    "<linearGradient id=\"fill-color-gradient-r1-0\" x1=\"0\" y1=\"0\" x2=\"1\" y2=\"0\">"
                    "<stop offset=\"0\" stop-color=\"#ff0000\" stop-opacity=\"1\"></stop>"
                    "<stop offset=\"1\" stop-color=\"#0000ff\" stop-opacity=\"1\"></stop>"
                    "</linearGradient></defs>"
                    "<rect fill=\"url(#fill-color-gradient-r1-0)\"></rect></g>")]
    (t/testing "SVG: SMIL plays the points and as many stops as the gradient with most"
      (let [svg (asvg/timeline->svg tl objects {sid {:markup markup}})]
        (t/is (str/includes? svg "<animate attributeName=\"x2\""))
        (t/is (str/includes? svg "<animate attributeName=\"y2\""))
        (t/is (not (str/includes? svg "<animate attributeName=\"x1\"")))
        (t/is (str/includes? svg "<animate attributeName=\"stop-color\""))
        (t/is (str/includes? svg "<animate attributeName=\"stop-opacity\""))
        (t/testing "beside a copy at rest, for reduced motion"
          (t/is (= 5 (count (re-seq #"<stop " svg))))
          (t/is (str/includes? svg "fill-color-gradient-r1-0-rest")))))
    (t/testing "SVG: a radial one turns and widens on its transform, but on a path"
      (let [radial  #(assoc % :type :radial)
            objects (assoc-in objects [sid :fills 0 :fill-color-gradient] (radial from))
            tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                        (cta/add-keyframe sid {:time 0 :property :fill-gradient :index 0 :value (radial from)})
                        (cta/add-keyframe sid {:time 1000 :property :fill-gradient :index 0 :value (radial to)}))
            svg     (asvg/timeline->svg tl objects
                                        {sid {:markup (-> markup
                                                          (str/replace "linearGradient" "radialGradient"))}})
            track   (get-in tl [:tracks sid])]
        (t/is (str/includes? svg "<animateTransform type=\"rotate\" additive=\"sum\" attributeName=\"gradientTransform\""))
        (t/is (str/includes? svg "<animate attributeName=\"r\""))
        (t/is (not (asvg/svg-gradient-static? (get objects sid) track)))
        (t/is (asvg/svg-gradient-static? (assoc (get objects sid) :type :path) track))))
    (t/testing "SVG: a change of type, or a text, keeps it as it rests"
      (let [typed (cta/add-keyframe tl sid {:time 500 :property :fill-gradient :index 0
                                            :value (assoc to :type :radial)})]
        (t/is (asvg/svg-gradient-static? shape (get-in typed [:tracks sid])))
        (t/is (asvg/svg-gradient-static? (assoc shape :type :text) (get-in tl [:tracks sid])))
        (t/is (not (asvg/svg-gradient-static? shape (get-in tl [:tracks sid]))))))
    (t/testing "Lottie: its points and stops play, as many stops in each"
      (let [L    (alottie/timeline->lottie tl {bid board sid shape})
            fill (d/seek #(= "gf" (:ty %)) (get-in (first (:layers L)) [:shapes 0 :it]))]
        (t/is (= 3 (get-in fill [:g :p])))
        (t/is (= 1 (get-in fill [:g :k :a])))
        (t/is (= 1 (get-in fill [:e :a])))
        (t/is (= 0 (get-in fill [:s :a])))
        ;; 3 stops: offset and RGB, then offset and opacity
        (t/is (= 18 (count (get-in fill [:g :k :k 0 :s]))))
        (t/is (= 18 (count (get-in fill [:g :k :k 1 :s]))))))))

(t/deftest the-dashes-march-in-svg-and-lottie
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid    (:id board)
        shape  (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                 :strokes [{:stroke-color "#00ff00" :stroke-opacity 1 :stroke-width 2
                                            :stroke-style :dashed :stroke-alignment :center
                                            :stroke-dash 6}]})
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id bid :duration 1000})
                   (cta/add-keyframe sid {:time 0 :property :stroke-dash-offset :index 0 :value 0})
                   (cta/add-keyframe sid {:time 1000 :property :stroke-dash-offset :index 0 :value 24}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}]
    (t/testing "SVG: its dash, gap (12 by default) and offset"
      (let [css (asvg/svg-appearance-css tl objects)]
        (t/is (re-find #"stroke-dasharray: 6 12; stroke-dashoffset: 0;" css))
        (t/is (re-find #"stroke-dasharray: 6 12; stroke-dashoffset: 24;" css))))
    (t/testing "SVG: a trim takes the dash of its vectors"
      (let [trimmed (-> tl
                        (cta/add-keyframe sid {:time 0 :property :trim-end :value 0})
                        (cta/add-keyframe sid {:time 1000 :property :trim-end :value 1}))
            css     (asvg/svg-appearance-css trimmed objects)]
        (t/is (not (re-find #"stroke-dasharray: 6 12" css)))))
    (t/testing "Lottie: its offset plays, dash and gap as they are"
      (let [L      (alottie/timeline->lottie tl {bid board sid shape})
            stroke (d/seek #(= "st" (:ty %)) (get-in (first (:layers L)) [:shapes 0 :it]))
            [d g o] (:d stroke)]
        (t/is (= ["d" 6] [(:n d) (get-in d [:v :k])]))
        (t/is (= ["g" 12] [(:n g) (get-in g [:v :k])]))
        (t/is (= 1 (get-in o [:v :a])))
        (t/is (= [24] (get-in o [:v :k 1 :s])))))))

(defn- styled-text
  "A text of a paragraph of two spans, of 20 px and 10 px."
  []
  (let [span (fn [text size]
               {:text text :font-id "sourcesanspro" :font-family "sourcesanspro"
                :font-variant-id "regular" :font-size size :font-weight "400"
                :font-style "normal" :line-height "1.2" :letter-spacing "0"})]
    (cts/setup-shape
     {:type :text :x 0 :y 0 :width 100 :height 40
      :content {:type "root"
                :children [{:type "paragraph-set"
                            :children [{:type "paragraph" :font-size "20" :line-height "1.2"
                                        :letter-spacing "0"
                                        :children [(span "Big" "20") (span "small" "10")]}]}]}})))

(defn- played-text
  [tl shape time]
  (let [tree (ctaf/timeline->modif-tree tl {(:id shape) shape} time)]
    (ctm/apply-structure-modifiers shape (get-in tree [(:id shape) :modifiers]))))

(defn- spans-of
  [shape]
  (vec (txt/node-seq txt/is-text-node? (:content shape))))

(t/deftest the-type-style-of-a-text-plays
  (let [shape (styled-text)
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :font-size :value 20 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :font-size :value 40})
                  (cta/add-keyframe sid {:time 0 :property :letter-spacing :value 0 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :letter-spacing :value 4})
                  (cta/add-keyframe sid {:time 0 :property :line-height :value 1.2 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :line-height :value 2}))
        half  (played-text tl shape 500)
        [big small] (spans-of half)
        para  (first (txt/node-seq txt/is-paragraph-node? (:content half)))]
    (t/testing "the first span plays the size, the others keep their share"
      (t/is (= ["30" "15"] [(:font-size big) (:font-size small)]))
      (t/is (= "30" (:font-size para))))
    (t/testing "letters and lines of all spans and paragraphs"
      (t/is (= ["2" "2" "2"] (mapv :letter-spacing [big small para])))
      (t/is (= ["1.6" "1.6" "1.6"] (mapv :line-height [big small para]))))
    (t/testing "its words stay"
      (t/is (= ["Big" "small"] (mapv :text [big small]))))
    (t/testing "a transform takes it along, as the Design tab shows the text"
      (let [tree  (ctaf/timeline->modif-tree tl {sid shape} 500)
            shown (gsh/transform-shape shape (get-in tree [sid :modifiers]))]
        (t/is (= "30" (:font-size (first (spans-of shown)))))))
    (t/testing "the values at rest are those of its first span"
      (t/is (= [20.0 0.0 1.2 400.0]
               (mapv #(double (ctat/text-style-rest shape %)) ctat/text-style-properties))))
    (t/testing "only texts take them"
      (t/is (cta/fits-keyframe? shape {:property :font-size}))
      (t/is (not (cta/fits-keyframe? (assoc shape :type :rect) {:property :font-weight}))))))

(t/deftest the-weight-of-a-text-steps-to-the-faces-of-its-font
  (let [shape (styled-text)
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :font-weight :value 400 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :font-weight :value 700}))
        faces (fn [_ style weight]
                (let [w (if (< weight 550) "400" "700")]
                  {:font-variant-id (if (= "400" w) "regular" w) :font-weight w :font-style style}))]
    (try
      (ctat/set-font-weight-face! faces)
      (t/is (= ["regular" "400"] ((juxt :font-variant-id :font-weight) (first (spans-of (played-text tl shape 400))))))
      (t/is (= ["700" "700"] ((juxt :font-variant-id :font-weight) (first (spans-of (played-text tl shape 600))))))
      (finally
        (ctat/set-font-weight-face! nil)))
    (t/testing "without the faces, the weight alone"
      (t/is (= "700" (:font-weight (first (spans-of (played-text tl shape 1000)))))))))

(t/deftest an-edit-of-the-type-style-is-a-keyframe
  (let [shape   (styled-text)
        sid     (:id shape)
        objects {sid shape}
        resized (fn [size] (assoc-in objects [sid :content :children 0 :children 0 :children 0 :font-size] size))
        tl      (-> (mk-timeline)
                    (cta/add-keyframe sid {:time 0 :property :font-size :value 20})
                    (cta/add-keyframe sid {:time 1000 :property :font-size :value 40}))
        kf-at   (fn [tl time property]
                  (d/seek #(and (= time (:time %)) (= property (:property %)))
                          (get-in tl [:tracks sid :keyframes])))]
    (t/is (= 24.0 (double (:value (kf-at (cta/record-edit tl objects (resized "24") 500) 500 :font-size))))
          "an animated size records at the playhead")
    (t/testing "with auto-keyframe, a style edit records, a change of words not"
      (let [tl' (cta/record-unanimated (mk-timeline) objects (resized "24") [sid] 500)]
        (t/is (= [[0 20.0] [500 24.0]]
                 (mapv (juxt :time (comp double :value))
                       (sort-by :time (filter #(= :font-size (:property %)) (get-in tl' [:tracks sid :keyframes])))))))
      (let [reworded (assoc-in objects [sid :content :children 0 :children 0 :children 0 :text] "Huge")]
        (t/is (empty? (get-in (cta/record-unanimated (mk-timeline) objects reworded [sid] 500)
                              [:tracks sid :keyframes])))))))

(defn- sided-rect
  "A rectangle with a stroke 2 px wide all round, its four sides set, as
  the Design tab sets them on any edit of its width
  (`stroke-width-all-attrs`)."
  []
  (cts/setup-shape
   {:type :rect :x 0 :y 0 :width 100 :height 60
    :strokes [{:stroke-color "#000000" :stroke-opacity 1 :stroke-alignment :inner
               :stroke-style :solid :stroke-width 2
               :stroke-width-top 2 :stroke-width-right 2 :stroke-width-bottom 2 :stroke-width-left 2}]}))

(defn- played-stroke
  [tl shape time]
  (let [tree (ctaf/timeline->modif-tree tl {(:id shape) shape} time)]
    (first (:strokes (ctm/apply-structure-modifiers shape (get-in tree [(:id shape) :modifiers]))))))

(t/deftest the-sides-of-a-stroke-play-one-by-one
  (let [shape (sided-rect)
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :stroke-width-top :index 0 :value 2 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :stroke-width-top :index 0 :value 10}))
        half  (played-stroke tl shape 500)]
    (t/testing "the top side plays, the others stay"
      (t/is (= [6.0 2.0 2.0 2.0] (mapv #(double (get half %)) ctap/stroke-side-properties))))
    (t/testing "the width of the stroke follows its top side, as the Design tab keeps it"
      (t/is (mth/close? 6 (:stroke-width half))))
    (t/testing "only the sides of rectangles and boards"
      (t/is (cta/fits-keyframe? shape {:property :stroke-width-left :index 0}))
      (t/is (not (cta/fits-keyframe? shape {:property :stroke-width-left :index 1})))
      (t/is (not (cta/fits-keyframe? (assoc shape :type :circle) {:property :stroke-width-left :index 0}))))))

(t/deftest the-width-of-a-stroke-with-sides-takes-the-sides-along
  (let [shape (sided-rect)
        sid   (:id shape)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 2 :easing :linear})
                  (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 8})
                  (cta/add-keyframe sid {:time 0 :property :stroke-width-right :index 0 :value 4}))]
    (t/testing "every side without keyframes of its own"
      (t/is (= [8.0 4.0 8.0 8.0] (mapv #(double (get (played-stroke tl shape 1000) %)) ctap/stroke-side-properties))))
    (t/testing "a stroke without sides plays its width alone"
      (let [plain (update shape :strokes (fn [ss] (mapv #(apply dissoc % ctap/stroke-side-properties) ss)))
            width (-> (mk-timeline)
                      (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 2 :easing :linear})
                      (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 8}))
            out   (played-stroke width plain 1000)]
        (t/is (mth/close? 8 (:stroke-width out)))
        (t/is (not (ctap/sided-stroke? out)))))))

(t/deftest an-edit-of-a-side-records-the-side
  (let [shape   (sided-rect)
        sid     (:id shape)
        objects {sid shape}
        after   (update-in objects [sid :strokes 0] assoc :stroke-width-top 6 :stroke-width 6)
        kfs     (get-in (cta/record-unanimated (mk-timeline) objects after [sid] 500) [:tracks sid :keyframes])]
    (t/is (= #{:stroke-width-top} (into #{} (map :property) kfs))
          "not the width of the stroke, which would take the other sides along")
    (t/is (= [[0 2] [500 6]] (mapv (juxt :time :value) (sort-by :time kfs))))))

(t/deftest an-edit-of-the-width-of-a-stroke-with-sides-records-the-width
  (let [shape   (sided-rect)
        sid     (:id shape)
        objects {sid shape}
        ;; as the width field of the Design tab sets it: all sides along
        widen   (fn [objects width]
                  (update-in objects [sid :strokes 0] assoc :stroke-width width
                             :stroke-width-top width :stroke-width-right width
                             :stroke-width-bottom width :stroke-width-left width))]
    (t/testing "its width keyframes record an edit at the playhead"
      (let [tl  (-> (mk-timeline)
                    (cta/add-keyframe sid {:time 0 :property :stroke-width :index 0 :value 2})
                    (cta/add-keyframe sid {:time 1000 :property :stroke-width :index 0 :value 4}))
            tl' (cta/record-edit tl objects (widen objects 10) 1000)
            kf  (d/seek #(= 1000 (:time %)) (get-in tl' [:tracks sid :keyframes]))]
        (t/is (= [:stroke-width 10] ((juxt :property :value) kf)))))
    (t/testing "auto-keyframe records the width alone, the sides ending alike"
      (let [kfs (get-in (cta/record-unanimated (mk-timeline) objects (widen objects 6) [sid] 500)
                        [:tracks sid :keyframes])]
        (t/is (= #{:stroke-width} (into #{} (map :property) kfs)))
        (t/is (= [[0 2] [500 6]] (mapv (juxt :time :value) (sort-by :time kfs))))))
    (t/testing "whether its sides are all as wide"
      (t/is (ctap/stroke-sides-even? (get-in shape [:strokes 0])))
      (t/is (not (ctap/stroke-sides-even? (assoc (get-in shape [:strokes 0]) :stroke-width-left 5)))))))

(t/deftest the-opacity-of-a-gradient-or-an-image-plays
  (let [board   (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid     (:id board)
        grad    (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                  {:color "#0000ff" :opacity 0.5 :offset 1}])
        shape   (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                  :fills [{:fill-color-gradient grad :fill-opacity 1}
                                          {:fill-image {:id (uuid/next) :width 10 :height 10 :mtype "image/png"}
                                           :fill-opacity 1}]
                                  :strokes [{:stroke-color-gradient grad :stroke-opacity 1 :stroke-width 2
                                             :stroke-style :solid :stroke-alignment :center}]})
        sid     (:id shape)
        tl      (-> (cta/make-timeline {:board-id bid :duration 1000})
                    (cta/add-keyframe sid {:time 0 :property :fill-opacity :index 0 :value 1 :easing :linear})
                    (cta/add-keyframe sid {:time 1000 :property :fill-opacity :index 0 :value 0}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}
        at      (fn [tl t] (ctm/apply-structure-modifiers
                            shape (get-in (ctaf/timeline->modif-tree tl {sid shape} t) [sid :modifiers])))]
    (t/testing "the opacity of the whole paint, of a gradient, an image or a gradient stroke"
      (t/is (mth/close? 0.5 (get-in (at tl 500) [:fills 0 :fill-opacity])))
      (t/is (= grad (get-in (at tl 500) [:fills 0 :fill-color-gradient])) "the gradient as it is")
      (let [tl (-> tl
                   (cta/add-keyframe sid {:time 0 :property :fill-opacity :index 1 :value 1 :easing :linear})
                   (cta/add-keyframe sid {:time 1000 :property :fill-opacity :index 1 :value 0.2})
                   (cta/add-keyframe sid {:time 0 :property :stroke-opacity :index 0 :value 1 :easing :linear})
                   (cta/add-keyframe sid {:time 1000 :property :stroke-opacity :index 0 :value 0}))]
        (t/is (mth/close? 0.6 (get-in (at tl 500) [:fills 1 :fill-opacity])))
        (t/is (mth/close? 0.5 (get-in (at tl 500) [:strokes 0 :stroke-opacity])))))
    (t/testing "an opacity keyframe fits any paint, a colour one a flat one only"
      (t/is (cta/fits-keyframe? shape {:property :fill-opacity :index 0}))
      (t/is (cta/fits-keyframe? shape {:property :fill-opacity :index 1}))
      (t/is (not (cta/fits-keyframe? shape {:property :fill-color :index 0})))
      (t/is (cta/fits-keyframe? shape {:property :stroke-opacity :index 0}))
      (t/is (= [[:fill-gradient :fill-opacity] [:fill-opacity]]
               (mapv :properties (filter #(= :fill (:group %)) (cta/appearance-slots shape))))))
    (t/testing "an edit of it at the playhead records it"
      (let [after (assoc-in {sid shape} [sid :fills 0 :fill-opacity] 0.4)
            kfs   (get-in (cta/record-unanimated (mk-timeline) {sid shape} after [sid] 500) [:tracks sid :keyframes])]
        (t/is (= #{[:fill-opacity 0]} (into #{} (map (juxt :property :index)) kfs)))))
    (t/testing "CSS fades the stops of the gradient, Lottie plays the opacity of the gradient fill"
      (let [css  (acss/frame-values (get objects sid) {:fill-opacity {0 0.5}} {:x 0 :y 0})
            ;; an image fill draws as a picture in Lottie: the gradient alone
            L    (alottie/timeline->lottie tl (update-in objects [sid :fills] #(vec (take 1 %))))
            gf   (d/seek #(= "gf" (:ty %)) (get-in (first (:layers L)) [:shapes 0 :it]))]
        (t/is (str/includes? (str (:gradient css)) "rgba(255, 0, 0, 0.5)"))
        (t/is (= 1 (get-in gf [:o :a])) "its opacity plays")))))

(t/deftest the-keyframes-a-layer-has
  (let [text  (cts/setup-shape {:type :text :x 0 :y 0 :width 100 :height 40
                                :content {:type "root"
                                          :children [{:type "paragraph-set"
                                                      :children [{:type "paragraph"
                                                                  :children [{:text "Hi" :fills [{:fill-color "#ff0000" :fill-opacity 1}]}]}]}]}})
        group (cts/setup-shape {:type :group :x 0 :y 0 :width 100 :height 40})]
    (t/testing "a text has the fills of its glyphs"
      (t/is (cta/fits-keyframe? text {:property :fill-color :index 0}))
      (t/is (not (cta/fits-keyframe? text {:property :fill-gradient :index 0}))))
    (t/testing "a group has none of the paint of its layers, its place and opacity"
      (t/is (not (cta/fits-keyframe? group {:property :fill-color :index 0})))
      (t/is (not (cta/fits-keyframe? group {:property :stroke-dash :index 0})))
      (t/is (not (cta/fits-keyframe? group {:property :font-size})))
      (t/is (cta/fits-keyframe? group {:property :opacity})))))

(t/deftest the-spacing-of-an-auto-layout-plays
  (let [board (cts/setup-shape {:type :frame :x 0 :y 0 :width 300 :height 200
                                :layout :flex :layout-flex-dir :column
                                :layout-gap {:row-gap 4 :column-gap 4}
                                :layout-padding {:p1 8 :p2 8 :p3 8 :p4 8}})
        card  (cts/setup-shape {:type :rect :x 8 :y 8 :width 100 :height 40})
        bid   (:id board)
        cid   (:id card)
        tl    (-> (mk-timeline)
                  (cta/add-keyframe bid {:time 0 :property :layout-row-gap :value 4 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :layout-row-gap :value 24})
                  (cta/add-keyframe bid {:time 0 :property :layout-padding-top :value 8 :easing :linear})
                  (cta/add-keyframe bid {:time 1000 :property :layout-padding-top :value 28})
                  (cta/add-keyframe cid {:time 0 :property :layout-margin-left :value 0 :easing :linear})
                  (cta/add-keyframe cid {:time 1000 :property :layout-margin-left :value 30})
                  (cta/add-keyframe cid {:time 0 :property :layout-min-width :value 100 :easing :linear})
                  (cta/add-keyframe cid {:time 1000 :property :layout-min-width :value 200}))
        objects {bid board cid card}
        tree  (ctaf/timeline->modif-tree tl objects 500)
        board' (ctm/apply-structure-modifiers board (get-in tree [bid :modifiers]))
        card'  (ctm/apply-structure-modifiers card (get-in tree [cid :modifiers]))]
    (t/testing "the gaps and the padding of the board, the rest as it is"
      (t/is (= {:row-gap 14.0 :column-gap 4} (update (:layout-gap board') :row-gap double)))
      (t/is (= [18.0 8 8 8] (update (mapv #(get (:layout-padding board') %) [:p1 :p2 :p3 :p4]) 0 double))))
    (t/testing "the margins and the least width of a layer in it"
      (t/is (mth/close? 15 (get-in card' [:layout-item-margin :m4])))
      (t/is (= [0 0 0] (mapv #(get-in card' [:layout-item-margin %]) [:m1 :m2 :m3]))
            "the sides it has none of at 0, as it draws")
      (t/is (mth/close? 150 (:layout-item-min-w card'))))
    (t/testing "the layout of a board only, the spacing of a layer any"
      (t/is (cta/fits-keyframe? board {:property :layout-row-gap}))
      (t/is (not (cta/fits-keyframe? card {:property :layout-padding-left})))
      (t/is (cta/fits-keyframe? card {:property :layout-margin-top})))
    (t/testing "the values at rest"
      (t/is (= [4 4 8 8 8 8] (mapv #(ctal/layout-rest board %) ctal/layout-container-properties)))
      (t/is (= 100 (ctal/layout-rest card :layout-min-width)) "its own width when it has no least one"))
    (t/testing "an edit of the gap at the playhead records it"
      (let [after (assoc-in objects [bid :layout-gap :row-gap] 12)
            kfs   (get-in (cta/record-unanimated (mk-timeline) objects after [bid] 500) [:tracks bid :keyframes])]
        (t/is (= #{:layout-row-gap} (into #{} (map :property) kfs)))))))

(t/deftest a-gradient-stroke-plays-its-keyframes
  (let [board  (cts/setup-shape {:type :frame :x 0 :y 0 :width 200 :height 100})
        bid    (:id board)
        from   (linear-gradient [{:color "#ff0000" :opacity 1 :offset 0}
                                 {:color "#0000ff" :opacity 1 :offset 1}])
        to     (linear-gradient [{:color "#0000ff" :opacity 0 :offset 0.2}
                                 {:color "#ff0000" :opacity 1 :offset 1}]
                                :end-x 0 :end-y 1)
        shape  (cts/setup-shape {:type :rect :x 10 :y 10 :width 40 :height 20
                                 :strokes [{:stroke-color "#00ff00" :stroke-opacity 1 :stroke-width 2
                                            :stroke-style :solid :stroke-alignment :center}
                                           {:stroke-color-gradient from :stroke-opacity 1 :stroke-width 4
                                            :stroke-style :solid :stroke-alignment :center}]})
        sid    (:id shape)
        tl     (-> (cta/make-timeline {:board-id bid :duration 1000})
                   (cta/add-keyframe sid {:time 0 :property :stroke-gradient :index 1 :value from})
                   (cta/add-keyframe sid {:time 1000 :property :stroke-gradient :index 1 :value to}))
        objects {bid (assoc board :shapes [sid])
                 sid (assoc shape :parent-id bid :frame-id bid)}]
    (t/testing "the gradient of the stroke mixes, the flat one stays as it is"
      (let [tree    (ctaf/timeline->modif-tree tl {sid shape} 500)
            strokes (vec (:strokes (ctm/apply-structure-modifiers shape (get-in tree [sid :modifiers]))))
            grad    (:stroke-color-gradient (second strokes))]
        (t/is (= "#00ff00" (:stroke-color (first strokes))))
        (t/is (mth/close? 0.5 (:end-x grad) 0.001))
        (t/is (hex-close? "#800080" (get-in grad [:stops 0 :color])))
        (t/is (mth/close? 0.1 (get-in grad [:stops 0 :offset]) 0.001))))
    (t/testing "a gradient keyframe fits a gradient stroke only, which takes its opacity and width too"
      (t/is (cta/fits-keyframe? shape {:property :stroke-gradient :index 1}))
      (t/is (not (cta/fits-keyframe? shape {:property :stroke-gradient :index 0})))
      (t/is (cta/keyframe-value-fits? {:property :stroke-gradient :value to}))
      (t/is (= :stroke (cta/property-area :stroke-gradient)))
      (t/is (= [:stroke-gradient :stroke-opacity :stroke-width]
               (:properties (d/seek #(and (= :stroke (:group %)) (= 1 (:index %)))
                                    (cta/appearance-slots shape))))))
    (t/testing "an edit at the playhead records the gradient, and the width"
      (let [edited (assoc-in from [:stops 0 :color] "#00ff00")
            after  (-> {sid shape}
                       (assoc-in [sid :strokes 1 :stroke-color-gradient] edited)
                       (assoc-in [sid :strokes 1 :stroke-width] 9))
            kfs    (get-in (cta/record-unanimated (mk-timeline) {sid shape} after [sid] 500)
                           [:tracks sid :keyframes])]
        (t/is (= #{[:stroke-gradient 1] [:stroke-width 1]} (into #{} (map (juxt :property :index)) kfs)))
        (t/is (= edited (:value (d/seek #(and (= 500 (:time %)) (= :stroke-gradient (:property %))) kfs))))))
    (t/testing "SVG: SMIL plays the gradient of the stroke"
      (let [markup (str "<g id=\"shape-" sid "\"><defs>"
                        "<linearGradient id=\"stroke-color-gradient-r1-1\" x1=\"0\" y1=\"0\" x2=\"1\" y2=\"0\">"
                        "<stop offset=\"0\" stop-color=\"#ff0000\" stop-opacity=\"1\"></stop>"
                        "<stop offset=\"1\" stop-color=\"#0000ff\" stop-opacity=\"1\"></stop>"
                        "</linearGradient></defs>"
                        "<rect stroke=\"url(#stroke-color-gradient-r1-1)\"></rect></g>")
            svg    (asvg/timeline->svg tl objects {sid {:markup markup}})]
        (t/is (str/includes? svg "<animate attributeName=\"x2\""))
        (t/is (str/includes? svg "<animate attributeName=\"stop-color\""))
        (t/is (str/includes? svg "stroke-color-gradient-r1-1-rest"))
        (t/is (not (asvg/svg-gradient-static? shape (get-in tl [:tracks sid]))))
        (t/is (asvg/svg-gradient-static? (assoc shape :type :text) (get-in tl [:tracks sid])))))
    (t/testing "Lottie: a gradient stroke, its stops playing, beside the flat one"
      (let [L     (alottie/timeline->lottie tl {bid board sid shape})
            items (get-in (first (:layers L)) [:shapes 0 :it])
            gs    (d/seek #(= "gs" (:ty %)) items)]
        (t/is (some #(= "st" (:ty %)) items))
        (t/is (some? gs))
        (t/is (= 1 (get-in gs [:g :k :a])))
        (t/is (= 1 (get-in gs [:e :a])))
        (t/is (= 4 (get-in gs [:w :k])))
        (t/is (nil? (:r gs)) "a stroke has no fill rule")))))

(t/deftest a-drag-in-the-list-moves-an-animation
  (let [sid   (uuid/next)
        tl    (reduce #(cta/add-animation %1 sid {:type %2 :start 0 :duration 300})
                      (cta/make-timeline {:board-id (uuid/next)})
                      [:fade :move :scale])
        order #(mapv :type (get-in % [:tracks sid :animations]))]
    (t/is (= [:move :scale :fade] (order (cta/move-animation tl sid 0 3))) "the first after the last")
    (t/is (= [:scale :fade :move] (order (cta/move-animation tl sid 2 0))) "the last before the first")
    (t/is (= [:fade :scale :move] (order (cta/move-animation tl sid 1 3))))
    (t/is (= [:move :fade :scale] (order (cta/move-animation tl sid 0 2))) "after the second")
    (t/is (= tl (cta/move-animation tl sid 1 1)) "onto its own place: nothing")
    (t/is (= tl (cta/move-animation tl sid 1 2)) "right after itself: nothing")
    (t/is (= tl (cta/move-animation tl sid 5 0)) "none there: nothing")
    (t/is (= tl (cta/move-animation tl (uuid/next) 0 2)) "another layer: nothing")
    (t/testing "a locked one stays where it is"
      (let [locked (cta/toggle-animation-flag tl sid (:id (first (get-in tl [:tracks sid :animations]))) :locked)]
        (t/is (= locked (cta/move-animation locked sid 0 3)))
        (t/is (= [:move :fade :scale] (order (cta/move-animation locked sid 1 0))) "the others move past it")))
    (t/testing "between two that start together, the later one in the list wins"
      (let [in    {:type :fade :direction :in :start 0 :duration 1000}
            out   {:type :fade :direction :out :start 0 :duration 1000}
            base  (cta/make-timeline {:board-id (uuid/next) :duration 1000})
            tl    (-> base (cta/add-animation sid in) (cta/add-animation sid out))
            alone #(cta/add-animation base sid %)
            at    #(get-in (cta/values-at (cta/resolve-animations % {sid {:id sid :type :rect :opacity 1}}) 250)
                           [sid :opacity])]
        (t/is (not= (at (alone in)) (at (alone out))) "two fades that differ there")
        (t/is (= (at (alone out)) (at tl)) "the fade out, the later one, plays")
        (t/is (= (at (alone in)) (at (cta/move-animation tl sid 1 0))) "moved first, the fade in plays")))))

;; A resize handle dragged in motion mode scales the layer about its pivot,
;; the handle following the pointer (see `cta/handle-scale`).

(defn- handle-rect
  "A 100×40 rect at (0, 0), turned `degrees` about its middle."
  [degrees]
  (let [rect (cts/setup-shape {:type :rect :x 0 :y 0 :width 100 :height 40})]
    (if (zero? degrees)
      rect
      (gsh/transform-shape rect (ctm/rotation (ctm/empty) (gpt/point 50 20) degrees)))))

(defn- along
  "The page point of the turned `shape` at `(x, y)` of its own box."
  [shape x y]
  (let [sr (:selrect shape)]
    (gmt/transform-point-center (gpt/point x y)
                                (gpt/point (+ (:x sr) (/ (:width sr) 2)) (+ (:y sr) (/ (:height sr) 2)))
                                (:transform shape))))

(defn- close-scale?
  [scale sx sy]
  (and (mth/close? (:x scale) sx 0.0001) (mth/close? (:y scale) sy 0.0001)))

(t/deftest handle-scale-keeps-the-pivot-and-follows-the-pointer
  (let [rect (handle-rect 0)]
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :right (gpt/point 120 20) false) 1.4 1)
          "about the middle the right side moves 20 for a size 40 larger")
    (t/is (close-scale? (cta/handle-scale rect {:x 0 :y 0.5} :right (gpt/point 120 20) false) 1.2 1)
          "about the left side it grows to the right only")
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :bottom-left (gpt/point -10 50) false) 1.2 1.5)
          "a corner scales both sides")))

(t/deftest handle-scale-on-the-pivot-keeps-the-side
  (t/is (close-scale? (cta/handle-scale (handle-rect 0) {:x 1 :y 0.5} :right (gpt/point 150 20) false) 1 1)
        "the right handle on the pivot moves nothing"))

(t/deftest handle-scale-of-a-turned-layer-counts-along-its-sides
  (let [rect (handle-rect 30)]
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :right (along rect 120 20) false) 1.4 1))
    (t/is (close-scale? (cta/handle-scale rect {:x 0 :y 0.5} :right (along rect 120 30) false) 1.2 1)
          "a pointer off its axis counts along it")))

(t/deftest handle-scale-with-the-lock-scales-both-sides-alike
  (let [rect (handle-rect 0)]
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :right (gpt/point 120 20) true) 1.4 1.4)
          "a side handle takes its scale for both")
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :bottom-right (gpt/point 110 50) true) 1.5 1.5)
          "a corner takes the larger change")))

(t/deftest handle-scale-about-a-pivot-given-keeps-that-point
  (let [rect (handle-rect 0)]
    (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :right (gpt/point 120 20) false
                                          :pivot (gpt/point 25 20))
                        1.2667 1)
          "the right side from 75 to 95 past the pivot at 25")
    (let [rect (handle-rect 30)]
      (t/is (close-scale? (cta/handle-scale rect {:x 0.5 :y 0.5} :right (along rect 120 20) false
                                            :pivot (along rect 0 20))
                          1.2 1)
            "a pivot of the page counts along the sides of a turned layer"))))

(t/deftest handle-scale-never-flips
  (let [scale (cta/handle-scale (handle-rect 0) {:x 0.5 :y 0.5} :right (gpt/point 10 20) false)]
    (t/is (pos? (:x scale)) "past the pivot it stays the right way round")
    (t/is (mth/close? (* 100 (:x scale)) 0.01 0.0001) "at the least size")))
