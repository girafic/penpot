;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.code-gen-style-test
  "Regression tests for the inspect code-generation (HTML/CSS export).

  Each test guards against a concrete bug found in the CSS/HTML generation
  of layout children and text shapes."
  (:require
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.uuid :as uuid]
   [app.util.code-gen.markup-html :as html]
   [app.util.code-gen.style-css :as css]
   [cljs.test :refer [deftest is testing] :include-macros true]
   [cuerdas.core :as str]))

;; --- Builders ------------------------------------------------------------

(defn- pts
  "Rectangular point ring matching a x/y/w/h box."
  [x y w h]
  [(gpt/point x y)
   (gpt/point (+ x w) y)
   (gpt/point (+ x w) (+ y h))
   (gpt/point x (+ y h))])

(defn- frame
  [id & {:as extra}]
  (merge {:id id :name "Board" :type :frame
          :parent-id uuid/zero :frame-id uuid/zero
          :selrect (grc/make-rect 0 0 200 200)
          :points (pts 0 0 200 200)}
         extra))

(defn- grid-frame
  "A grid board with a single auto cell that holds `child-id`."
  [id child-id & {:as extra}]
  (let [cell-id (uuid/next)]
    (merge (frame id)
           {:name "Grid"
            :layout :grid
            :layout-grid-rows [{:type :flex :value 1}]
            :layout-grid-columns [{:type :flex :value 1}]
            :layout-grid-cells {cell-id {:id cell-id :row 1 :column 1
                                         :row-span 1 :column-span 1
                                         :position :auto
                                         :align-self :auto :justify-self :auto
                                         :shapes [child-id]}}}
           extra)))

(defn- child
  [id parent-id & {:as extra}]
  (merge {:id id :name "Child" :type :rect :parent-id parent-id
          :selrect (grc/make-rect 0 0 50 50)
          :points (pts 0 0 50 50)
          :transform (gmt/matrix)}
         extra))

(defn- objects [& shapes]
  (into {} (map (juxt :id identity)) shapes))

(def ^:private sample-margin
  {:m1 10 :m2 20 :m3 30 :m4 40})

;; --- Margins on layout children -----------------------------------------

(deftest grid-child-margins-use-logical-longhand
  (testing "margins of grid children map to logical longhand properties"
    (let [pid (uuid/next)
          cid (uuid/next)
          c   (child cid pid
                     :layout-item-margin sample-margin
                     :layout-item-margin-type :multiple)
          objs (objects (grid-frame pid cid) c)]
      (is (= "10px" (css/get-css-value objs c :margin-block-start)))
      (is (= "20px" (css/get-css-value objs c :margin-inline-end)))
      (is (= "30px" (css/get-css-value objs c :margin-block-end)))
      (is (= "40px" (css/get-css-value objs c :margin-inline-start))))))

(deftest grid-child-css-has-no-redundant-margin-shorthand
  (testing "the generated rule emits logical longhand margins, not a shorthand"
    (let [pid (uuid/next)
          cid (uuid/next)
          c   (child cid pid
                     :layout-item-margin sample-margin
                     :layout-item-margin-type :multiple)
          out (css/get-shape-css-selector (objects (grid-frame pid cid) c) c)]
      (is (str/includes? out "margin-block-start: 10px;"))
      (is (not (re-find #"margin:" out))
          "must not emit the `margin` shorthand alongside the longhand props"))))

(deftest wrapped-layout-child-margin-only-on-wrapper
  (testing "a rotated (wrapped) child keeps margins on the wrapper, not the inner element"
    (let [pid (uuid/next)
          cid (uuid/next)
          c   (child cid pid
                     :layout-item-margin {:m1 10 :m2 0 :m3 0 :m4 0}
                     :layout-item-margin-type :multiple
                     :transform (gmt/rotate-matrix 30))
          out (css/get-shape-css-selector (objects (grid-frame pid cid) c) c)
          ;; the inner element is the only rule carrying the transform matrix
          inner (->> (str/split out "}")
                     (filter #(str/includes? % "transform:"))
                     (first))]
      (is (str/includes? out "-wrapper {"))
      (is (str/includes? out "margin-block-start: 10px;")
          "margin is emitted (on the wrapper)")
      (is (some? inner))
      (is (not (str/includes? inner "margin"))
          "the inner transformed element must not double the margin"))))

(deftest absolute-positioned-child-has-no-margin
  (testing "absolutely positioned layout children drop their margin"
    (let [pid (uuid/next)
          cid (uuid/next)
          c   (child cid pid
                     :layout-item-margin sample-margin
                     :layout-item-margin-type :multiple
                     :layout-item-absolute true)
          objs (objects (grid-frame pid cid) c)]
      (is (nil? (css/get-css-value objs c :margin)))
      (is (nil? (css/get-css-value objs c :margin-block-start))))))

;; --- Grid fill sizing ----------------------------------------------------

(deftest grid-fill-child-stretches-instead-of-fixed-size
  (testing "fill-sized grid children rely on stretch instead of width/height: 100%"
    (let [pid (uuid/next)
          cid (uuid/next)
          c   (child cid pid
                     :layout-item-h-sizing :fill
                     :layout-item-v-sizing :fill)
          objs (objects (grid-frame pid cid) c)]
      (is (nil? (css/get-css-value objs c :width))
          "no explicit width: 100% that would overflow the cell with a margin")
      (is (nil? (css/get-css-value objs c :height)))
      (is (= "stretch" (css/get-css-value objs c :justify-self)))
      (is (= "stretch" (css/get-css-value objs c :align-self))))))

;; --- Absolute positioning vs parent border -------------------------------

(deftest absolute-position-discounts-parent-border
  (testing "absolute coords are measured from the padding box, so the parent border is discounted"
    (let [pid    (uuid/next)
          cid    (uuid/next)
          parent (frame pid :strokes [{:stroke-width 80
                                       :stroke-style :solid
                                       :stroke-color "#000000"
                                       :stroke-alignment :inner}])
          c      (child cid pid
                        :selrect (grc/make-rect 100 100 50 50)
                        :points (pts 100 100 50 50))
          objs   (objects parent c)]
      ;; left/top = 100 (shape) - 0 (parent) - 80 (border) = 20
      (is (= "20px" (css/get-css-value objs c :left)))
      (is (= "20px" (css/get-css-value objs c :top))))))

(deftest absolute-position-without-border-is-unchanged
  (testing "without a parent border the absolute coords are the raw offset"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          c    (child cid pid
                      :selrect (grc/make-rect 100 100 50 50)
                      :points (pts 100 100 50 50))
          objs (objects (frame pid) c)]
      (is (= "100px" (css/get-css-value objs c :left)))
      (is (= "100px" (css/get-css-value objs c :top))))))

;; --- Text node markup ----------------------------------------------------

(def ^:private text-content
  {:type "root"
   :children [{:type "paragraph-set"
               :children [{:type "paragraph"
                           :children [{:text "Hello"
                                       :fills [{:fill-color "#000000" :fill-opacity 1}]}]}]}]})

(deftest text-markup-emits-node-id-classes
  (testing "generated text markup carries the $id classes the CSS rules target"
    (let [tid  (uuid/next)
          text {:id tid :name "Text" :type :text
                :parent-id uuid/zero :frame-id uuid/zero
                :selrect (grc/make-rect 0 0 100 20)
                :points (pts 0 0 100 20)
                :grow-type :fixed
                :content text-content}
          markup (html/generate-markup (objects text) [text])]
      (is (string? markup))
      (is (str/includes? markup "root-0")
          "the text nodes must expose their $id as a class for the CSS to apply")
      (is (str/includes? markup "root-0-paragraph-set-0-paragraph-0")))))

;; --- 3D rotation (Penpot Motion) -------------------------------------------

(deftest a-tilted-layer-tilts-in-its-own-axes
  (testing "rotateX and rotateY after its turn in the plane, its parent the perspective"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          c    (child cid pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 100)
                      :points (pts 50 50 100 100)
                      :rotate-x 20
                      :rotate-y 45
                      :backface-hidden true)
          b    (frame pid :shapes [cid] :perspective 800)
          objs (objects b c)]
      (is (= "rotateX(20deg) rotateY(45deg)" (css/get-css-value objs c :transform))
          "a layer flat in the plane writes only its tilt")
      (is (= "hidden" (css/get-css-value objs c :backface-visibility)))
      (is (= "800px" (css/get-css-value objs b :perspective)))
      (is (= "100px 100px" (css/get-css-value objs b :perspective-origin))
          "the middle of the board")
      (is (nil? (css/get-css-value objs c :perspective)) "a layer holding no tilt has none")
      (is (= "50px 300px" (css/get-css-value (assoc objs pid (assoc b :perspective-x 0.25 :perspective-y 1.5))
                                             (assoc b :perspective-x 0.25 :perspective-y 1.5)
                                             :perspective-origin))
          "its vanishing point"))))

(deftest a-tilted-layer-turns-about-its-origin
  (testing "off its middle by a move there and back"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          c    (child cid pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 60)
                      :points (pts 50 50 100 60)
                      :rotate-y 45
                      :tilt-origin {:x 0 :y 0.5})
          b    (frame pid :shapes [cid] :perspective 800)
          objs (objects b c)]
      (is (= "translate(-50px, 0px) rotateX(0deg) rotateY(45deg) translate(50px, 0px)"
             (css/get-css-value objs c :transform)))
      (is (= "rotateX(0deg) rotateY(45deg)"
             (css/get-css-value (assoc objs cid (assoc c :tilt-origin {:x 0.5 :y 0.5}))
                                (assoc c :tilt-origin {:x 0.5 :y 0.5})
                                :transform))
          "at its middle as without one"))))

(deftest the-camera-of-a-board-goes-before-the-transform-of-its-layers
  (testing "a camera that moved from where it rests, as the canvas sees it"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          c    (child cid pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 100)
                      :points (pts 50 50 100 100))
          b    (frame pid :shapes [cid] :perspective 800 :camera-x 30 :camera-z -200)
          objs (objects b c)]
      (is (= "translate3d(-30px, 0px, 200px)" (css/get-css-value objs c :transform))
          "a camera that only moves: the layer moves back")
      (is (= "800px" (css/get-css-value objs b :perspective))
          "the board sees its flat layers with its perspective, as the camera moved")
      (is (= "100px 100px" (css/get-css-value objs b :perspective-origin)))
      (let [b    (assoc b :camera-pan 15)
            objs (assoc objs pid b)]
        (is (= (str "translate3d(0px, 0px, 800px) rotateZ(0deg) rotateX(0deg) rotateY(15deg) "
                    "translate3d(-30px, 0px, -600px)")
               (css/get-css-value objs c :transform))
            "a turn about the viewer, the layer at the middle of the board"))
      (is (nil? (css/get-css-value (assoc objs pid (dissoc b :camera-x :camera-z)) c :transform))
          "at rest, nothing"))))

(deftest a-turned-layout-child-sees-the-camera-on-its-wrapper
  (testing "the wrapper takes the camera and keeps the layer in 3D, the layer its own transform"
    (let [pid   (uuid/next)
          cid   (uuid/next)
          c     (child cid pid
                       :frame-id pid
                       :selrect (grc/make-rect 50 50 100 100)
                       :points (pts 50 50 100 100)
                       :transform (gmt/rotate-matrix 30))
          b     (grid-frame pid cid :shapes [cid] :perspective 800 :camera-x 30)
          out   (css/get-shape-css-selector (objects b c) c)
          rules (str/split out "}")
          wrap  (first (filter #(str/includes? % "-wrapper {") rules))
          inner (first (filter #(and (str/includes? % "transform:") (not (str/includes? % "-wrapper"))) rules))]
      (is (str/includes? wrap "transform: translate3d(-30px, 0px, 0px);"))
      (is (str/includes? wrap "transform-style: preserve-3d;"))
      (is (some? inner))
      (is (not (str/includes? inner "translate3d")) "the layer itself without the camera"))))

(deftest a-turned-layout-child-that-is-a-3d-space-keeps-it-in-its-wrapper
  (testing "a group of layers in depth, flat itself, needs the perspective of the board through its wrapper"
    (let [pid   (uuid/next)
          cid   (uuid/next)
          c     (child cid pid
                       :type :group
                       :frame-id pid
                       :preserve-depth true
                       :selrect (grc/make-rect 50 50 100 100)
                       :points (pts 50 50 100 100)
                       :transform (gmt/rotate-matrix 30))
          b     (grid-frame pid cid :shapes [cid] :perspective 800)
          out   (css/get-shape-css-selector (objects b c) c)
          wrap  (first (filter #(str/includes? % "-wrapper {") (str/split out "}")))]
      (is (some? wrap))
      (is (str/includes? wrap "transform-style: preserve-3d;")))))

(deftest an-orthographic-board-writes-no-perspective
  (testing "its tilted layers seen without perspective, as CSS without one"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          c    (child cid pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 100)
                      :points (pts 50 50 100 100)
                      :rotate-y 45)
          b    (frame pid :shapes [cid] :perspective 800 :orthographic true)
          objs (objects b c)]
      (is (nil? (css/get-css-value objs b :perspective)))
      (is (nil? (css/get-css-value objs b :perspective-origin)))
      (is (= "rotateX(0deg) rotateY(45deg)" (css/get-css-value objs c :transform)) "the tilt stays"))))

(deftest the-light-and-depth-cues-of-a-board-show-in-the-css
  (testing "a layer turned to the light shows brighter, one set back fades and blurs"
    (let [pid  (uuid/next)
          cid  (uuid/next)
          did  (uuid/next)
          c    (child cid pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 100)
                      :points (pts 50 50 100 100)
                      :rotate-y 60)
          d    (child did pid
                      :frame-id pid
                      :selrect (grc/make-rect 50 50 100 100)
                      :points (pts 50 50 100 100)
                      :opacity 0.8
                      :blur {:id (uuid/next) :type :layer-blur :value 3 :hidden false}
                      :translate-z -1000)
          b    (frame pid :shapes [cid did] :perspective 800
                      :light {:angle 90 :height 30 :ambient 0.2}
                      :depth-fade 0.5 :depth-blur 0.4)
          objs (objects b c d)]
      (is (= "brightness(1.667)" (css/get-css-value objs c :filter)))
      (is (= "blur(5px)" (css/get-css-value objs d :filter)) "its blur and theirs, 3 and 4")
      (is (= "0.4" (str (css/get-css-value objs d :opacity))) "its opacity half gone")
      (is (nil? (css/get-css-value (objects (dissoc b :light :depth-fade :depth-blur) c) c :filter))
          "no light, no filter"))))

(deftest a-3d-space-keeps-the-depth-of-its-layers
  (testing "a group that is a 3D space preserves 3D, its board sees it"
    (let [pid   (uuid/next)
          gid   (uuid/next)
          cid   (uuid/next)
          c     (child cid gid
                       :frame-id pid
                       :selrect (grc/make-rect 50 50 100 100)
                       :points (pts 50 50 100 100)
                       :translate-z 40
                       :rotate-y 90)
          group (merge (child gid pid :type :group :frame-id pid :shapes [cid])
                       {:preserve-depth true :rotate-x -20})
          b     (frame pid :shapes [gid] :perspective 800)
          objs  (objects b group c)]
      (is (= "translateZ(40px) rotateX(0deg) rotateY(90deg)" (css/get-css-value objs c :transform))
          "towards the viewer, then in its own axes")
      (is (= "preserve-3d" (css/get-css-value objs group :transform-style)))
      (is (= "800px" (css/get-css-value objs b :perspective)) "on the parent of the 3D space")
      (is (nil? (css/get-css-value objs group :perspective)) "not on the space itself: seen once")
      (is (nil? (css/get-css-value (assoc-in objs [gid :opacity] 0.5) (assoc group :opacity 0.5) :transform-style))
          "an opacity flattens it"))))

(deftest a-flip-card-keeps-its-faces-in-3d
  (testing "a tilted group whose faces hide their backs preserves 3D, unless it fades"
    (let [gid   (uuid/next)
          fid   (uuid/next)
          bid   (uuid/next)
          face  #(child %1 gid :backface-hidden true :rotate-y %2)
          group (merge (child gid uuid/zero :type :group :shapes [fid bid]) {:rotate-y 180})
          objs  (objects group (face fid nil) (face bid 180))]
      (is (= "preserve-3d" (css/get-css-value objs group :transform-style)))
      (is (nil? (css/get-css-value (assoc-in objs [gid :opacity] 0.5) (assoc group :opacity 0.5) :transform-style))
          "an opacity would flatten it"))))

;; --- Corners ---------------------------------------------------------------

(deftest an-ellipse-shows-round
  (let [pid     (uuid/next)
        ellipse (child (uuid/next) pid :frame-id pid :type :circle)
        rect    (child (uuid/next) pid :frame-id pid :r1 8 :r2 0 :r3 8 :r4 0)
        objs    (objects (frame pid) ellipse rect)]
    (is (= ["50%" "50%" "50%" "50%"]
           (map #(css/get-css-value objs ellipse %)
                [:border-start-start-radius :border-start-end-radius
                 :border-end-start-radius :border-end-end-radius])))
    (testing "a box keeps the corners it rounds"
      (is (= ["8px" nil "8px" nil]
             (map #(css/get-css-value objs rect %)
                  [:border-start-start-radius :border-start-end-radius
                   :border-end-start-radius :border-end-end-radius]))))))

;; --- SVG of a layer with a stroke ------------------------------------------

(deftest the-svg-of-a-stroked-layer-sits-in-place
  (let [pid    (uuid/next)
        rect   (child (uuid/next) pid :frame-id pid
                      :strokes [{:stroke-style :solid :stroke-alignment :center :stroke-width 4
                                 :stroke-color "#000000" :stroke-opacity 1}])
        objs   (objects (frame pid) rect)
        markup (html/generate-markup objs [rect])
        [vx vy] (map js/parseFloat (rest (re-find #"viewBox=\"([-\d.]+) ([-\d.]+)" markup)))
        css    (css/get-shape-css-selector objs rect)
        [tx ty] (map js/parseFloat (rest (re-find #"> svg \{[^}]*translate\(([-\d.]+)px,\s*([-\d.]+)px\)" css)))]
    (is (neg? vx) "its SVG takes the margin of its stroke")
    (is (= [vx vy] [tx ty]) "moved back by that margin, so the stroke lies where it is drawn")))

;; --- Blur ------------------------------------------------------------------

(deftest a-hidden-blur-blurs-nothing
  (let [pid    (uuid/next)
        blur   #(hash-map :id (uuid/next) :type :layer-blur :value 3 :hidden %)
        shown  (child (uuid/next) pid :frame-id pid :blur (blur false))
        hidden (child (uuid/next) pid :frame-id pid :blur (blur true))
        objs   (objects (frame pid) shown hidden)]
    (is (= "blur(3px)" (css/get-css-value objs shown :filter)))
    (is (nil? (css/get-css-value objs hidden :filter))))
  (testing "nor beside the blur of the depth cues of its board"
    (let [pid    (uuid/next)
          in-3d  {:frame-id pid :rotate-y 30 :translate-z -500}
          plain  (apply child (uuid/next) pid (mapcat identity in-3d))
          hidden (apply child (uuid/next) pid (mapcat identity (assoc in-3d :blur {:id (uuid/next) :type :layer-blur
                                                                                   :value 30 :hidden true})))
          objs   (objects (frame pid :depth-blur 4) plain hidden)]
      (is (some? (css/get-css-value objs plain :filter)) "the depth blur")
      (is (= (css/get-css-value objs plain :filter) (css/get-css-value objs hidden :filter))))))

;; --- Overflow --------------------------------------------------------------

(deftest a-board-that-scrolls-in-the-prototype-scrolls-its-content
  (let [clipped   (frame (uuid/next))
        shown     (frame (uuid/next) :show-content true)
        scrolling (frame (uuid/next) :scroll-overflow :vertical)
        objs      (objects clipped shown scrolling)]
    (is (= "hidden" (css/get-css-value objs clipped :overflow)))
    (is (nil? (css/get-css-value objs shown :overflow)))
    (is (= "hidden auto" (css/get-css-value objs scrolling :overflow))
        "clipped across, scrolling down (see `app.main.data.viewer.scroll`)"))
  (testing "a board inside another along its axes, a top board vertically only"
    (let [pid      (uuid/next)
          inner    #(frame (uuid/next) :parent-id pid :frame-id pid :scroll-overflow %)
          across   (inner :horizontal)
          both     (inner :both)
          down     (inner :vertical)
          top      #(frame (uuid/next) :scroll-overflow %)
          top-both (top :both)
          top-side (top :horizontal)
          objs     (objects (frame pid) across both down top-both top-side)]
      (is (= "auto hidden" (css/get-css-value objs across :overflow)))
      (is (= "auto" (css/get-css-value objs both :overflow)))
      (is (= "hidden auto" (css/get-css-value objs down :overflow)))
      (is (= "hidden auto" (css/get-css-value objs top-both :overflow)))
      (is (= "hidden" (css/get-css-value objs top-side :overflow)) "it does not scroll: clipped as it is"))))

;; --- Sticky layers (Penpot Motion) -------------------------------------------

(deftest a-sticky-layer-of-a-layout-sticks-as-css-does
  (let [pid  (uuid/next)
        head (child (uuid/next) pid :frame-id pid :sticky-scroll true :selrect (grc/make-rect 0 40 50 50))
        objs (objects (frame pid :layout :flex :layout-flex-dir :column :scroll-overflow :vertical) head)]
    (is (= "sticky" (css/get-css-value objs head :position)))
    (is (= "0px" (css/get-css-value objs head :top)) "at the top of what scrolls it, not where it is")
    (is (nil? (css/get-css-value objs head :left))))
  (testing "at the left of a board that scrolls sideways, at the top only of one that scrolls both ways"
    (let [top-id  (uuid/next)
          row-id  (uuid/next)
          map-id  (uuid/next)
          tag     (child (uuid/next) row-id :frame-id row-id :sticky-scroll true)
          pin     (child (uuid/next) map-id :frame-id map-id :sticky-scroll true)
          objs    (objects (frame top-id)
                           (frame row-id :parent-id top-id :frame-id top-id :layout :flex :scroll-overflow :horizontal)
                           (frame map-id :parent-id top-id :frame-id top-id :layout :flex :scroll-overflow :both)
                           tag pin)]
      (is (= ["0px" nil] [(css/get-css-value objs tag :left) (css/get-css-value objs tag :top)]))
      (is (= [nil "0px"] [(css/get-css-value objs pin :left) (css/get-css-value objs pin :top)]))))
  (testing "at the edge it has, its offset from it"
    (let [pid    (uuid/next)
          cta    (child (uuid/next) pid :frame-id pid :sticky-scroll true :sticky-edge :bottom :sticky-offset 16)
          aside  (child (uuid/next) pid :frame-id pid :sticky-scroll true :sticky-edge :right)
          objs   (objects (frame pid :layout :flex :layout-flex-dir :column :scroll-overflow :vertical) cta aside)
          values (fn [shape] (mapv #(css/get-css-value objs shape %) [:position :top :right :bottom :left]))]
      (is (= ["sticky" nil nil "16px" nil] (values cta)))
      (is (= [nil nil nil nil nil] (values aside)) "an edge along which nothing scrolls: as any other layer")
      (is (str/includes? (css/get-shape-css-selector objs aside)
                         (str "/* " (:name aside) ": sticky when scrolling in the prototype */"))
          "the CSS says it sticks in the prototype")))
  (testing "an offset at the top, and at the left of a board that scrolls sideways"
    (let [top-id (uuid/next)
          row-id (uuid/next)
          head   (child (uuid/next) top-id :frame-id top-id :sticky-scroll true :sticky-offset 44)
          tag    (child (uuid/next) row-id :frame-id row-id :sticky-scroll true :sticky-edge :left :sticky-offset 8)
          objs   (objects (frame top-id :layout :flex :layout-flex-dir :column :scroll-overflow :vertical)
                          (frame row-id :parent-id top-id :frame-id top-id :layout :flex :scroll-overflow :horizontal)
                          head tag)]
      (is (= "44px" (css/get-css-value objs head :top)))
      (is (= ["8px" nil] [(css/get-css-value objs tag :left) (css/get-css-value objs tag :top)]))))
  (testing "in a layout that does not scroll: at the top of the page"
    (let [pid  (uuid/next)
          head (child (uuid/next) pid :frame-id pid :sticky-scroll true)
          objs (objects (frame pid :layout :flex) head)]
      (is (= ["sticky" "0px"] [(css/get-css-value objs head :position) (css/get-css-value objs head :top)])))))

(deftest a-board-a-sticky-layer-sticks-past-clips-without-scrolling
  (testing "a section of a list that scrolls: the header of the section sticks in the list"
    (let [list-id    (uuid/next)
          section-id (uuid/next)
          head-id    (uuid/next)
          head       (child head-id section-id :frame-id section-id :sticky-scroll true)
          section    (frame section-id :parent-id list-id :frame-id list-id :layout :flex
                            :layout-flex-dir :column :shapes [head-id])
          scrolling  (frame list-id :layout :flex :layout-flex-dir :column :scroll-overflow :vertical
                            :shapes [section-id])
          objs       (objects scrolling section head)]
      (is (= "clip" (css/get-css-value objs section :overflow))
          "`hidden` would make the section the box it sticks in")
      (is (= "hidden auto" (css/get-css-value objs scrolling :overflow)))
      (is (= ["sticky" "0px"] [(css/get-css-value objs head :position) (css/get-css-value objs head :top)]))))
  (testing "a top board that does not scroll: the header sticks at the top of the page"
    (let [pid  (uuid/next)
          hid  (uuid/next)
          top  (frame pid :layout :flex :shapes [hid])
          objs (objects top (child hid pid :frame-id pid :sticky-scroll true))]
      (is (= "clip" (css/get-css-value objs top :overflow)))))
  (testing "a board without one clips as it did, and one around a board that scrolls with one"
    (let [pid       (uuid/next)
          inner-id  (uuid/next)
          cid       (uuid/next)
          hid       (uuid/next)
          plain     (frame cid :layout :flex :shapes [(uuid/next)])
          top       (frame pid :layout :flex :shapes [inner-id])
          inner     (frame inner-id :parent-id pid :frame-id pid :layout :flex :scroll-overflow :vertical
                           :shapes [hid])
          objs      (objects plain top inner (child hid inner-id :frame-id inner-id :sticky-scroll true))]
      (is (= "hidden" (css/get-css-value objs plain :overflow)))
      (is (= "hidden" (css/get-css-value objs top :overflow)) "the header sticks in the board in it"))))

(deftest a-sticky-layer-goes-over-what-scrolls-under-it
  (let [pid  (uuid/next)
        head (child (uuid/next) pid :frame-id pid :sticky-scroll true)
        own  (child (uuid/next) pid :frame-id pid :sticky-scroll true :layout-item-z-index 5)
        row  (child (uuid/next) pid :frame-id pid)
        objs (objects (frame pid :layout :flex :layout-flex-dir :column :scroll-overflow :vertical) head own row)]
    (is (= 1 (css/get-css-value objs head :z-index)) "as in the prototype, though later rows paint after it")
    (is (= 5 (css/get-css-value objs own :z-index)) "but for its own")
    (is (nil? (css/get-css-value objs row :z-index)))))

(deftest a-sticky-layer-placed-absolutely-keeps-its-place
  (let [pid  (uuid/next)
        head (child (uuid/next) pid :frame-id pid :name "Header" :sticky-scroll true
                    :selrect (grc/make-rect 0 40 50 50) :points (pts 0 40 50 50))
        objs (objects (frame pid :scroll-overflow :vertical) head)
        out  (css/get-shape-css-selector objs head)]
    (is (= "absolute" (css/get-css-value objs head :position)))
    (is (= "40px" (css/get-css-value objs head :top)))
    (is (str/includes? out "/* Header: sticky when scrolling in the prototype */") "the CSS says it sticks there"))
  (testing "fixed wins"
    (let [pid  (uuid/next)
          head (child (uuid/next) pid :frame-id pid :sticky-scroll true :fixed-scroll true)
          objs (objects (frame pid :layout :flex :scroll-overflow :vertical) head)]
      (is (nil? (css/get-css-value objs head :position))))))
