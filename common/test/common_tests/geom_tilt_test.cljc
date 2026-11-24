;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.geom-tilt-test
  (:require
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.math :as mth]
   [app.common.types.modifiers :as ctm]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

;; The expected corners are those Chromium's DOMMatrix gives for the
;; same CSS: `translate(vp) perspective(d) translate(-vp)` and the turns
;; around the pivot (the same literals are in `render-wasm/src/math/tilt.rs`).

(def ^:private board-id (uuid/custom 1 1))
(def ^:private group-id (uuid/custom 1 2))
(def ^:private rect-id (uuid/custom 1 3))

(defn- board
  [x y w h & {:as attrs}]
  (-> (cts/setup-shape {:type :frame :x x :y y :width w :height h})
      (merge {:id board-id :parent-id uuid/zero :frame-id uuid/zero} attrs)))

(defn- rect
  [x y w h & {:as attrs}]
  (-> (cts/setup-shape {:type :rect :x x :y y :width w :height h})
      (merge {:id rect-id :parent-id board-id :frame-id board-id} attrs)))

(defn- objects
  [& shapes]
  (into {} (map (juxt :id identity)) shapes))

(defn- corners
  [objects id]
  (mapv (fn [p] [(:x p) (:y p)]) (gtl/projected-points objects (get objects id))))

(defn- close-corners?
  [expected actual]
  (and (= (count expected) (count actual))
       (every? true? (map (fn [[ex ey] [ax ay]]
                            (and (mth/close? ex ax 1e-3) (mth/close? ey ay 1e-3)))
                          expected actual))))

(t/deftest a-flat-shape-has-no-projection
  (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100))]
    (t/is (nil? (gtl/tilt-matrix objs (get objs rect-id))))
    (t/is (nil? (gtl/projection objs (get objs rect-id))))
    (t/is (nil? (gtl/projected-points objs (get objs rect-id))))
    (t/is (false? (gtl/back-facing? objs (get objs rect-id))))))

(t/deftest a-tilt-shows-as-css-draws-it
  (t/testing "rotate-y: the right edge goes back"
    (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-y 60))]
      (t/is (close-corners? [[145.2593178650658 145.25931786506578]
                             [246.014985371363 153.98501462863697]
                             [246.014985371363 246.01498537136305]
                             [145.2593178650658 254.74068213493425]]
                            (corners objs rect-id)))))

  (t/testing "rotate-x: the top edge goes back"
    (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-x 30))]
      (t/is (close-corners? [[102.43902439024389 157.75485835197856]
                             [297.56097560975604 157.75485835197856]
                             [302.56410256410254 244.41155916843272]
                             [97.43589743589743 244.41155916843272]]
                            (corners objs rect-id)))))

  (t/testing "rotate-x, then rotate-y, as rotateX() rotateY()"
    (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-x 20 :rotate-y 35))]
      (t/is (close-corners? [[114.9553614615924 130.8534770133438]
                             [276.48481601970104 174.44708427275793]
                             [279.007907225437 264.2382890559766]
                             [111.82436407334525 229.4587175766942]]
                            (corners objs rect-id)))))

  (t/testing "the tilt turns in the axes of a turned layer"
    (let [turned (-> (rect 100 150 200 100)
                     (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 200 200) 30))
                     (assoc :rotate-x 45))
          objs   (objects (board 0 0 400 400) turned)]
      (t/is (close-corners? [[133.42877730132543 122.13434485397467]
                             [300.7192467881137 218.71954244503078]
                             [271.4510468358039 283.5733872265198]
                             [91.89780016361794 179.90827192646196]]
                            (corners objs rect-id)))))

  (t/testing "the vanishing point is the middle of the board"
    (let [objs (objects (board 0 0 1200 400) (rect 1050 150 100 100 :rotate-y 70))]
      (t/is (close-corners? [[1106.7064063828627 147.53494893316707]
                             [1093.8955089082638 152.2438071031022]
                             [1093.8955089082638 247.75619289689791]
                             [1106.7064063828627 252.46505106683296]]
                            (corners objs rect-id))))))

(t/deftest the-vanishing-point-of-a-board-moves
  (t/testing "as CSS `perspective-origin: 25% 75%`"
    (let [objs (objects (board 0 0 1200 400 :perspective-x 0.25 :perspective-y 0.75)
                        (rect 1050 150 100 100 :rotate-y 70))]
      (t/is (gpt/close? (gpt/point 300 300) (gtl/vanishing-point (get objs board-id))))
      (t/is (close-corners? [[1121.4967127838604 142.60484679950116]
                             [1080.4326662896508 156.7314213093065]
                             [1080.4326662896508 252.24380710310214]
                             [1121.4967127838604 247.53494893316704]]
                            (corners objs rect-id)))))

  (t/testing "at its fractions as the board lies, turned"
    (let [quarter (-> (board 0 0 200 100 :perspective-x 0 :perspective-y 0)
                      (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 100 50) 90)))
          vp      (gtl/vanishing-point quarter)]
      ;; its top left corner turns to the top right
      (t/is (mth/close? 150 (:x vp) 1e-6))
      (t/is (mth/close? -50 (:y vp) 1e-6)))))

(def ^:private face-id (uuid/custom 1 4))

(defn- cube-corner
  "A board seen from 800 px, a group turned 30° about Y holding a face
  100 px forward and a face turned 90° on its right: a corner of a cube."
  [& {:as group-attrs}]
  (let [group (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 300 :height 200})
                  (merge {:id group-id :parent-id board-id :frame-id board-id
                          :shapes [rect-id face-id] :rotate-y 30}
                         group-attrs))]
    (objects (board 0 0 400 400 :perspective 800)
             group
             (rect 100 100 200 200 :parent-id group-id :translate-z 100)
             (merge (rect 200 100 200 200 :parent-id group-id :rotate-y 90) {:id face-id}))))

(t/deftest a-3d-space-keeps-the-depth-of-what-it-holds
  (t/testing "as CSS draws `transform-style: preserve-3d`"
    (let [objs (cube-corner :preserve-depth true)]
      (t/is (true? (gtl/three-d-space? (get objs group-id))))
      (t/is (close-corners? [[162.52640405506264 74.68621813215825]
                             [355.2565148451803 91.65726539606239]
                             [355.2565148451803 308.34273460393763]
                             [162.52640405506264 325.3137818678418]]
                            (corners objs rect-id)))
      (t/is (close-corners? [[355.2565148451804 91.65726539606241]
                             [238.00013121617312 112.24245605240561]
                             [238.00013121617312 287.7575439475945]
                             [355.2565148451804 308.3427346039377]]
                            (corners objs face-id)))
      (t/is (mth/close? 111.60254037844386 (gtl/depth objs (get objs rect-id)) 1e-6))
      (t/is (mth/close? -25 (gtl/depth objs (get objs face-id)) 1e-6))
      (t/is (= [face-id rect-id] (gtl/depth-sorted objs (get objs group-id) [rect-id face-id]))
            "back to front")
      (t/is (nil? (gtl/own-matrix objs (get objs group-id)))
            "the group passes its tilt to what it holds")))

  (t/testing "a group that is no 3D space flattens what it holds"
    (let [objs (cube-corner)]
      (t/is (false? (gtl/three-d-space? (get objs group-id))))
      (t/is (not (close-corners? [[162.52640405506264 74.68621813215825]
                                  [355.2565148451803 91.65726539606239]
                                  [355.2565148451803 308.34273460393763]
                                  [162.52640405506264 325.3137818678418]]
                                 (corners objs rect-id))))
      (t/is (= [rect-id face-id] (gtl/depth-sorted objs (get objs group-id) [rect-id face-id])))))

  (t/testing "an opacity, a shadow or a blur flattens it, as in CSS"
    (t/is (false? (gtl/three-d-space? (get (cube-corner :preserve-depth true :opacity 0.5) group-id))))
    (t/is (false? (gtl/three-d-space? (get (cube-corner :preserve-depth true :blur {:id (uuid/next) :type :layer-blur :value 4 :hidden false}) group-id))))
    (t/is (false? (gtl/three-d-space? (assoc (board 0 0 10 10) :preserve-depth true))) "a board that clips")
    (t/is (true? (gtl/three-d-space? (assoc (board 0 0 10 10) :preserve-depth true :show-content true))))))

(t/deftest what-flattens-a-3d-space-shows-and-goes
  (let [group  (get (cube-corner :preserve-depth true) group-id)
        shadow {:id (uuid/next) :style :drop-shadow :offset-x 4 :offset-y 4 :blur 4 :spread 0
                :hidden false :color {:color "#000000" :opacity 0.2}}
        blur   {:id (uuid/next) :type :layer-blur :value 4 :hidden false}
        flat   (assoc group :opacity 0.5 :shadow [shadow] :blur blur :blend-mode :multiply
                      :applied-tokens {:opacity "fade.half"})]
    (t/is (= [] (gtl/flatteners group)))
    (t/is (= [:opacity :shadow :blur :blend] (gtl/flatteners flat)))
    (t/is (= [] (gtl/flatteners (dissoc flat :preserve-depth))) "only of a 3D space")
    (t/is (= [:clip] (gtl/flatteners (assoc (board 0 0 10 10) :preserve-depth true))))
    (t/is (= [:mask] (gtl/flatteners (assoc group :masked-group true))))
    (t/is (= [] (gtl/flatteners (assoc flat :opacity 1 :shadow [(assoc shadow :hidden true)]
                                       :blur (assoc blur :hidden true) :blend-mode :normal)))
          "hidden shadows and blur do not")
    (let [fixed (gtl/unflatten flat)]
      (t/is (true? (gtl/three-d-space? fixed)))
      (t/is (= 1 (:opacity fixed)))
      (t/is (nil? (get-in fixed [:applied-tokens :opacity])) "no token sets the opacity again")
      (t/is (= [(assoc shadow :hidden true)] (:shadow fixed)) "the shadow is kept, hidden")
      (t/is (true? (get-in fixed [:blur :hidden])))
      (t/is (= :normal (:blend-mode fixed))))
    (t/is (true? (gtl/three-d-space? (gtl/unflatten (assoc (board 0 0 10 10) :preserve-depth true)))))
    (t/is (= [:mask] (gtl/flatteners (gtl/unflatten (assoc flat :masked-group true))))
          "a mask stays")
    (t/is (= group (gtl/unflatten group)))))

(t/deftest the-3d-of-a-layer-hides-and-shows-again
  (let [card   (rect 100 100 200 200 :rotate-x 20 :rotate-y 30 :translate-z 40
                     :backface-hidden true :tilt-origin {:x 0 :y 0.5}
                     :applied-tokens {:rotate-y "turn.door" :opacity "fade.half"})
        hidden (gtl/hide-tilt card)]
    (t/is (gtl/tilt-hidden? hidden))
    (t/is (not (gtl/three-d? hidden)) "it shows flat")
    (t/is (= {:rotate-x 20 :rotate-y 30 :translate-z 40 :applied-tokens {:rotate-y "turn.door"}}
             (:tilt-hidden hidden)))
    (t/is (= {:opacity "fade.half"} (:applied-tokens hidden)) "no token sets the tilt again")
    (t/is (= [true {:x 0 :y 0.5}] [(:backface-hidden hidden) (:tilt-origin hidden)]))
    (t/is (cts/valid-shape? hidden))
    (t/is (= card (gtl/show-tilt hidden)) "its tilt, depth and tokens come back")
    (t/is (= card (gtl/show-tilt card)))
    (t/is (= (rect 0 0 10 10) (gtl/hide-tilt (rect 0 0 10 10))) "a flat layer stays as it is")
    (t/is (= 5 (:rotate-x (gtl/show-tilt (assoc hidden :rotate-x 5))))
          "a value it got while hidden stays")
    (let [edited (gtl/set-tilt-value hidden :rotate-x 45)]
      (t/is (not (gtl/tilt-hidden? edited)) "an edit shows it again")
      (t/is (= [45 30 40] [(:rotate-x edited) (:rotate-y edited) (:translate-z edited)])))
    (t/is (not (contains? (gtl/set-tilt-value card :rotate-y 0) :rotate-y)) "0 is none")
    (t/testing "a value set where a token is applied, hidden or not, takes its place"
      (let [edited (gtl/set-tilt-value hidden :rotate-y 45)]
        (t/is (= 45 (:rotate-y edited)))
        (t/is (= {:opacity "fade.half"} (:applied-tokens edited))
              "the token would set 30 again"))
      (t/is (= {:opacity "fade.half"} (:applied-tokens (gtl/set-tilt-value card :rotate-y 10))))
      (t/is (= {:rotate-y "turn.door" :opacity "fade.half"}
               (:applied-tokens (gtl/set-tilt-value hidden :rotate-x 10)))
            "the token of another comes back"))))

(t/deftest parallel-layers-draw-by-their-planes
  ;; turned 32° the small moon, 34 px in front of the picture but off its
  ;; middle, is less deep by its middle: its plane tells
  (let [group   (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 200 :height 200})
                    (merge {:id group-id :parent-id board-id :frame-id board-id
                            :shapes [rect-id face-id] :rotate-y 32 :preserve-depth true}))
        picture (rect 106 140 188 120 :parent-id group-id :translate-z 36)
        moon    (merge (rect 238 183 34 34 :parent-id group-id :translate-z 70) {:id face-id})
        objs    (objects (board 0 0 400 400 :perspective 800) group picture moon)]
    (t/is (< (gtl/depth objs moon) (gtl/depth objs picture)))
    (t/is (= [rect-id face-id] (gtl/depth-sorted objs (get objs group-id) [face-id rect-id])))
    (t/is (true? (gtl/in-front? [[0 0 0] [10 0 0] [10 10 0] [0 10 0]]
                                [[0 0 10] [10 0 10] [10 10 10] [0 10 10]]
                                [5 5 1000])))
    (t/is (nil? (gtl/in-front? [[0 0 0] [10 0 0] [10 10 0] [0 10 0]]
                               [[0 0 0] [10 0 0] [10 10 0] [0 10 0]]
                               [5 5 1000]))
          "one plane: nothing tells")
    (t/testing "in one plane they keep their order, however the space turns"
      (let [flat (-> objs
                     (update group-id assoc :rotate-x 14 :rotate-y -32)
                     (update rect-id dissoc :translate-z)
                     (update face-id dissoc :translate-z))]
        (t/is (= [face-id rect-id] (gtl/depth-sorted flat (get flat group-id) [face-id rect-id])))
        (t/is (= [rect-id face-id] (gtl/depth-sorted flat (get flat group-id) [rect-id face-id])))))))

(t/deftest the-layers-of-a-3d-space-group-in-a-3d-space-sort-with-its-layers
  ;; a platform at depth 0, a rim at 10 and a cube group whose lid is at 50:
  ;; the cube as one plane lay at 0, under the rim (render-wasm sorts alike)
  (let [[scene-id cube-id rim-id lid-id] (map #(uuid/custom 1 %) [20 21 22 23])
        group    (fn [id parent-id shapes & {:as attrs}]
                   (-> (cts/setup-shape {:type :group :x 0 :y 0 :width 400 :height 400})
                       (merge {:id id :parent-id parent-id :frame-id board-id :shapes shapes
                               :preserve-depth true}
                              attrs)))
        objs     (fn [& {:as cube-attrs}]
                   (objects (board 0 0 400 400 :shapes [scene-id])
                            (group scene-id board-id [rect-id rim-id cube-id])
                            (group cube-id scene-id [lid-id] cube-attrs)
                            (rect 0 0 400 400 :parent-id scene-id)
                            (merge (rect 20 20 360 360 :parent-id scene-id :translate-z 10) {:id rim-id})
                            (merge (rect 150 150 100 100 :parent-id cube-id :translate-z 50) {:id lid-id})))
        sorted   (fn [objs]
                   (let [[layers groups] (gtl/space-layers objs [rect-id rim-id cube-id])]
                     [(gtl/depth-sorted objs (get objs scene-id) layers) groups]))]
    (t/is (= [[rect-id rim-id lid-id] [cube-id]] (sorted (objs))) "back to front, the lid in front")
    (t/is (= [[rect-id cube-id rim-id] []]
             (sorted (objs :fills [{:fill-color "#ff0000" :fill-opacity 1}])))
          "a group whose layers take its fills sorts as one")
    (t/is (= [[rect-id cube-id rim-id] []] (sorted (objs :hidden true))) "nor a hidden one")))

(t/deftest an-orthographic-board-sees-without-perspective
  (let [near? (fn [expected actual]
                (every? true? (map (fn [[ex ey] [ax ay]]
                                     (and (mth/close? ex ax 1e-2) (mth/close? ey ay 1e-2)))
                                   expected actual)))]
    (t/testing "a turn about Y narrows the layer, its edges stay as long"
      (let [objs (objects (board 0 0 400 400 :orthographic true) (rect 100 150 200 100 :rotate-y 60))]
        (t/is (near? [[150 150] [250 150] [250 250] [150 250]] (corners objs rect-id)))))
    (t/testing "turned isometrically, a square is the rhombus of an isometric drawing"
      ;; as CSS rotateX(54.7356deg) rotateZ(45deg) without perspective
      (let [square (-> (rect 150 150 100 100)
                       (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 200 200) 60))
                       (assoc :rotate-x 35.2644 :rotate-y -45))
            objs   (objects (board 0 0 400 400 :orthographic true) square)]
        (t/is (near? [[129.289322 200] [200 159.175161] [200 240.824839] [270.710678 200]]
                     (sort (corners objs rect-id))))))
    (t/is (cts/valid-shape? (assoc (board 0 0 10 10) :orthographic true)))))

(t/deftest a-layer-forward-shows-bigger
  ;; 100 px towards a viewer 1000 px away: 1000/900 as big, from the
  ;; vanishing point
  (let [objs (objects (board 0 0 400 400) (rect 110 110 180 180 :translate-z 100))
        k    (/ 1000 900)]
    (t/is (true? (gtl/three-d? (get objs rect-id))))
    (t/is (false? (gtl/tilted? (get objs rect-id))))
    (t/is (close-corners? [[(- 200 (* 90 k)) (- 200 (* 90 k))]
                           [(+ 200 (* 90 k)) (- 200 (* 90 k))]
                           [(+ 200 (* 90 k)) (+ 200 (* 90 k))]
                           [(- 200 (* 90 k)) (+ 200 (* 90 k))]]
                          (corners objs rect-id)))))

(t/deftest the-layers-of-a-tilted-group-tilt-with-it
  (let [group (-> (cts/setup-shape {:type :group :x 50 :y 50 :width 300 :height 300})
                  (merge {:id group-id :parent-id board-id :frame-id board-id :rotate-x 20}))
        objs  (objects (board 0 0 400 400)
                       group
                       (rect 100 150 200 100 :parent-id group-id :rotate-y 40))]
    (t/is (close-corners? [[119.60258629812793 150.68898608655059]
                           [270.8395390492815 156.55122055748268]
                           [273.1532388209567 244.86786590785678]
                           [116.60923452951954 251.14695867725789]]
                          (corners objs rect-id)))))

(t/deftest a-pivot-turns-from-where-the-layer-rests
  (t/testing "a door turns around its hinge"
    (let [objs (objects (board 0 0 400 400)
                        (rect 100 150 200 100 :rotate-y 50
                              :tilt-pivot {:x 0 :y 0.5 :rest-x 0 :rest-y 0}))]
      (t/is (close-corners? [[100 150]
                             [224.7635291567927 156.64272059187087]
                             [224.7635291567927 243.35727940812916]
                             [100 250]]
                            (corners objs rect-id)))))

  (t/testing "at its values at rest a layer shows as it rests, whatever its pivot"
    (let [rest   [[108.83943118058538 147.3684210526316]
                  [282.47860988423224 152.38095238095238]
                  [282.47860988423224 247.61904761904762]
                  [108.83943118058538 252.63157894736844]]
          at     (fn [pivot]
                   (corners (objects (board 0 0 400 400)
                                     (rect 100 150 200 100 :rotate-y 30 :tilt-pivot pivot))
                            rect-id))]
      (t/is (close-corners? rest (corners (objects (board 0 0 400 400)
                                                   (rect 100 150 200 100 :rotate-y 30))
                                          rect-id)))
      (t/is (close-corners? rest (at {:x 0 :y 0.5 :rest-x 0 :rest-y 30})))
      (t/is (close-corners? rest (at {:x 1 :y 0 :rest-x 0 :rest-y 30})))))

  (t/testing "the lift of a pivot is where the rest tilt takes it"
    (let [shape (rect 100 150 200 100)
          [dx dy dz] (gtl/lift shape 0 0.5 0 30)]
      ;; the left edge, 100 px left of the middle, comes 50 px forward
      (t/is (mth/close? (- 100 (* 100 (mth/cos (mth/radians 30)))) dx 1e-6))
      (t/is (mth/close? 0 dy 1e-6))
      (t/is (mth/close? 50 dz 1e-6)))))

(t/deftest a-layer-tilts-about-its-origin
  (let [door  [[100 150]
               [224.7635291567927 156.64272059187087]
               [224.7635291567927 243.35727940812916]
               [100 250]]
        hinge {:x 0 :y 0.5}]
    (t/testing "a door at rest turns around its hinge"
      (t/is (close-corners? door (corners (objects (board 0 0 400 400)
                                                   (rect 100 150 200 100 :rotate-y 50 :tilt-origin hinge))
                                          rect-id))))

    (t/testing "the middle is the origin without one"
      (t/is (close-corners? (corners (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-y 50)) rect-id)
                            (corners (objects (board 0 0 400 400)
                                              (rect 100 150 200 100 :rotate-y 50 :tilt-origin {:x 0.5 :y 0.5}))
                                     rect-id))))

    (t/testing "an animation turning it about another pivot starts from where it rests"
      (doseq [pivot [{:x 0.5 :y 0.5} {:x 1 :y 0} {:x 0 :y 0.5}]]
        (t/is (close-corners? door (corners (objects (board 0 0 400 400)
                                                     (rect 100 150 200 100 :rotate-y 50 :tilt-origin hinge
                                                           :tilt-pivot (assoc pivot :rest-x 0 :rest-y 50)))
                                            rect-id))
              (str "pivot " pivot))))

    (t/testing "its origin does not move as it tilts"
      (t/is (= [0.0 0.0 0.0] (mapv #(mth/precision % 9) (gtl/lift (rect 100 150 200 100 :tilt-origin hinge) 0 0.5 20 50)))))

    (t/testing "the gizmo turns about it"
      (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-y 50 :tilt-origin hinge))]
        (t/is (gpt/close? (gpt/point 100 200) (:pivot (gtl/gizmo objs (get objs rect-id) 40))))))))

(t/deftest back-faces
  (let [at-vp (fn [ry & {:as attrs}]
                (let [objs (objects (board 0 0 400 400)
                                    (merge (rect 150 150 100 100 :rotate-y ry) attrs))]
                  (gtl/back-facing? objs (get objs rect-id))))]
    (t/testing "a layer at the vanishing point turns over at 90"
      (t/is (false? (at-vp 89)))
      (t/is (true? (at-vp 91))))

    (t/testing "a layer away from the vanishing point turns over earlier, as browsers show it"
      (let [off (fn [ry]
                  (let [objs (objects (board 0 0 1200 400) (rect 1050 150 100 100 :rotate-y ry))]
                    (gtl/back-facing? objs (get objs rect-id))))]
        (t/is (false? (off 60)))
        (t/is (true? (off 65)))))

    (t/testing "a flip in the plane is no back"
      (let [flipped (-> (rect 150 150 100 100)
                        (gsh/transform-shape (ctm/resize (ctm/empty) (gpt/point -1 1) (gpt/point 200 200)))
                        (assoc :rotate-y 30))
            objs    (objects (board 0 0 400 400) flipped)]
        (t/is (false? (gtl/back-facing? objs (get objs rect-id))))
        (t/is (true? (gtl/back-facing? (assoc-in objs [rect-id :rotate-y] 120)
                                       (assoc flipped :rotate-y 120)))))))

  (t/testing "a group turned over turns over what it holds"
    (let [group (fn [ry]
                  (-> (cts/setup-shape {:type :group :x 50 :y 50 :width 300 :height 300})
                      (merge {:id group-id :parent-id board-id :frame-id board-id :rotate-y ry})))
          back  (fn [group-ry rect-ry]
                  (let [objs (objects (board 0 0 400 400)
                                      (group group-ry)
                                      (rect 150 150 100 100 :parent-id group-id :rotate-y rect-ry))]
                    (gtl/back-facing? objs (get objs rect-id))))]
      (t/is (true? (back 180 0)))
      (t/is (false? (back 180 180)))
      (t/is (false? (back 0 0))))))

(t/deftest a-layer-that-reaches-the-viewer-shows-what-is-in-front-of-it
  ;; a floor turned away along the depth, its near end past the viewer:
  ;; cut there, as a camera cuts it (render-wasm cuts alike)
  (let [objs  (objects (board 0 0 400 400) (rect -1800 150 4000 100 :rotate-y 89))
        shape (get objs rect-id)
        h     (gtl/projection objs shape)
        shown (gtl/projected-points objs shape)]
    (t/is (some? h))
    (t/is (= 4 (count shown)) "cut along one line")
    (t/is (every? some? shown))
    (t/is (= 4 (count (gtl/visible-points h (:points shape)))))
    (t/testing "its outline, closed, stays closed"
      (let [[line & more] (gtl/projected-outline objs shape)]
        (t/is (nil? more))
        (t/is (true? (:closed? line)))
        (t/is (every? some? (:points line))))))
  (t/testing "a layer wholly behind the viewer shows nothing"
    (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :translate-z 3000))]
      (t/is (nil? (gtl/projected-points objs (get objs rect-id))))
      (t/is (nil? (gtl/projected-outline objs (get objs rect-id))))))
  (t/testing "one in front of the viewer shows whole"
    (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-y 60))
          h    (gtl/projection objs (get objs rect-id))]
      (t/is (= (vec (:points (get objs rect-id))) (gtl/visible-points h (:points (get objs rect-id))))))))

(def ^:private flat-lit
  "How a face looking at the viewer is lit from 30° above the plane,
  a fifth of the light all round."
  (+ 0.2 (* 0.8 0.5)))

(t/deftest a-light-shades-the-layers-in-3d
  ;; from the right, 30° above the plane: a face turned to it shows
  ;; brighter, one turned away darker, one looking at the viewer as it is
  (let [lit (fn [& attrs]
              (let [objs (objects (board 0 0 400 400 :light {:angle 90 :height 30 :ambient 0.2})
                                  (apply rect 100 150 200 100 attrs))]
                (gtl/scene-effects objs (get objs rect-id))))]
    (t/is (nil? (lit)) "a layer in the plane")
    (t/is (nil? (lit :translate-z -50)) "a layer off the plane looking at the viewer")
    (t/is (mth/close? (/ (+ 0.2 (* 0.8 (+ (* 0.5 0.8660254037844386) (* 0.8660254037844386 0.5)))) flat-lit)
                      (:shade (lit :rotate-y 30)) 1e-6)
          "its right edge back, it looks to the right")
    (t/is (mth/close? (/ 0.2 flat-lit) (:shade (lit :rotate-y -60)) 1e-6)
          "its left edge back, away from the light: what comes from all round")
    (t/is (nil? (lit :rotate-y 180)) "its back looks at the viewer as its face did")
    (t/is (nil? (let [objs (objects (board 0 0 400 400) (rect 100 150 200 100 :rotate-y 30))]
                  (gtl/scene-effects objs (get objs rect-id))))
          "a board with no light")))

(t/deftest a-3d-space-group-lights-what-it-holds
  (let [objs (-> (cube-corner :preserve-depth true)
                 (update board-id assoc :light {:angle 90 :height 30 :ambient 0.2}))]
    (t/is (nil? (gtl/scene-effects objs (get objs group-id))) "it draws nothing of its own")
    (t/is (mth/close? (/ (+ 0.2 (* 0.8 0.8660254037844386)) flat-lit)
                      (:shade (gtl/scene-effects objs (get objs rect-id))) 1e-6)
          "turned 30° to the light with the group")
    (t/is (mth/close? (/ 0.2 flat-lit) (:shade (gtl/scene-effects objs (get objs face-id))) 1e-6)
          "turned 120°: it shows its back, which looks away from the light"))
  (t/testing "a group that flattens what it holds is shaded as one"
    (let [objs (-> (cube-corner)
                   (update board-id assoc :light {:angle 90 :height 30 :ambient 0.2}))]
      (t/is (mth/close? (/ (+ 0.2 (* 0.8 0.8660254037844386)) flat-lit)
                        (:shade (gtl/scene-effects objs (get objs group-id))) 1e-6))
      (t/is (nil? (gtl/scene-effects objs (get objs rect-id))) "in the plane of the group"))))

(t/deftest a-light-casts-shadows-away-from-it
  (let [cast (fn [angle ox oy] ((juxt :offset-x :offset-y) (gtl/cast-shadow {:angle angle} {:offset-x ox :offset-y oy})))]
    (t/is (= [4.0 4.0] (cast 315 4 4)) "from the top left, to the bottom right, as it was")
    (t/is (= [-4.0 4.0] (cast 45 4 4)) "from the top right, to the bottom left")
    (t/is (= [0.0 -5.66] (cast 180 4 4)) "from below, up, as long")
    (t/is (= [0.0 0.0] (cast 90 0 0)) "none stays none")))

(t/deftest depth-cues-fade-and-blur-the-layers-in-3d
  (let [cued (fn [cues & attrs]
               (let [objs (objects (apply board 0 0 400 400 (mapcat identity cues))
                                   (apply rect 100 150 200 100 attrs))]
                 (gtl/scene-effects objs (get objs rect-id))))]
    (t/is (mth/close? 0.5 (:fade (cued {:depth-fade 0.5} :translate-z -1000)) 1e-9)
          "half gone 1000 px behind")
    (t/is (mth/close? (mth/sqrt 0.5) (:fade (cued {:depth-fade 0.5} :translate-z -500)) 1e-9))
    (t/is (nil? (cued {:depth-fade 0.5} :translate-z 200)) "none in front")
    (t/is (mth/close? 0.5 (:fade (cued {:depth-fade 0.5 :depth-focus 150} :translate-z -850)) 1e-9)
          "behind its focus")
    (t/is (nil? (cued {:depth-fade 0.5 :depth-blur 2})) "none in the plane")
    (t/is (mth/close? 5 (:blur (cued {:depth-blur 2} :translate-z -250)) 1e-9)
          "2 px each 100 px off the plane")
    (t/is (mth/close? 4 (:blur (cued {:depth-blur 2 :depth-focus -50} :translate-z 150)) 1e-9)
          "and off a focus")
    (t/is (nil? (cued {:depth-blur 2 :depth-focus -250} :translate-z -250)) "sharp at its focus")
    (t/is (= gtl/max-depth-blur (:blur (cued {:depth-blur 100} :translate-z -5000))) "up to a limit")))

(t/deftest the-tilt-attributes-validate
  (let [shape (rect 0 0 10 10)
        frame (board 0 0 100 100)]
    (t/is (cts/valid-shape? (assoc shape :rotate-x 30 :rotate-y -10 :backface-hidden true)))
    (t/is (not (cts/valid-shape? (assoc shape :rotate-x nil))))
    (t/is (not (cts/valid-shape? (assoc shape :rotate-y "30"))))
    (t/is (cts/valid-shape? (assoc frame :perspective 800)))
    (t/is (cts/valid-shape? (assoc frame :perspective-x 0.25 :perspective-y 1.5)))
    (t/is (cts/valid-shape? (assoc shape :translate-z -40)))
    (t/is (cts/valid-shape? (assoc shape :tilt-origin {:x 0 :y 0.5})))
    (t/is (not (cts/valid-shape? (assoc shape :tilt-origin {:x 0}))))
    (t/is (not (cts/valid-shape? (assoc shape :tilt-origin {:x "0" :y 0.5}))))
    (t/is (cts/valid-shape? (assoc shape :tilt-hidden {:rotate-y 30 :applied-tokens {:rotate-y "turn"}})))
    (t/is (not (cts/valid-shape? (assoc shape :tilt-hidden {:rotate-y "30"}))))
    (t/is (cts/valid-shape? (assoc frame :preserve-depth true)))
    (t/is (not (cts/valid-shape? (assoc frame :preserve-depth "yes"))))
    (t/is (not (cts/valid-shape? (assoc frame :perspective-x "0.5"))))
    (t/is (not (cts/valid-shape? (assoc frame :perspective 50))))
    (t/is (not (cts/valid-shape? (assoc frame :perspective nil))))
    (t/is (cts/valid-shape? (assoc frame :light gtl/default-light :depth-fade 0.4 :depth-blur 3 :depth-focus -120)))
    (t/is (not (cts/valid-shape? (assoc frame :light {:angle 0 :height 120 :ambient 0}))))
    (t/is (not (cts/valid-shape? (assoc frame :light {:angle 0}))))
    (t/is (not (cts/valid-shape? (assoc frame :depth-fade 2))))))

(t/deftest the-box-a-layer-shows-in-is-seen-from-the-viewer
  (let [flat [[0 0 0] [10 0 0] [10 10 0] [0 10 0]]]
    (t/is (= [0.0 0.0 10.0 10.0] (mapv double (gtl/screen-box flat [5 5 1000]))))
    (t/is (= [-5.0 -5.0 15.0 15.0] (mapv double (gtl/screen-box (mapv (fn [[x y _]] [x y 500]) flat) [5 5 1000])))
          "half way to the viewer, twice as large about the vanishing point")
    (let [past  (mapv (fn [[x y _]] [x y 1500]) flat)
          [l _ r] (gtl/screen-box (gtl/visible-corners past [5 5 1000]) [5 5 1000])]
      (t/is (empty? (gtl/visible-corners past [5 5 1000])) "past it: nothing of it shows")
      (t/is (> l r) "a box that meets none"))
    (t/testing "a layer across the viewer is cut where it passes it"
      (let [across [[0 0 500] [10 0 1500] [10 10 1500] [0 10 500]]
            shown  (gtl/visible-corners across [0 0 1000])]
        (t/is (= 4 (count shown)))
        (t/is (every? (fn [[_ _ z]] (< z 1000)) shown))))))

(t/deftest layers-that-cover-each-other-draw-the-one-behind-first
  (let [all [0 0 10 10]]
    (t/is (= [2 1 0] (gtl/sorted-by-constraints [all all all] (fn [i j] (> i j)) (constantly 0))))
    (t/is (= [0 1 2] (gtl/sorted-by-constraints [all all all] (fn [i j] (< i j)) (constantly 0)))
          "nothing to order: as they are"))
  (t/testing "layers apart keep their order whatever their planes say"
    (t/is (= [1 0 2] (gtl/sorted-by-constraints [[0 0 10 10] [5 0 25 10] [20 0 30 10]]
                                                (fn [i j] (cond (= i 1) true (= j 1) false :else (> i j)))
                                                (constantly 0)))))
  (t/testing "a circle draws the one furthest back first"
    (t/is (= [1 2 0] (gtl/sorted-by-constraints [[0 0 10 10] [0 0 10 10] [0 0 10 10]]
                                                (fn [i j] (= j (mod (inc i) 3)))
                                                [5 -3 1]))))
  (t/testing "an order out of a circle holds"
    ;; 3 behind 0, 1 and 2, which go round; less far back by its middle,
    ;; 3 still draws first
    (t/is (= 3 (first (gtl/sorted-by-constraints (vec (repeat 4 [0 0 10 10]))
                                                 (fn [i j] (cond (= i 3) true (= j 3) false :else (= j (mod (inc i) 3))))
                                                 [0 0 0 9]))))))

(t/deftest a-3d-space-of-many-layers-sorts-by-their-planes
  ;; 200 small cards in a row, each 10 px in front of a long wall turned a
  ;; little: those on its far side are less deep by their middle than the
  ;; wall, which sorting by middles (over the old limit of 128) drew over
  ;; them
  (let [wall-id  (uuid/custom 1 40)
        card-ids (mapv #(uuid/custom 2 %) (range 200))
        group    (-> (cts/setup-shape {:type :group :x 0 :y 0 :width 4000 :height 100})
                     (merge {:id group-id :parent-id board-id :frame-id board-id
                             :shapes (into card-ids [wall-id]) :rotate-y 10 :preserve-depth true}))
        wall     (merge (rect 0 0 4000 100 :parent-id group-id :translate-z 0) {:id wall-id})
        cards    (map-indexed (fn [i id] (merge (rect (* i 20) 40 10 10 :parent-id group-id :translate-z 10) {:id id}))
                              card-ids)
        ;; a board that does not clip: the near cards show past its edge too
        objs     (apply objects (board 0 0 4000 400 :perspective 800 :show-content true) group wall cards)
        sorted   (gtl/depth-sorted objs (get objs group-id) (into card-ids [wall-id]))
        box      (fn [id] (let [[corners eye] (#'gtl/face objs (get objs id))]
                            (gtl/screen-box (gtl/visible-corners corners eye) eye)))
        meet?    (fn [[al at ar ab] [bl bt br bb]] (and (<= al br) (<= bl ar) (<= at bb) (<= bt ab)))
        over     (filterv #(meet? (box wall-id) (box %)) card-ids)
        at       (fn [id] (.indexOf sorted id))]
    (t/is (> (count over) 150) "most cards show over the wall")
    (t/is (every? #(< (at wall-id) (at %)) over) "the wall behind each of them, drawn before")
    (t/is (= (set (conj card-ids wall-id)) (set sorted)))))

(t/deftest a-board-in-a-3d-space-opens-into-it
  ;; the corner of a cube of `cube-corner`, its group a board (as the main
  ;; of a component always is) in a 3D space group: it keeps its depth,
  ;; seen by the camera of the space (800 px), not its own (1000)
  (let [scene-id (uuid/custom 1 30)
        objs     (fn [& {:as pack-attrs}]
                   (objects (board 0 0 400 400 :perspective 800 :shapes [scene-id])
                            (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 300 :height 200})
                                (merge {:id scene-id :parent-id board-id :frame-id board-id
                                        :shapes [group-id] :preserve-depth true}))
                            (-> (cts/setup-shape {:type :frame :x 100 :y 100 :width 300 :height 200})
                                (merge {:id group-id :parent-id scene-id :frame-id board-id
                                        :shapes [rect-id face-id] :rotate-y 30 :preserve-depth true
                                        :show-content true :fills [] :strokes []}
                                       pack-attrs))
                            (rect 100 100 200 200 :parent-id group-id :frame-id group-id :translate-z 100)
                            (merge (rect 200 100 200 200 :parent-id group-id :frame-id group-id :rotate-y 90)
                                   {:id face-id})))
        open     (objs)
        as-group (cube-corner :preserve-depth true)]
    (t/is (true? (gtl/open-board? open (get open group-id))))
    (t/is (nil? (gtl/own-matrix open (get open group-id))) "it passes its tilt to what it holds")
    (t/is (= board-id (:id (gtl/camera-board open (get open rect-id)))) "seen by the camera of the space")
    (t/is (close-corners? (corners as-group rect-id) (corners open rect-id)) "as the group draws it")
    (t/is (close-corners? (corners as-group face-id) (corners open face-id)))
    (t/is (= [[rect-id face-id] [group-id]] (gtl/space-layers open [group-id]))
          "its layers sort with the space")
    (t/testing "with a fill of its own to draw it stays a camera of its own"
      (let [filled (objs :fills [{:fill-color "#ff0000" :fill-opacity 1}])]
        (t/is (false? (gtl/open-board? filled (get filled group-id))))
        (t/is (not (close-corners? (corners as-group face-id) (corners filled face-id))))))
    (t/testing "nor does one that clips, nor one that is not in a 3D space"
      (let [clipped (objs :show-content false)]
        (t/is (false? (gtl/open-board? clipped (get clipped group-id)))))
      (let [alone (update (objs) scene-id dissoc :preserve-depth)]
        (t/is (false? (gtl/open-board? alone (get alone group-id))))))))

(t/deftest faces-that-meet-at-an-edge-need-no-order
  ;; the front of a box and its lid, seen from above (render-wasm alike)
  (let [eye   [5 -500 1000]
        front [[0 0 10] [10 0 10] [10 10 10] [0 10 10]]
        lid   [[0 0 10] [10 0 10] [10 0 0] [0 0 0]]]
    (t/is (= [true true] (gtl/fronts front front lid lid eye)))
    (t/is (nil? (gtl/in-front-shown? front front lid lid eye)))
    (t/is (= [0 1] (gtl/sorted-by-constraints [[0 0 10 10] [0 0 10 10]] (constantly nil) (constantly 0)))
          "no order needed: as they are")))

;; the camera of a board (the same sums as `render-wasm/src/math/tilt.rs`)

(defn- close3?
  [a b]
  (every? true? (map #(< (mth/abs (- %1 %2)) 1e-6) a b)))

(defn- seen-by
  "Where the camera of `board` takes the point `p` of its space."
  [board p]
  (#'gtl/apply44 (gtl/camera-view board) p))

(t/deftest a-camera-at-rest-sees-nothing-else
  (t/is (nil? (gtl/camera-view (board 0 0 1280 720 :perspective 760))))
  (t/is (some? (gtl/camera-view (board 0 0 1280 720 :perspective 760 :camera-z -1)))))

(t/deftest a-camera-walks-and-turns-around-the-viewer
  ;; as the two nested 3D groups of the aisle demo did:
  ;; W(p) = Ry(pan) (p + (0, 0, s) - e) + e
  (let [b (board 0 0 1280 720 :perspective 760 :camera-z -1000 :camera-pan -55)
        e [640 360 760]]
    (doseq [p [[100 200 0] [377 300 -424] [900 781 50]]]
      (let [[qx qy qz] (map - [(nth p 0) (nth p 1) (+ (nth p 2) 1000)] e)
            r   (#'gtl/apply44 (#'gtl/rotate-y44 -55) [qx qy qz])
            rig (mapv + r e)]
        (t/is (close3? (seen-by b p) rig) (str p))))))

(t/deftest a-camera-moves-pans-tilts-and-rolls-as-named
  (let [cam (fn [& {:as attrs}] (apply board 0 0 1000 800 :perspective 1000 (mapcat identity attrs)))]
    (t/testing "moved 100 px right, the scene shows 100 px to the left"
      (t/is (close3? (seen-by (cam :camera-x 100) [500 400 0]) [400 400 0])))
    (t/testing "500 px in, the plane comes 500 px nearer"
      (t/is (close3? (seen-by (cam :camera-z -500) [500 400 0]) [500 400 500])))
    (t/testing "turned right by 90°, what was to the right of the viewer is ahead"
      (t/is (close3? (seen-by (cam :camera-pan 90) [600 400 1000]) [500 400 900])))
    (t/testing "tilted up by 90°, what was above the viewer is ahead"
      (t/is (close3? (seen-by (cam :camera-tilt 90) [500 300 1000]) [500 400 900])))
    (t/testing "rolled clockwise by 90°, what was to the right shows above"
      (t/is (close3? (seen-by (cam :camera-roll 90) [600 400 0]) [500 300 0])))))

(t/deftest an-orthographic-camera-turns-around-its-vanishing-point
  (let [b (board 0 0 1000 800 :orthographic true :camera-pan 90)]
    (t/is (close3? (seen-by b [500 400 0]) [500 400 0]))
    (t/is (close3? (seen-by b [600 400 0]) [500 400 -100]))))

(t/deftest the-light-stays-in-the-scene-as-the-camera-turns
  (let [light {:angle 0 :height 25 :ambient 0.6}
        turn  (#'gtl/camera-turn44 (board 0 0 100 100 :camera-pan -55 :camera-tilt 10 :camera-roll 5))]
    (doseq [n [[1 0 0] [0 -1 0] [0 0 1]]]
      (t/is (mth/close? (gtl/shade light n)
                        (gtl/shade light (#'gtl/apply44 turn n) turn))
            (str n)))))

(t/deftest a-moving-camera-sees-the-layers-in-the-plane
  (let [inner-id (uuid/custom 1 4)
        objs     (fn [camera]
                   (objects (apply board 0 0 400 400 :shapes [rect-id group-id] (mapcat identity camera))
                            (rect 100 100 100 100)
                            (-> (cts/setup-shape {:type :group :x 250 :y 250 :width 100 :height 100})
                                (merge {:id group-id :parent-id board-id :frame-id board-id :shapes [inner-id]}))
                            (rect 250 250 100 100 :id inner-id :parent-id group-id)))
        still    (objs {})
        moving   (objs {:camera-z -500 :camera-pan 20})]
    (t/is (nil? (gtl/own-matrix still (get still rect-id))) "at rest")
    (t/is (some? (gtl/own-matrix moving (get moving rect-id))) "the rect in the board")
    (t/is (some? (gtl/own-matrix moving (get moving group-id))) "the flat group")
    (t/is (nil? (gtl/own-matrix moving (get moving inner-id))) "what a flat group holds shows in its plane")
    (t/is (= (gtl/projection moving (get moving inner-id))
             (gtl/projection moving (get moving group-id))))
    (t/is (pos? (gtl/depth moving (get moving rect-id))) "the camera came nearer")))

;; what covers nothing on the board needs no order (as in render-wasm)

(t/deftest polygons-cover-each-other-or-not
  (let [square (fn [x y] [[x y] [(+ x 10) y] [(+ x 10) (+ y 10)] [x (+ y 10)]])]
    (t/is (gtl/polygons-meet? (square 0 0) (square 5 5)))
    (t/is (not (gtl/polygons-meet? (square 0 0) (square 10 0))) "touching")
    (t/is (not (gtl/polygons-meet? (square 0 0) (square 20 0))))
    (t/is (not (gtl/polygons-meet? [[0 0] [10 0] [0 10]] [[10 2] [10 10] [2 10]])) "a diagonal parts them")
    (t/is (not (gtl/polygons-meet? (square 0 0) [])) "nothing shows")))

(t/deftest a-polygon-clips-to-a-box
  (let [clip [[0 0] [10 0] [10 10] [0 10]]]
    (t/is (= [0.0 2.0 5.0 8.0]
             (mapv double (gtl/polygon-box (gtl/clip-polygon [[-5 2] [5 2] [5 8] [-5 8]] clip)))))
    (t/is (empty? (gtl/clip-polygon [[20 0] [30 0] [30 5]] clip)))
    (t/is (= [0.0 2.0 5.0 8.0]
             (mapv double (gtl/polygon-box (gtl/clip-polygon [[-5 2] [5 2] [5 8]] (vec (reverse clip)))))))))

(t/deftest what-covers-nothing-on-the-board-needs-no-order
  ;; four faces of the coffee aisle at 7 s of its camera walk: a plank, the
  ;; front of a pack on it, the top of a pack of the shelf before, near the
  ;; viewer, and that shelf's end (the same literals are in render.rs)
  (let [eye     [640 1560 760]
        clip    [[0 1200] [1280 1200] [1280 1920] [0 1920]]
        shown   (fn [corners] (gtl/clip-polygon (gtl/screen-polygon (gtl/visible-corners corners eye) eye) clip))
        plank   (shown [[297.597 1715.0 656.07] [693.827 1715.0 280.414] [726.852 1715.0 315.247] [330.622 1715.0 690.904]])
        front   (shown [[673.914 1628.333 364.059] [717.455 1628.333 322.778] [717.455 1715.0 322.778] [673.914 1715.0 364.059]])
        top     (shown [[255.667 1628.333 716.493] [299.209 1628.333 675.212] [321.225 1628.333 698.434] [277.683 1628.333 739.715]])
        upright (shown [[330.622 1453 690.904] [297.597 1453 656.07] [297.597 1981.0 656.07] [330.622 1981.0 690.904]])]
    (t/is (gtl/polygons-meet? plank front) "the plank and the front on it")
    (t/is (not (gtl/polygons-meet? plank top)) "the top meets the plank off the board only")
    (t/is (not (gtl/polygons-meet? upright plank)) "the end lies off the board")))

;; the gizmo of the canvas

(defn- ring-points
  [gizmo axis]
  (into [] cat (get-in gizmo [:rings axis])))

(defn- segment-distance
  [p a b]
  (let [ax (:x a) ay (:y a) dx (- (:x b) ax) dy (- (:y b) ay)
        l2 (+ (* dx dx) (* dy dy))
        t  (if (zero? l2) 0 (mth/clamp (/ (+ (* (- (:x p) ax) dx) (* (- (:y p) ay) dy)) l2) 0 1))]
    (mth/hypot (- (:x p) (+ ax (* t dx))) (- (:y p) (+ ay (* t dy))))))

(defn- on-ring?
  "Whether `p` lies on a run of the ring `axis` of `gizmo`, within 0.01 px
  (an orthographic board sees from far, not from infinitely far)."
  [gizmo axis p]
  (some (fn [run]
          (some (fn [[a b]] (< (segment-distance p a b) 1e-2)) (partition 2 1 run)))
        (get-in gizmo [:rings axis])))

(defn- edge-midpoints
  "The middles of the left, right, top and bottom edges of `shape` as they
  show."
  [objects shape]
  (let [[p0 p1 p2 p3] (:points shape)
        mid (fn [a b] (gpt/point (/ (+ (:x a) (:x b)) 2) (/ (+ (:y a) (:y b)) 2)))]
    (mapv #(gtl/shown-point objects shape %)
          [(mid p0 p3) (mid p1 p2) (mid p0 p1) (mid p2 p3)])))

(t/deftest the-gizmo-of-a-flat-layer-faces-the-viewer
  (let [objs  (objects (board 0 0 400 400) (rect 150 150 100 100))
        g     (gtl/gizmo objs (get objs rect-id) 50)]
    (t/is (gpt/close? (gpt/point 200 200) (:pivot g)))
    (t/is (every? #(mth/close? 50 (mth/hypot (- (:x %) 200) (- (:y %) 200)) 1e-6) (ring-points g :z))
          "the ring of the turn in the plane is a circle")
    (t/is (every? :front? (ring-points g :z)))
    (t/is (every? #(mth/close? 200 (:x %) 1e-6) (ring-points g :x))
          "seen from the vanishing point, the ring about X is a line")
    (t/is (some :front? (ring-points g :x)))
    (t/is (some (complement :front?) (ring-points g :x)) "half of it behind the layer")
    (t/is (every? #(mth/close? 200 (:y %) 1e-6) (ring-points g :y)))))

(t/deftest the-rings-of-the-gizmo-pass-through-the-middles-of-the-edges
  ;; seen without perspective (orthographic boards), as the gizmo is drawn: the
  ;; turns lie on points of the rings (steps of 5.625°), so the middles of the
  ;; edges fall on them, not between
  (let [turned  {:rotate-x 22.5 :rotate-y 45 :translate-z 40}
        check   (fn [objs id]
                  (let [shape (get objs id)
                        w2    (/ (-> shape :selrect :width) 2)
                        h2    (/ (-> shape :selrect :height) 2)
                        [l r t b] (edge-midpoints objs shape)
                        gy    (gtl/gizmo objs shape w2)
                        gx    (gtl/gizmo objs shape h2)]
                    (t/is (on-ring? gy :y l) "left edge")
                    (t/is (on-ring? gy :y r) "right edge")
                    (t/is (on-ring? gx :x t) "top edge")
                    (t/is (on-ring? gx :x b) "bottom edge")))]
    (t/testing "in a board"
      (let [objs (objects (board 0 0 400 400 :orthographic true) (apply rect 120 140 200 100 (mapcat identity turned)))]
        (check objs rect-id)))
    (t/testing "turned in the plane"
      (let [shape (-> (apply rect 120 140 200 100 (mapcat identity turned))
                      (gsh/transform-shape (ctm/rotation (ctm/empty) (gpt/point 220 190) 30)))
            objs  (objects (board 0 0 400 400 :orthographic true) shape)]
        (t/is (mth/close? 30 (:rotation shape) 1e-6))
        (check objs rect-id)))
    (t/testing "in a 3D space group"
      (let [objs (-> (cube-corner :preserve-depth true)
                     (update board-id assoc :orthographic true)
                     (update rect-id merge {:rotate-x 22.5 :rotate-y 45}))]
        (check objs rect-id)))
    (t/testing "seen by a camera that moved"
      (let [objs (objects (board 0 0 400 400 :orthographic true :camera-x 30 :camera-pan 20)
                          (apply rect 120 140 200 100 (mapcat identity turned)))]
        (check objs rect-id)))))

(t/deftest each-ring-of-the-gizmo-is-one-value
  (let [at (fn [attrs] (let [objs (objects (board 0 0 400 400) (apply rect 120 140 200 100 (mapcat identity attrs)))]
                         (gtl/gizmo objs (get objs rect-id) 60)))
        a  (at {:rotate-x 10 :rotate-y 30})
        b  (at {:rotate-x 40 :rotate-y 30})
        c  (at {:rotate-x 10 :rotate-y 70})
        same? (fn [ga gb axis]
                (every? true? (map #(and (mth/close? (:x %1) (:x %2) 1e-6) (mth/close? (:y %1) (:y %2) 1e-6))
                                   (ring-points ga axis) (ring-points gb axis))))]
    (t/is (same? a b :x) "a turn about X leaves its ring")
    (t/is (not (same? a b :y)) "and turns the ring about Y")
    (t/is (same? a c :x) "a turn about Y leaves the ring about X")
    (t/is (same? a c :y) "and its own")
    (t/is (same? a c :z))))

(t/deftest a-gizmo-behind-the-viewer-shows-not
  (let [objs (objects (board 0 0 400 400 :perspective 800) (rect 150 150 100 100 :translate-z 900))]
    (t/is (nil? (gtl/gizmo objs (get objs rect-id) 50)))))

(t/deftest the-gizmo-turns-about-the-pivot-of-an-animation
  (let [objs (objects (board 0 0 400 400)
                      (rect 100 150 200 100 :rotate-y 50
                            :tilt-pivot {:x 0 :y 0.5 :rest-x 0 :rest-y 0}))
        g    (gtl/gizmo objs (get objs rect-id) 40)]
    (t/is (gpt/close? (gpt/point 100 200) (:pivot g)) "the hinge on the left edge")))

(t/deftest a-point-of-the-canvas-goes-back-to-the-layer
  (let [objs  (objects (board 0 0 400 400) (rect 120 140 200 100 :rotate-x 30 :rotate-y -50 :translate-z 60))
        shape (get objs rect-id)]
    (doseq [p [(gpt/point 120 140) (gpt/point 220 190) (gpt/point 300 230)]]
      (t/is (gpt/close? p (gtl/plane-point objs shape (gtl/shown-point objs shape p)))))
    (t/is (nil? (gtl/invert [1 2 3 2 4 6 0 0 1])) "a plane folded onto a line")
    (let [flat (objects (board 0 0 400 400) (rect 120 140 200 100))]
      (t/is (= (gpt/point 10 20) (gtl/plane-point flat (get flat rect-id) (gpt/point 10 20)))))))

(t/deftest the-gizmo-keeps-its-size-however-the-layer-shows
  (let [size (fn [objs]
               (let [g (gtl/gizmo objs (get objs rect-id) 50)
                     c (:pivot g)]
                 (reduce max (map #(mth/hypot (- (:x %) (:x c)) (- (:y %) (:y c)))
                                  (mapcat #(ring-points g %) [:x :y :z])))))]
    ;; 700 px towards a viewer 800 px away: the layer shows 8 times as big
    (t/is (mth/close? 50 (size (objects (board 0 0 400 400 :perspective 800)
                                        (rect 150 150 100 100 :translate-z 700))) 0.01))
    (t/is (mth/close? 50 (size (objects (board 0 0 400 400 :perspective 800)
                                        (rect 300 20 80 60 :rotate-x 40 :rotate-y -65 :translate-z -300))) 0.5)
          "turned and far, off the vanishing point: within 1 %")
    (t/is (mth/close? 50 (size (objects (board 0 0 400 400) (rect 150 150 100 100))) 0.01) "flat")))

;; the slider of the perspective

(t/deftest the-perspective-slider-follows-the-board
  (t/testing "flat layers: near a tenth of the board, far ten boards"
    (let [objs (objects (board 0 0 1080 720 :shapes [rect-id]) (rect 100 150 200 100))]
      (t/is (= 0 (gtl/nearest-depth objs (get objs board-id))))
      (t/is (= {:min 108 :max 10800} (gtl/perspective-range objs (get objs board-id))))))

  (t/testing "a layer towards the viewer: the near end in front of it"
    (let [objs  (objects (board 0 0 1080 720 :shapes [rect-id]) (rect 100 150 200 100 :translate-z 300))
          range (gtl/perspective-range objs (get objs board-id))]
      (t/is (mth/close? 300 (gtl/nearest-depth objs (get objs board-id))))
      (t/is (= 408 (:min range)))))

  (t/testing "a tilted layer: its nearest corner"
    (let [objs (objects (board 0 0 400 400 :shapes [rect-id]) (rect 100 150 200 100 :rotate-y 60))]
      ;; its left edge comes 100 · sin 60° towards the viewer
      (t/is (mth/close? 86.6025 (gtl/nearest-depth objs (get objs board-id)) 1e-3))))

  (t/testing "a small board: within the limits, the far end four times the near one"
    (let [objs (objects (board 0 0 20 20))]
      (t/is (= {:min 100 :max 400} (gtl/perspective-range objs (get objs board-id)))))))

(t/deftest the-perspective-slider-goes-by-ratio
  (let [range {:min 100 :max 10000}]
    (t/is (mth/close? 0 (gtl/perspective->share range 100)))
    (t/is (mth/close? 0.5 (gtl/perspective->share range 1000)) "the middle of 100 and 10000")
    (t/is (mth/close? 1 (gtl/perspective->share range 50000)) "beyond the far end, at it")
    (t/is (mth/close? 0 (gtl/perspective->share range 20)))
    (t/is (= 1000 (gtl/share->perspective range 0.5)))
    (t/is (= 100 (gtl/share->perspective range -1)))
    (doseq [d [100 237 1000 4321 10000]]
      (t/is (mth/close? d (gtl/share->perspective range (gtl/perspective->share range d)) 1) "there and back"))))

(defn- space
  "A 3D space group in the board (800 px of perspective) that holds
  `layers`, the shapes of `objects`."
  [& layers]
  (apply objects
         (board 0 0 400 400 :perspective 800 :shapes [group-id])
         (-> (cts/setup-shape {:type :group :x 0 :y 0 :width 400 :height 400})
             (merge {:id group-id :parent-id board-id :frame-id board-id
                     :shapes (mapv :id (filter #(= group-id (:parent-id %)) layers))
                     :preserve-depth true}))
         layers))

(t/deftest a-point-hits-the-layer-of-a-3d-space-in-front-first
  (let [[back-id front-id other-id] (map #(uuid/custom 2 %) [1 2 3])
        layer (fn [id & {:as attrs}]
                (merge (rect 100 100 200 200 :parent-id group-id) {:id id} attrs))
        at    (gpt/point 200 200)]
    (t/testing "the one in front, not the one on top in the tree"
      (let [objs (space (layer back-id) (layer front-id :translate-z 50))]
        (t/is (= [front-id back-id] (gtl/front-first objs [back-id front-id] at)))
        (t/is (= [front-id back-id] (gtl/front-first objs [front-id back-id] at)))))

    (t/testing "what is in no 3D space keeps its place"
      (let [objs (assoc (space (layer back-id) (layer front-id :translate-z 50))
                        other-id (merge (rect 150 150 100 100) {:id other-id}))]
        (t/is (= [other-id front-id back-id] (gtl/front-first objs [other-id back-id front-id] at)))))

    (t/testing "crossing layers: the one in front where the point is"
      ;; turned 40° each way about their middle: the left half of the one
      ;; comes forward, the right half of the other
      (let [objs (space (layer back-id :rotate-y 40) (layer front-id :rotate-y -40))]
        (t/is (= [back-id front-id] (gtl/front-first objs [front-id back-id] (gpt/point 150 200))))
        (t/is (= [front-id back-id] (gtl/front-first objs [back-id front-id] (gpt/point 250 200))))))

    (t/testing "the shapes of a flat group in the space keep their order"
      (let [inner-id (uuid/custom 2 4)
            objs     (space (-> (cts/setup-shape {:type :group :x 100 :y 100 :width 200 :height 200})
                                (merge {:id other-id :parent-id group-id :frame-id board-id
                                        :shapes [back-id inner-id]}))
                            (merge (rect 100 100 200 200 :parent-id other-id) {:id back-id})
                            (merge (rect 150 150 100 100 :parent-id other-id) {:id inner-id})
                            (layer front-id :translate-z 30))]
        (t/is (= [front-id inner-id back-id other-id]
                 (gtl/front-first objs [inner-id back-id other-id front-id] at)))))

    (t/testing "one that hides its back and shows it comes last"
      (let [objs (space (layer back-id) (layer front-id :translate-z 50 :rotate-y 180 :backface-hidden true))]
        (t/is (= [back-id front-id] (gtl/front-first objs [front-id back-id] at)))))

    (t/testing "nothing in a 3D space: the same ids"
      (let [objs (objects (board 0 0 400 400) (rect 100 100 200 200))
            ids  [rect-id board-id]]
        (t/is (identical? ids (gtl/front-first objs ids at)))))

    (t/testing "in a 3D space, in the order they show already: the same ids"
      (let [objs (space (layer back-id) (layer front-id :translate-z 50))
            ids  (list front-id back-id)]
        (t/is (identical? ids (gtl/front-first objs ids at)))))

    (t/testing "no point yet: the same ids"
      (let [objs (space (layer back-id) (layer front-id :translate-z 50))
            ids  [back-id front-id]]
        (t/is (identical? ids (gtl/front-first objs ids nil)))))))

(t/deftest a-point-hits-a-layer-of-a-3d-space-in-a-3d-space-in-front-first
  ;; a board with a fill in a 3D space is a 3D space of its own, and one
  ;; layer of the space it is in: what it holds shows in front of another
  ;; layer of that space where the board does, and behind it where the
  ;; board does
  (let [[inner-id child-id other-id] (map #(uuid/custom 3 %) [1 2 3])
        at     (gpt/point 200 200)
        nested (fn [& {:keys [inner-z other-z inner-fills inner-back?]}]
                 (space (-> (cts/setup-shape {:type :frame :x 50 :y 50 :width 300 :height 300})
                            (merge {:id inner-id :parent-id group-id :frame-id board-id
                                    :shapes [child-id] :preserve-depth true :show-content true
                                    :translate-z inner-z})
                            (cond-> (some? inner-fills) (assoc :fills inner-fills))
                            (cond-> inner-back? (assoc :rotate-y 180 :backface-hidden true)))
                        (merge (rect 100 100 200 200 :parent-id inner-id :frame-id inner-id)
                               {:id child-id})
                        (merge (rect 100 100 200 200 :parent-id group-id) {:id other-id :translate-z other-z})))]
    (t/testing "another layer of the outer space in front of the board"
      (let [objs (nested :inner-z 0 :other-z 50)]
        (t/is (= [other-id child-id inner-id]
                 (gtl/front-first objs [child-id inner-id other-id] at)))))

    (t/testing "the board in front of the other layer: what it holds too"
      (let [objs (nested :inner-z 50 :other-z 0)]
        (t/is (= [child-id inner-id other-id]
                 (gtl/front-first objs [other-id child-id inner-id] at)))))

    (t/testing "a board with no fill opens into the space: its shapes sort with its layers"
      (let [objs (nested :inner-z 0 :other-z 50 :inner-fills [])]
        (t/is (= [other-id child-id]
                 (gtl/front-first objs [child-id other-id] at)))))

    (t/testing "a board in front that turns its hidden back to the viewer: what it holds shows not"
      (let [objs (nested :inner-z 50 :other-z 0 :inner-back? true)]
        (t/is (= [other-id child-id inner-id]
                 (gtl/front-first objs [child-id inner-id other-id] at)))))))
