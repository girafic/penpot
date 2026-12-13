;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.viewer-fold-test
  "The iPhone Duo of the view mode unfolding and folding: where its
  halves are at each end, on the stage."
  (:require
   [app.common.math :as mth]
   [app.main.data.viewer.devices :as dvd]
   [app.main.data.viewer.fold :as dvfold]
   [cljs.test :as t :include-macros true]))

(defn- layout-of
  "The layout of the device `choice` for a board `bw` × `bh` in a stage
  1400 × 800, as the view mode lays it out."
  [choice bw bh]
  (dvd/layout (dvd/resolve-device choice bw bh) 1400 800 dvd/stage-padding nil true))

(defn- close-point?
  [[ax ay] [bx by]]
  (and (mth/close? ax bx 0.01) (mth/close? ay by 0.01)))

(defn- on-stage
  "Where the point `[px py]` of the drawing of `layout` as it stands shows
  on its stage."
  [{:keys [x y scale landscape? geometry]} [px py]]
  (if landscape?
    [(+ x (* scale py)) (+ y (* scale (- (:w geometry) px)))]
    [(+ x (* scale px)) (+ y (* scale py))]))

(t/deftest the-duo-unfolds-from-closed-to-open
  (t/is (= :unfold (dvfold/change :iphone-duo-closed :iphone-duo-open)))
  (t/is (= :fold (dvfold/change :iphone-duo-open :iphone-duo-closed)))
  (t/is (nil? (dvfold/change :iphone-duo-open :iphone-duo-open)) "turned, it turns")
  (t/is (nil? (dvfold/change nil :iphone-duo-open)) "shown at first, it shows")
  (t/is (nil? (dvfold/change :iphone-island :iphone-duo-open)))
  (t/is (nil? (dvfold/change :iphone-duo-closed nil))))

(t/deftest open-it-shows-where-the-open-device-is-drawn
  (let [open   (layout-of "auto" 890 626)
        closed (layout-of "auto" 466 678)
        plan   (dvfold/plan open closed)
        pose   (dvfold/pose plan 1)
        {:keys [w h]} (:geometry open)]
    (t/is (zero? (:angle pose)) "its halves side by side")
    (doseq [point [[0 0] [w 0] [w h] [0 h] [(/ w 3) (/ h 5)]]]
      (t/is (close-point? (on-stage open point) (dvfold/pose-point plan pose point)) (str point)))))

(t/deftest closed-its-right-half-is-the-body-of-the-closed-device
  (let [open   (layout-of "auto" 890 626)
        closed (layout-of "auto" 466 678)
        plan   (dvfold/plan open closed)
        pose   (dvfold/pose plan 0)
        {:keys [x y w h]} (:right plan)
        body   (get-in closed [:geometry :body])]
    (t/is (= 180 (:angle pose)) "the half with the cover over the other")
    (t/is (close-point? (on-stage closed [(:x body) (:y body)]) (dvfold/pose-point plan pose [x y])))
    (t/is (close-point? (on-stage closed [(+ (:x body) (:w body)) (+ (:y body) (:h body))])
                        (dvfold/pose-point plan pose [(+ x w) (+ y h)])))
    (t/is (mth/close? (:hinge plan) (/ (+ (:x (:left plan)) (:x (:right plan)) (:w (:right plan))) 2) 0.01)
          "the hinge between the halves")
    (t/is (> (:x (:right plan)) (:hinge plan)) "the right half right of it")))

(t/deftest the-closed-drawing-lies-on-the-right-half
  (let [plan  (dvfold/plan (layout-of "auto" 890 626) (layout-of "auto" 466 678))
        {:keys [cover right closed]} plan
        body  (:body closed)
        kx    (/ (:w cover) (:w closed))
        ky    (/ (:h cover) (:h closed))]
    (t/is (mth/close? (:x right) (+ (:x cover) (* kx (:x body))) 0.01))
    (t/is (mth/close? (:y right) (+ (:y cover) (* ky (:y body))) 0.01))
    (t/is (mth/close? (:w right) (* kx (:w body)) 0.01))
    (t/is (mth/close? (:h right) (* ky (:h body)) 0.01))
    (t/is (< 0.95 (/ kx ky) 1.05) "much as the closed one is drawn")))

(t/deftest a-duo-that-turns-as-it-unfolds
  ;; a board higher than wide: closed it stands, open it lies on its side
  (let [open   (layout-of "iphone-duo-open" 466 678)
        closed (layout-of "iphone-duo-closed" 466 678)
        plan   (dvfold/plan open closed)
        {:keys [w h]} (:geometry open)]
    (t/is (and (:landscape? open) (not (:landscape? closed))))
    (t/is (zero? (:turn (dvfold/pose plan 0))))
    (t/is (= -90 (:turn (dvfold/pose plan 1))) "a quarter to the left once open")
    (t/is (= -45 (:turn (dvfold/pose plan 0.5))))
    (doseq [point [[0 0] [w h] [(/ w 4) (/ h 3)]]]
      (t/is (close-point? (on-stage open point) (dvfold/pose-point plan (dvfold/pose plan 1) point))
            (str point)))))

(t/deftest the-css-transform-of-a-pose
  (let [plan (dvfold/plan (layout-of "auto" 890 626) (layout-of "auto" 466 678))
        [ax ay] (:anchor plan)
        css  (dvfold/pose-transform plan {:at [10 20] :turn -90 :sx 2 :sy 3})]
    (t/is (= (str "translate(10px,20px) rotate(-90deg) scale(2,3) translate(" (- ax) "px," (- ay) "px)") css))))

(t/deftest the-screen-of-a-half-is-drawn-from-the-picture
  (let [apply-m (fn [[a b c d e f] [x y]] [(+ (* a x) (* c y) e) (+ (* b x) (* d y) f)])]
    (let [m (dvfold/screen-matrix false 0.5 1 800 600 200 300)]
      (t/is (close-point? [0 0] (apply-m m [400 0])) "the right half from the middle of the picture")
      (t/is (close-point? [200 300] (apply-m m [800 600]))))
    ;; on its side the device stands a quarter to the right of how it shows
    (let [m (dvfold/screen-matrix true 0 1 600 800 800 600)]
      (t/is (close-point? [800 0] (apply-m m [0 0])) "the top left of the picture, top right standing")
      (t/is (close-point? [800 600] (apply-m m [600 0])))
      (t/is (close-point? [0 0] (apply-m m [0 800]))))
    (let [m (dvfold/screen-matrix true 0 0.5 600 800 400 600)]
      (t/is (close-point? [0 0] (apply-m m [0 800])) "its left half, the lower half of the picture")
      (t/is (close-point? [400 600] (apply-m m [600 400])) "to the hinge in its middle"))))

(t/deftest the-cover-turns-the-spine-and-the-buttons-stay
  (let [g      (dvd/geometry :iphone-duo-closed 466 678)
        cover  (dvfold/cover-parts g)
        spine  (dvfold/spine-parts g)
        x      (get-in g [:body :x])]
    (t/is (= 2 (count spine)) "the half behind past the hinge")
    (t/is (every? #(< (:x %) x) spine))
    (t/is (= :band (:role (first cover))) "the body first")
    (t/is (not-any? #(= :button (:role %)) (concat cover spine)) "the buttons are on the half behind")
    (t/is (= (count (:parts g))
             (+ (count cover) (count spine) (count (filter #(= :button (:role %)) (:parts g))))))))

(t/deftest a-fold-starts-and-ends-slowly
  (t/is (zero? (dvfold/ease 0)))
  (t/is (= 1 (dvfold/ease 1)))
  (t/is (= 0.5 (dvfold/ease 0.5)))
  (t/is (= 1 (dvfold/ease 2)) "held at its end")
  (t/is (< (dvfold/ease 0.1) 0.1) "slow to start")
  (t/is (> (dvfold/ease 0.9) 0.9) "and to end")
  (t/is (apply < (map dvfold/ease (range 0 1.01 0.1)))))

(t/deftest the-cover-blurs-from-its-free-end-before-it-opens
  (let [{:keys [closed moving]} (:unfold dvfold/phases)
        total (dvfold/duration :unfold)
        at    #(dvfold/moment :unfold (/ % total))]
    (t/is (= (+ closed moving) total))
    (t/is (= {:p 0 :sweep 0 :left 1 :glint 0} (at 0)) "closed, sharp")
    (t/is (< 0 (:sweep (at (/ closed 2))) 1) "the blur sweeping over the cover")
    (t/is (zero? (:p (at (/ closed 2)))) "still closed")
    (t/is (< 0 (:glint (at (/ closed 2))) 1) "its glass catching the light meanwhile")
    (t/is (= [0 1] ((juxt :p :sweep) (at closed))) "the cover blurred all over, as it starts to move")
    (t/is (< 0 (:p (at (+ closed (/ moving 2)))) 1) "opening")
    (t/is (= 1 (:left (at (+ closed (/ moving 2))))) "the open screen on the half that turns blurred half way")
    (t/is (= {:p 1 :sweep 1 :left 0 :glint nil} (at total)) "open, sharp")))

(t/deftest a-fold-runs-the-other-way
  (let [{:keys [closed]} (:fold dvfold/phases)
        total (dvfold/duration :fold)
        at    #(dvfold/moment :fold (/ % total))]
    (t/is (= {:p 1 :left 0} (select-keys (at 0) [:p :left])) "open, sharp")
    (t/is (< 0 (:left (at (/ total 3)))) "the half that turns blurs as it moves")
    (t/is (= [0 1] ((juxt :p :sweep) (at (- total closed)))) "shut, its cover still blurred")
    (t/is (= {:p 0 :sweep 0} (select-keys (at total) [:p :sweep])) "shut, its cover sharp")))

(t/deftest standing-up-the-half-shows-its-side-no-higher-than-the-device
  ;; its free end, as near as the half is wide, comes larger by the
  ;; perspective: its side, between the round of its corners, still fits
  (let [{:keys [left hinge perspective edge-inset]} (dvfold/plan (layout-of "auto" 890 626) (layout-of "auto" 466 678))
        near  (- hinge (:x left))
        side  (- (:h left) (* 2 edge-inset))
        shown (* side (/ perspective (- perspective near)))]
    (t/is (pos? edge-inset))
    (t/is (< shown (:h left)) (str shown " of " (:h left)))))
