;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.gizmo-test
  "The 3D gizmo on the canvas (see `app.main.ui.workspace.viewport.gizmo`):
  when it shows, how a drag turns its rings, moves the depth and the
  pivot."
  (:require
   [app.common.geom.point :as gpt]
   [app.common.geom.tilt :as gtl]
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.data.workspace.undo :as dwu]
   [app.main.store :as st]
   [app.main.ui.workspace.viewport.gizmo :as gizmo]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(def ^:private board-id (uuid/custom 2 1))
(def ^:private card-id (uuid/custom 2 2))

(defn- scene
  "A board 400 px wide holding a card 200 × 100 with `attrs`."
  [& {:as attrs}]
  (let [board (-> (cts/setup-shape {:type :frame :x 0 :y 0 :width 400 :height 400})
                  (merge {:id board-id :parent-id uuid/zero :frame-id uuid/zero}))
        card  (-> (cts/setup-shape {:type :rect :x 100 :y 150 :width 200 :height 100})
                  (merge {:id card-id :parent-id board-id :frame-id board-id} attrs))]
    {board-id board card-id card}))

(defn- rings
  [objects]
  (:rings (gtl/gizmo objects (get objects card-id) 56)))

(t/deftest the-gizmo-shows-for-layers-in-3d
  (let [board {:id :board}
        flat  {:id :card}
        tilt  {:id :card :rotate-y 30}]
    (t/is (= #{:rings :pivot :vanishing-point} (gizmo/shown-parts [tilt] board false false)))
    (t/is (= #{:vanishing-point} (gizmo/shown-parts [flat] board false false))
          "a flat layer only with the gizmo always on")
    (t/is (= #{:rings :pivot :vanishing-point} (gizmo/shown-parts [flat] board true false)))
    (t/is (= #{:vanishing-point} (gizmo/shown-parts [(assoc tilt :blocked true)] board true false))
          "a locked layer keeps its turn")
    (t/is (= #{:rings :pivot} (gizmo/shown-parts [tilt] (assoc board :blocked true) false false))
          "a locked board keeps its vanishing point")
    (t/is (= #{:rings :pivot} (gizmo/shown-parts [tilt] nil false false)) "no board that sees it in 3D")
    (t/is (= #{:rings :pivot} (gizmo/shown-parts [tilt] nil false true)) "the pivot of its animations")
    (t/is (= #{:rings} (gizmo/shown-parts [tilt flat] nil false true)) "of one layer only")
    (t/is (= #{:rings} (gizmo/shown-parts [flat tilt] nil false false))
          "several layers, one of them in 3D")))

(t/deftest a-ring-turns-the-way-it-goes-under-the-pointer
  ;; seen from aside (the vanishing point at the top left), no ring shows edge on
  (let [objects (-> (scene :rotate-x 20 :rotate-y 30)
                    (update board-id assoc :perspective-x 0.1 :perspective-y 0.2))
        {:keys [x y]} (rings objects)
        top     (first (first x))]
    (t/is (not (gizmo/edge-on? x)))
    (let [[ux uy] (gizmo/ring-direction x top)]
      (t/is (mth/close? 1 (mth/hypot ux uy) 1e-9))
      (t/is (pos? (gizmo/ring-turn :x {:direction [ux uy] :dx (* 10 ux) :dy (* 10 uy)}))
            "along the ring the value grows")
      (t/is (mth/close? 6 (gizmo/ring-turn :x {:direction [ux uy] :dx (* 10 ux) :dy (* 10 uy)}) 1e-9)
            "0.6° a px")
      (t/is (neg? (gizmo/ring-turn :x {:direction [ux uy] :dx (* -10 ux) :dy (* -10 uy)}))))
    (t/is (some? (gizmo/ring-direction y top)) "the nearest point of the ring")))

(t/deftest a-ring-seen-edge-on-turns-as-the-pad-of-the-3d-tool
  ;; a flat card seen from its vanishing point: the rings about X and Y show as lines
  (let [{:keys [x y z]} (rings (scene))]
    (t/is (gizmo/edge-on? x))
    (t/is (gizmo/edge-on? y))
    (t/is (not (gizmo/edge-on? z)))
    (let [dir-y (gizmo/ring-direction y {:x 0 :y 0})
          dir-x (gizmo/ring-direction x {:x 0 :y 0})]
      (t/is (pos? (gizmo/ring-turn :y {:direction dir-y :dx 10 :dy 0})) "across to the right: Y grows")
      (t/is (neg? (gizmo/ring-turn :x {:direction dir-x :dx 0 :dy 10})) "down: X falls"))
    (t/is (= 6.0 (gizmo/ring-turn :y {:dx 10 :dy 0})) "no way on screen: as the pad")
    (t/is (= -6.0 (gizmo/ring-turn :x {:dx 0 :dy 10})))))

(t/deftest the-ring-grabbed-is-the-nearest-one
  (let [rings {:x [[{:x 0 :y -50} {:x 0 :y 50}]]
               :y [[{:x -50 :y 10} {:x 50 :y 10}]]
               :z [[{:x -50 :y -50} {:x 50 :y -50} {:x 50 :y 50}]]}]
    (t/is (= :x (gizmo/nearest-ring rings {:x 3 :y -20})))
    (t/is (= :y (gizmo/nearest-ring rings {:x 30 :y 14})) "though the ring in the plane is drawn over it")
    (t/is (= :z (gizmo/nearest-ring rings {:x 48 :y -46})))
    (t/is (nil? (gizmo/nearest-ring {} {:x 0 :y 0})))))

(t/deftest the-ring-in-the-plane-turns-by-the-angle-the-pointer-goes-round
  (let [{:keys [z]} (rings (scene))
        pivot (gpt/point 200 200)]
    (t/is (gizmo/clockwise? z) "flat, it goes round as the turn of the canvas")
    (t/is (mth/close? 90 (gizmo/swept-degrees pivot (gpt/point 250 200) (gpt/point 200 250)) 1e-9)
          "clockwise on screen")
    (t/is (mth/close? -90 (gizmo/swept-degrees pivot (gpt/point 250 200) (gpt/point 200 150)) 1e-9))
    (t/is (mth/close? 2.2913 (gizmo/swept-degrees pivot (gpt/point 150 201) (gpt/point 150 199)) 1e-3)
          "across the left: no jump of 360°")
    (t/is (= 30 (gizmo/ring-turn :z {:swept 30 :clockwise? true :dx 99 :dy 99})))
    (t/is (= -30 (gizmo/ring-turn :z {:swept 30 :clockwise? false})) "seen from behind")))

(t/deftest several-layers-turn-by-the-same-amount
  (let [a (uuid/custom 3 1)
        b (uuid/custom 3 2)]
    (t/is (= {a 30.0 b 60.0} (gizmo/turned-values {a 10 b 40} a 20 15 false)))
    (t/is (= {a 15 b 45} (gizmo/turned-values {a 10 b 40} a 7 15 true))
          "with Shift the one shown lands on a step of 15°")
    (t/is (= {a 0.1} (gizmo/turned-values {a 0} a 0.06 15 false)) "to a tenth")
    (t/is (= {a 20 b 50} (gizmo/turned-values {a 0 b 30} a 23 10 true)) "depth in steps of 10")))

(t/deftest the-arrow-of-the-depth-points-to-the-viewer
  (t/is (pos? (gizmo/depth-move 10 10)) "along it, nearer")
  (t/is (neg? (gizmo/depth-move -10 -10)))
  (t/is (mth/close? 0 (gizmo/depth-move 10 -10) 1e-9) "across it, nothing"))

(t/deftest the-ring-in-the-plane-turns-the-layers-or-their-animation
  (let [a        (uuid/custom 3 1)
        b        (uuid/custom 3 2)
        timeline (-> (cta/make-timeline {:board-id board-id :duration 1000})
                     (cta/add-keyframe b {:time 0 :property :rotation :value 0})
                     (cta/add-keyframe b {:time 1000 :property :rotation :value 90}))
        types    #(mapv ptk/type %)]
    (t/is (= [::dwt/increase-rotation]
             (types (gizmo/rotation-events {a 30 b 60} {a 10 b 40} false timeline)))
          "outside motion mode both turn by the same amount")
    (t/is (= [::dwa/turn-at-playhead]
             (types (gizmo/rotation-events {a 30 b 60} {a 10 b 40} true timeline)))
          "in motion mode each turns as motion mode turns it, the animated one at the playhead")
    (t/testing "in motion mode each by its own turn"
      (let [turned (atom nil)]
        (with-redefs [dwa/turn-at-playhead (mock/stub (fn [deltas] (reset! turned deltas) nil))]
          (gizmo/rotation-events {a 30 b 50} {a 10 b 40} true timeline))
        (t/is (= {a 20 b 10} @turned))))
    (t/is (= [] (gizmo/rotation-events {a 10} {a 10} false timeline)) "no turn, no event")
    (t/testing "a single layer turns about its pivot"
      (let [turned (atom nil)]
        (with-redefs [dw/increase-rotation (mock/stub (fn [ids delta opts] (reset! turned [ids delta opts]) nil))]
          (gizmo/rotation-events {a 30} {a 10} false timeline (gpt/point 100 200)))
        (t/is (= [[a] 20 {:delta? true :center (gpt/point 100 200)}] @turned))))))

(t/deftest the-pivot-goes-where-the-pointer-is-on-the-layer
  (let [objects (scene :rotate-x 20 :rotate-y 30)
        card    (get objects card-id)
        at      (fn [fx fy] (gtl/shown-point objects card (gpt/point (+ 100 (* 200 fx)) (+ 150 (* 100 fy)))))]
    (t/is (= [0.25 0.75] (gizmo/pivot-fractions objects card (at 0.25 0.75) false)))
    (t/is (= [0 0.5] (gizmo/pivot-fractions objects card (at 0.1 0.4) true)) "with Shift an edge or the middle")
    (t/is (= [1 0] (gizmo/pivot-fractions objects card (at 1.4 -0.2) false)) "inside its box")))

(t/deftest the-tilt-origin-shows-where-the-layer-turns-about
  (let [objects (scene :rotate-x 20 :rotate-y 30 :tilt-origin {:x 0 :y 0.5})
        card    (get objects card-id)
        hinge   (gizmo/tilt-origin-point card)
        shown   (gtl/shown-point objects (gizmo/untilted card) hinge)]
    (t/is (gpt/close? (gpt/point 100 200) hinge) "the middle of its left edge")
    (t/is (gpt/close? shown (gtl/shown-point objects card hinge)) "where the tilted layer shows it")
    (t/is (= [0 0.5] (gizmo/pivot-fractions objects (gizmo/untilted card) shown false))
          "a drag of it goes back to its place on the layer")))

(defn- pointer!
  "Dispatch the pointer event `type` at `x`, `y` with `buttons` down on
  `node` (React reads its type, jsdom has no `PointerEvent`)."
  [window node type x y buttons]
  (thd/act #(.dispatchEvent node (new (.-MouseEvent window) type
                                      #js {:bubbles true :clientX x :clientY y
                                           :button 0 :buttons buttons}))))

(t/deftest a-ring-stays-while-it-turns-a-layer-flat-and-its-drag-ends-once
  ;; a ring took the pointer and went as its layer turned flat (at 0): the
  ;; drag never ended, its undo step stayed open and a later hover turned
  ;; the layer
  (let [emitted (atom [])
        types   #(mapv ptk/type @emitted)
        count-of (fn [type] (count (filter #(= type %) (types))))]
    (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events) nil))]
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (set! (.. window -Element -prototype -setPointerCapture) (fn [_]))
          (set! (.. window -SVGElement -prototype -getScreenCTM) (fn [] nil))
          (let [render (fn [objects]
                         (thd/render! root (mf/html [:svg
                                                     [:> gizmo/gizmo* {:shapes [(get objects card-id)]
                                                                       :objects objects
                                                                       :zoom 1
                                                                       :motion? false
                                                                       :always? false}]])))
                ring   #(.querySelector document "polyline[data-part=\"x\"]")
                _      (render (scene :rotate-x 15))
                [x y]  (->> (str/split (.getAttribute (ring) "points") #"[ ,]+")
                            (remove str/blank?)
                            (take 2)
                            (map js/parseFloat))]
            (pointer! window (ring) "pointerdown" x y 1)
            (t/is (= 1 (count-of ::dwu/start-undo-transaction)))
            ;; the drag turned the layer flat
            (render (scene))
            (t/is (some? (ring)) "the ring stays while it turns the layer")
            (.dispatchEvent window (new (.-MouseEvent window) "pointerup" #js {:bubbles true}))
            (t/is (= 1 (count-of ::dwu/commit-undo-transaction)) "its undo step closes")
            (render (scene))
            (t/is (nil? (ring)) "then it goes, the layer flat")
            ;; turned again, a pointer over the ring with no button down
            (render (scene :rotate-x 15))
            (reset! emitted [])
            (pointer! window (ring) "pointermove" (+ x 5) (+ y 5) 0)
            (t/is (empty? (types)) "turns nothing")
            (pointer! window (ring) "lostpointercapture" x y 0)
            (t/is (zero? (count-of ::dwu/commit-undo-transaction)) "and no drag ends twice")))))))

(t/deftest a-tap-on-a-ring-turns-nothing-and-opens-no-undo-step
  ;; the press of a tap comes once the finger lifted (see
  ;; `app.main.ui.workspace.viewport.touch`): there is no pointer to
  ;; capture, which threw, and no drag to end, whose undo step stayed open
  (let [emitted  (atom [])
        captured (atom 0)
        types    #(mapv ptk/type @emitted)]
    (with-redefs [st/emit! (mock/stub (fn [& events] (swap! emitted into events) nil))]
      (thd/with-dom
        (fn [{:keys [root document window]}]
          (set! (.. window -Element -prototype -setPointerCapture)
                (fn [_]
                  (swap! captured inc)
                  (throw (js/Error. "No active pointer with the given id is found."))))
          (set! (.. window -SVGElement -prototype -getScreenCTM) (fn [] nil))
          (thd/render! root (mf/html [:svg
                                      [:> gizmo/gizmo* {:shapes [(get (scene :rotate-x 15) card-id)]
                                                        :objects (scene :rotate-x 15)
                                                        :zoom 1
                                                        :motion? false
                                                        :always? false}]]))
          (let [ring  (.querySelector document "polyline[data-part=\"x\"]")
                press (fn [lifted?]
                        (let [event (new (.-MouseEvent window) "pointerdown"
                                         #js {:bubbles true :button 0 :buttons 1})]
                          (set! (.-penpotReplay event) true)
                          (set! (.-penpotLifted event) lifted?)
                          (thd/act #(.dispatchEvent ring event))
                          event))
                tap   (press true)]
            (t/is (zero? @captured) "no capture tried")
            (t/is (empty? (types)) "no undo step, no turn")
            (t/is (true? (.-penpotTaken tap)) "what is under it hears none of it")
            ;; a press whose pointer went before it could be captured
            (press false)
            (t/is (= 1 @captured) "it tried")
            (t/is (empty? (types)) "and starts no drag")))))))
