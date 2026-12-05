;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.animation-tilt-test
  "The drags of the 3D tool and of the handles on the canvas (see
  `dwa/tilt-layers` and `dwa/move-vanishing-point`)."
  (:require
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.tilt :as gtl]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.animation :as cta]
   [app.common.uuid :as uuid]
   [app.main.data.changes :as dch]
   [app.main.data.workspace.animation :as dwa]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.ui.workspace.sidebar.options.menus.tilt-tool :as tilt-tool]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.state :as fths]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before thi/reset-idmap!})

(defn- tilt-file
  "Board A with a card whose turn about Y the timeline plays, and a
  second card."
  []
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
                 (ths/add-sample-shape :card :type :rect :parent-label :board-a
                                       :x 40 :y 40 :width 100 :height 100)
                 (ths/add-sample-shape :other :type :rect :parent-label :board-a
                                       :x 200 :y 40 :width 100 :height 100))
        tl   (-> (cta/make-timeline {:board-id (thi/id :board-a) :duration 1000})
                 (cta/add-keyframe (thi/id :card) {:time 0 :property :rotate-y :value 0})
                 (cta/add-keyframe (thi/id :card) {:time 1000 :property :rotate-y :value 90})
                 (cta/add-keyframe (thi/id :board-a) {:time 0 :property :perspective-x :value 0.5})
                 (cta/add-keyframe (thi/id :board-a) {:time 1000 :property :perspective-x :value 1}))
        page (thf/current-page file)]
    (thf/apply-changes file (-> (pcb/empty-changes nil)
                                (pcb/with-page page)
                                (pcb/set-timeline (thi/id :board-a) tl)))))

(defn- workspace-state
  [file]
  {:current-file-id (:id file)
   :current-page-id (:id (thf/current-page file))
   :files {(:id file) file}
   :permissions {:can-edit true}
   :workspace-layout #{:animation-timeline}
   :workspace-local {:selected #{(thi/id :card)}}
   :workspace-animation {:board-id (thi/id :board-a)}})

(defn- ^:async emitted
  "The types of the events `event` emits on `state`, once its watch ends."
  [event state]
  (let [events (atom [])]
    (await (async/observe (ptk/watch event state (rx/empty)) :on-next #(swap! events conj %)))
    (mapv ptk/type @events)))

(t/deftest ^:async a-tilt-plays-at-the-playhead-where-it-is-animated
  (let [state (workspace-state (tilt-file))]
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/tilt-layers [(thi/id :card)] nil [10 20]) state)))
          "outside motion mode the layer takes it")
    (t/is (= [::dwsh/update-shapes ::dwa/set-values-at-playhead]
             (await (emitted (dwa/tilt-layers [(thi/id :card)] [(thi/id :card)] [10 20]) state)))
          "its animated turn about Y at the playhead, X on the layer")
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/tilt-layers [(thi/id :other)] [(thi/id :other)] [10 20]) state)))
          "a layer that does not play it takes it")))

(t/deftest ^:async a-vanishing-point-plays-at-the-playhead-where-it-is-animated
  (let [state (workspace-state (tilt-file))]
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/move-vanishing-point (thi/id :board-a) false [0.25 0.75]) state))))
    (t/is (= [::dwsh/update-shapes ::dwa/set-value-at-playhead]
             (await (emitted (dwa/move-vanishing-point (thi/id :board-a) true [0.25 0.75]) state)))
          "its animated X at the playhead, Y on the board")))

(t/deftest ^:async a-drag-of-the-gizmo-sets-each-layer-or-its-animation
  (let [state (workspace-state (tilt-file))
        card  (thi/id :card)
        other (thi/id :other)]
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/set-layer-values {card 30 other 60} false :rotate-y) state)))
          "outside motion mode both layers take theirs")
    (t/is (= [::dwsh/update-shapes ::dwa/set-value-at-playhead]
             (await (emitted (dwa/set-layer-values {card 30 other 60} true :rotate-y) state)))
          "in motion mode the animated turn of the card at the playhead")
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/set-layer-values {card 30 other 60} true :rotate-x) state)))
          "a turn the timeline does not play: on the layers")))

(t/deftest the-tilt-origin-of-layers-is-set-and-cleared
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          card  (thi/id :card)
          other (thi/id :other)]
      (fths/run-store
       store done
       [(dwa/set-tilt-origin [card other] 0 0.5)
        (dwa/set-tilt-origin [other] 0.5 0.5)]
       (fn [state]
         (let [objects (:objects (thf/current-page (fths/get-file-from-state state)))]
           (t/is (= {:x 0 :y 0.5} (get-in objects [card :tilt-origin])) "the hinge on the left edge")
           (t/is (not (contains? (get objects other) :tilt-origin)) "the middle is none")))))))

(t/deftest an-axis-of-the-tilt-origin-keeps-the-other-of-each-layer
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          card  (thi/id :card)
          other (thi/id :other)]
      (fths/run-store
       store done
       [(dwa/set-tilt-origin [card] 0 0.2)
        (dwa/set-tilt-origin [other] 1 0.8)
        ;; the X field of the two, their Y differing
        (dwa/set-tilt-origin [card other] 0.25 nil)]
       (fn [state]
         (let [objects (:objects (thf/current-page (fths/get-file-from-state state)))]
           (t/is (= {:x 0.25 :y 0.2} (get-in objects [card :tilt-origin])))
           (t/is (= {:x 0.25 :y 0.8} (get-in objects [other :tilt-origin])))))))))

(t/deftest the-pivot-of-an-animation-is-the-tilt-origin-without-one
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          card  (thi/id :card)
          other (thi/id :other)]
      (fths/run-store
       store done
       [(dwa/set-active-board (thi/id :board-a))
        (dwa/set-tilt-origin [card other] 0 0.5)
        (dwa/set-track-origin card 0.5 0.5)
        (dwa/set-track-origin other 0.25 0.25)
        (dwa/set-track-origin other 0 0.5)]
       (fn [state]
         (let [page   (thf/current-page (fths/get-file-from-state state))
               tracks (get-in page [:timelines (thi/id :board-a) :tracks])]
           (t/is (= {:x 0.5 :y 0.5} (get-in tracks [card :origin]))
                 "the middle, which it would not turn about, is kept")
           (t/is (nil? (get-in tracks [other :origin]))
                 "its tilt origin, which it turns about anyway, is none")
           (t/is (= {:x 0.0 :y 0.5} (cta/track-origin (get tracks other) (get-in page [:objects other]))))))))))

(t/deftest the-3d-of-layers-hides-and-shows-again
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          card  (thi/id :card)
          other (thi/id :other)]
      (fths/run-store
       store done
       [(dwsh/update-shapes [card other] #(assoc % :rotate-x 20 :rotate-y 30 :translate-z 40))
        (dwa/hide-tilt [card other] true)
        (dwa/hide-tilt [other] false)
        (dwa/set-tilt-values [other] :rotate-x 45)]
       (fn [state]
         (let [objects (:objects (thf/current-page (fths/get-file-from-state state)))
               hidden  (get objects card)
               edited  (get objects other)]
           (t/is (= {:rotate-x 20 :rotate-y 30 :translate-z 40} (:tilt-hidden hidden)))
           (t/is (not (gtl/three-d? hidden)) "it shows flat")
           (t/is (not (gtl/tilt-hidden? edited)) "shown again")
           (t/is (= [45 30 40] [(:rotate-x edited) (:rotate-y edited) (:translate-z edited)]))))))))

(t/deftest an-edit-of-a-hidden-3d-shows-it-again
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          other (thi/id :other)]
      (fths/run-store
       store done
       [(dwsh/update-shapes [other] #(assoc % :rotate-x 20 :translate-z 40))
        (dwa/hide-tilt [other] true)
        (dwa/tilt-layers [other] nil [0 15])]
       (fn [state]
         (let [shape (get-in (thf/current-page (fths/get-file-from-state state)) [:objects other])]
           (t/is (not (gtl/tilt-hidden? shape)))
           (t/is (= [nil 15 40] [(:rotate-x shape) (:rotate-y shape) (:translate-z shape)])
                 "the drag sets the tilt, the depth comes back")))))))

(t/deftest what-flattens-a-3d-space-goes
  (t/async
    done
    (let [file  (tilt-file)
          store (fths/setup-store file)
          board (thi/id :board-a)]
      (fths/run-store
       store done
       [(dwsh/update-shapes [board] #(assoc % :preserve-depth true :opacity 0.5 :blend-mode :multiply
                                            :show-content false))
        (dwa/unflatten-spaces [board])]
       (fn [state]
         (let [shape (get-in (thf/current-page (fths/get-file-from-state state)) [:objects board])]
           (t/is (gtl/three-d-space? shape))
           (t/is (= [1 :normal true] [(:opacity shape) (:blend-mode shape) (:show-content shape)]))))))))

(t/deftest the-note-lists-what-flattens-the-spaces-once
  (t/is (= [:clip :opacity :blur]
           (tilt-tool/flat-reasons [{:type :frame :preserve-depth true :opacity 0.5}
                                    {:type :group :preserve-depth true :opacity 0.2
                                     :blur {:value 3 :hidden false}}
                                    {:type :group :opacity 0.2}]))))

(defn- lit-file
  "Board A lit from the top left (or as `light` says), casting the
  shadows of its layers, with a card whose shadow falls straight down and
  one whose shadow falls from the light already (or is `cast`)."
  ([] (lit-file {:angle 315 :height 45 :ambient 0.3 :shadows true} [4 4]))
  ([light [cx cy]]
   (let [shadow (fn [ox oy] [{:id (thi/new-id! :shadow) :style :drop-shadow :offset-x ox :offset-y oy
                              :blur 8 :spread 0 :hidden false :color {:color "#000000" :opacity 0.3}}])]
     (-> (thf/sample-file :file1)
         (tho/add-frame :board-a :x 0 :y 0 :width 400 :height 300)
         (ths/update-shape :board-a :light light)
         (ths/add-sample-shape :down :type :rect :parent-label :board-a :x 40 :y 40 :width 100 :height 100
                               :shadow (shadow 0 10))
         (ths/add-sample-shape :cast :type :rect :parent-label :board-a :x 200 :y 40 :width 100 :height 100
                               :shadow (shadow cx cy))))))

(t/deftest ^:async a-shadow-the-light-does-not-cast-yet-falls-from-it
  (let [state (workspace-state (lit-file))]
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/cast-shadows-of #{(thi/id :down)} (uuid/next)) state)))
          "a shadow straight down turns")
    (t/is (= []
             (await (emitted (dwa/cast-shadows-of #{(thi/id :cast)} (uuid/next)) state)))
          "one that falls from the light already stays")
    (t/is (= [::dwsh/update-shapes]
             (await (emitted (dwa/cast-shadows-of #{(thi/id :board-a)} (uuid/next)) state)))
          "the layers in a board that changed, too")))

(defn- ^:async watched
  "The types of the events the watch of cast shadows emits on `state` for
  the commits `commits`."
  [state commits]
  (let [events (atom [])]
    (await (async/observe (ptk/watch (dwa/watch-cast-shadows) state (rx/from commits))
                          :on-next #(swap! events conj %)))
    (mapv ptk/type @events)))

(t/deftest ^:async the-watch-casts-after-local-edits-only
  (let [state  (workspace-state (lit-file))
        commit (fn [opts]
                 (dch/commit (merge {:redo-changes [{:type :mod-obj :id (thi/id :down)
                                                     :page-id (:current-page-id state) :operations []}]
                                     :undo-changes []
                                     :save-undo? true
                                     :undo-group (uuid/next)}
                                    opts)))]
    (t/is (= [::dwa/cast-shadows-of] (await (watched state [(commit {})]))) "an edit here")
    (t/is (= [] (await (watched state [(commit {:save-undo? false})]))) "not an undo or a redo")
    (t/is (= [] (await (watched state [(commit {:source :remote})]))) "nor an edit of someone else")))

(t/deftest ^:async a-cast-shadow-settles-at-once
  ;; at 2° casting again may round its offset the other way
  (let [light {:angle 2 :height 45 :ambient 0.3 :shadows true}
        cast  (gtl/cast-shadow light {:offset-x -18.5 :offset-y -16.5})
        state (workspace-state (lit-file light [(:offset-x cast) (:offset-y cast)]))]
    (t/is (= [] (await (emitted (dwa/cast-shadows-of #{(thi/id :cast)} (uuid/next)) state))))))

(t/deftest flat-again-turns-a-layer-back-flat
  (let [calls (atom [])
        call  (fn [kind] (fn [& args] (swap! calls conj (into [kind] args))))
        pose  #(do (reset! calls [])
                   (tilt-tool/apply-pose % (call :start) (call :rotation) (call :tilt) (call :end))
                   @calls)]
    (t/is (= [[:start] [:rotation 0] [:tilt [0 0]] [:end]] (pose tilt-tool/flat))
          "no turn in the plane nor tilt, in one undo step")
    (t/is (= [[:start] [:rotation 60] [:tilt [35.2644 -45]] [:end]] (pose tilt-tool/isometric))
          "as Isometric sets both")))
