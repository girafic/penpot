;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.types-shape-tree-test
  (:require
   #?(:cljs [app.common.transit :as transit])
   #?(:cljs [app.common.types.objects-map :as omap])
   #?(:cljs [clojure.datafy :refer [datafy]])
   [app.common.geom.point :as gpt]
   [app.common.types.shape-tree :as ctt]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(defn- make-frame
  [id parent-id shapes x y width height show-content]
  {:id id
   :type :frame
   :parent-id parent-id
   :frame-id parent-id
   :shapes (vec shapes)
   :x x
   :y y
   :width width
   :height height
   :rotation nil
   :hidden false
   :blocked false
   :show-content show-content})

(t/deftest top-nested-frame-clip-content-test
  (t/testing "board A (clip) contains a wider board B; point inside both resolves to B"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 false)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 150 150)
          result   (ctt/top-nested-frame objects position)]
      (t/is (= b-id result))))

  (t/testing "point inside B but outside A's clipped bounds is not reachable at all"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 false)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 300 300)
          result   (ctt/top-nested-frame objects position)]
      ;; Outside A (the clip ancestor) and B's visible/clipped region there is
      ;; not visible either, so no frame should be resolved at that point.
      (t/is (= uuid/zero result))))

  (t/testing "with show-content true on A, the same point can resolve into B"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 true)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 300 300)
          result   (ctt/top-nested-frame objects position)]
      (t/is (= b-id result)))))

(defn- encoded-objects
  "`objects` as the workspace gets them from the backend: in the
  browser an objects map with every shape encoded and none decoded yet.
  The objects map of the JVM takes no metadata, so the page index is
  for the browser only and the JVM tests it on a plain map."
  [objects]
  #?(:cljs (-> {:objects (omap/wrap objects)}
               (transit/encode-str)
               (transit/decode-str)
               (:objects))
     :clj objects))

(t/deftest page-index-test
  (let [board-id  (uuid/next)
        nested-id (uuid/next)
        rect-id   (uuid/next)
        objects   (encoded-objects
                   {uuid/zero (make-frame uuid/zero uuid/zero [board-id] 0 0 0 0 false)
                    board-id  (make-frame board-id uuid/zero [nested-id rect-id] 0 0 100 100 false)
                    nested-id (make-frame nested-id board-id [] 10 10 20 20 false)
                    rect-id   {:id rect-id :type :rect :parent-id board-id :frame-id board-id}})
        indexed   (ctt/start-page-index objects)]

    #?(:cljs
       (t/testing "the indexed objects keep the shapes decoded while indexing"
         (t/is (omap/objects-map? indexed))
         (t/is (every? (partial contains? (:cache (datafy indexed)))
                       [board-id nested-id rect-id]))))

    (t/testing "the frames are indexed as a vector"
      (let [index (::ctt/index-frames (meta indexed))]
        (t/is (vector? index))
        (t/is (= #{board-id nested-id} (set (map :id index))))
        (t/is (= index (vec (ctt/get-frames indexed))))))

    (t/testing "an update indexes the frames anew, not the index it finds"
      (let [added-id (uuid/next)
            updated  (-> indexed
                         (assoc added-id (make-frame added-id uuid/zero [] 200 0 50 50 false))
                         (ctt/update-page-index))]
        (t/is (= #{board-id nested-id added-id}
                 (set (map :id (ctt/get-frames updated)))))
        (t/is (= #{board-id nested-id added-id}
                 (set (map :id (::ctt/index-frames (meta updated))))))))))

(t/deftest add-shape-without-root-test
  (t/testing "a missing parent does not create a root entry"
    (let [id        (uuid/next)
          container {:objects {}}
          result    (ctt/add-shape id {:type :rect} container nil nil nil false)]
      (t/is (= #{id} (set (keys (:objects result)))))
      (t/is (= uuid/zero (get-in result [:objects id :parent-id])))
      (t/is (not (contains? (:objects result) uuid/zero)))))

  (t/testing "a root shape does not list itself"
    (let [result (ctt/add-shape uuid/zero {:type :frame :shapes []} {:objects {}}
                                uuid/zero uuid/zero nil false)]
      (t/is (= [] (get-in result [:objects uuid/zero :shapes])))))

  (t/testing "a shape replaces a stub root without the root listing itself"
    (let [child  (uuid/next)
          result (ctt/add-shape uuid/zero {:type :frame :shapes [child]}
                                {:objects {uuid/zero {:shapes [child]}}}
                                uuid/zero uuid/zero nil false)]
      (t/is (= [child] (get-in result [:objects uuid/zero :shapes]))))))
