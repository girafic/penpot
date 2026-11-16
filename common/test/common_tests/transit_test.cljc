;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.transit-test
  (:require
   [app.common.transit :as transit]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private nested-tag "common-tests/nested")
(def ^:private failing-tag "common-tests/failing")

(deftype ^:private Nested [encoded])
(deftype ^:private Failing [])

;; read handlers of the tests' own tags: one decodes a string of transit
;; while its value is read, the other stops the read halfway
(transit/add-handlers!
 {:id nested-tag
  :class Nested
  :wfn #(.-encoded ^Nested %)
  :rfn transit/decode-str}
 {:id failing-tag
  :class Failing
  :wfn (constantly nil)
  :rfn (fn [_] (throw (ex-info "the read stops here" {})))})

(t/deftest decode-str-round-trips
  (t/testing "the same value, decoded over and over"
    (let [value {:shape-name "Board" :id (uuid/custom 0 1) :shapes [(uuid/custom 0 2)]}
          data  (transit/encode-str value)]
      (t/is (= (repeat 3 value)
               (repeatedly 3 #(transit/decode-str data))))))

  (t/testing "values whose keys repeat do not take the keys of an earlier read"
    (let [first-value  [{:first-key 1} {:first-key 2}]
          second-value [{:second-key 1} {:second-key 2}]]
      (t/is (= first-value (transit/decode-str (transit/encode-str first-value))))
      (t/is (= second-value (transit/decode-str (transit/encode-str second-value)))))))

(t/deftest decode-str-in-a-read-handler
  (let [inner {:inner-key "inside" :id (uuid/custom 0 3)}
        outer {:outer-key 1
               :nested (Nested. (transit/encode-str inner))
               :after-key [{:outer-key 2}]}]
    (t/is (= {:outer-key 1 :nested inner :after-key [{:outer-key 2}]}
             (transit/decode-str (transit/encode-str outer))))))

(t/deftest decode-str-after-a-failed-read
  (let [failing (transit/encode-str [{:failed-key 1} (Failing.)])
        value   [{:next-key 1} {:next-key 2}]]
    (t/is (thrown? #?(:clj Exception :cljs :default)
                   (transit/decode-str failing)))
    (t/is (= value (transit/decode-str (transit/encode-str value))))))
