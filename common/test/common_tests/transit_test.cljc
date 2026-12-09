;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.transit-test
  (:require
   [app.common.transit :as tr]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

;; A handler that always fails, to make a read throw after the reader has
;; already written to its read cache.
#?(:cljs
   (tr/add-handlers!
    {:id "test/throws"
     :rfn (fn [_] (throw (js/Error. "invalid representation")))}))

(t/deftest decode-str-round-trip
  (let [data {:a 1 :b [:c "d"] :e #{1 2}}]
    (t/is (= data (-> data tr/encode-str tr/decode-str)))
    (t/is (= data (-> data (tr/encode-str {:type :json-verbose})
                      (tr/decode-str {:type :json-verbose}))))))

;; `decode-str` reuses the readers across calls, but `add-handlers!` rebuilds
;; them, so a handler registered after the first read still applies.
#?(:cljs
   (t/deftest decode-str-uses-handlers-added-after-the-first-read
     (t/is (= [:x] (tr/decode-str "[\"~:x\"]")))
     (tr/add-handlers! {:id "test/late" :rfn (fn [v] (str "late:" v))})
     (t/is (= "late:x" (tr/decode-str "[\"~#test/late\",\"x\"]")))))

;; In ClojureScript `decode-str` reuses the same reader across calls, and a
;; read that throws leaves that reader's read cache dirty. The next message
;; would then resolve its cache codes ("^0", "^1") to entries of the failed
;; one if the cache is not cleared.
#?(:cljs
   (t/deftest decode-str-after-a-failed-read
     (let [good     "[\"~:aaaa\",\"~:bbbb\",\"^0\",\"^1\"]"
           bad      "[\"~:cccc\",[\"~#test/throws\",1]]"
           expected [:aaaa :bbbb :aaaa :bbbb]]
       (t/is (= expected (tr/decode-str good)))
       (t/is (thrown? js/Error (tr/decode-str bad)))
       (t/is (= expected (tr/decode-str good)))
       (t/is (= expected (tr/decode-str good))))))

(def ^:private nested-tag "common-tests/nested")
(def ^:private failing-tag "common-tests/failing")

(deftype ^:private Nested [encoded])
(deftype ^:private Failing [])

;; read handlers of the tests' own tags: one decodes a string of transit
;; while its value is read, the other stops the read halfway
(tr/add-handlers!
 {:id nested-tag
  :class Nested
  :wfn #(.-encoded ^Nested %)
  :rfn tr/decode-str}
 {:id failing-tag
  :class Failing
  :wfn (constantly nil)
  :rfn (fn [_] (throw (ex-info "the read stops here" {})))})

(t/deftest decode-str-round-trips
  (t/testing "the same value, decoded over and over"
    (let [value {:shape-name "Board" :id (uuid/custom 0 1) :shapes [(uuid/custom 0 2)]}
          data  (tr/encode-str value)]
      (t/is (= (repeat 3 value)
               (repeatedly 3 #(tr/decode-str data))))))

  (t/testing "values whose keys repeat do not take the keys of an earlier read"
    (let [first-value  [{:first-key 1} {:first-key 2}]
          second-value [{:second-key 1} {:second-key 2}]]
      (t/is (= first-value (tr/decode-str (tr/encode-str first-value))))
      (t/is (= second-value (tr/decode-str (tr/encode-str second-value)))))))

(t/deftest decode-str-in-a-read-handler
  (let [inner {:inner-key "inside" :id (uuid/custom 0 3)}
        outer {:outer-key 1
               :nested (Nested. (tr/encode-str inner))
               :after-key [{:outer-key 2}]}]
    (t/is (= {:outer-key 1 :nested inner :after-key [{:outer-key 2}]}
             (tr/decode-str (tr/encode-str outer))))))

(t/deftest decode-str-after-a-read-handler-failed
  (let [failing (tr/encode-str [{:failed-key 1} (Failing.)])
        value   [{:next-key 1} {:next-key 2}]]
    (t/is (thrown? #?(:clj Exception :cljs :default)
                   (tr/decode-str failing)))
    (t/is (= value (tr/decode-str (tr/encode-str value))))))