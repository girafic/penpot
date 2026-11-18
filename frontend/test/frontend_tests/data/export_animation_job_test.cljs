;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.export-animation-job-test
  (:require
   [app.common.uuid :as uuid]
   [app.main.data.exports.animation-job :as job]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.export-job :as thj]
   [promesa.core :as p]))

(defn- job-params
  [& {:as more}]
  (merge {:file-id (uuid/next)
          :page-id (uuid/next)
          :board-id (uuid/next)
          :job-id (job/new-job-id)
          :format :mp4
          :quality :high
          :fps 30
          :scale 1.5
          :loop? true
          :audio? false
          :wasm? true}
         more))

(t/deftest the-settings-of-a-job-travel-in-the-url
  (let [params (job-params)]
    (t/is (= params (job/decode-params (job/encode-params params))))
    (t/is (every? string? (vals (job/encode-params params))) "as query params"))
  (t/testing "the options of an SVG"
    (let [params (job-params :format :svg :ids? true :bbox? true :outline? true)]
      (t/is (= params (job/decode-params (job/encode-params params))))))
  (t/testing "a size that fits a small board to a large height"
    (let [params (job-params :scale 21.6)]
      (t/is (= params (job/decode-params (job/encode-params params))))))
  (t/testing "several boards, each at its scale"
    (let [params (job-params :boards [{:board-id (uuid/next) :scale 2.0} {:board-id (uuid/next) :scale 0.5}])]
      (t/is (= params (job/decode-params (job/encode-params params))))
      (t/is (nil? (job/decode-params (assoc (job/encode-params params) :boards "nope:1,x"))))
      (t/is (nil? (job/decode-params (assoc (job/encode-params params) :boards (str (uuid/next) ":1"))))
            "one board is no list")))
  (t/testing "nothing to save first, as from the view mode"
    (let [params (job-params :saved true)]
      (t/is (= params (job/decode-params (job/encode-params params))))
      (t/is (= "true" (:saved (job/encode-params params)))))
    (t/is (not (contains? (job/decode-params (job/encode-params (job-params))) :saved))
          "a job of the workspace has none")
    (t/is (true? (:saved (job/job-params {:file-id (uuid/next) :page-id (uuid/next) :board-id (uuid/next)
                                          :wasm? true :saved true}
                                         {:format :lottie}))))
    (t/is (not (contains? (job/job-params {:file-id (uuid/next) :page-id (uuid/next) :board-id (uuid/next)}
                                          {:format :lottie})
                          :saved))))
  (t/testing "bad ones are refused"
    (let [query (job/encode-params (job-params))]
      (t/is (nil? (job/decode-params (assoc query :format "mov"))))
      (t/is (nil? (job/decode-params (assoc query :fps "0"))))
      (t/is (nil? (job/decode-params (assoc query :fps "500"))))
      (t/is (nil? (job/decode-params (assoc query :scale "0"))))
      (t/is (nil? (job/decode-params (dissoc query :board-id))))
      (t/is (nil? (job/decode-params (assoc query :job-id "nope"))))))
  (t/testing "the options of the formats that name a kind"
    (let [params (job-params :format :sequence :image-format :webp)]
      (t/is (= params (job/decode-params (job/encode-params params))))
      (t/is (= "webp" (:image (job/encode-params params)))))
    (let [params (job-params :format :sprite :sprite-layout :column)]
      (t/is (= params (job/decode-params (job/encode-params params)))))
    (let [params (job-params :format :audio :audio-format :m4a)]
      (t/is (= params (job/decode-params (job/encode-params params)))))
    (t/is (nil? (job/decode-params (assoc (job/encode-params (job-params)) :sound "mp3")))
          "a kind it does not know")
    (t/is (= {:image-format :jpg}
             (select-keys (job/job-params {:file-id (uuid/next) :page-id (uuid/next) :board-id (uuid/next)}
                                          {:format :sequence :image-format :jpg :sprite-layout :spiral})
                          [:image-format :sprite-layout]))
          "a job takes the kinds it knows"))
  (t/testing "the sound alone, without WASM: it draws nothing"
    (t/is (some? (job/decode-params (job/encode-params (job-params :wasm? false :format :audio)))))
    (t/is (nil? (job/decode-params (job/encode-params (job-params :wasm? false :format :sequence)))))
    (t/is (false? (job/renders? :audio)))
    (t/is (true? (job/renders? :sprite))))
  (t/testing "without WASM, only the Lottie formats of vector layers"
    (t/is (nil? (job/decode-params (job/encode-params (job-params :wasm? false)))))
    (t/is (nil? (job/decode-params (job/encode-params (job-params :wasm? false :format :svg)))))
    (t/is (some? (job/decode-params (job/encode-params (job-params :wasm? false :format :lottie)))))
    (t/is (some? (job/decode-params (job/encode-params (job-params :wasm? false :format :dotlottie)))))))

(t/deftest the-messages-of-a-job
  (let [message {:type :done :name "Hero" :size 1234 :notes [[:fitted 4092 2302]]}]
    (t/is (= message (job/decode-message (job/encode-message message)))))
  (t/is (= {:type :progress :phase :capture :current 3 :total 9 :percent 27}
           (job/decode-message (job/encode-message {:type :progress :phase :capture :current 3 :total 9 :percent 27}))))
  (t/testing "what is no message of a job is ignored"
    (t/is (nil? (job/decode-message (job/encode-message {:type :launch}))))
    (t/is (nil? (job/decode-message "not transit")))
    (t/is (nil? (job/decode-message #js {:type "hello"})))))

(t/deftest how-far-a-job-is-as-its-tab-says
  (let [job      (job-params)
        progress (job/started job)]
    (t/testing "as its tab opens: nothing done, the tab not heard"
      (t/is (= job (:job progress)))
      (t/is (= :mp4 (:format progress)))
      (t/is (true? (:in-tab? progress)))
      (t/is (false? (:opened? progress)))
      (t/is (zero? (:percent progress))))
    (t/testing "the tab is there: no offer to open it again"
      (let [heard (job/heard (assoc progress :offer? true) {:type :hello})]
        (t/is (true? (:opened? heard)))
        (t/is (false? (:offer? heard)))))
    (t/testing "how far it is, frozen and resumed"
      (let [heard (job/heard progress {:type :progress :phase :capture :current 3 :total 9 :percent 27
                                       :other "not kept"})]
        (t/is (= [:capture 3 9 27] ((juxt :phase :current :total :percent) heard)))
        (t/is (nil? (:other heard))))
      (t/is (true? (:paused? (job/heard progress {:type :paused}))))
      (t/is (false? (:paused? (job/heard (assoc progress :paused? true) {:type :resumed})))))
    (t/testing "any word of the tab says it is there, its hello lost"
      (let [heard (job/heard (assoc progress :offer? true) {:type :progress :percent 10})]
        (t/is (true? (:opened? heard)))
        (t/is (false? (:offer? heard)))
        (t/is (= 10 (:percent heard))))
      (t/is (true? (:opened? (job/heard progress {:type :paused})))))
    (t/testing "what ends it leaves it as it is: who started it ends it"
      (doseq [type [:done :error :cancelled :closed]]
        (t/is (job/ended? {:type type}))
        (t/is (= progress (job/heard progress {:type type}))))
      (t/is (not (job/ended? {:type :hello})))
      (t/is (not (job/ended? {:type :progress}))))))

(t/deftest the-two-sides-of-a-job-hear-each-other
  (t/async
    done
    (let [ctor     (thj/broadcast-channels)
          id       (job/new-job-id)
          heard-ws (atom [])
          heard-tb (atom [])
          ws       (job/open-channel id #(swap! heard-ws conj %) ctor)
          tab      (job/open-channel id #(swap! heard-tb conj %) ctor)
          other    (job/open-channel (job/new-job-id) #(swap! heard-ws conj [:other %]) ctor)]
      ((:post tab) {:type :hello})
      ((:post ws) {:type :saved})
      (js/setTimeout
       (fn []
         (t/is (= [{:type :hello}] @heard-ws) "not what it posts itself, not another job")
         (t/is (= [{:type :saved}] @heard-tb))
         (doseq [c [ws tab other]] ((:close c)))
         (done))
       20))))

(t/deftest the-workspace-knows-the-tab-is-gone-by-its-lock
  (t/async
    done
    (let [locks   (thj/locks)
          id      (job/new-job-id)
          release (atom nil)
          gone?   (atom false)]
      (-> (job/hold-lock id (js/Promise. (fn [resolve _] (reset! release resolve))) locks)
          (.then (fn [_]
                   (-> (job/when-released id locks)
                       (.then (fn [_] (reset! gone? true))))
                   (js/Promise. (fn [resolve _] (js/setTimeout resolve 20)))))
          (.then (fn [_]
                   (t/is (not @gone?) "while the tab holds it")
                   (@release nil)
                   (js/Promise. (fn [resolve _] (js/setTimeout resolve 20)))))
          (.then (fn [_] (t/is @gone? "once it lets it go")))
          (.finally (fn [] (done) nil))))))

(t/deftest a-second-tab-does-not-get-the-lock-of-the-job
  (t/async
    done
    (let [locks  (thj/locks)
          id     (job/new-job-id)
          first  (p/deferred)
          second (p/deferred)]
      (-> (job/hold-lock id first locks)
          (.then (fn [held?]
                   (t/is (true? held?) "the first tab holds it")
                   (job/hold-lock id second locks)))
          (.then (fn [held?]
                   (t/is (false? held?) "the second does not wait for it")
                   (p/resolve first nil)
                   ;; the lock goes once its holder's promise settles
                   (js/Promise. (fn [resolve] (js/setTimeout resolve 10)))))
          (.then (fn [_] (job/hold-lock id second locks)))
          (.then (fn [held?] (t/is (true? held?) "free once the first tab is gone")))
          (.catch (fn [cause] (t/is false (ex-message cause))))
          (.finally (fn [] (p/resolve second nil) (done) nil))))))
