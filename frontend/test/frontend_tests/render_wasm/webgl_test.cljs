;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.webgl-test
  "Unit tests for `app.render-wasm.api.webgl` context init and release."
  (:require
   [app.common.logging :as log]
   [app.render-wasm.api.webgl :as webgl]
   [cljs.test :as t :include-macros true]))

(defn- fake-env
  "Builds `{canvas context module calls}` fakes.
  - `calls` records `:register`, `:delete`, `:clean`, `:lose` and `:init`
    (with its arguments) events.
  - Options:
    - `:throw-in` makes that module fn throw (`:_init`, `:_set_browser`, ...),
    - `:register-throws?` fails Emscripten registration (no handle exists),
    - `:nil-context?` makes `getContext` return nil (nothing is acquired)."
  [{:keys [throw-in register-throws? nil-context?]}]
  (let [calls   (atom [])
        lose    (fn [] (swap! calls conj [:lose]) nil)
        context #js {:getExtension (fn [name]
                                     (when (= name "WEBGL_lose_context")
                                       #js {:loseContext lose}))}
        gl      #js {:registerContext (fn [_ _]
                                        (swap! calls conj [:register])
                                        (when register-throws?
                                          (throw (js/Error. "register failed")))
                                        7)
                     :makeContextCurrent (fn [_] nil)
                     :deleteContext (fn [handle]
                                      (swap! calls conj [:delete handle])
                                      nil)}
        thrower (fn [name]
                  (fn [& _]
                    (when (= name throw-in)
                      (throw (js/Error. (str "fake " (pr-str name) " failure"))))
                    nil))
        module  #js {:GL gl
                     :_init (fn [& args]
                              (swap! calls conj (into [:init] args))
                              (apply (thrower :_init) args))
                     :_set_render_options (thrower :_set_render_options)
                     :_set_browser (thrower :_set_browser)
                     :_clean_up (fn [& _] (swap! calls conj [:clean]) nil)}
        canvas  #js {:getContext (fn [_ _] (when-not nil-context? context))}]
    {:calls calls :canvas canvas :context context :module module}))

(defn- init-opts
  [module]
  {:module module
   :context-id "webgl2"
   :css-width 100
   :css-height 100
   :dpr 1
   :flags 0
   :browser 0
   :params {}})

(defn- init-failure
  "Runs `init-context` against `env`, returning the thrown cause."
  [{:keys [canvas module]}]
  (try
    (webgl/init-context canvas (init-opts module))
    nil
    (catch :default cause
      cause)))

(defn- effect-count
  [calls effect]
  (count (filter #(= effect (first %)) calls)))

(t/deftest init-failure-releases-the-acquired-context
  (let [{:keys [canvas module calls]} (fake-env {:throw-in :_set_browser})
        failure (init-failure {:canvas canvas :module module})]
    (t/is (some? failure) "the original failure propagates")
    (t/is (= "_set_browser" (:fn (ex-data failure)))
          "the cause keeps the failing fn")
    (t/is (= 1 (effect-count @calls :clean)) "renderer state is released")
    (t/is (some #{[:delete 7]} @calls) "the registered handle is deleted")
    (t/is (some #{[:lose]} @calls) "the browser context is released")))

(t/deftest init-success-returns-context-and-handle
  (let [{:keys [canvas context module calls]} (fake-env {})
        result (webgl/init-context canvas (init-opts module))]
    (t/is (= 7 (:handle result)))
    (t/is (identical? context (:context result)))
    (t/is (zero? (effect-count @calls :clean)) "no release on success")
    (t/is (zero? (effect-count @calls :delete)) "no release on success")
    (t/is (zero? (effect-count @calls :lose)) "no release on success")))

(t/deftest nil-context-returns-nil-without-releasing
  (let [{:keys [canvas module calls]} (fake-env {:nil-context? true})]
    (t/is (nil? (webgl/init-context canvas (init-opts module))))
    (t/is (empty? @calls) "nothing acquired, nothing released")))

(t/deftest registration-failure-releases-browser-context-only
  (let [{:keys [canvas module calls]} (fake-env {:register-throws? true})
        failure (init-failure {:canvas canvas :module module})]
    (t/is (some? failure) "the original failure propagates")
    (t/is (zero? (effect-count @calls :clean))
          "no renderer state exists without registration")
    (t/is (zero? (effect-count @calls :delete))
          "no handle exists to delete")
    (t/is (= 1 (effect-count @calls :lose))
          "the browser context is still released")))

(t/deftest init-asks-for-fewer-render-passes-on-a-phone
  ;; the GPU of a phone pays for each switch of render target (see
  ;; `GpuState::try_new` in render-wasm)
  (let [{:keys [canvas module calls]} (fake-env {})]
    (webgl/init-context canvas (assoc (init-opts module) :reduce-render-passes? true))
    (webgl/init-context canvas (init-opts module))
    (t/is (= [[:init 100 100 true] [:init 100 100 false]]
             (filter #(= :init (first %)) @calls)))))

(t/deftest init-passes-the-budget-of-a-frame
  (let [{:keys [canvas module]} (fake-env {})
        budget (atom nil)]
    (unchecked-set module "_set_max_blocking_time_ms" (fn [ms] (reset! budget ms) nil))
    (t/is (some? (webgl/init-context canvas (assoc (init-opts module)
                                                   :params {:max_blocking_time_ms 12})))
          "it starts")
    (t/is (= 12 @budget) "the setter takes its value")))

(t/deftest init-says-when-the-renderer-lacks-the-setter-of-a-param
  ;; the call of one it lacks failed the start ("WebGL is not
  ;; available"); left out silently, a value would do nothing unseen
  (t/async done
    (let [{:keys [canvas module]} (fake-env {})
          warned (atom [])]
      ;; the log writes its records a moment later
      ;; its own: a test before it may warn meanwhile in the full run
      (add-watch log/log-record ::lacks
                 (fn [_ _ _ record]
                   (when (and (= :warn (::log/level record))
                              (= "app.render-wasm.api.webgl" (str (::log/logger record))))
                     (swap! warned conj (::log/props record)))))
      (t/is (some? (webgl/init-context canvas (assoc (init-opts module)
                                                     :params {:max_blocking_time_ms 12})))
            "it starts")
      (t/is (some? (webgl/init-context canvas (assoc (init-opts module) :params {})))
            "no value, nothing to say")
      (js/setTimeout
       (fn []
         (remove-watch log/log-record ::lacks)
         (t/is (= 1 (count @warned)) "it says so, once")
         (t/is (= "_set_max_blocking_time_ms" (get (first @warned) :setter)))
         (t/is (= 12 (get (first @warned) :value)))
         (done))
       50))))
