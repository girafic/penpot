;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.exports.animation-job
  "The job of an animated export run in a tab of its own (see
  `app.main.ui.export-animation`): the settings the tab gets in its URL,
  the messages the workspace and the tab exchange on the channel of the
  job, and the lock the tab holds while it lives, by which the workspace
  knows when it is gone."
  (:require
   [app.common.data :as d]
   [app.common.exceptions :as ex]
   [app.common.schema :as sm]
   [app.common.transit :as t]
   [app.common.types.animation :as cta]
   [app.common.uuid :as uuid]
   [app.main.data.exports.animation-formats :as daf]
   [cuerdas.core :as str]))

(def formats
  (set daf/formats))

(def ^:private qualities
  #{:low :medium :high})

(def svg-options
  "The options of an SVG export, by the key of each in the export settings
  of a board (see `cta/schema:export`) and in the URL of the tab of a job
  (see `encode-params`): the names of its layers as ids, a bounding box,
  its texts as outlines."
  {:ids? :ids :bbox? :bbox :outline? :outline})

(def format-options
  "The options of the formats that name a kind, by the key of each in the
  export settings of a board (see `cta/schema:export`), its values, and
  the param of the URL of the tab of a job: the pictures of an image
  sequence, how a sprite sheet lays out its frames, the file of the sound
  alone."
  {:image-format  [cta/export-image-formats :image]
   :sprite-layout [cta/export-sprite-layouts :layout]
   :audio-format  [cta/export-audio-formats :sound]})

(def param-keys
  "The keys of the params of an export (see `dea/export-animation`) a job
  carries to its tab, the boards and the size aside."
  (into [:format :quality :fps :loop? :audio?]
        (concat (keys svg-options) (keys format-options))))

(def schema:params
  "The settings of a job, as the tab reads them from its URL."
  [:map {:title "ExportAnimationJob"}
   [:file-id ::sm/uuid]
   [:page-id ::sm/uuid]
   [:board-id ::sm/uuid]
   [:job-id ::sm/uuid]
   [:format (into [:enum] formats)]
   [:quality (into [:enum] qualities)]
   [:fps [::sm/int {:min 1 :max 120}]]
   ;; a preset that fits a height or a width may scale a small board up a lot
   [:scale [::sm/number {:min 0.001}]]
   [:loop? :boolean]
   [:audio? :boolean]
   ;; SVG (see `svg-options`)
   [:ids? {:optional true} :boolean]
   [:bbox? {:optional true} :boolean]
   [:outline? {:optional true} :boolean]
   ;; the options of a format that names a kind (see `format-options`)
   [:image-format {:optional true} (into [:enum] cta/export-image-formats)]
   [:sprite-layout {:optional true} (into [:enum] cta/export-sprite-layouts)]
   [:audio-format {:optional true} (into [:enum] cta/export-audio-formats)]
   [:wasm? :boolean]
   ;; nothing to save before it (the view mode): its tab loads at once
   ;; instead of waiting for `:saved` (see `animation-tab/initialize`)
   [:saved {:optional true} :boolean]
   ;; several boards, each at its scale, exported into a ZIP (see
   ;; `dea/run-exports`); `board-id` and `scale` are those of the first
   [:boards {:optional true}
    [:vector {:min 2} [:map [:board-id ::sm/uuid] [:scale [::sm/number {:min 0.001}]]]]]])

(def ^:private valid-params?
  (sm/lazy-validator schema:params))

(defn renders?
  "Whether the export as `format` draws the board: all but the sound
  alone, which mixes the audio clips only."
  [format]
  (not= format :audio))

(defn needs-wasm?
  "Whether `format` cannot be exported without WASM: all but the Lottie
  formats, which draw vector layers as they are (see
  `dea/export-formats`), and the sound alone, which draws nothing. With
  WASM, a Lottie takes the pictures of the layers that are not vectors
  through it too."
  [format]
  (and (renders? format)
       (not (contains? (set daf/vector-formats) format))))

(defn new-job-id
  []
  (uuid/next))

(defn job-params
  "The job (see `schema:params`) exporting, on the page `page-id` of the
  file `file-id`, the `boards` (`[{:board-id :scale}]`) of `params`, one
  as a file and several into a ZIP, else the board `board-id`, as
  `params` (see `dea/export-animation`), with the renderer `wasm?`: from
  the workspace (see `deaw/export-job`) or the view mode (see
  `app.main.data.viewer.export-job`), which has nothing to save first
  (`saved`). It keeps `:boards` for several boards only (see
  `job-boards`)."
  [{:keys [file-id page-id board-id wasm? saved]}
   {:keys [format quality fps scale loop? audio? boards] :as params}]
  (cond-> {:file-id file-id
           :page-id page-id
           :board-id (or (:board-id (first boards)) board-id)
           :job-id (new-job-id)
           :format format
           :quality (or quality :high)
           :fps (or fps 30)
           :scale (or (:scale (first boards)) scale 1)
           :loop? (not (false? loop?))
           :audio? (not (false? audio?))
           :wasm? (boolean wasm?)}
    :always              (into (keep #(when (true? (get params %)) [% true])) (keys svg-options))
    :always              (into (keep (fn [[option [values]]]
                                       (when-let [value (some #{(get params option)} values)]
                                         [option value])))
                               format-options)
    (true? saved)        (assoc :saved true)
    (> (count boards) 1) (assoc :boards (vec boards))))

(defn job-boards
  "The boards of the job `params`, `[{:board-id :scale}]`: its `:boards`
  (several, into a ZIP), else its one board (see `job-params`)."
  [{:keys [board-id scale boards]}]
  (or (not-empty boards) [{:board-id board-id :scale scale}]))

(defn encode-params
  "The query params of the tab of the job `params` (see `schema:params`),
  the renderer the workspace uses as `wasm`, which the app honours (see
  `app.main.features/setup-wasm-features`)."
  [{:keys [file-id page-id board-id job-id format quality fps scale loop? audio? wasm? saved boards] :as params}]
  (cond-> (into {:file-id (str file-id)
                 :page-id (str page-id)
                 :board-id (str board-id)
                 :job-id (str job-id)
                 :format (name format)
                 :quality (name quality)
                 :fps (str fps)
                 :scale (str scale)
                 :loop (str (boolean loop?))
                 :audio (str (boolean audio?))
                 :wasm (str (boolean wasm?))}
                (concat
                 (keep (fn [[option param]] (when (get params option) [param "true"])) svg-options)
                 (keep (fn [[option [_ param]]]
                         (when-let [value (get params option)] [param (name value)]))
                       format-options)))
    (true? saved)
    (assoc :saved "true")
    ;; `<board-id>:<scale>,…`
    (seq boards)
    (assoc :boards (str/join "," (map #(str (:board-id %) ":" (:scale %)) boards)))))

(defn- decode-boards
  [text]
  (when (some? text)
    (mapv (fn [part]
            (let [[id scale] (str/split part #":")]
              {:board-id (uuid/parse* id)
               :scale (d/parse-double scale)}))
          (str/split text #","))))

(defn decode-params
  "The settings of a job from the query params of its tab (strings), or
  nil when they are not valid: a format the renderer cannot draw (a
  picture without WASM) is not."
  [{:keys [file-id page-id board-id job-id format quality fps scale loop audio wasm saved boards] :as query}]
  (let [params (cond-> {:file-id (uuid/parse* file-id)
                        :page-id (uuid/parse* page-id)
                        :board-id (uuid/parse* board-id)
                        :job-id (uuid/parse* job-id)
                        :format (some-> format keyword)
                        :quality (some-> quality keyword)
                        :fps (d/parse-integer fps)
                        :scale (d/parse-double scale)
                        :loop? (= "true" loop)
                        :audio? (= "true" audio)
                        :wasm? (= "true" wasm)}
                 :always          (into (keep (fn [[option param]]
                                                (when (= "true" (get query param)) [option true])))
                                        svg-options)
                 :always          (into (keep (fn [[option [_ param]]]
                                                (when-let [value (get query param)]
                                                  [option (keyword value)])))
                                        format-options)
                 (= "true" saved) (assoc :saved true)
                 (some? boards)   (assoc :boards (decode-boards boards)))]
    (when (and (valid-params? params)
               (or (:wasm? params) (not (needs-wasm? (:format params)))))
      params)))

;; HOW FAR A JOB IS, AS THE ONE WHO STARTED IT SEES IT (the workspace,
;; see `deaw/start-export-job`, and the view mode, see
;; `app.main.data.viewer.export-job`)

(def hello-wait-ms
  "How long the side that started a job waits for its tab to say it is
  there before it offers to open it again: the browser may have blocked
  it."
  8000)

(def cancel-wait-ms
  "How long a Cancel waits for the tab to say it stopped before the panel
  is free anyway: a tab that hangs must not block it."
  10000)

(defn started
  "How far `job` is as its tab opens: nothing done, the tab not heard
  yet."
  [job]
  {:in-progress true
   :in-tab? true
   :job job
   :format (:format job)
   :current 0
   :total 0
   :percent 0
   :cancelling? false
   :paused? false
   :opened? false
   :offer? false})

(defn ended?
  "Whether the tab of a job ends it saying `message`: done, failed,
  cancelled or closed."
  [{:keys [type]}]
  (contains? #{:done :error :cancelled :closed} type))

(defn heard
  "How far a job is, `progress` (see `started`), once its tab said
  `message`: any word of it that does not end the job says it is there
  (no offer to open it again), even when its `:hello` was lost (a view
  mode asleep as the tab started); then how far it is, that the browser
  froze it or resumed it. A message that ends it (see `ended?`) leaves it
  as it is: who started it ends it."
  [progress {:keys [type] :as message}]
  (if (ended? message)
    progress
    (let [progress (assoc progress :opened? true :offer? false)]
      (case type
        :progress (merge progress (select-keys message [:phase :current :total :percent]))
        :paused   (assoc progress :paused? true)
        :resumed  (assoc progress :paused? false)
        progress))))

;; MESSAGES

(def ^:private message-types
  #{;; tab -> workspace
    :hello :progress :paused :resumed :done :error :cancelled :closed
    ;; workspace -> tab
    :saved :save-failed :cancel})

(defn encode-message
  [message]
  (t/encode-str message))

(defn decode-message
  "The message of `data`, nil when it is none (another sender, a later
  version)."
  [data]
  (let [message (when (string? data) (ex/ignoring (t/decode-str data)))]
    (when (and (map? message) (contains? message-types (:type message)))
      message)))

(defn error-text
  "The text of the `:error` message of a tab (`:reason` `:save-failed`
  `:load` `:wasm` `:unavailable` `:nothing` `:export`, `:message`), as
  `[key & args]` for `tr`."
  [{:keys [reason message]}]
  (case reason
    :save-failed ["export-animation.error.save-failed"]
    :load        ["export-animation.error.load"]
    :wasm        ["export-animation.error.wasm"]
    :unavailable ["workspace.options.export.codec-unavailable"]
    :nothing     ["export-animation.error.nothing"]
    ["export-animation.error.export" (or message "")]))

(defn channel-name
  [job-id]
  (str "penpot-export-" job-id))

(defn default-channel-ctor
  "The `BroadcastChannel` of the browser, nil without one."
  []
  (unchecked-get js/globalThis "BroadcastChannel"))

(defn open-channel
  "The channel of the job `job-id`: `{:post :close}`, `on-message`
  hearing each message the other side posts (see `decode-message`).
  `ctor` replaces `BroadcastChannel` (in tests); nil without one."
  ([job-id on-message]
   (open-channel job-id on-message (default-channel-ctor)))
  ([job-id on-message ctor]
   (when (some? ctor)
     (let [^js channel (new ctor (channel-name job-id))]
       (set! (.-onmessage channel)
             (fn [^js event]
               (when-let [message (decode-message (.-data event))]
                 (on-message message))))
       {:post  (fn [message] (.postMessage channel (encode-message message)))
        :close (fn [] (.close channel))}))))

;; THE LOCK OF THE TAB

(defn lock-name
  [job-id]
  (str "penpot-export-" job-id))

(defn default-locks
  "The `navigator.locks` of the browser, nil without them (not a secure
  context)."
  []
  (some-> (unchecked-get js/globalThis "navigator") (unchecked-get "locks")))

(defn hold-lock
  "Hold the lock of the job `job-id` until the promise `release`
  resolves, as the tab does while it lives (the browser lets it go when
  the tab closes or crashes), unless another tab holds it already: a
  promise of true once it is held, of false when another tab has it.
  `locks` replaces `navigator.locks`; without one, true at once."
  ([job-id release]
   (hold-lock job-id release (default-locks)))
  ([job-id release ^js locks]
   (if (some? locks)
     (js/Promise.
      (fn [resolve _]
        (.request locks (lock-name job-id) #js {:ifAvailable true}
                  (fn [lock]
                    (if (nil? lock)
                      (do (resolve false) nil)
                      (do (resolve true) release))))))
     (js/Promise.resolve true))))

(defn when-released
  "A promise resolved once nobody holds the lock of the job `job-id`: the
  tab that held it is gone. `locks` replaces `navigator.locks`; without
  one, never."
  ([job-id]
   (when-released job-id (default-locks)))
  ([job-id ^js locks]
   (if (some? locks)
     (.request locks (lock-name job-id) (fn [_] nil))
     (js/Promise. (fn [_ _])))))
