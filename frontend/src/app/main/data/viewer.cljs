;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.viewer
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.features :as cfeat]
   [app.common.files.changes :as cpc]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.logic.timelines :as cltl]
   [app.common.math :as mth]
   [app.common.schema :as sm]
   [app.common.transit :as t]
   [app.common.types.animation :as cta]
   [app.common.types.shape-tree :as ctt]
   [app.common.types.shape.interactions :as ctsi]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.main.data.comments :as dcmt]
   [app.main.data.common :as dcm]
   [app.main.data.event :as ev]
   [app.main.data.fonts :as df]
   [app.main.data.helpers :as dsh]
   [app.main.data.viewer.canvas :as dvc]
   [app.main.data.viewer.devices :as dvd]
   [app.main.data.viewer.turn :as dvt]
   [app.main.features :as features]
   [app.main.features.pointer-map :as fpmap]
   [app.main.repo :as rp]
   [app.main.router :as rt]
   [app.render-wasm.api :as wasm.api]
   [app.util.audio :as audio]
   [app.util.globals :as ug]
   [app.util.storage :as storage]
   [app.util.timers :as ts]
   [app.util.touch :as touch]
   [beicon.v2.core :as rx]
   [potok.v2.core :as ptk]))

;; --- Local State Initialization

(def ^:private
  default-local-state
  {:zoom 1
   :fullscreen? false
   :interactions-mode :show-on-click
   :show-interactions false
   :comments-mode :all
   :comments-show :unresolved
   :selected #{}
   :collapsed #{}
   :hover nil
   :share-id ""})

(declare fetch-comment-threads)
(declare fetch-bundle)
(declare bundle-fetched)
(declare zoom-to-fill)
(declare zoom-to-fit)
(declare zoom-to-width)
(declare reset-zoom)
(declare initial-device)
(declare phone?)
(declare fills-screen?)
(declare update-device-querystring)

(def ^:private
  schema:initialize
  [:map {:title "initialize"}
   [:file-id ::sm/uuid]
   [:share-id {:optional true} [:maybe ::sm/uuid]]
   [:page-id {:optional true} [:maybe ::sm/uuid]]])

(defn can-comment?
  "Whether a viewer with `permissions` sees and writes comments: one who
  edits the file, or one logged in where the link lets all comment."
  [permissions]
  (boolean (or (:can-edit permissions)
               (and (true? (:is-logged permissions))
                    (= (:who-comment permissions) "all")))))

(defn name-window!
  "Name the window `viewer-<file-id>`, for inter-tab navigation: a tab
  opened with that name, when one is open already, is that one, focused,
  not a new one. Only a view mode that has the window to itself takes it:
  framed, as the preview of the prototype in the workspace, it would take
  the tab its \"open in the view mode\" opens for itself."
  [file-id]
  (when (identical? ug/global (unchecked-get ug/global "top"))
    (unchecked-set ug/global "name" (str "viewer-" file-id))))

(defn initialize
  [{:keys [file-id share-id] :as params}]
  (dm/assert!
   "expected valid params"
   (sm/check schema:initialize params))

  (ptk/reify ::initialize
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (assoc :current-file-id file-id)
          (assoc :current-share-id share-id)
          (update :viewer-local
                  (fn [lstate]
                    (if (nil? lstate)
                      default-local-state
                      lstate)))
          (assoc-in [:viewer-local :share-id] share-id)
          ;; on a phone the board fills it, the phone is its device
          ;; (see `phone?`)
          (assoc-in [:viewer-local :phone?] (touch/phone?))
          (assoc-in [:viewer-local :device] (initial-device (rt/get-params state) (touch/phone?)))
          (update :comments-local dcmt/merge-persisted-filters)
          ;; the canvas of a phone shows its comments once its sheet
          ;; switches them on
          (update :comments-local assoc :canvas-shown? false)))

    ptk/WatchEvent
    (watch [_ state _]
      (rx/of (let [bundle (get state ::page-less-bundle)]
               ;; the bundle of a link without a page, which now has its
               ;; first one (see `bundle-fetched`), is not fetched again
               (if (= file-id (dm/get-in bundle [:file :id]))
                 (bundle-fetched bundle)
                 (fetch-bundle (d/without-nils params))))
             update-device-querystring
             ;; Only fetch threads for logged-in users, of the page
             ;; shown: a link without a page gets them once it has its
             ;; first one (see `show-page`)
             (when (and (some? (:profile state)) (some? (:page-id params)))
               (fetch-comment-threads params))
             (when (:share-id params)
               (rx/of (ev/event {::ev/name "shared-prototipe-visited"})))))
    ptk/EffectEvent
    (effect [_ _ _]
      (name-window! file-id)
      ;; Make every `cf/resolve-file-media` call (inspector, code panel,
      ;; image previews, ...) share-link aware for the lifetime of this
      ;; viewer. Cleared by `finalize` below.
      (cf/set-current-share-id! share-id))))

(defn finalize
  [_]
  (ptk/reify ::finalize
    ptk/UpdateEvent
    (update [_ state]
      (dissoc state :viewer))
    ptk/EffectEvent
    (effect [_ _ _]
      ;; the sound of a timeline playing stops with the viewer, and its
      ;; decoded files go
      (audio/forget-all!)
      (cf/set-current-share-id! nil))))

;; --- Data Fetching

(def ^:private
  schema:fetch-bundle
  [:map {:title "fetch-bundle"}
   [:page-id {:optional true} ::sm/uuid]
   [:file-id ::sm/uuid]
   [:share-id {:optional true} ::sm/uuid]])

(defn resolve-viewer-fragment
  "Resolves one pointer-mapped entry of the view-only bundle into a
  [key data] pair. Thin wrapper over the shared `fpmap/resolve-pointer`
  with share-link scoping; see it for the failure contract."
  [file-id share-id entry]
  (fpmap/resolve-pointer file-id share-id entry))

(defn load-bundle
  "An observable of the view-only bundle of the file `file-id` (the RPC
  `get-view-only-bundle`, through the share link `share-id` when given)
  with the pointers of its pages and data resolved: what the view mode
  shows, and what the export tab exports (see
  `app.main.data.exports.animation-tab`). Changes no state."
  [{:keys [file-id share-id]}]
  (let [;; NOTE: in viewer we don't have access to the team when
        ;; user is not logged-in, so we can't know which features
        ;; are active from team, so in this case it is necesary
        ;; report the whole set of supported features instead of
        ;; the enabled ones.
        features cfeat/supported-features
        params'  (cond-> {:file-id file-id :features features}
                   (uuid? share-id)
                   (assoc :share-id share-id))

        resolve  (partial resolve-viewer-fragment file-id share-id)]

    (->> (rp/cmd! :get-view-only-bundle params')
         (rx/mapcat
          (fn [bundle]
            (->> (rx/from (-> bundle :file :data :pages-index seq))
                 (rx/merge-map
                  (fn [[_ page :as kp]]
                    (if (t/pointer? page)
                      (resolve kp)
                      (rx/of kp))))
                 (rx/reduce conj {})
                 (rx/map (fn [pages-index]
                           (update-in bundle [:file :data] assoc :pages-index pages-index))))))
         (rx/mapcat
          (fn [bundle]
            (->> (rx/from (-> bundle :file :data seq))
                 (rx/merge-map
                  (fn [[_ object :as kp]]
                    (if (t/pointer? object)
                      (resolve kp)
                      (rx/of kp))))
                 (rx/reduce conj {})
                 (rx/map (fn [data]
                           (update bundle :file assoc :data data)))))))))

(defn- fetch-bundle
  [params]

  (dm/assert!
   "expected valid params"
   (sm/check schema:fetch-bundle params))

  (ptk/reify ::fetch-bundle
    ptk/WatchEvent
    (watch [_ _ _]
      (->> (load-bundle params)
           (rx/mapcat
            (fn [{:keys [fonts team] :as bundle}]
              (rx/of (df/fonts-fetched fonts)
                     (features/initialize (:features team))
                     (bundle-fetched (merge bundle params)))))))))

(declare go-to-frame)
(declare go-to-frame-by-index)
(declare go-to-frame-auto)

(defn- viewer-page
  "The page `page-id` of `file` as the viewer shows it: its data, with
  the boards it lists (`:frames`, not hidden in view mode) and all of
  them (`:all-frames`)."
  [file page-id]
  (let [data (dm/get-in file [:data :pages-index page-id])]
    (assoc data
           :frames (ctt/get-viewer-frames (:objects data))
           :all-frames (ctt/get-viewer-frames (:objects data) {:all-frames? true}))))

(def ^:private page-change-types
  #{:add-page :mod-page :del-page :mov-page})

(defn- changed-page-ids
  "The pages `changes` change: those of the shapes they change, and those
  they add, change, move or remove."
  [changes]
  (into #{}
        (keep (fn [{:keys [type page-id id page]}]
                (or page-id
                    (when (contains? page-change-types type)
                      (or id (:id page))))))
        changes))

(defn apply-changes
  "`state` with `changes` applied to the file the viewer shows, without
  saving them, and the boards of the pages they change listed again (see
  `viewer-page`); the other pages stay as they are."
  [state changes]
  (let [file   (-> (dm/get-in state [:viewer :file])
                   (update :data cpc/process-changes changes false))
        listed (set (dm/get-in file [:data :pages]))
        pages  (reduce (fn [pages page-id]
                         (if (contains? listed page-id)
                           (assoc pages page-id (viewer-page file page-id))
                           (dissoc pages page-id)))
                       (dm/get-in state [:viewer :pages])
                       (changed-page-ids changes))]

    (-> state
        (assoc-in [:viewer :file] file)
        (assoc-in [:viewer :pages] pages)
        (cond-> (contains? (:files state) (:id file))
          (assoc-in [:files (:id file)] file)))))

;; Applies to the viewer the changes passed as parameters
;; will not save the data but just modify the data localy
(defn- apply-changes-viewer
  [changes]
  (ptk/reify ::apply-changes-viewer
    ptk/UpdateEvent
    (update [_ state]
      (apply-changes state changes))))

(defn- generate-update-position-data-changes
  [shapes page-id]
  (reduce
   (fn [result shape]
     (conj result
           {:type :mod-obj
            :id (:id shape)
            :page-id page-id
            :operations
            [{:type :set
              :attr :position-data
              :val (wasm.api/calculate-position-data shape)
              :ignore-touched true
              :ignore-geometry true}]}))
   []
   shapes))

(defn- wasm-viewer?
  "Whether the view mode in `state` draws with WASM."
  [state]
  (and (features/active-feature? state "render-wasm/v1")
       (contains? cf/flags :available-viewer-wasm)))

(defn update-page-position-data
  [file-id page-id]
  (ptk/reify ::update-page-position-data
    ptk/WatchEvent
    (watch [_ state _]
      (if (wasm-viewer? state)
        ;; Fallback matches the viewer UI when the URL omits page-id.
        (let [page-id (or page-id
                          (-> (dsh/lookup-file-data state file-id)
                              :pages
                              first))
              objects (dsh/lookup-page-objects state file-id page-id)

              shapes
              (reduce-kv
               (fn [result _ shape]
                 (cond-> result
                   (and (cfh/text-shape? shape) (nil? (:position-data shape)))
                   (conj shape)))
               []
               objects)

              ;; Positive size required: OffscreenCanvas(0, 0) crashes
              ;; `_set_render_options` on some browsers.
              set-objects-stream
              (rx/create
               (fn [subs]
                 (wasm.api/init-canvas-context (js/OffscreenCanvas. 64 64))
                 (wasm.api/set-objects-callback shapes #(rx/push! subs :done))
                 nil))]

          (if (d/not-empty? shapes)
            (->> (rx/from @wasm.api/module)
                 (rx/mapcat (constantly set-objects-stream))
                 (rx/mapcat
                  (fn []
                    (let [changes (generate-update-position-data-changes shapes page-id)
                          _ (wasm.api/clear-canvas)]
                      (if (d/not-empty? changes)
                        (rx/of (apply-changes-viewer changes))
                        (rx/empty))))))
            (rx/empty)))

        ;; Render wasm disabled, we do nothing
        (rx/empty)))))

(defn assoc-bundle
  "`state` with the view-only `bundle` (see `load-bundle`) as what the
  viewer shows."
  [state {:keys [project file team share-links libraries users permissions thumbnails]}]
  (let [pages   (into {}
                      (map (juxt identity (partial viewer-page file)))
                      (dm/get-in file [:data :pages]))
        team-id (:id team)
        team    (assoc team :members users)]
    (-> state
        (assoc :share-links share-links)
        (assoc :current-team-id team-id)
        (assoc :teams {team-id team})
        (assoc :files (-> (d/index-by :id libraries)
                          (assoc (:id file) file)))
        (assoc :viewer {:libraries (d/index-by :id libraries)
                        :users (d/index-by :id users)
                        :permissions permissions
                        :project project
                        :pages pages
                        :thumbnails thumbnails
                        :file file}))))

(declare preview?)
(declare preview-frames)

;; --- The canvas of a phone (see `app.main.data.viewer.canvas`)

(defn- canvas-able?
  "Whether the view mode in `state` can show the canvas: on a phone,
  drawing with WASM, the canvas not turned off (`disable-phone-canvas`)."
  [state]
  (and (phone? state)
       (wasm-viewer? state)
       (contains? cf/flags :phone-canvas)))

(defn- canvas-start?
  "Whether the view mode in `state` starts on the canvas at the route
  `params`: from a link to no board (see `dvc/starts-on-canvas?`)."
  [state params]
  (and (canvas-able? state)
       (dvc/starts-on-canvas? params)))

(defn canvas-shown?
  "Whether the view mode in `state` shows the canvas of a phone, the page
  as a whole, instead of a board."
  [state]
  (dvc/canvas-shown? (canvas-able? state) (rt/get-params state)))
(declare preview-go)

(defn- page-start
  "What starts the page of the route in `state` the view mode shows, its
  file fetched: the zoom of the route, the position data of its texts and
  where it starts, the canvas of a phone or a board. In the preview of
  the prototype, a board its page does not list (hidden in view mode, not
  saved yet) is kept for a refresh to bring it (see `preview-go`) and it
  starts where the view mode starts."
  [state]
  (let [qparams  (dm/get-in state [:route :query-params])
        index    (some-> (rt/get-query-param qparams :index) parse-long)
        frame-id (some-> (:frame-id qparams) uuid/parse)
        page-id  (some-> (rt/get-query-param qparams :page-id) uuid/parse)
        file-id  (some-> (rt/get-query-param qparams :file-id) uuid/parse)]
    (rx/merge
     (rx/of (case (:zoom qparams)
              "fit"   zoom-to-fit
              "fill"  zoom-to-fill
              "width" zoom-to-width
              (when (fills-screen? state) zoom-to-width)))
     (rx/of (update-page-position-data file-id page-id))
     (cond
       ;; a phone shows the page as a whole from a link to no
       ;; board, a share link too: in the URL, without a step in the
       ;; history; and no board while it shows
       (canvas-start? state (rt/get-params state))
       (rx/of (rt/nav :viewer (dvc/canvas-params (rt/get-params state)) {::rt/replace true}))

       (canvas-shown? state)
       (rx/empty)

       (and (some? frame-id)
            (preview? state)
            (not (some #(= frame-id (:id %)) (preview-frames state))))
       (rx/of (preview-go frame-id) (go-to-frame-auto))

       (some? frame-id) (rx/of (go-to-frame frame-id))
       (some? index)    (rx/of (go-to-frame-by-index index))
       :else            (rx/of (go-to-frame-auto))))))

(defn bundle-fetched
  "The view mode showing `bundle`, at the board of the route (see
  `page-start`). In the
  preview of the prototype, a board its page does not list (hidden in
  view mode, not saved yet) is kept for a refresh to bring it (see
  `preview-go`) and it starts where the view mode starts."
  [bundle]
  (ptk/reify ::bundle-fetched
    ptk/UpdateEvent
    (update [_ state]
      ;; a link without a page, as a tap on a file in the dashboard of a
      ;; phone opens, keeps its bundle for the view mode on the first
      ;; page (see `initialize`)
      (if (nil? (dm/get-in state [:route :query-params :page-id]))
        (-> (assoc-bundle state bundle)
            (assoc ::page-less-bundle bundle))
        (-> (assoc-bundle state bundle)
            (dissoc ::page-less-bundle))))

    ptk/WatchEvent
    (watch [_ state _]
      (if (and (nil? (some-> (rt/get-query-param (dm/get-in state [:route :query-params]) :page-id) uuid/parse))
               (some? (-> bundle :file :data :pages first)))
        ;; the boards, the zoom and the links all go by the page of the
        ;; URL: the first one goes in, without a step in the history,
        ;; and on a phone the canvas of it; a file without pages keeps
        ;; the route
        (let [params (assoc (rt/get-params state)
                            :page-id (-> bundle :file :data :pages first))]
          (rx/of (rt/nav :viewer
                         (cond-> params
                           (canvas-start? state params)
                           (dvc/canvas-params))
                         {::rt/replace true})))
        (page-start state)))))

(defn- route-page-id
  "The id of the page of the route in `state`, or nil."
  [state]
  (some-> (rt/get-query-param (dm/get-in state [:route :query-params]) :page-id) uuid/parse))

(defn- page-threads
  "The comment threads of the page of the route in `state`, fetched for a
  profile logged in: the view mode keeps those of the page it shows (see
  `fetch-comment-threads`)."
  [state]
  (let [page-id (route-page-id state)]
    (if (and (some? (:profile state)) (some? page-id))
      (rx/of (fetch-comment-threads {:file-id (dm/get-in state [:viewer :file :id])
                                     :page-id page-id
                                     :share-id (dm/get-in state [:viewer-local :share-id])}))
      (rx/empty))))

(defn show-page
  "The view mode at the page of the route, another one of the file it
  shows (see `go-to-page`), or the first one of a link without a page:
  started as `bundle-fetched` starts it, without fetching the file
  again, which holds all its pages, and with the comment threads of that
  page; the thread open, or one begun, closes, as it was about the page
  left. The bundle of a link without a page is done with then (see
  `initialize`). Nothing while another file loads, which
  `bundle-fetched` starts."
  []
  (ptk/reify ::show-page
    ptk/UpdateEvent
    (update [_ state]
      (dissoc state ::page-less-bundle))

    ptk/WatchEvent
    (watch [_ state _]
      (when (= (some-> (dm/get-in state [:route :query-params :file-id]) uuid/parse)
               (dm/get-in state [:viewer :file :id]))
        (rx/merge (rx/of (dcmt/close-thread))
                  (page-start state)
                  (page-threads state))))))

;; --- The preview of a prototype in the workspace

(defn preview?
  "Whether the viewer shows as the preview of the prototype in a window
  of the workspace (`?preview=true`, see
  `app.main.ui.workspace.prototype-preview`)."
  [state]
  (contains? state :viewer-preview))

(defn preview-frames
  "The boards the view mode in `state` lists on the page it shows: those
  saved, not hidden in view mode."
  [state]
  (let [page-id (some-> (dm/get-in state [:route :query-params :page-id]) uuid/parse)]
    (dm/get-in state [:viewer :pages page-id :frames])))

(defn preview-go
  "The preview to the board `frame-id`, the one selected in the workspace,
  when the view mode lists it (see `preview-frames`); else kept, to go
  there once a refresh brings it (see `dvp/refresh-bundle`), unless another
  board takes its place first. A board hidden in view mode is never
  gone to."
  [frame-id]
  (ptk/reify ::preview-go
    ptk/UpdateEvent
    (update [_ state]
      (let [listed? (some #(= frame-id (:id %)) (preview-frames state))]
        (d/update-when state :viewer-preview
                       #(if listed? (dissoc % :pending) (assoc % :pending frame-id)))))

    ptk/WatchEvent
    (watch [_ state _]
      (let [index   (d/index-of-pred (preview-frames state) #(= frame-id (:id %)))
            current (some-> (rt/get-query-param (dm/get-in state [:route :query-params]) :index) parse-long)]
        (if (and (some? index) (not= index current))
          (rx/of (go-to-frame frame-id))
          (rx/empty))))))

(defn fetch-comment-threads
  "The comment threads of the page `page-id` of the file `file-id`. An
  answer is kept only while the view mode shows that page: one that comes
  after another page showed, and fetched its own, is dropped."
  [{:keys [file-id page-id share-id] :as params}]
  (letfn [(fetched [data state]
            (if (= page-id (route-page-id state))
              (->> data
                   (filter #(= page-id (:page-id %)))
                   (d/index-by :id)
                   (assoc state :comment-threads))
              state))
          (on-error [cause]
            (let [{:keys [type]} (ex-data cause)]
              (if (or (= :authentication type)
                      (= :not-found type))
                (rx/empty)
                (rx/throw cause))))]

    (ptk/reify ::fetch-comment-threads
      ptk/WatchEvent
      (watch [_ _ _]
        (->> (rp/cmd! :get-comment-threads {:file-id file-id :share-id share-id})
             (rx/map #(partial fetched %))
             (rx/catch on-error))))))

(defn refresh-comment-thread
  [{:keys [id file-id] :as thread}]
  (letfn [(fetched [thread state]
            (assoc-in state [:comment-threads id] thread))]
    (ptk/reify ::refresh-comment-thread
      ptk/WatchEvent
      (watch [_ _ _]
        (->> (rp/cmd! :get-comment-thread {:file-id file-id :id id})
             (rx/map #(partial fetched %)))))))

(defn fetch-comments
  [{:keys [thread-id]}]
  (assert (uuid? thread-id))
  (letfn [(fetched [comments state]
            (update state :comments assoc thread-id (d/index-by :id comments)))]
    (ptk/reify ::retrieve-comments
      ptk/WatchEvent
      (watch [_ _ _]
        (->> (rp/cmd! :get-comments {:thread-id thread-id})
             (rx/map #(partial fetched %)))))))

;; --- Devices
;;
;; The view mode can show its boards in a device (see
;; `app.main.data.viewer.devices`): the one picked, `{:choice :finish
;; :fit}`, kept in the URL (`device`, `device-color`, `device-fit`) and, in
;; a view mode of its own, for the next time; the preview of the prototype
;; tells its own. Fitted to its height or whole, a board shows in the
;; device's own proportions (see `dvd/fit-screen`).
;; While one shows, the board is as wide as its screen: the zoom of the
;; menus and shortcuts rests, their zoom type kept for when it goes.

(defn- initial-device
  "The device the view mode starts with, as its URL `params` say; else,
  in a view mode of its own, the one picked last; else none, as on a
  `phone?`: it is the device."
  [params phone?]
  (let [choice   (rt/get-query-param params :device)
        preview? (= "true" (rt/get-query-param params :preview))]
    (cond
      phone?
      {:choice nil :finish nil}

      (or (some? choice) preview?)
      {:choice (dvd/parse-choice choice)
       :finish (dvd/parse-finish (rt/get-query-param params :device-color))
       :fit (dvd/parse-fit (rt/get-query-param params :device-fit))}

      :else
      {:choice (dvd/parse-choice (get storage/user ::device))
       :finish (dvd/parse-finish (get storage/user ::device-color))
       :fit (dvd/parse-fit (get storage/user ::device-fit))})))

(defn phone?
  "Whether the view mode in `state` shows on a phone: its boards as wide
  as its screen (see `zoom-to-width`), no device round them, its bars
  shown on request."
  [state]
  (true? (dm/get-in state [:viewer-local :phone?])))

(defn device
  "The device picked for the view mode in `state`, `{:choice :finish
  :hold}`: held the other way than the boards stand, `:hold` (see
  `dvt/shown`)."
  [state]
  (dm/get-in state [:viewer-local :device]))

(defn- shown-page
  "The page the view mode in `state` shows."
  [state]
  (let [page-id (some-> (:page-id (rt/get-params state)) uuid/parse)]
    (dm/get-in state [:viewer :pages page-id])))

(defn- shown-frame
  "The board the view mode in `state` shows, as it is drawn (see
  `dvt/shown` for the one its device shows)."
  [state]
  (let [index  (some-> (rt/get-query-param (rt/get-params state) :index) parse-long)
        frames (:frames (shown-page state))]
    (when (seq frames)
      (nth frames (min (or index 0) (dec (count frames)))))))

(defn fills-screen?
  "Whether the view mode in `state` shows its board as a phone shows its
  boards: as wide as the screen, no device round it, its bars out of the
  way. On a phone only (a tablet shows the view mode as a desktop does,
  user 11-18), never in the preview of the workspace."
  [state]
  (and (phone? state) (not (preview? state))))

(defn device-shown
  "The device the view mode in `state` shows its board in (see
  `dvt/shown`): the one picked, held as picked, for the board shown, in
  the Interactions section only; nil for none."
  [state]
  (let [{:keys [choice hold]} (device state)
        section (or (some-> (rt/get-query-param (rt/get-params state) :section) keyword)
                    :interactions)
        frame   (shown-frame state)]
    (when (and (some? choice) (not= "none" choice) (= :interactions section) (some? frame)
               ;; a board that fills the screen of a phone has none
               (not (fills-screen? state)))
      (let [frames (:all-frames (shown-page state))]
        (:device (dvt/fitted (dvt/shown frames frame choice hold) frames (:fit (device state))))))))

(defn- device-zoom
  "The zoom of the board shown as wide as the screen of its device (the
  viewport then, see `set-viewport-size`); nil when no device shows it."
  [state]
  (when-let [{:keys [screen-w]} (device-shown state)]
    (let [width (dm/get-in state [:viewer-local :viewport-size :width])]
      (when (and (number? width) (pos? width) (number? screen-w) (pos? screen-w))
        (/ width screen-w)))))

(defn phone-hold
  "How a phone is held, by `viewport-size`, the part of the page its
  browser shows (see `set-viewport-size`): `:landscape` wider than high,
  else `:portrait`; nil before the page has a size. Held the other way
  than a board stands, it shows the board turned or its counterpart, as
  a device does (see `dvt/shown`)."
  [{:keys [width height]}]
  (when (and (number? width) (number? height) (pos? width) (pos? height))
    (if (> width height) :landscape :portrait)))

(defn- phone-width
  "How wide the board shown filling the screen of a phone is
  (see `fills-screen?`), held as the view mode in `state` has it (see
  `phone-hold`): as it is, its counterpart, or it turned to the screen of
  the device \"auto\" (see `dvt/shown`); nil for a board that does not
  fill the screen."
  [state]
  (when (fills-screen? state)
    (when-let [frame (shown-frame state)]
      (let [frames (:all-frames (shown-page state))
            hold   (phone-hold (dm/get-in state [:viewer-local :viewport-size]))
            {:keys [frame-id device turned?]} (dvt/shown frames frame "auto" hold)]
        (if turned?
          (:screen-w device)
          (dm/get-in (d/seek #(= frame-id (:id %)) frames) [:selrect :width]))))))

(def ^:private update-device-querystring
  (ptk/reify ::update-device-querystring
    ptk/WatchEvent
    (watch [_ state _]
      (let [{:keys [choice finish fit]} (device state)
            params   (rt/get-params state)
            framed?  (and (some? choice) (not= "none" choice))
            expected (cond-> (dissoc params :device :device-color :device-fit)
                       framed?
                       (assoc :device choice)

                       (and framed? (= "light" finish))
                       (assoc :device-color finish)

                       (and framed? (not= "width" (dvd/parse-fit fit)))
                       (assoc :device-fit fit))]
        ;; as the zoom: only when the URL does not say it already
        (when (not= params expected)
          (rx/of (rt/nav :viewer expected {::rt/replace true})))))))

(defn set-device
  "The view mode showing its boards in the device `choice` (one of
  `dvd/choices`) in its `finish`: kept in the URL, and, in a view mode
  of its own, for the next time."
  [choice finish]
  (let [choice (dvd/parse-choice choice)
        finish (dvd/parse-finish finish)]
    (ptk/reify ::set-device
      ptk/UpdateEvent
      (update [_ state]
        (update-in state [:viewer-local :device]
                   (fn [{:keys [fit]}] {:choice choice :finish finish :fit (dvd/parse-fit fit)})))

      ptk/WatchEvent
      (watch [_ _ _]
        (rx/of update-device-querystring))

      ptk/EffectEvent
      (effect [_ state _]
        (when-not (preview? state)
          (swap! storage/user assoc ::device choice ::device-color finish))))))

(defn set-device-fit
  "The boards fitted in their device as `fit` says (one of `dvd/fits`,
  see `dvd/fit-screen`): kept in the URL and, in a view mode of its own,
  for the next time."
  [fit]
  (let [fit (dvd/parse-fit fit)]
    (ptk/reify ::set-device-fit
      ptk/UpdateEvent
      (update [_ state]
        (assoc-in state [:viewer-local :device :fit] fit))

      ptk/WatchEvent
      (watch [_ _ _]
        (rx/of update-device-querystring))

      ptk/EffectEvent
      (effect [_ state _]
        (when-not (preview? state)
          (swap! storage/user assoc ::device-fit fit))))))

(def turn-device
  "The device of the view mode turned a quarter, on its side or standing
  up again, when it is a phone or a tablet: the boards then show as it
  is held (see `dvt/shown`); turned back, as they are drawn."
  (ptk/reify ::turn-device
    ptk/UpdateEvent
    (update [_ state]
      (let [{:keys [choice]} (device state)
            shown (device-shown state)]
        (if (and (some? shown) (dvd/turns? (:kind shown)))
          (assoc-in state [:viewer-local :device :hold]
                    (dvt/next-hold (shown-frame state) choice shown))
          state)))))

(def zoom-to-device
  "The board shown as wide as the screen of its device, while one shows
  it."
  (ptk/reify ::zoom-to-device
    ptk/UpdateEvent
    (update [_ state]
      (if-let [zoom (device-zoom state)]
        (assoc-in state [:viewer-local :zoom] zoom)
        state))))

(def refit-zoom
  "The board shown as wide as the screen of its device, or fitted or
  filled again as its zoom type says, as the viewport resizes or another
  board shows; at a zoom of its own it stays, but a board that fills the
  screen (see `fills-screen?`), which is as wide as it then."
  (ptk/reify ::refit-zoom
    ptk/WatchEvent
    (watch [_ state _]
      (if (some? (device-shown state))
        (rx/of zoom-to-device)
        (case (dm/get-in state [:viewer-local :zoom-type])
          :fit   (rx/of zoom-to-fit)
          :fill  (rx/of zoom-to-fill)
          :width (rx/of zoom-to-width)
          (if (fills-screen? state)
            (rx/of zoom-to-width)
            (rx/empty)))))))

;; --- Zoom Management

(def update-zoom-querystring
  (ptk/reify ::update-zoom-querystring
    ptk/WatchEvent
    (watch [_ state _]
      (let [zoom-type (get-in state [:viewer-local :zoom-type])
            params    (rt/get-params state)
            current   (rt/get-query-param params :zoom)
            ;; as wide as the screen is what a phone shows anyway: kept
            ;; out of the URL, whose board it would race to set
            expected  (when-not (= :width zoom-type)
                        (some-> zoom-type name))]
        ;; Zoom is view state: mirror it into the URL, replacing the history
        ;; entry, only when the query string does not already describe it.
        (when (not= current expected)
          (rx/of (rt/nav :viewer
                         (if (some? zoom-type)
                           (assoc params :zoom zoom-type)
                           (dissoc params :zoom))
                         {::rt/replace true})))))))

(def increase-zoom
  (ptk/reify ::increase-zoom
    ptk/UpdateEvent
    (update [_ state]
      (let [increase #(min (* % 1.3) 200)]
        ;; a device shows the board as wide as its screen
        (if (some? (device-shown state))
          state
          (-> state
              (update-in  [:viewer-local :zoom] (fnil increase 1))
              (d/dissoc-in  [:viewer-local :zoom-type])))))))

(def decrease-zoom
  (ptk/reify ::decrease-zoom
    ptk/UpdateEvent
    (update [_ state]
      (let [decrease #(max (/ % 1.3) 0.01)]
        (if (some? (device-shown state))
          state
          (-> state
              (update-in [:viewer-local :zoom] (fnil decrease 1))
              (d/dissoc-in  [:viewer-local :zoom-type])))))))

(def reset-zoom
  (ptk/reify ::reset-zoom
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (assoc-in  [:viewer-local :zoom] (or (device-zoom state) 1))
          (d/dissoc-in  [:viewer-local :zoom-type])))))

(defn- with-zoom
  "`state` with the view mode at `zoom`, unless that is as good as the
  zoom it has: as the board changes, one a hair apart in size (402 px
  and 401.9999999999998 px wide) would else draw all its layers again."
  [state zoom]
  (let [current (dm/get-in state [:viewer-local :zoom])]
    (if (and (number? current) (mth/close? current zoom (* 1e-9 (abs zoom))))
      state
      (assoc-in state [:viewer-local :zoom] zoom))))

(def zoom-to-fit
  (ptk/reify ::zoom-to-fit
    ptk/UpdateEvent
    (update [_ state]
      (let [params (rt/get-params state)
            page-id (some-> (:page-id params) uuid/parse)
            index   (some-> (rt/get-query-param params :index) parse-long)

            frames  (dm/get-in state [:viewer :pages page-id :frames])
            index   (min (or index 0) (max 0 (dec (count frames))))
            srect   (-> (nth frames index)
                        (get :selrect))
            osize   (dm/get-in state [:viewer-local :viewport-size])
            wdiff   (/ (:width osize) (:width srect))
            hdiff   (/ (:height osize) (:height srect))
            minzoom (min wdiff hdiff)]
        (-> state
            (with-zoom (or (device-zoom state) minzoom))
            (assoc-in  [:viewer-local :zoom-type] :fit))))

    ptk/WatchEvent
    (watch [_ _ _] (rx/of update-zoom-querystring))))

(def zoom-to-fill
  (ptk/reify ::zoom-to-fill
    ptk/UpdateEvent
    (update [_ state]

      (let [params (rt/get-params state)
            page-id (some-> (:page-id params) uuid/parse)
            index   (some-> (rt/get-query-param params :index) parse-long)

            frames  (dm/get-in state [:viewer :pages page-id :frames])
            index   (min (or index 0) (max 0 (dec (count frames))))
            srect   (-> (nth frames index)
                        (get :selrect))

            osize   (dm/get-in state [:viewer-local :viewport-size])

            wdiff   (/ (:width osize) (:width srect))
            hdiff   (/ (:height osize) (:height srect))

            maxzoom (max wdiff hdiff)]
        (-> state
            (with-zoom (or (device-zoom state) maxzoom))
            (assoc-in  [:viewer-local :zoom-type] :fill))))

    ptk/WatchEvent
    (watch [_ _ _] (rx/of update-zoom-querystring))))

(def zoom-to-width
  "The board shown as wide as the view mode: on a phone, as wide as its
  screen, a tall board scrolling down."
  (ptk/reify ::zoom-to-width
    ptk/UpdateEvent
    (update [_ state]
      (let [params  (rt/get-params state)
            page-id (some-> (:page-id params) uuid/parse)
            index   (some-> (rt/get-query-param params :index) parse-long)
            frames  (dm/get-in state [:viewer :pages page-id :frames])
            index   (min (or index 0) (max 0 (dec (count frames))))
            ;; on a phone the board shown held as it is (see `phone-width`)
            width   (or (phone-width state) (dm/get-in frames [index :selrect :width]))
            vwidth  (dm/get-in state [:viewer-local :viewport-size :width])]
        ;; until the view mode has its size, it keeps the zoom it has,
        ;; to fit once it gets it (see `refit-zoom`)
        (cond-> (assoc-in state [:viewer-local :zoom-type] :width)
          (and (number? width) (pos? width) (number? vwidth) (pos? vwidth))
          (with-zoom (or (device-zoom state) (/ vwidth width))))))

    ptk/WatchEvent
    (watch [_ _ _] (rx/of update-zoom-querystring))))

(def toggle-zoom-style
  (ptk/reify ::toggle-zoom-style
    ptk/WatchEvent
    (watch [_ state _]
      (let [zoom-type (get-in state [:viewer-local :zoom-type])]
        (if (= zoom-type :fit)
          (rx/of zoom-to-fill)
          (rx/of zoom-to-fit))))))

(def toggle-fullscreen
  (ptk/reify ::toggle-fullscreen
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :fullscreen?] not))))

(defn exit-fullscreen
  []
  (ptk/reify ::exit-fullscreen
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :fullscreen?] false))))

(defn set-viewport-size
  [{:keys [size]}]
  (ptk/reify ::set-viewport-size
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :viewport-size] size))))

;; --- Local State Management

(def toggle-thumbnails-panel
  (ptk/reify ::toggle-thumbnails-panel
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :show-thumbnails] not))))

(def close-thumbnails-panel
  (ptk/reify ::close-thumbnails-panel
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :show-thumbnails] false))))

(def select-prev-frame
  (ptk/reify ::select-prev-frame
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (dissoc :viewer-animations)
          (assoc  :viewer-overlays [])))

    ptk/WatchEvent
    (watch [_ state _]
      (let [params  (rt/get-params state)
            index   (some-> (rt/get-query-param params :index) parse-long)]
        (when (pos? index)
          (rx/of
           (dcmt/close-thread)
           (rt/nav :viewer (dvc/board-params params (dec index)))))))))

(def select-next-frame
  (ptk/reify ::select-next-frame
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (dissoc :viewer-animations)
          (assoc  :viewer-overlays [])))
    ptk/WatchEvent
    (watch [_ state _]
      (let [params  (rt/get-params state)
            index   (some-> (rt/get-query-param params :index) parse-long)
            page-id (some-> params :page-id uuid/parse)

            total   (count (get-in state [:viewer :pages page-id :frames]))]

        (when (< index (dec total))
          (rx/of
           (dcmt/close-thread)
           (rt/nav :viewer (dvc/board-params params (inc index)))))))))

(def select-first-frame
  (ptk/reify ::select-first-frame
    ptk/WatchEvent
    (watch [_ state _]
      (let [params (rt/get-params state)]
        (rx/of
         (dcmt/close-thread)
         (rt/nav :viewer (dvc/board-params params 0)))))))

(def valid-interaction-modes
  #{:hide :show :show-on-click})

(defn set-interactions-mode
  [mode]
  (dm/assert!
   "expected valid interaction mode"
   (contains? valid-interaction-modes mode))
  (ptk/reify ::set-interactions-mode
    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (assoc-in [:viewer-local :interactions-mode] mode)
          (assoc-in [:viewer-local :show-interactions] (case mode
                                                         :hide false
                                                         :show true
                                                         :show-on-click false))))
    ptk/WatchEvent
    (watch [_ state _]
      (let [params  (rt/get-params state)]
        (rx/of (rt/nav :viewer (assoc params :interactions-mode mode)))))))

(declare flash-done)

(defn flash-interactions
  []
  (ptk/reify ::flash-interactions
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :show-interactions] true))

    ptk/WatchEvent
    (watch [_ _ stream]
      (let [stopper (rx/filter (ptk/type? ::flash-interactions) stream)]
        (->> (rx/of flash-done)
             (rx/delay 500)
             (rx/take-until stopper))))))

(def flash-done
  (ptk/reify ::flash-done
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :show-interactions] false))))

(defn set-nav-scroll
  [scroll]
  (ptk/reify ::set-nav-scroll
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :nav-scroll] scroll))))

;; --- Scroll of containers
;;
;; Boards that scroll their content inside their box (Penpot Motion, see
;; `app.main.data.viewer.scroll`) keep how far in `[:viewer-local
;; :scroll]`: `{:board-id …, :containers {id {:offset [x y] :past [x y]}}}`,
;; for the board shown. It changes at each step of a scroll, so it stays
;; out of what renders the view mode (see `steady-local`).

(defn steady-local
  "The local state of the view mode `local` but what changes at each
  frame: the playback of the animation and the scroll of the containers."
  [local]
  (dissoc local :timeline :scroll))

(defn scroll-container
  "Scroll the container `id` of the board `board-id` shown to `offset`
  (`[x y]`, within its range) and `past` (`[x y]`, how far it gives past
  an end). The containers of another board are forgotten."
  [board-id id offset past]
  (ptk/reify ::scroll-container
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :scroll]
                 (fn [scroll]
                   (-> (if (= board-id (:board-id scroll))
                         scroll
                         {:board-id board-id :containers {}})
                       (assoc-in [:containers id] {:offset offset :past past})))))))

(defn reset-container-scroll
  "Every container at rest again (the board shown changed)."
  []
  (ptk/reify ::reset-container-scroll
    ptk/UpdateEvent
    (update [_ state]
      (d/update-when state :viewer-local dissoc :scroll))))

(defn- forget-container-scroll
  "`state` with the containers in the board `frame-id` of the page shown
  at rest: an overlay opens with its content where it is in the design."
  [state frame-id]
  (let [objects (:objects (shown-page state))]
    (d/update-in-when state [:viewer-local :scroll :containers]
                      #(apply dissoc % (cfh/get-children-ids-with-self objects frame-id)))))

(defn reset-nav-scroll
  []
  (ptk/reify ::reset-nav-scroll
    ptk/UpdateEvent
    (update [_ state]
      (d/dissoc-in state [:viewer-local :nav-scroll]))))

(defn update-exports-cache
  [shapes-key exports]
  (ptk/reify ::update-exports-cache
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:inspect-exports-cache shapes-key] exports))))

(defn complete-animation
  "The animations of the view mode are done: all of them, or only the
  ones `which` names, a kind (`:go-to-frame` `:open-overlay`) or an
  overlay by its id. An overlay that opens or closes while the board
  changes would end the change midway otherwise."
  ([]
   (ptk/reify ::complete-animation
     ptk/UpdateEvent
     (update [_ state]
       (dissoc state :viewer-animations))))
  ([which]
   (ptk/reify ::complete-animations-of
     ptk/UpdateEvent
     (update [_ state]
       (let [done?      (fn [[id animation]]
                          (if (keyword? which)
                            (= which (:kind animation))
                            (= which id)))
             animations (into {} (remove done?) (:viewer-animations state))]
         (if (seq animations)
           (assoc state :viewer-animations animations)
           (dissoc state :viewer-animations)))))))

;; --- Navigation inside page

(defn go-to-frame-by-index
  [index]
  (ptk/reify ::go-to-frame-by-index
    ptk/UpdateEvent
    (update [_ state]
      (assoc state :viewer-overlays []))

    ptk/WatchEvent
    (watch [_ state _]
      ;; every way to a board goes here: it leaves the canvas of a phone
      ;; in the same step
      (let [params  (rt/get-params state)]
        (rx/of (rt/nav :viewer (dvc/board-params params index)))))))

(defn go-to-frame
  "The board `frame-id`, with `animation` from the one shown; that one was
  scrolled `nav-shift` px further than this one will be (see
  `viewer/alone-offset`): it leaves as it showed."
  ([frame-id]
   (go-to-frame frame-id nil))

  ([frame-id animation]
   (go-to-frame frame-id animation nil))

  ([frame-id animation nav-shift]
   (dm/assert!
    "expected valid parameters"
    (and (uuid? frame-id)
         (or (nil? animation)
             (ctsi/check-animation! animation))))

   (ptk/reify ::go-to-frame
     ptk/UpdateEvent
     (update [_ state]
       (let [route   (:route state)
             qparams (:query-params route)
             page-id (some-> (:page-id qparams) uuid/parse)
             index   (some-> (rt/get-query-param qparams :index) parse-long)
             frames  (get-in state [:viewer :pages page-id :frames])
             frame   (get frames index)]
         (cond-> state
           :always
           (assoc :viewer-overlays [])

           (some? animation)
           (assoc-in [:viewer-animations (:id frame)]
                     {:kind :go-to-frame
                      :orig-frame-id (:id frame)
                      :animation animation
                      :nav-shift nav-shift}))))

     ptk/WatchEvent
     (watch [_ state _]
       (let [route   (:route state)
             qparams (:query-params route)
             page-id (some-> (:page-id qparams) uuid/parse)
             frames  (get-in state [:viewer :pages page-id :frames])
             index   (d/index-of-pred frames #(= (:id %) frame-id))]
         (rx/of (go-to-frame-by-index (or index 0))))))))

(defn- start-index
  "The index of the board the view mode in `state` starts its page at
  from a link to no board: the start of its first flow, else the first
  board."
  [state]
  (let [page-id  (some-> (dm/get-in state [:route :query-params :page-id]) uuid/parse)
        page     (dm/get-in state [:viewer :pages page-id])
        start-id (some-> (:flows page) vals first :starting-frame)]
    (or (when (some? start-id)
          (d/index-of-pred (:frames page) #(= start-id (:id %))))
        0)))

(defn go-to-frame-auto
  []
  (ptk/reify ::go-to-frame-auto
    ptk/WatchEvent
    (watch [_ state _]
      (rx/of (go-to-frame-by-index (start-index state))))))

(defn go-to-section
  [section]
  (ptk/reify ::go-to-section
    ev/Event
    (-data [_]
      {::ev/origin "viewer"
       :section (name section)})

    ptk/UpdateEvent
    (update [_ state]
      (assoc state :viewer-overlays []))

    ptk/WatchEvent
    (watch [_ state _]
      (let [params (rt/get-params state)]
        (rx/of (rt/nav :viewer
                       (if (and (canvas-shown? state) (not= :interactions (keyword section)))
                         ;; Comments and Inspect go by board, off the canvas
                         ;; of a phone: the one its page starts at
                         (assoc (dvc/board-params params (start-index state)) :section section)
                         (assoc params :section section))))))))

(def show-canvas
  "The canvas of a phone, the page as a whole, instead of the board shown:
  a step in the history."
  (ptk/reify ::show-canvas
    ptk/UpdateEvent
    (update [_ state]
      (assoc state :viewer-overlays []))

    ptk/WatchEvent
    (watch [_ state _]
      (rx/of (rt/nav :viewer (dvc/canvas-params (rt/get-params state)))))))

(defn focus-canvas
  "Move the canvas of a phone smoothly to `target` (see
  `app.main.ui.viewer.canvas`): `:page`, its start view; `{:board id}`,
  that board as wide as the screen; `{:point p :board id}`, a bubble at
  the point `p` of the page above a thread docked at the bottom. It holds
  the target and changes nothing: the canvas keeps its view to itself."
  [target]
  (ptk/reify ::focus-canvas
    IDeref
    (-deref [_] target)))

(defn open-thread-moment
  "The board `thread` is about in the prototype, its Comments section,
  the thread open: there the view mode shows the board paused at the
  moment of the animation the thread is about (see `comments-layer`), or
  at `time` (ms), a timestamp in its text, which the thread keeps while
  it is open (`:moment` of the comments). From the canvas of a phone,
  which plays no animation, off it. It holds `{:thread-id :time}`."
  ([thread]
   (open-thread-moment thread nil))
  ([{:keys [id frame-id] :as thread} time]
   (ptk/reify ::open-thread-moment
     IDeref
     (-deref [_] {:thread-id id :time time})

     ptk/WatchEvent
     (watch [_ state _]
       (when-let [index (d/index-of-pred (:frames (shown-page state)) #(= frame-id (:id %)))]
         (rx/from
          (cond-> [(rt/nav :viewer (-> (dvc/board-params (rt/get-params state) index)
                                       (assoc :section :comments)))
                   (-> (dcmt/open-thread thread)
                       (with-meta {::ev/origin "viewer"}))]
            ;; after the thread opens, which clears it
            (some? time)
            (conj (dcmt/update-options {:moment time})))))))))

(declare pause-timeline)

;; --- Overlays
;;
;; An overlay opens over the board shown, which goes on playing its
;; animation and its sound: a hover state, a menu or a dialog do not stop
;; it, as going to another board does.

(defn- open-overlay*
  "`anchor`, what it holds to as the page scrolls: `:page`, `:screen` or
  `:layer` (see `app.main.ui.viewer.shapes/overlay-anchor`)."
  [state frame position snap-to close-click-outside background-overlay animation fixed-source? anchor]
  (cond-> (forget-container-scroll state (:id frame))
    :always
    (update :viewer-overlays conj
            {:frame frame
             :id (:id frame)
             :position position
             :snap-to snap-to
             :close-click-outside close-click-outside
             :background-overlay background-overlay
             :animation animation
             :fixed-source? fixed-source?
             :anchor anchor})

    (some? animation)
    (assoc-in [:viewer-animations (:id frame)]
              {:kind :open-overlay
               :overlay-id (:id frame)
               :animation animation})))

(defn- close-overlay*
  [state frame-id animation]
  (if (nil? animation)
    (update state :viewer-overlays
            (fn [overlays]
              (d/removev #(= (:id (:frame %)) frame-id) overlays)))
    (assoc-in state [:viewer-animations frame-id]
              {:kind :close-overlay
               :overlay-id frame-id
               :animation animation})))

(defn open-overlay
  [frame-id position snap-to close-click-outside background-overlay animation fixed-source? anchor]
  (dm/assert! (uuid? frame-id))
  (dm/assert! (gpt/point? position))
  (dm/assert! (or (nil? close-click-outside)
                  (boolean? close-click-outside)))
  (dm/assert! (or (nil? background-overlay)
                  (boolean? background-overlay)))
  (dm/assert! (or (nil? animation)
                  (ctsi/check-animation! animation)))
  (ptk/reify ::open-overlay
    ptk/UpdateEvent
    (update [_ state]
      (let [route    (:route state)
            qparams  (:query-params route)
            page-id  (some-> (:page-id qparams) uuid/parse)
            frames   (dm/get-in state [:viewer :pages page-id :all-frames])
            frame    (d/seek #(= (:id %) frame-id) frames)
            overlays (:viewer-overlays state)]
        (if-not (some #(= (:frame %) frame) overlays)
          (open-overlay* state
                         frame
                         position
                         snap-to
                         close-click-outside
                         background-overlay
                         animation
                         fixed-source?
                         anchor)
          state)))))


(defn toggle-overlay
  [frame-id position snap-to close-click-outside background-overlay animation fixed-source? anchor]
  (dm/assert! (uuid? frame-id))
  (dm/assert! (gpt/point? position))
  (dm/assert! (or (nil? close-click-outside)
                  (boolean? close-click-outside)))
  (dm/assert! (or (nil? background-overlay)
                  (boolean? background-overlay)))
  (dm/assert! (or (nil? animation)
                  (ctsi/check-animation! animation)))

  (ptk/reify ::toggle-overlay
    ptk/UpdateEvent
    (update [_ state]
      (let [route    (:route state)
            qparams  (:query-params route)
            page-id  (some-> (:page-id qparams) uuid/parse)
            frames   (get-in state [:viewer :pages page-id :all-frames])
            frame    (d/seek #(= (:id %) frame-id) frames)
            overlays (:viewer-overlays state)]
        (if-not (some #(= (:frame %) frame) overlays)
          (open-overlay* state
                         frame
                         position
                         snap-to
                         close-click-outside
                         background-overlay
                         animation
                         fixed-source?
                         anchor)
          (close-overlay* state
                          (:id frame)
                          (ctsi/invert-direction animation)))))))

(defn close-overlay
  ([frame-id] (close-overlay frame-id nil))
  ([frame-id animation]
   (dm/assert! (uuid? frame-id))
   (dm/assert! (or (nil? animation)
                   (ctsi/check-animation! animation)))

   (ptk/reify ::close-overlay
     ptk/UpdateEvent
     (update [_ state]
       (close-overlay* state
                       frame-id
                       animation)))))

;; --- Objects selection

(defn deselect-all []
  (ptk/reify ::deselect-all
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :selected] #{}))))

(defn select-shape
  ([id]
   (ptk/reify ::select-shape
     ptk/UpdateEvent
     (update [_ state]
       (-> state
           (assoc-in [:viewer-local :selected] #{id}))))))

(defn toggle-selection
  [id]
  (ptk/reify ::toggle-selection
    ptk/UpdateEvent
    (update [_ state]
      (let [selected (get-in state [:viewer-local :selected])]
        (cond-> state
          (not (selected id)) (update-in [:viewer-local :selected] conj id)
          (selected id)       (update-in [:viewer-local :selected] disj id))))))

(defn shift-select-to
  [id]
  (ptk/reify ::shift-select-to
    ptk/UpdateEvent
    (update [_ state]
      (let [route     (:route state)
            qparams   (:query-params route)
            page-id   (some-> (:page-id qparams) uuid/parse)
            objects   (get-in state [:viewer :pages page-id :objects])
            selection (-> state
                          (get-in [:viewer-local :selected] #{})
                          (conj id))]
        (-> state
            (assoc-in [:viewer-local :selected]
                      (cfh/expand-region-selection objects selection)))))))

(defn select-all
  []
  (ptk/reify ::select-all
    ptk/UpdateEvent
    (update [_ state]
      (let [route     (:route state)
            qparams   (:query-params route)
            page-id   (some-> (:page-id qparams) uuid/parse)
            index     (some-> (rt/get-query-param qparams :index) parse-long)
            objects   (get-in state [:viewer :pages page-id :objects])
            frame-id  (get-in state [:viewer :pages page-id :frames index :id])

            selection (->> objects
                           (filter #(= (:frame-id (second %)) frame-id))
                           (map first)
                           (into #{frame-id}))]
        (-> state
            (assoc-in [:viewer-local :selected] selection))))))

(defn toggle-collapse [id]
  (ptk/reify ::toggle-collapse
    ptk/UpdateEvent
    (update [_ state]
      (let [toggled? (contains? (get-in state [:viewer-local :collapsed]) id)]
        (update-in state [:viewer-local :collapsed] (if toggled? disj conj) id)))))

(defn hover-shape
  [id hover?]
  (ptk/reify ::hover-shape
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :hover] (when hover? id)))))

;; --- Navigation outside page

(defn go-to-dashboard
  []
  (ptk/reify ::go-to-dashboard
    ptk/WatchEvent
    (watch [_ state _]
      (let [team-id (get-in state [:viewer :project :team-id])]
        (rx/of (dcm/go-to-dashboard-recent :team-id team-id))))))

(defn go-to-page
  [page-id]
  (ptk/reify ::go-to-page
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :overlays] []))

    ptk/WatchEvent
    (watch [_ state _]
      ;; the canvas of a phone shows the other page as a whole
      (let [params (cond-> (assoc (rt/get-params state) :page-id page-id)
                     (not (canvas-shown? state))
                     (assoc :index 0))]
        (rx/of (rt/nav :viewer params))))))

(defn go-to-workspace
  ([] (go-to-workspace nil))
  ([page-id]
   (ptk/reify ::go-to-workspace
     ptk/WatchEvent
     (watch [_ state _]
       (let [params  (rt/get-params state)
             file-id (get-in state [:viewer :file :id])
             team-id (get-in state [:viewer :project :team-id])
             page-id (or page-id
                         (some-> (:page-id params) uuid/parse))
             params {:page-id page-id
                     :file-id file-id
                     :team-id team-id}
             name   (dm/str "workspace-" file-id)]

         (rx/of (rt/nav :workspace params
                        ::rt/new-window true
                        ::rt/window-name name)))))))

;; --- Timeline animation playback (Penpot Motion) ---
;;
;; Plays a page-level keyframe timeline in the viewer. State lives under
;; `[:viewer-local :timeline] {:timeline-id :time :elapsed :playing?}`:
;; `:time` the time of the board's timeline, `:elapsed` the ms since
;; playback started, the clock of the component copies (see
;; `cltl/view-animation-tree`). Playback is
;; a requestAnimationFrame-paced loop feeding the shared pure engine
;; `app.common.types.animation`; the rendered shapes are recomputed from
;; geometry (not WAAPI) in `app.main.ui.viewer`.

(def ^:private max-frame-gap
  "The most playback moves on in one frame, in ms: back in a hidden tab,
  it goes on where it was instead of jumping."
  500)

(def ^:private max-first-step
  "The most playback moves on in its first frame, in ms: it starts as a
  board shows, in a frame that drew the board, stamped with the time
  that frame began; its whole length would skip the start of the
  animation."
  (/ 1000 60))

(defn frame-times
  "The time played from `start` (ms) at each animation frame: it keeps to
  the time that passes, however long the frames take, so a slow frame is
  skipped rather than the animation slowed down. The time passes by the
  frames, or by `clock` (ms, or nil while it has none), as while sound
  plays (see `audio/now-ms`); `clamp?` keeps a step to `max-frame-gap`,
  `first-step` (ms, or nil) the first one."
  ([start]
   (frame-times start nil true nil))
  ([start clock clamp? first-step]
   (rx/create
    (fn [subs]
      (let [frame  (volatile! nil)
            before (volatile! nil)
            moved? (volatile! false)
            time   (volatile! start)
            tick   (fn tick [frame-now]
                     (let [now (if (some? clock) (clock) frame-now)]
                       (when-let [then (when (some? now) @before)]
                         (vswap! time + (cond-> (max 0 (- now then))
                                          clamp? (min max-frame-gap)
                                          (and (some? first-step) (not @moved?)) (min first-step)))
                         (vreset! moved? true)
                         (rx/push! subs @time))
                       (vreset! before now)
                       (vreset! frame (ts/raf tick))))]
        (vreset! frame (ts/raf tick))
        #(ts/cancel-af! @frame))))))

(defn audio-muted?
  "Whether the view mode plays the animations without their sound, as
  last chosen."
  [state]
  (let [value (dm/get-in state [:viewer-local :audio-muted?])]
    (if (some? value) value (get storage/user ::audio-muted false))))

(defn toggle-audio-muted
  "Play the sound of the audio clips in the view mode, or not. The choice
  is kept for the next time."
  []
  (ptk/reify ::toggle-audio-muted
    ptk/UpdateEvent
    (update [_ state]
      (assoc-in state [:viewer-local :audio-muted?] (not (audio-muted? state))))

    ptk/EffectEvent
    (effect [_ state _]
      (let [muted? (audio-muted? state)]
        (swap! storage/user assoc ::audio-muted muted?)
        (when muted?
          (audio/stop-all!))))))

(defn- direction-at
  "Which way playback of `timeline` goes `elapsed` ms after its start: 1,
  or -1 on the way back of ping-pong."
  [timeline elapsed]
  (let [duration (max 1 (:duration timeline))]
    (if (and (= :ping-pong (cta/playback-mode timeline))
             (> (mod elapsed (* 2 duration)) duration))
      -1
      1)))

(defn- viewer-current-page
  [state]
  (let [params  (rt/get-params state)
        page-id (some-> (:page-id params) uuid/parse)]
    (dm/get-in state [:viewer :pages page-id])))

(defn board-clock
  "The timeline the board `board-id` of `page` plays on: its own, keeping
  time with the animations of the component copies in it while it has no
  tracks (see `cltl/with-copies-clock`), or nil when it plays nothing.
  `files` holds the files of the components, by id."
  [page files board-id]
  (let [own    (dm/get-in page [:timelines board-id])
        copies (vals (cltl/copy-timelines (:objects page) (:timelines page) files board-id))]
    (when (or (some? own) (seq copies))
      (cltl/with-copies-clock (or own (cta/make-timeline {:board-id board-id}))
        copies
        (some? own)))))

(defn board-export-timeline
  "The timeline the animated export of the board `board-id` of `page`
  reads, as its settings show it (see `uea/animated-export*`): its own,
  a new one while it has none, with the animations of the component
  copies in it, the sound of their mains and, while it has no tracks,
  their clock (see `cltl/with-copies`); nil when it has neither. Without
  what only the export itself does to it (see
  `dwa/board-export-timeline`). `files` holds the files of the
  components, by id."
  [page files board-id]
  (let [objects   (:objects page)
        timelines (:timelines page)
        stored?   (contains? timelines board-id)
        copies    (cltl/copy-timelines objects timelines files board-id)]
    (when (or stored? (seq copies))
      (-> (cltl/board-timeline timelines (or (get objects board-id) {:id board-id}))
          (cltl/with-copies copies objects stored?)))))

(defn boards-export-timelines
  "The timelines the animated export of the boards `board-ids` of `page`
  reads, by board id, of those that have one (see
  `board-export-timeline`): as the Design tab of the workspace offers
  them (see `dwa/boards-export-timelines`)."
  [page files board-ids]
  (into {}
        (keep (fn [id]
                (when-let [timeline (board-export-timeline page files id)]
                  [id timeline])))
        board-ids))

(defn board-sound?
  "Whether the board `board-id` of `page` plays sound: its own audio
  clips, or those of the mains of the component copies in it (see
  `cltl/sounding-mains`). `files` holds the files of the components, by
  id."
  [page files board-id]
  (boolean
   (or (seq (dm/get-in page [:timelines board-id :audio-clips]))
       (seq (cltl/sounding-mains (cltl/copy-timelines (:objects page) (:timelines page) files board-id))))))

(defn seek-timeline
  "Show the board at the `time` of its timeline, the component copies in
  it `elapsed` ms after playback started (`time` by default)."
  ([time]
   (seek-timeline time time))
  ([time elapsed]
   (ptk/reify ::seek-timeline
     ptk/UpdateEvent
     (update [_ state]
       (update-in state [:viewer-local :timeline] assoc
                  :time (max 0 (int time))
                  :elapsed (max 0 (int elapsed)))))))

(defn cue-timeline
  "Show the board `timeline-id` at the start of its timeline, not playing:
  a board that comes in hidden shows its first frame once it shows (see
  `play-timeline`)."
  [timeline-id]
  (ptk/reify ::cue-timeline
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :timeline] assoc
                 :timeline-id timeline-id :time 0 :elapsed 0 :playing? false))))

(defn play-timeline
  [timeline-id]
  (ptk/reify ::play-timeline
    ptk/UpdateEvent
    (update [_ state]
      ;; another board's timeline plays from its start
      (update-in state [:viewer-local :timeline]
                 (fn [local]
                   (-> (cond-> local
                         (not= timeline-id (:timeline-id local))
                         (assoc :time 0 :elapsed 0))
                       (assoc :timeline-id timeline-id :playing? true)
                       (dissoc :target)))))

    ptk/WatchEvent
    (watch [_ state stream]
      (let [page     (viewer-current-page state)
            files    (:files state)
            timeline (board-clock page files timeline-id)
            copies   (cltl/copy-timelines (:objects page) (:timelines page) files timeline-id)
            voices   (cltl/sounding-mains copies)
            duration (or (:duration timeline) 0)
            ;; from where it was paused, from the start once played
            start    (let [{:keys [time elapsed]} (:timeline (:viewer-local state))
                           at (or elapsed time 0)]
                       (if (and (= :once (cta/playback-mode timeline)) (>= at duration)) 0 at))
            stopper  (rx/filter (ptk/type? ::pause-timeline) stream)]
        (if (or (nil? timeline) (<= duration 0))
          (rx/empty)
          ;; While its clips sound, it keeps time with them (see
          ;; `audio/follow!`), unclamped, so they cannot drift apart.
          (let [sound?  (and (or (seq (:audio-clips timeline)) (seq voices))
                             (not (audio-muted? state))
                             (some? (audio/now-ms)))
                ;; The board and the mains of the component copies in it
                ;; each sound on their clock, a voice each: a copy that
                ;; loops goes on once the board's own animation, and its
                ;; sound, have ended. Muted meanwhile (see
                ;; `toggle-audio-muted`), silent.
                follow  (fn [voice tl t on?]
                          (audio/follow! voice tl (cta/playback-time tl t) (direction-at tl t)
                                         (and on? (not (cta/playback-ended? tl t)))))
                sound!  (fn [t]
                          (let [on? (not (get storage/user ::audio-muted false))]
                            (follow ::board timeline t on?)
                            ;; each copy from its start, at its pace (see
                            ;; `cta/copy-clock`)
                            (doseq [[main-id copy] voices]
                              (let [start (:clock-start copy 0)]
                                (follow main-id (cltl/at-pace copy) (- t start) (and on? (>= t start)))))))]
            (rx/concat
             (->> (frame-times start (when sound? audio/now-ms) (not sound?)
                               (when-not sound? max-first-step))
                  (rx/take-while (fn [t] (not (cltl/view-playback-ended? timeline (vals copies) t))))
                  (rx/tap sound!)
                  (rx/take-until stopper)
                  (rx/map (fn [t] (seek-timeline (cta/playback-time timeline t) t))))
             (rx/of (pause-timeline)))))))))

(defn pause-timeline
  []
  (ptk/reify ::pause-timeline
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :timeline]
                 #(-> % (assoc :playing? false) (dissoc :target))))

    ;; stop, show-moment and the end of playback pause too
    ptk/EffectEvent
    (effect [_ _ _]
      (audio/stop-all!))))

(defn marker-jump-speed
  "How much faster than its pace the timeline plays from `time` to the
  marker at `target` (ms): a jump over `n` stretches between markers
  takes √n times as long as one, so a far one comes quickly but is seen
  on the way."
  [timeline time target]
  (let [lo (min time target)
        hi (max time target)
        n  (inc (count (filter #(< lo (:time %) hi) (:markers timeline))))]
    (mth/sqrt n)))

(defn play-to
  "Play the timeline of the board `board-id` from where it shows to its
  `target` time (ms), forwards or backwards, `speed` times its pace (1
  without), and pause there; its sound plays along forwards at its pace
  (it has no way to play backwards, or faster). A pause, another play or
  `play-timeline` stops it on the way."
  ([board-id target]
   (play-to board-id target 1))
  ([board-id target speed]
   (ptk/reify ::play-to
     ptk/UpdateEvent
     (update [_ state]
       ;; another board's timeline from its start
       (update-in state [:viewer-local :timeline]
                  (fn [local]
                    (-> (cond-> local
                          (not= board-id (:timeline-id local))
                          (assoc :time 0 :elapsed 0))
                        (assoc :timeline-id board-id :playing? true :target target)))))

     ptk/WatchEvent
     (watch [_ state stream]
       (let [page     (viewer-current-page state)
             timeline (board-clock page (:files state) board-id)
             start    (or (dm/get-in state [:viewer-local :timeline :time]) 0)
             span     (mth/abs (- target start))
             dir      (if (< target start) -1 1)
             speed    (if (and (number? speed) (pos? speed)) speed 1)
             sound?   (and (= 1 dir)
                           (mth/close? speed 1)
                           (seq (:audio-clips timeline))
                           (not (audio-muted? state))
                           (some? (audio/now-ms)))
             stopper  (rx/filter #(or (ptk/type? ::pause-timeline %)
                                      (ptk/type? ::play-to %)
                                      (ptk/type? ::play-timeline %))
                                 stream)]
         (if (or (nil? timeline) (mth/almost-zero? span))
           (rx/of (seek-timeline target) (pause-timeline))
           (->> (rx/concat
                 (->> (frame-times 0)
                      (rx/map #(* speed %))
                      (rx/take-while #(< % span))
                      (rx/map #(+ start (* dir %)))
                      (rx/tap #(when sound? (audio/follow! ::board timeline % 1 true)))
                      (rx/map seek-timeline))
                 ;; there, unless stopped on the way
                 (rx/of (seek-timeline target) (pause-timeline)))
                (rx/take-until stopper))))))))

(defn play-to-marker
  "Play the timeline of the board `board-id` from where it shows to the
  marker `interaction` says (see `cta/target-marker`), a prototype action
  (see `ctsi/schema:play-to-marker-interaction`): the next or previous one
  counted from the marker it plays to while it plays to one, so that a
  quick second click goes on from there. A jump over several markers
  plays faster (see `marker-jump-speed`). Nothing past the ends."
  [board-id interaction]
  (ptk/reify ::play-to-marker
    ptk/WatchEvent
    (watch [_ state _]
      (let [page     (viewer-current-page state)
            timeline (board-clock page (:files state) board-id)
            local    (:timeline (:viewer-local state))
            same?    (= board-id (:timeline-id local))
            now      (if same? (or (:time local) 0) 0)
            from     (if same? (or (when (:playing? local) (:target local)) now) 0)]
        (if-let [marker (some-> timeline (cta/target-marker from interaction))]
          (rx/of (play-to board-id (:time marker) (marker-jump-speed timeline now (:time marker))))
          (rx/empty))))))

(defn toggle-play-timeline
  [timeline-id]
  (ptk/reify ::toggle-play-timeline
    ptk/WatchEvent
    (watch [_ state _]
      (if (dm/get-in state [:viewer-local :timeline :playing?])
        (rx/of (pause-timeline))
        (rx/of (play-timeline timeline-id))))))

(defn- viewer-frame
  "The board currently shown in the viewer."
  [state]
  (let [params (rt/get-params state)
        page   (viewer-current-page state)
        frames (:frames page)
        index  (or (some-> (rt/get-query-param params :index) parse-long) 0)]
    (when (and (seq frames) (< index (count frames)))
      (nth frames index))))

(defn toggle-timeline-or-next-frame
  "Space plays the timeline of the board on screen. Without one, it
  still moves to the next frame."
  []
  (ptk/reify ::toggle-timeline-or-next-frame
    ptk/WatchEvent
    (watch [_ state _]
      (let [page     (viewer-current-page state)
            frame-id (:id (viewer-frame state))]
        (if (and (some? frame-id) (some? (board-clock page (:files state) frame-id)))
          (rx/of (toggle-play-timeline frame-id))
          (rx/of select-next-frame))))))

(defn stop-timeline
  []
  (ptk/reify ::stop-timeline
    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (pause-timeline) (seek-timeline 0)))))

(defn show-moment
  "Show the board `board-id` at the moment `time` (ms) of its animation,
  paused: the one a comment thread is about."
  [board-id time]
  (ptk/reify ::show-moment
    ptk/UpdateEvent
    (update [_ state]
      (update-in state [:viewer-local :timeline] assoc :timeline-id board-id))

    ptk/WatchEvent
    (watch [_ _ _]
      (rx/of (pause-timeline) (seek-timeline time)))))
