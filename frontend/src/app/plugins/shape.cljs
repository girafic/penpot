;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.plugins.shape
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.offset-lines :as gol]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.tilt :as gtl]
   [app.common.json :as json]
   [app.common.path-names :as cpn]
   [app.common.record :as crc]
   [app.common.schema :as sm]
   [app.common.svg.path :as svg.path]
   [app.common.types.color :as clr]
   [app.common.types.component :as ctk]
   [app.common.types.container :as ctn]
   [app.common.types.file :as ctf]
   [app.common.types.fills :as types.fills]
   [app.common.types.grid :as ctg]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.types.shape.background-blur :as ctsbb]
   [app.common.types.shape.blur :as ctsb]
   [app.common.types.shape.export :as ctse]
   [app.common.types.shape.interactions :as ctsi]
   [app.common.types.shape.layout :as ctl]
   [app.common.types.shape.radius :as ctsr]
   [app.common.types.shape.shadow :as ctss]
   [app.common.types.stroke :as types.stroke]
   [app.common.types.text :as txt]
   [app.common.types.token :as ctt]
   [app.common.uuid :as uuid]
   [app.main.data.exports.assets :as de]
   [app.main.data.exports.wasm :as wasm.exports]
   [app.main.data.persistence :as dwp]
   [app.main.data.plugins :as dp]
   [app.main.data.workspace :as dw]
   [app.main.data.workspace.groups :as dwg]
   [app.main.data.workspace.guides :as dwgu]
   [app.main.data.workspace.interactions :as dwi]
   [app.main.data.workspace.libraries :as dwl]
   [app.main.data.workspace.offset-lines :as dwol]
   [app.main.data.workspace.selection :as dws]
   [app.main.data.workspace.shape-layout :as dwsl]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.texts :as dwt]
   [app.main.data.workspace.tokens.application :as dwta]
   [app.main.data.workspace.variants :as dwv]
   [app.main.features :as features]
   [app.main.repo :as rp]
   [app.main.store :as st]
   [app.plugins.exports :as exports]
   [app.plugins.fills :as fills]
   [app.plugins.flex :as flex]
   [app.plugins.format :as format]
   [app.plugins.grid :as grid]
   [app.plugins.motion :as motion]
   [app.plugins.parser :as parser]
   [app.plugins.reflow :as wrfp]
   [app.plugins.register :as r]
   [app.plugins.ruler-guides :as rg]
   [app.plugins.shadows :as shadows]
   [app.plugins.strokes :as strokes]
   [app.plugins.system-events :as se]
   [app.plugins.text :as text]
   [app.plugins.tokens :refer [applied-tokens-plugin->applied-tokens expand-token-attrs per-side-stroke-attrs-restricted? per-side-stroke-widths-message token-attr? valid-token-resolution?]]
   [app.plugins.utils :as u]
   [app.util.http :as http]
   [app.util.object :as obj]
   [beicon.v2.core :as rx]
   [cuerdas.core :as str]))

(declare shape-proxy)
(declare shape-proxy?)
;; This is injected from plugin/librraies
(def variant-proxy nil)

(defn interaction-proxy? [p]
  (obj/type-of? p "InteractionProxy"))

(defn- valid-interaction-action?
  [file-id page-id source raw-action interaction]
  (let [page              (u/locate-page file-id page-id)
        destination-proxy (obj/get raw-action "destination")
        destination-id    (:destination interaction)
        animation-type    (get-in interaction [:animation :animation-type])]
    (and (sm/validate ctsi/schema:interaction interaction)
         (ctsi/valid-delay? interaction)
         ;; Interactions keep a stale destination after switching to an action
         ;; without one, so only check it for actions that use it
         (or (not (ctsi/has-destination interaction))
             (and (or (nil? destination-proxy)
                      (and (shape-proxy? destination-proxy)
                           (= file-id (obj/get destination-proxy "$file"))
                           (= page-id (obj/get destination-proxy "$page"))))
                  (ctsi/valid-destination? (:objects page) source destination-id)))
         (ctsi/allowed-animation? (:action-type interaction) animation-type))))

(defn interaction-proxy
  "Proxy over one interaction of a shape.

  Interactions are addressed by position, which shifts as interactions are added
  or removed, so the position is resolved on each access from `interaction`,
  kept up to date with the writes made through the proxy."
  [plugin-id file-id page-id shape-id interaction index]
  (let [current      (atom interaction)
        locate-index (fn [] (u/locate-interaction-index file-id page-id shape-id @current index))]
    (obj/reify {:name "InteractionProxy"}
      :$plugin {:enumerable false :get (fn [] plugin-id)}
      :$file   {:enumerable false :get (fn [] file-id)}
      :$page   {:enumerable false :get (fn [] page-id)}
      :$shape  {:enumerable false :get (fn [] shape-id)}
      :$index  {:enumerable false :get locate-index}

      ;; Not enumerable so we don't have an infinite loop
      :shape
      {:enumerable false
       :get (fn [] (shape-proxy plugin-id file-id page-id shape-id))}

      :trigger
      {:this true
       :get #(-> % u/proxy->interaction :event-type format/format-key)
       :set
       (fn [_ value]
         (let [value (parser/parse-keyword value)
               shape (u/locate-shape file-id page-id shape-id)
               index (locate-index)]
           (cond
             (not (ctsi/valid-event-type-for-shape? shape value))
             (u/not-valid plugin-id :trigger value)

             (not (r/check-permission plugin-id "content:write"))
             (u/not-valid plugin-id :trigger "Plugin doesn't have 'content:write' permission")

             (nil? index)
             (u/not-valid plugin-id :trigger "The interaction is not part of the shape anymore")

             :else
             (do
               (st/emit! (dwi/update-interaction
                          shape
                          index
                          #(ctsi/set-event-type % value shape)
                          {:page-id page-id}))
               (swap! current ctsi/set-event-type value shape)))))}

      :delay
      {:this true
       :get #(-> % u/proxy->interaction :delay)
       :set
       (fn [_ value]
         (let [index (locate-index)]
           (cond
             (or (not (sm/valid-safe-int? value)) (neg? value))
             (u/not-valid plugin-id :delay value)

             (not (r/check-permission plugin-id "content:write"))
             (u/not-valid plugin-id :delay "Plugin doesn't have 'content:write' permission")

             (nil? index)
             (u/not-valid plugin-id :delay "The interaction is not part of the shape anymore")

             :else
             (do
               (st/emit! (dwi/update-interaction
                          (u/locate-shape file-id page-id shape-id)
                          index
                          #(assoc % :delay value)
                          {:page-id page-id}))
               (swap! current assoc :delay value)))))}

      :action
      {:this true
       :get #(-> % u/proxy->interaction (format/format-action plugin-id file-id page-id))
       :set
       (fn [self value]
         (let [shape       (u/locate-shape file-id page-id shape-id)
               params      (parser/parse-action value)
               index       (locate-index)
               interaction (-> (u/proxy->interaction self)
                               (d/patch-object params))]
           (cond
             (not (r/check-permission plugin-id "content:write"))
             (u/not-valid plugin-id :action "Plugin doesn't have 'content:write' permission")

             ;; Precedes the schema check, which sees only the partial map that
             ;; patching a missing interaction produces.
             (nil? index)
             (u/not-valid plugin-id :action "The interaction is not part of the shape anymore")

             (not (valid-interaction-action? file-id page-id shape value interaction))
             (u/not-valid plugin-id :action interaction)

             :else
             (do
               (st/emit! (dwi/update-interaction
                          shape
                          index
                          #(d/patch-object % params)
                          {:page-id page-id}))
               (reset! current interaction)))))}

      :remove
      (fn []
        (cond
          (not (r/check-permission plugin-id "content:write"))
          (u/not-valid plugin-id :remove "Plugin doesn't have 'content:write' permission")

          :else
          (st/emit! (dwi/remove-interaction {:id shape-id} (locate-index))))))))

(def lib-typography-proxy? nil)
(def lib-component-proxy nil)

(defn text-props
  [shape]
  (d/merge
   (dwt/current-root-values {:shape shape :attrs txt/root-attrs})
   (dwt/current-paragraph-values {:shape shape :attrs txt/paragraph-attrs})
   (dwt/current-text-values {:shape shape :attrs txt/text-node-attrs})))

(defn- shadow-defaults
  [shadow]
  (d/patch-object
   {:id (uuid/next)
    :style :drop-shadow
    :color {:color clr/black :opacity 0.2}
    :offset-x 4
    :offset-y 4
    :blur 4
    :spread 0
    :hidden false}
   shadow))

(defn- blur-defaults
  [blur]
  (d/patch-object
   {:id (uuid/next)
    :type :layer-blur
    :value 4
    :hidden false}
   blur))

(defn- background-blur-defaults
  [blur]
  (d/patch-object
   {:id (uuid/next)
    :type :background-blur
    :value 4
    :hidden false}
   blur))

(defn commit-fills!
  [plugin-id ^js self value]
  (let [shape (u/proxy->shape self)
        id    (:id shape)
        value (parser/parse-fills value)]
    (cond
      (not (sm/validate [:vector types.fills/schema:fill] value))
      (u/not-valid plugin-id :fills value)

      (not (r/check-permission plugin-id "content:write"))
      (u/not-valid plugin-id :fills "Plugin doesn't have 'content:write' permission")

      (not (u/page-active? (obj/get self "$page")))
      (u/not-valid plugin-id :fills "Cannot modify a page that is not currently active")

      (cfh/text-shape? shape)
      (st/emit! (dwt/update-attrs id {:fills value}))

      :else
      (st/emit! (dwsh/update-shapes [id] #(assoc % :fills value))))))

(defn commit-strokes!
  ([plugin-id self value]
   (commit-strokes! plugin-id self value nil))
  ([plugin-id ^js self value options]
   (let [id    (obj/get self "$id")
         value (parser/parse-strokes value)]
     (cond
       (not (sm/validate [:vector cts/schema:stroke] value))
       (u/not-valid plugin-id :strokes value)

       (not (r/check-permission plugin-id "content:write"))
       (u/not-valid plugin-id :strokes "Plugin doesn't have 'content:write' permission")

       (not (u/page-active? (obj/get self "$page")))
       (u/not-valid plugin-id :strokes "Cannot modify a page that is not currently active")

       (and (not (ctt/per-side-stroke-shape? (:type (u/proxy->shape self))))
            (some #(= :multiple (types.stroke/width-type %)) value))
       (u/not-valid plugin-id :strokes per-side-stroke-widths-message)

       :else
       (st/emit! (dwsh/update-shapes [id] #(assoc % :strokes value) options))))))

(defn commit-shadows!
  [plugin-id ^js self value]
  (let [id    (obj/get self "$id")
        value (mapv #(shadow-defaults (parser/parse-shadow %)) value)]
    (cond
      (not (sm/validate [:vector ctss/schema:shadow] value))
      (u/not-valid plugin-id :shadows value)

      (not (r/check-permission plugin-id "content:write"))
      (u/not-valid plugin-id :shadows "Plugin doesn't have 'content:write' permission")

      (not (u/page-active? (obj/get self "$page")))
      (u/not-valid plugin-id :shadows "Cannot modify a page that is not currently active")

      :else
      (st/emit! (dwsh/update-shapes [id] #(assoc % :shadow value))))))

(defn commit-exports!
  [plugin-id ^js self value]
  (let [id    (obj/get self "$id")
        value (parser/parse-exports value)]
    (cond
      (not (sm/validate [:vector ctse/schema:export] value))
      (u/not-valid plugin-id :exports value)

      (not (r/check-permission plugin-id "content:write"))
      (u/not-valid plugin-id :exports "Plugin doesn't have 'content:write' permission")

      (not (u/page-active? (obj/get self "$page")))
      (u/not-valid plugin-id :exports "Cannot modify a page that is not currently active")

      :else
      (st/emit! (dwsh/update-shapes [id] #(assoc % :exports value))))))

(defn- commit-tilt!
  "Set `attr` of the shape of `self` to `value` (see `app.common.geom.tilt`),
  removed at `default`: a flat layer has none."
  [self attr value default]
  (let [id (obj/get self "$id")]
    (st/emit! (dwsh/update-shapes [id] #(if (= value default)
                                          (dissoc % attr)
                                          (assoc % attr value))))))

(defn- commit-tilt-value!
  "Set `attr` (`:rotate-x`, `:rotate-y` or `:translate-z`) of the shape of
  `self` to `value`, none at 0: a hidden 3D shows again (see
  `gtl/set-tilt-value`)."
  [self attr value]
  (let [id (obj/get self "$id")]
    (st/emit! (dwsh/update-shapes [id] #(gtl/set-tilt-value % attr value)))))

(defn shape-proxy? [p]
  (obj/type-of? p "ShapeProxy"))

;; Cannot use token/token-proxy? here because of circular dependency in applyToShapes in token proxy
(defn token-proxy? [t]
  (obj/type-of? t "TokenProxy"))

(defn- z-order-location
  "Map a plugin z-order intent (:top/:bottom/:up/:down) to the internal
  vertical-order location. Flex layouts store their children in reverse of the
  order the plugin exposes (see the `:children` getter), so front/back and
  forward/backward are inverted for a flex parent under natural child ordering."
  [plugin-id file-id page-id id loc]
  (let [shape     (u/locate-shape file-id page-id id)
        parent    (u/locate-shape file-id page-id (:parent-id shape))
        reversed? (and (u/natural-child-ordering? plugin-id)
                       (ctl/flex-layout? parent))]
    (if reversed?
      (case loc :top :bottom :bottom :top :up :down :down :up)
      loc)))

(defn- offset-lines-settings
  "The settings of offset lines a plugin gives (`count`, `spacing`,
  `width`, `innerColor`, `innerOpacity`, `outerColor`, `outerOpacity`,
  `stripeEvery`, `stripeDim`, `accents`, each optional), as `gol/defaults`
  names them, `stripeEvery` 0 or `null` for no stripes, `accents` empty
  for none: nil when one is not valid."
  [value]
  (when (or (nil? value) (object? value))
    (let [color    (fn [v] (if (string? v) (str/lower v) v))
          accents  (obj/get value "accents")
          every    (obj/get value "stripeEvery")
          settings (when (some? value)
                     (cond-> (d/without-nils
                              {:count (obj/get value "count")
                               :spacing (obj/get value "spacing")
                               :width (obj/get value "width")
                               :inner-color (color (obj/get value "innerColor"))
                               :inner-opacity (obj/get value "innerOpacity")
                               :outer-color (color (obj/get value "outerColor"))
                               :outer-opacity (obj/get value "outerOpacity")
                               :stripe-every every
                               :stripe-dim (obj/get value "stripeDim")
                               :accents (cond
                                          (nil? accents) nil
                                          (array? accents)
                                          (mapv (fn [a]
                                                  (if (object? a)
                                                    (d/without-nils
                                                     {:line (obj/get a "line")
                                                      :color (color (obj/get a "color"))
                                                      :opacity (obj/get a "opacity")
                                                      :width (obj/get a "width")})
                                                    a))
                                                accents)
                                          :else accents)})
                       ;; none
                       (or (= 0 every) (and (obj/contains? value "stripeEvery") (nil? every)))
                       (assoc :stripe-every nil)

                       (and (array? accents) (zero? (alength accents)))
                       (assoc :accents nil)))]
      (when (sm/validate cts/schema:offset-lines (d/without-nils (merge gol/defaults settings)))
        (or settings {})))))

(defn shape-proxy
  ([plugin-id id]
   (shape-proxy plugin-id (:current-file-id @st/state) (:current-page-id @st/state) id))

  ([plugin-id page-id id]
   (shape-proxy plugin-id (:current-file-id @st/state) page-id id))

  ([plugin-id file-id page-id id]
   (assert (uuid? file-id))
   (assert (uuid? page-id))
   (assert (uuid? id))

   (let [data (u/locate-shape file-id page-id id)]
     (-> (obj/reify {:name "ShapeProxy"
                     :on-error (u/handle-error plugin-id)}
           :$plugin {:enumerable false :get (fn [] plugin-id)}
           :$id {:enumerable false :get (fn [] id)}
           :$file {:enumerable false :get (fn [] file-id)}
           :$page {:enumerable false :get (fn [] page-id)}

           :id
           {:this true
            :get #(-> % u/proxy->shape :id str)}

           :type
           {:this true
            :get #(-> % u/proxy->shape :type format/shape-type)}

           :name
           {:this true
            :get #(-> % u/proxy->shape :name)
            :set
            (fn [self value]
              (let [id    (obj/get self "$id")
                    value (cpn/normalize-path-name value)]
                (cond
                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :name "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :name "Cannot modify a page that is not currently active")

                  (nil? value)
                  (u/not-valid plugin-id :name value)

                  :else
                  (st/emit! (dw/rename-shape-or-variant file-id page-id id value)))))}

           :blocked
           {:this true
            :get #(-> % u/proxy->shape :blocked boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :blocked value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :blocked "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :blocked "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :blocked value))))))}

           :hidden
           {:this true
            :get #(-> % u/proxy->shape :hidden boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :hidden value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :hidden "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :hidden "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :hidden value))))))}

           :visible
           {:this true
            :get #(-> % u/proxy->shape :hidden boolean not)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :visible value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :visible "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :visible "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :hidden (not value)))))))}

           :proportionLock
           {:this true
            :get #(-> % u/proxy->shape :proportion-lock boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :proportionLock value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :proportionLock "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :proportionLock "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :proportion-lock value))))))}

           :constraintsHorizontal
           {:this true
            :get #(-> % u/proxy->shape :constraints-h d/name)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")
                    value (keyword value)]
                (cond
                  (not (contains? cts/horizontal-constraint-types value))
                  (u/not-valid plugin-id :constraintsHorizontal value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :constraintsHorizontal "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :constraintsHorizontal "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :constraints-h value))))))}

           :constraintsVertical
           {:this true
            :get #(-> % u/proxy->shape :constraints-v d/name)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")
                    value (keyword value)]
                (cond
                  (not (contains? cts/vertical-constraint-types value))
                  (u/not-valid plugin-id :constraintsVertical value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :constraintsVertical "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :constraintsVertical "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :constraints-v value))))))}

           :fixedWhenScrolling
           {:this true
            :get #(-> % u/proxy->shape :fixed-scroll boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :fixedWhenScrolling value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :fixedWhenScrolling "Plugin doesn't have 'content:write' permission")

                :else
                (let [id (obj/get self "$id")]
                  ;; fixed and sticky exclude each other (Penpot Motion)
                  (st/emit! (dwsh/update-shapes [id] #(if value
                                                        (cfh/apply-scroll-behavior % :fixed)
                                                        (assoc % :fixed-scroll false)))))))}

           :stickyWhenScrolling
           {:this true
            :get #(-> % u/proxy->shape :sticky-scroll true?)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :stickyWhenScrolling value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :stickyWhenScrolling "Plugin doesn't have 'content:write' permission")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] #(if value
                                                        (cfh/apply-scroll-behavior % :sticky)
                                                        (dissoc % :sticky-scroll)))))))}

           ;; the edge of what scrolls it a sticky shape stops at, and
           ;; how far from it (Penpot Motion, see `cfh/sticky-side`)
           :stickyEdge
           {:this true
            :get #(some-> % u/proxy->shape :sticky-edge d/name)
            :set
            (fn [self value]
              (let [id   (obj/get self "$id")
                    edge (when (string? value) (keyword value))]
                (cond
                  (not (or (nil? value) (contains? cts/sticky-edges edge)))
                  (u/not-valid plugin-id :stickyEdge value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :stickyEdge "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :stickyEdge "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(if (some? edge)
                                                        (assoc % :sticky-edge edge)
                                                        (dissoc % :sticky-edge)))))))}

           :stickyOffset
           {:this true
            :get #(-> % u/proxy->shape (:sticky-offset 0))
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-safe-number? value))
                  (u/not-valid plugin-id :stickyOffset value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :stickyOffset "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :stickyOffset "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(if (zero? value)
                                                        (dissoc % :sticky-offset)
                                                        (assoc % :sticky-offset value)))))))}

           :borderRadius
           {:this true
            :get #(-> % u/proxy->shape :r1)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (or (not (sm/valid-safe-number? value)) (< value 0))
                  (u/not-valid plugin-id :borderRadius value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :borderRadius "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :borderRadius "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(ctsr/set-radius-to-all-corners % value))))))}

           :borderRadiusTopLeft
           {:this true
            :get #(-> % u/proxy->shape :r1)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-non-negative-safe-number? value))
                  (u/not-valid plugin-id :borderRadiusTopLeft value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :borderRadiusTopLeft "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :borderRadiusTopLeft "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(ctsr/set-radius-to-single-corner % :r1 value))))))}

           :borderRadiusTopRight
           {:this true
            :get #(-> % u/proxy->shape :r2)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-non-negative-safe-number? value))
                  (u/not-valid plugin-id :borderRadiusTopRight value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :borderRadiusTopRight "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :borderRadiusTopRight "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(ctsr/set-radius-to-single-corner % :r2 value))))))}

           :borderRadiusBottomRight
           {:this true
            :get #(-> % u/proxy->shape :r3)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-non-negative-safe-number? value))
                  (u/not-valid plugin-id :borderRadiusBottomRight value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :borderRadiusBottomRight "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :borderRadiusBottomRight "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(ctsr/set-radius-to-single-corner % :r3 value))))))}

           :borderRadiusBottomLeft
           {:this true
            :get #(-> % u/proxy->shape :r4)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-non-negative-safe-number? value))
                  (u/not-valid plugin-id :borderRadiusBottomLeft value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :borderRadiusBottomLeft "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :borderRadiusBottomLeft "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(ctsr/set-radius-to-single-corner % :r4 value))))))}

           :opacity
           {:this true
            :get #(-> % u/proxy->shape :opacity)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (or (not (sm/valid-safe-number? value)) (< value 0) (> value 1))
                  (u/not-valid plugin-id :opacity value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :opacity "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :opacity "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :opacity value))))))}

           :blendMode
           {:this true
            :get #(-> % u/proxy->shape :blend-mode (d/nilv :normal) d/name)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")
                    value (keyword value)]
                (cond
                  (not (contains? cts/blend-modes value))
                  (u/not-valid plugin-id :blendMode value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :blendMode "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :blendMode "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dwsh/update-shapes [id] #(assoc % :blend-mode value))))))}

           :shadows
           {:this true
            :get (fn [^js self]
                   (shadows/format-shadows (-> self u/proxy->shape :shadow)
                                           #(commit-shadows! plugin-id self %)))
            :set (fn [self value] (commit-shadows! plugin-id self value))}

           :blur
           {:this true
            :get #(-> % u/proxy->shape :blur format/format-blur)
            :set
            (fn [self value]
              (if (nil? value)
                (st/emit! (dwsh/update-shapes [id] #(dissoc % :blur)))
                (let [id (obj/get self "$id")
                      value (blur-defaults (parser/parse-blur value))
                      value (assoc value :type :layer-blur)]
                  (cond
                    (not (sm/validate ctsb/schema:blur value))
                    (u/not-valid plugin-id :blur value)

                    (not (r/check-permission plugin-id "content:write"))
                    (u/not-valid plugin-id :blur "Plugin doesn't have 'content:write' permission")

                    (not (u/page-active? page-id))
                    (u/not-valid plugin-id :blur "Cannot modify a page that is not currently active")

                    :else
                    (st/emit! (dwsh/update-shapes [id] #(assoc % :blur value)))))))}

           :backgroundBlur
           {:this true
            :get #(-> % u/proxy->shape :background-blur format/format-blur)
            :set
            (fn [self value]
              (if (nil? value)
                (st/emit! (dwsh/update-shapes [id] #(dissoc % :background-blur)))
                (let [id (obj/get self "$id")
                      value (background-blur-defaults (parser/parse-blur value))
                      value (assoc value :type :background-blur)]
                  (cond
                    (not (sm/validate ctsbb/schema:background-blur value))
                    (u/not-valid plugin-id :background-blur value)

                    (not (r/check-permission plugin-id "content:write"))
                    (u/not-valid plugin-id :background-blur "Plugin doesn't have 'content:write' permission")

                    (not (u/page-active? page-id))
                    (u/not-valid plugin-id :background-blur "Cannot modify a page that is not currently active")

                    :else
                    (st/emit! (dwsh/update-shapes [id] #(assoc % :background-blur value)))))))}

           :exports
           {:this true
            :get (fn [^js self]
                   (exports/format-exports (-> self u/proxy->shape :exports)
                                           #(commit-exports! plugin-id self %)))
            :set (fn [self value] (commit-exports! plugin-id self value))}

           ;; Geometry properties
           :x
           {:this true
            :get #(-> % u/proxy->shape :points grc/points->rect :x)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-safe-number? value))
                  (u/not-valid plugin-id :x value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :x "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :x "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dw/update-position id
                                                {:x value}
                                                {:absolute? true})))))}

           :y
           {:this true
            :get #(-> % u/proxy->shape :points grc/points->rect :y)
            :set
            (fn [self value]
              (let [id (obj/get self "$id")]
                (cond
                  (not (sm/valid-safe-number? value))
                  (u/not-valid plugin-id :y value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :y "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :y "Cannot modify a page that is not currently active")

                  :else
                  (st/emit! (dw/update-position id
                                                {:y value}
                                                {:absolute? true})))))}

           :parent
           {:this true
            ;; not enumerable so there are no infinite loops
            :enumerable false
            :get (fn [self]
                   (let [shape (u/proxy->shape self)]
                     (when-not (cfh/root? shape)
                       (let [parent-id (:parent-id shape)]
                         (shape-proxy plugin-id (obj/get self "$file") (obj/get self "$page") parent-id)))))}

           :parentIndex
           {:this true
            :get
            (fn [self]
              (let [shape (u/proxy->shape self)]
                (if (cfh/root? shape)
                  0
                  (let [file-id (obj/get self "$file")
                        page-id (obj/get self "$page")
                        parent (u/locate-shape file-id page-id (:parent-id shape))
                        index (d/index-of (:shapes parent) id)]
                    index))))}

           :parentX
           {:this true
            :get (fn [self]
                   (let [shape (u/proxy->shape self)
                         shape-x (-> shape :points grc/points->rect :x)
                         parent-id (:parent-id shape)
                         parent (u/locate-shape (obj/get self "$file") (obj/get self "$page") parent-id)]
                     (- shape-x (:x parent))))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :parentX value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :parentX "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :parentX "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")
                      parent-id (-> self u/proxy->shape :parent-id)
                      parent (u/locate-shape (obj/get self "$file") (obj/get self "$page") parent-id)
                      parent-x (:x parent)]
                  (st/emit! (dw/update-position id
                                                {:x (+ parent-x value)}
                                                {:absolute? true})))))}

           :parentY
           {:this true
            :get (fn [self]
                   (let [shape (u/proxy->shape self)
                         shape-y (-> shape :points grc/points->rect :y)
                         parent-id (:parent-id shape)
                         parent (u/locate-shape (obj/get self "$file") (obj/get self "$page") parent-id)
                         parent-y (:y parent)]
                     (- shape-y parent-y)))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :parentY value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :parentY "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :parentY "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")
                      parent-id (-> self u/proxy->shape :parent-id)
                      parent (u/locate-shape (obj/get self "$file") (obj/get self "$page") parent-id)
                      parent-y (:y parent)]
                  (st/emit! (dw/update-position id
                                                {:y (+ parent-y value)}
                                                {:absolute? true})))))}

           :boardX
           {:this true
            :get (fn [self]
                   (let [shape (u/proxy->shape self)
                         shape-x (-> shape :points grc/points->rect :x)
                         frame-id (:parent-id shape)
                         frame (u/locate-shape (obj/get self "$file") (obj/get self "$page") frame-id)
                         frame-x (:x frame)]
                     (- shape-x frame-x)))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :frameX value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :frameX "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :frameX "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")
                      frame-id (-> self u/proxy->shape :frame-id)
                      frame (u/locate-shape (obj/get self "$file") (obj/get self "$page") frame-id)
                      frame-x (:x frame)]
                  (st/emit! (dw/update-position id
                                                {:x (+ frame-x value)}
                                                {:absolute? true})))))}

           :boardY
           {:this true
            :get (fn [self]
                   (let [shape (u/proxy->shape self)
                         shape-y (-> shape :points grc/points->rect :y)
                         frame-id (:parent-id shape)
                         frame (u/locate-shape (obj/get self "$file") (obj/get self "$page") frame-id)
                         frame-y (:y frame)]
                     (- shape-y frame-y)))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :frameY value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :frameY "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :frameY "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")
                      frame-id (-> self u/proxy->shape :frame-id)
                      frame (u/locate-shape (obj/get self "$file") (obj/get self "$page") frame-id)
                      frame-y (:y frame)]
                  (st/emit! (dw/update-position id
                                                {:y (+ frame-y value)}
                                                {:absolute? true})))))}

           :width
           {:this true
            :get #(-> % u/proxy->shape :selrect :width)}

           :height
           {:this true
            :get #(-> % u/proxy->shape :selrect :height)}

           :bounds
           {:this true
            :get #(-> % u/proxy->shape :points grc/points->rect format/format-bounds)}

           :center
           {:this true
            :get #(-> % u/proxy->shape gsh/shape->center format/format-point)}

           :rotation
           {:this true
            :get #(-> % u/proxy->shape :rotation)
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :rotation value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :rotation "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :rotation "Cannot modify a page that is not currently active")

                :else
                (let [shape (u/proxy->shape self)]
                  (st/emit! (dw/increase-rotation #{(:id shape)} value)))))}

           :flipX
           {:this true
            :get #(-> % u/proxy->shape :flip-x boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :flipX value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :flipX "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :flipX "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dw/flip-horizontal-selected #{id})))))}

           :flipY
           {:this true
            :get #(-> % u/proxy->shape :flip-y boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :flipY value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :flipY "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :flipY "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dw/flip-vertical-selected #{id})))))}

           :rotateX
           {:this true
            :get #(-> % u/proxy->shape (:rotate-x 0))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :rotateX value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :rotateX "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :rotateX "Cannot modify a page that is not currently active")

                :else
                (commit-tilt-value! self :rotate-x value)))}

           :rotateY
           {:this true
            :get #(-> % u/proxy->shape (:rotate-y 0))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :rotateY value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :rotateY "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :rotateY "Cannot modify a page that is not currently active")

                :else
                (commit-tilt-value! self :rotate-y value)))}

           :translateZ
           {:this true
            :get #(-> % u/proxy->shape (:translate-z 0))
            :set
            (fn [self value]
              (cond
                (not (sm/valid-safe-number? value))
                (u/not-valid plugin-id :translateZ value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :translateZ "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :translateZ "Cannot modify a page that is not currently active")

                :else
                (commit-tilt-value! self :translate-z value)))}

           :tiltHidden
           {:this true
            :get #(-> % u/proxy->shape gtl/tilt-hidden?)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :tiltHidden value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :tiltHidden "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :tiltHidden "Cannot modify a page that is not currently active")

                :else
                (let [id (obj/get self "$id")]
                  (st/emit! (dwsh/update-shapes [id] (if value gtl/hide-tilt gtl/show-tilt))))))}

           :backfaceHidden
           {:this true
            :get #(-> % u/proxy->shape :backface-hidden boolean)
            :set
            (fn [self value]
              (cond
                (not (boolean? value))
                (u/not-valid plugin-id :backfaceHidden value)

                (not (r/check-permission plugin-id "content:write"))
                (u/not-valid plugin-id :backfaceHidden "Plugin doesn't have 'content:write' permission")

                (not (u/page-active? page-id))
                (u/not-valid plugin-id :backfaceHidden "Cannot modify a page that is not currently active")

                :else
                (commit-tilt! self :backface-hidden value false)))}

           :tiltOrigin
           {:this true
            :get #(when-let [{:keys [x y]} (-> % u/proxy->shape :tilt-origin)]
                    #js {:x x :y y})
            :set
            (fn [self value]
              (let [x (some-> value (obj/get "x"))
                    y (some-> value (obj/get "y"))]
                (cond
                  (and (some? value) (not (and (sm/valid-safe-number? x) (sm/valid-safe-number? y))))
                  (u/not-valid plugin-id :tiltOrigin value)

                  (not (r/check-permission plugin-id "content:write"))
                  (u/not-valid plugin-id :tiltOrigin "Plugin doesn't have 'content:write' permission")

                  (not (u/page-active? page-id))
                  (u/not-valid plugin-id :tiltOrigin "Cannot modify a page that is not currently active")

                  :else
                  (let [origin (when (some? value) {:x x :y y})]
                    (commit-tilt! self :tilt-origin origin nil)))))}

           ;; Strokes and fills
           :fills
           {:this true
            :get (fn [^js self]
                   (let [fill-data (if (cfh/text-shape? data)
                                     (-> self u/proxy->shape text-props :fills)
                                     (-> self u/proxy->shape :fills))]
                     (fills/format-fills fill-data #(commit-fills! plugin-id self %))))
            :set (fn [self value] (commit-fills! plugin-id self value))}

           :strokes
           {:this true
            :get (fn [^js self]
                   (let [shape (u/proxy->shape self)]
                     (strokes/format-strokes
                      (:strokes shape)
                      #(commit-strokes! plugin-id self %1 %2)
                      {:per-side-allowed? (ctt/per-side-stroke-shape? (:type shape))
                       :not-valid (fn [code value] (u/not-valid plugin-id code value))})))
            :set (fn [self value] (commit-strokes! plugin-id self value))}

           :layoutChild
           {:this true
            :get
            (fn [self]
              (let [file-id (obj/get self "$file")
                    page-id (obj/get self "$page")
                    id (obj/get self "$id")
                    objects (u/locate-objects file-id page-id)]
                (when (ctl/any-layout-immediate-child-id? objects id)
                  (flex/layout-child-proxy plugin-id file-id page-id id))))}

           :layoutCell
           {:this true
            :get
            (fn [self]
              (let [file-id (obj/get self "$file")
                    page-id (obj/get self "$page")
                    id (obj/get self "$id")
                    objects (u/locate-objects file-id page-id)]
                (when (ctl/grid-layout-immediate-child-id? objects id)
                  (grid/layout-cell-proxy plugin-id file-id page-id id))))}

           ;; Interactions

           :interactions
           {:this true
            :get
            (fn [self]
              (let [interactions (-> self u/proxy->shape :interactions)]
                (format/format-array
                 (fn [[index interaction]]
                   (interaction-proxy plugin-id file-id page-id id interaction index))
                 (d/enumerate interactions))))}

           ;; Methods
           :resize
           (fn [width height]
             (cond
               (or (not (sm/valid-safe-number? width)) (<= width 0))
               (u/not-valid plugin-id :resize width)

               (or (not (sm/valid-safe-number? height)) (<= height 0))
               (u/not-valid plugin-id :resize height)

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :resize "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :resize "Cannot modify a page that is not currently active")

               :else
               ;; A layout container that hugs its content (or a hugging/filling
               ;; layout child) ignores explicit dimensions and snaps back, so
               ;; switch the non-fixed axes to fixed sizing first, mirroring an
               ;; interactive drag resize. The sizing change must commit before
               ;; the resize, otherwise the layout reflows the new size away.
               (let [shape   (u/locate-shape file-id page-id id)
                     objects (u/locate-objects file-id page-id)
                     layout? (or (ctl/any-layout-immediate-child? objects shape)
                                 (ctl/any-layout? shape))
                     sizing  (cond-> {}
                               (and layout? (not= (:layout-item-h-sizing shape) :fix))
                               (assoc :layout-item-h-sizing :fix)

                               (and layout? (not= (:layout-item-v-sizing shape) :fix))
                               (assoc :layout-item-v-sizing :fix))]
                 (apply st/emit!
                        (cond-> []
                          (seq sizing)
                          (conj (dwsl/update-layout #{id} sizing))

                          :always
                          (conj (dw/update-dimensions [id] :width width)
                                (dw/update-dimensions [id] :height height)))))))

           :rotate
           (fn [angle center]
             (let [center (when center {:x (obj/get center "x") :y (obj/get center "y")})]
               (cond
                 (not (sm/valid-safe-number? angle))
                 (u/not-valid plugin-id :rotate-angle angle)

                 (and (some? center) (or (not (sm/valid-safe-number? (:x center))) (not (sm/valid-safe-number? (:y center)))))
                 (u/not-valid plugin-id :rotate-center center)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :rotate "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :rotate "Cannot modify a page that is not currently active")

                 :else
                 (st/emit! (dw/increase-rotation [id] angle {:center center :delta? true})))))

           :clone
           (fn []
             (let [ret-v (atom nil)]
               (cond
                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :clone "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :clone "Cannot modify a page that is not currently active")

                 :else
                 (do (st/emit! (dws/duplicate-shapes #{id} :change-selection? false :return-ref ret-v))
                     (shape-proxy plugin-id (deref ret-v))))))

           :remove
           (fn []
             (cond
               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :remove "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :remove "Cannot modify a page that is not currently active")

               :else
               (st/emit! (dwsh/delete-shapes #{id}))))

           :waitForLayoutUpdate
           (fn [timeout]
             ;; Wait for layout work that can affect this shape.
             (let [objects (u/locate-objects file-id page-id)]
               (wrfp/wait-for-layout-update
                (wrfp/shape-wait-ids objects file-id id)
                timeout)))

           ;; Plugin data
           :getPluginData
           (fn [key]
             (cond
               (not (string? key))
               (u/not-valid plugin-id :getPluginData key)

               :else
               (let [shape (u/locate-shape file-id page-id id)]
                 (dm/get-in shape [:plugin-data (keyword "plugin" (str plugin-id)) key]))))

           :setPluginData
           (fn [key value]
             (cond
               (not (string? key))
               (u/not-valid plugin-id :setPluginData-key key)

               (and (some? value) (not (string? value)))
               (u/not-valid plugin-id :setPluginData-value value)

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :setPluginData "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :setPluginData "Cannot modify a page that is not currently active")

               :else
               (st/emit! (dp/set-plugin-data file-id :shape id page-id (keyword "plugin" (str plugin-id)) key value))))

           :getPluginDataKeys
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (apply array (keys (dm/get-in shape [:plugin-data (keyword "plugin" (str plugin-id))])))))

           :getSharedPluginData
           (fn [namespace key]
             (cond
               (not (string? namespace))
               (u/not-valid plugin-id :getSharedPluginData-namespace namespace)

               (not (string? key))
               (u/not-valid plugin-id :getSharedPluginData-key key)

               :else
               (let [shape (u/locate-shape file-id page-id id)]
                 (dm/get-in shape [:plugin-data (keyword "shared" namespace) key]))))

           :setSharedPluginData
           (fn [namespace key value]
             (cond
               (not (string? namespace))
               (u/not-valid plugin-id :setSharedPluginData-namespace namespace)

               (not (string? key))
               (u/not-valid plugin-id :setSharedPluginData-key key)

               (and (some? value) (not (string? value)))
               (u/not-valid plugin-id :setSharedPluginData-value value)

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :setSharedPluginData "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :setSharedPluginData "Cannot modify a page that is not currently active")

               :else
               (st/emit! (dp/set-plugin-data file-id :shape id page-id (keyword "shared" namespace) key value))))

           :getSharedPluginDataKeys
           (fn [namespace]
             (cond
               (not (string? namespace))
               (u/not-valid plugin-id :getSharedPluginDataKeys namespace)

               :else
               (let [shape (u/locate-shape file-id page-id id)]
                 (apply array (keys (dm/get-in shape [:plugin-data (keyword "shared" namespace)]))))))

           ;; Only for frames + groups + booleans
           :getChildren
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (and (not (cfh/frame-shape? shape))
                      (not (cfh/group-shape? shape))
                      (not (cfh/svg-raw-shape? shape))
                      (not (cfh/bool-shape? shape)))
                 (u/not-valid plugin-id :getChildren (:type shape))

                 :else
                 (let [is-reversed? (ctl/flex-layout? shape)
                       reverse-fn
                       (if (and (u/natural-child-ordering? plugin-id) is-reversed?)
                         reverse identity)]
                   (->> (u/locate-shape file-id page-id id)
                        (:shapes)
                        (reverse-fn)
                        (format/format-array #(shape-proxy plugin-id file-id page-id %)))))))

           :appendChild
           (fn [child]
             (let [shape        (u/locate-shape file-id page-id id)
                   valid-child? (shape-proxy? child)
                   child-page   (when valid-child? (obj/get child "$page"))
                   child-id     (when valid-child? (obj/get child "$id"))
                   objects      (when valid-child? (u/locate-objects file-id page-id))
                   child-shape  (when valid-child? (u/locate-shape file-id page-id child-id))
                   is-reversed? (ctl/flex-layout? shape)
                   index        (if (or (not (u/natural-child-ordering? plugin-id)) is-reversed?)
                                  0
                                  (count (:shapes shape)))]
               (cond
                 (and (not (cfh/frame-shape? shape))
                      (not (cfh/group-shape? shape))
                      (not (cfh/svg-raw-shape? shape))
                      (not (cfh/bool-shape? shape)))
                 (u/not-valid plugin-id :appendChild (:type shape))

                 (not valid-child?)
                 (u/not-valid plugin-id :appendChild-child child)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :appendChild "Plugin doesn't have 'content:write' permission")

                 (or (not (u/page-active? page-id))
                     (not (u/page-active? child-page)))
                 (u/not-valid plugin-id :appendChild "Cannot modify a page that is not currently active")

                 (u/changes-component-copy-structure? objects shape child-shape)
                 (u/not-valid plugin-id :appendChild "Cannot change the structure of a component copy")

                 (u/non-main-into-variant-container? shape child)
                 (u/not-valid plugin-id :appendChild "Only main instances can be added to a variant container")

                 :else
                 (st/emit!
                  (dwsh/relocate-shapes #{child-id} id index)
                  (se/event plugin-id (if (ctl/any-layout? shape) "add-layout-element" "add-element")
                            :type (:type child-shape)
                            :parent-type (:type shape))))))

           :insertChild
           (fn [index child]
             (let [shape        (u/locate-shape file-id page-id id)
                   valid-child? (shape-proxy? child)
                   child-page   (when valid-child? (obj/get child "$page"))
                   child-id     (when valid-child? (obj/get child "$id"))
                   objects      (when valid-child? (u/locate-objects file-id page-id))
                   child-shape  (when valid-child? (u/locate-shape file-id page-id child-id))
                   is-reversed? (ctl/flex-layout? shape)
                   index        (if (or (not (u/natural-child-ordering? plugin-id)) is-reversed?)
                                  (- (count (:shapes shape)) index)
                                  index)]
               (cond
                 (and (not (cfh/frame-shape? shape))
                      (not (cfh/group-shape? shape))
                      (not (cfh/svg-raw-shape? shape))
                      (not (cfh/bool-shape? shape)))
                 (u/not-valid plugin-id :insertChild (:type shape))

                 (not valid-child?)
                 (u/not-valid plugin-id :insertChild-child child)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :insertChild "Plugin doesn't have 'content:write' permission")

                 (or (not (u/page-active? page-id))
                     (not (u/page-active? child-page)))
                 (u/not-valid plugin-id :insertChild "Cannot modify a page that is not currently active")

                 (u/changes-component-copy-structure? objects shape child-shape)
                 (u/not-valid plugin-id :insertChild "Cannot change the structure of a component copy")

                 (u/non-main-into-variant-container? shape child)
                 (u/not-valid plugin-id :insertChild "Only main instances can be added to a variant container")

                 :else
                 (st/emit!
                  (dwsh/relocate-shapes #{child-id} id index)
                  (se/event plugin-id (if (ctl/any-layout? shape) "add-layout-element" "add-element")
                            :type (:type child-shape)
                            :parent-type (:type shape))))))

           ;; Only for frames
           :addFlexLayout
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/frame-shape? shape))
                 (u/not-valid plugin-id :addFlexLayout (:type shape))

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :addFlexLayout "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :addFlexLayout "Cannot modify a page that is not currently active")

                 :else
                 (do (st/emit!
                      (dwsl/create-layout-from-id id :flex :from-frame? true :calculate-params? false)
                      (se/event plugin-id "create-shape-layout" :layout "flex"))
                     (flex/flex-layout-proxy plugin-id file-id page-id id)))))

           :addGridLayout
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/frame-shape? shape))
                 (u/not-valid plugin-id :addGridLayout (:type shape))

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :addGridLayout "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :addGridLayout "Cannot modify a page that is not currently active")

                 :else
                 (do (st/emit!
                      (dwsl/create-layout-from-id id :grid :from-frame? true :calculate-params? false)
                      (se/event plugin-id "create-shape-layout" :layout "grid"))
                     (grid/grid-layout-proxy plugin-id file-id page-id id)))))

           ;; Make masks for groups
           :makeMask
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/group-shape? shape))
                 (u/not-valid plugin-id :makeMask (:type shape))

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :makeMask "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :makeMask "Cannot modify a page that is not currently active")

                 :else
                 (st/emit!
                  (dwg/mask-group #{id})
                  (se/event plugin-id "create-shape" :type "mask")))))

           :removeMask
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/mask-shape? shape))
                 (u/not-valid plugin-id :removeMask (:type shape))

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :removeMask "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :removeMask "Cannot modify a page that is not currently active")

                 :else
                 (st/emit! (dwg/unmask-group #{id})))))

           :isMask
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (boolean (cfh/mask-shape? shape))))

           ;; Only for path and bool shapes
           :toD
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (and (not (cfh/path-shape? shape)) (not (cfh/bool-shape? shape)))
                 (u/not-valid plugin-id :toD (:type shape))

                 :else
                 (.toString (:content shape)))))

           ;; Only for paths: offset lines of it (see `gol/lines`)
           :makeOffsetLines
           (fn [value]
             (let [shape    (u/locate-shape file-id page-id id)
                   settings (offset-lines-settings value)]
               (cond
                 (not (cfh/path-shape? shape))
                 (u/not-valid plugin-id :makeOffsetLines (:type shape))

                 (ctk/in-component-copy? shape)
                 (u/not-valid plugin-id :makeOffsetLines "A layer of a copy of a component cannot make offset lines")

                 (nil? settings)
                 (u/not-valid plugin-id :makeOffsetLines value)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :makeOffsetLines "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :makeOffsetLines "Cannot modify a page that is not currently active")

                 :else
                 (let [group-id (uuid/next)]
                   (st/emit! (dwol/make-offset-lines id group-id settings false))
                   (shape-proxy plugin-id file-id page-id group-id)))))

           ;; Text shapes
           :getRange
           (fn [start end]
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/text-shape? shape))
                 (u/not-valid plugin-id :getRange-shape "shape is not text")

                 (or (not (sm/valid-safe-int? start)) (< start 0) (> start end))
                 (u/not-valid plugin-id :getRange-start start)

                 (not (sm/valid-safe-int? end))
                 (u/not-valid plugin-id :getRange-end end)

                 :else
                 ;; Clamp the end to the actual character count so an
                 ;; out-of-bounds range yields the trailing text instead of
                 ;; reading past the content.
                 (let [end (min end (count (txt/content->text (:content shape))))]
                   (text/text-range-proxy plugin-id file-id page-id id start end)))))

           :applyTypography
           (fn [typography]
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (lib-typography-proxy? typography))
                 (u/not-valid plugin-id :applyTypography-typography typography)

                 (not (cfh/text-shape? shape))
                 (u/not-valid plugin-id :applyTypography-shape (:type shape))

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :applyTypography "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :applyTypography "Cannot modify a page that is not currently active")

                 :else
                 (let [typography (u/proxy->library-typography typography)]
                   (st/emit! (dwt/apply-typography #{id} typography file-id))))))

           ;; Change index method
           :setParentIndex
           (fn [index]
             (let [objects (u/locate-objects file-id page-id)
                   shape   (get objects id)]
               (cond
                 (not (sm/valid-safe-int? index))
                 (u/not-valid plugin-id :setParentIndex index)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :setParentIndex "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :setParentIndex "Cannot modify a page that is not currently active")

                 (u/inside-component-copy? objects shape)
                 (u/not-valid plugin-id :setParentIndex "Cannot change the structure of a component copy")

                 :else
                 (st/emit! (dw/set-shape-index file-id page-id id index)))))

           :bringForward
           (fn []
             (st/emit! (dw/vertical-order-selected (z-order-location plugin-id file-id page-id id :up) [id])))

           :sendBackward
           (fn []
             (st/emit! (dw/vertical-order-selected (z-order-location plugin-id file-id page-id id :down) [id])))

           :bringToFront
           (fn []
             (st/emit! (dw/vertical-order-selected (z-order-location plugin-id file-id page-id id :top) [id])))

           :sendToBack
           (fn []
             (st/emit! (dw/vertical-order-selected (z-order-location plugin-id file-id page-id id :bottom) [id])))

           ;; COMPONENTS
           :isComponentInstance
           (fn []
             (let [shape (u/locate-shape file-id page-id id)
                   objects (u/locate-objects file-id page-id)]
               (ctn/in-any-component? objects shape)))

           :isComponentMainInstance
           (fn []
             (let [shape (u/locate-shape file-id page-id id)
                   objects (u/locate-objects file-id page-id)]
               (ctn/inside-component-main? objects shape)))

           :isComponentCopyInstance
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (ctk/in-component-copy? shape)))

           :isComponentRoot
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (ctk/instance-root? shape)))

           :isComponentHead
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (ctk/instance-head? shape)))

           :componentRefShape
           (fn []
             (let [objects (u/locate-objects file-id page-id)
                   shape (u/locate-shape file-id page-id id)]
               (when (ctn/in-any-component? objects shape)
                 (let [[root component] (u/locate-component objects shape)
                       component-page-id (:main-instance-page component)
                       component-file (u/locate-file (:component-file root))
                       ref-shape (ctf/get-ref-shape (:data component-file) component shape)]
                   (when (and (not (:deleted component)) (some? ref-shape) (some? component-file))
                     (shape-proxy plugin-id (:id component-file) component-page-id (:id ref-shape)))))))

           :componentRoot
           (fn []
             (let [objects (u/locate-objects file-id page-id)
                   shape (u/locate-shape file-id page-id id)]
               (when (ctn/in-any-component? objects shape)
                 (let [[root component] (u/locate-component objects shape)]
                   (shape-proxy plugin-id (:component-file root) (:main-instance-page component) (:id root))))))

           :componentHead
           (fn []
             (let [objects (u/locate-objects file-id page-id)
                   shape (u/locate-shape file-id page-id id)]
               (when (ctn/in-any-component? objects shape)
                 (let [head (ctn/get-head-shape (u/locate-objects file-id page-id) shape)]
                   (shape-proxy plugin-id file-id page-id (:id head))))))

           :component
           (fn []
             (let [objects (u/locate-objects file-id page-id)
                   shape (u/locate-shape file-id page-id id)]
               (when (ctn/in-any-component? objects shape)
                 (when-let [[head component] (u/locate-head-component objects shape)]
                   (lib-component-proxy plugin-id (:component-file head) (:id component))))))

           :detach
           (fn []
             (cond
               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :detach "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :detach "Cannot modify a page that is not currently active")

               :else
               (st/emit! (dwl/detach-component id))))

           :swapComponent
           (fn [component]
             (let [shape            (u/locate-shape file-id page-id id)
                   objects          (u/locate-objects file-id page-id)
                   valid-component? (obj/type-of? component "LibraryComponentProxy")
                   target-file      (when valid-component? (obj/get component "$file"))
                   target-id        (when valid-component? (obj/get component "$id"))
                   target-data      (some-> (u/locate-file target-file) :data)]
               (cond
                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :swapComponent "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :swapComponent "Cannot modify a page that is not currently active")

                 (not valid-component?)
                 (u/not-valid plugin-id :swapComponent "Component not valid")

                 (not (ctk/in-component-copy? shape))
                 (u/not-valid plugin-id :swapComponent "The shape is not a component copy instance")

                 (dwl/component-swap-nesting-loop? objects shape target-data target-id)
                 (u/not-valid plugin-id :swapComponent "The swap would create a component nesting loop")

                 :else
                 (st/emit! (dwl/component-swap shape
                                               target-file
                                               target-id
                                               true)))))

           :updateMain
           (fn []
             (let [shape     (u/locate-shape file-id page-id id)
                   objects   (u/locate-objects file-id page-id)
                   component (when (:component-id shape)
                               (u/locate-library-component (:component-file shape) (:component-id shape)))]
               (cond
                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :updateMain "Plugin doesn't have 'content:write' permission")

                 (not (r/check-permission plugin-id "library:write"))
                 (u/not-valid plugin-id :updateMain "Plugin doesn't have 'library:write' permission")

                 (not= file-id (:current-file-id @st/state))
                 (u/not-valid plugin-id :updateMain "Can only update a component from a copy in the current file")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :updateMain "Cannot modify a page that is not currently active")

                 (not (and (ctk/instance-head? shape) (ctk/in-component-copy? shape)))
                 (u/not-valid plugin-id :updateMain "The shape is not a component copy head")

                 (u/inside-component-copy? objects shape)
                 (u/not-valid plugin-id :updateMain "Cannot update the main from a shape inside another component copy")

                 (or (nil? component) (:deleted component))
                 (u/not-valid plugin-id :updateMain "The main component does not exist or is deleted")

                 :else
                 (st/emit! (-> (dwl/update-component-sync id (:component-file shape))
                               (se/add-event plugin-id))))))

           :resetOverrides
           (fn []
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :resetOverrides "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :resetOverrides "Cannot modify a page that is not currently active")

                 (not (ctk/in-component-copy? shape))
                 (u/not-valid plugin-id :resetOverrides "The shape is not a component copy instance")

                 :else
                 (st/emit! (dwl/reset-component id)))))

           ;; Export
           :export
           (fn [value]
             (let [value (parser/parse-export value)]
               (cond
                 (not (sm/validate ctse/schema:export value))
                 (u/not-valid plugin-id :export value)

                 (not (r/check-permission plugin-id "content:read"))
                 (u/not-valid plugin-id :export "Plugin doesn't have 'content:read' permission")

                 :else
                 (let [export-type (:type value :png)
                       wasm-enabled? (features/active-feature? @st/state "render-wasm/v1")]
                   (if (and wasm-enabled?
                            (contains? #{:jpeg :webp :png :pdf :svg} export-type))
                     ;; Render in the browser with render-wasm.
                     (let [export {:file-id   file-id
                                   :page-id   page-id
                                   :object-id id
                                   :type      export-type
                                   :scale     (:scale value 1)}
                           uri (case export-type
                                 :pdf (wasm.exports/export-pdf-uri export)
                                 :svg (wasm.exports/export-svg-uri export)
                                 (wasm.exports/export-image-uri export))]
                       (js/Promise.
                        (fn [resolve reject]
                          (->> (http/send!
                                {:method :get
                                 :uri uri
                                 :response-type :blob
                                 :omit-default-headers true})
                               (rx/map :body)
                               (rx/mapcat #(.arrayBuffer %))
                               (rx/map #(js/Uint8Array. %))
                               (rx/tap #(st/emit! (se/event plugin-id "export-shapes" :method "wasm")))
                               (rx/subs! resolve reject)))))

                     ;; Render via the exporter service.
                     (let [shape (u/locate-shape file-id page-id id)
                           payload
                           {:cmd :export-shapes
                            :profile-id (:profile-id @st/state)
                            :wait true
                            :is-wasm wasm-enabled?
                            :exports [(de/normalize-export {:file-id   file-id
                                                            :page-id   page-id
                                                            :object-id id
                                                            :name      (:name shape)
                                                            :type      export-type
                                                            :suffix    (:suffix value "")
                                                            :scale     (:scale value 1)})]}]
                       (js/Promise.
                        (fn [resolve reject]
                          ;; Exporter reads persisted file state; flush first
                          ;; so the export is not stale. Browser WASM above
                          ;; renders from local state and needs no flush.
                          (st/emit! ::dwp/force-persist)
                          (->> (rx/concat
                                (->> (dwp/wait-persisted 5000)
                                     (rx/ignore))
                                (rp/cmd! :export payload))
                               (rx/mapcat (fn [{:keys [uri]}]
                                            (->> (http/send! {:method :get
                                                              :uri uri
                                                              :response-type :blob
                                                              :omit-default-headers true})
                                                 (rx/map :body))))
                               (rx/mapcat #(.arrayBuffer %))
                               (rx/map #(js/Uint8Array. %))
                               (rx/tap #(st/emit! (se/event plugin-id "export-shapes" :method "exporter")))
                               (rx/subs! resolve reject))))))))))

           ;; Interactions
           :addInteraction
           (fn [trigger action delay]
             (let [shape       (u/locate-shape file-id page-id id)
                   event-type  (parser/parse-keyword trigger)
                   interaction (when (ctsi/valid-event-type-for-shape? shape event-type)
                                 (-> ctsi/default-interaction
                                     (ctsi/set-event-type event-type shape)
                                     (d/patch-object (parser/parse-action action))
                                     (cond-> (some? delay) (assoc :delay delay))))]
               (cond
                 (not (valid-interaction-action? file-id page-id shape action interaction))
                 (u/not-valid plugin-id :addInteraction interaction)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :addInteraction "Plugin doesn't have 'content:write' permission")

                 :else
                 (let [index (-> (u/locate-shape file-id page-id id) (:interactions [])  count)]
                   (st/emit!
                    (dwi/add-interaction page-id id interaction)
                    (se/event plugin-id "add-interaction"))
                   (interaction-proxy plugin-id file-id page-id id interaction index)))))

           :removeInteraction
           (fn [interaction]
             (cond
               (not (interaction-proxy? interaction))
               (u/not-valid plugin-id :removeInteraction interaction)

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :removeInteraction "Plugin doesn't have 'content:write' permission")

               (not= id (obj/get interaction "$shape"))
               (u/not-valid plugin-id :removeInteraction "The interaction doesn't belong to this shape")

               :else
               (st/emit!
                (dwi/remove-interaction {:id id} (obj/get interaction "$index"))
                (se/event plugin-id "remove-interaction"))))

           ;; Motion
           :addTimeline
           (fn [options]
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (cfh/root-frame? shape))
                 (u/not-valid plugin-id :addTimeline "Only a board at the top of the page has an animation")

                 (and (some? options) (not (object? options)))
                 (u/not-valid plugin-id :addTimeline options)

                 :else
                 (motion/add-timeline! plugin-id file-id page-id id options))))

           ;; Ruler guides
           :addRulerGuide
           (fn [orientation value]
             (let [shape (u/locate-shape file-id page-id id)]
               (cond
                 (not (sm/valid-safe-number? value))
                 (u/not-valid plugin-id :addRulerGuide "Value not a safe number")

                 (not (contains? #{"vertical" "horizontal"} orientation))
                 (u/not-valid plugin-id :addRulerGuide "Orientation should be either 'vertical' or 'horizontal'")

                 (not (cfh/frame-shape? shape))
                 (u/not-valid plugin-id :addRulerGuide "The shape is not a board")

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :addRulerGuide "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :addRulerGuide "Cannot modify a page that is not currently active")

                 :else
                 (let [ruler-id  (uuid/next)
                       axis      (parser/orientation->axis orientation)
                       objects   (u/locate-objects file-id page-id)
                       frame     (get objects id)
                       board-pos (get frame axis)
                       position  (+ board-pos value)]
                   (st/emit!
                    (-> (dwgu/update-guides
                         {:id       ruler-id
                          :axis     axis
                          :position position
                          :frame-id id})
                        (se/add-event plugin-id)))
                   (rg/ruler-guide-proxy plugin-id file-id page-id ruler-id)))))

           :removeRulerGuide
           (fn [value]
             (cond
               (not (rg/ruler-guide-proxy? value))
               (u/not-valid plugin-id :removeRulerGuide "Guide not provided")

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :removeRulerGuide "Plugin doesn't have 'content:write' permission")

               (not (u/page-active? page-id))
               (u/not-valid plugin-id :removeRulerGuide "Cannot modify a page that is not currently active")

               :else
               (let [guide (u/proxy->ruler-guide value)]
                 (st/emit! (-> (dwgu/remove-guide guide)
                               (se/add-event plugin-id))))))

           :tokens
           {:this true
            :get
            (fn [_]
              (let [applied-tokens
                    (-> (u/locate-shape file-id page-id id)
                        (get :applied-tokens)
                        (applied-tokens-plugin->applied-tokens))]
                (reduce
                 (fn [acc [prop name]]
                   (obj/set! acc (json/write-camel-key prop) name))
                 #js {}
                 applied-tokens)))}

           :applyToken
           {:enumerable false
            :schema [:tuple
                     [:fn token-proxy?]
                     [:maybe [::sm/set [:and ::sm/keyword [:fn token-attr?]]]]]
            :fn (fn [token attrs]
                  (let [set-id   (obj/get token "$set-id")
                        token-id (obj/get token "$id")
                        token    (u/locate-token file-id set-id token-id)
                        kw-attrs (expand-token-attrs attrs)]
                    (cond
                      (not (r/check-permission plugin-id "content:write"))
                      (u/not-valid plugin-id :applyToken "Plugin doesn't have 'content:write' permission")

                      (nil? token)
                      (u/not-valid plugin-id :applyToken token-id)

                      (contains? ctt/motion-token-types (:type token))
                      (u/not-valid plugin-id :applyToken "A duration, cubicBezier or spring token applies to no shape: the settings of animations bind it")

                      (not (valid-token-resolution? file-id set-id token-id))
                      (u/not-valid plugin-id :applyToken (:value token))

                      (some #(not (token-attr? %)) kw-attrs)
                      (u/not-valid plugin-id :applyToken attrs)

                      ;; The uniform `strokeWidth` alias is exempt: it expands
                      ;; to a uniform width on every side.
                      (per-side-stroke-attrs-restricted? file-id page-id [id] attrs)
                      (u/not-valid plugin-id :applyToken per-side-stroke-widths-message)

                      :else
                      (st/emit!
                       (-> (dwta/toggle-token {:token token
                                               :attrs kw-attrs
                                               :shape-ids [id]
                                               :expand-with-children false})
                           (se/add-event plugin-id))))))}

           :isVariantHead
           (fn []
             (let [shape     (u/locate-shape file-id page-id id)
                   component (u/locate-library-component file-id (:component-id shape))]
               (and (ctk/instance-head? shape) (ctk/is-variant? component))))

           :isVariantContainer
           (fn []
             (let [shape     (u/locate-shape file-id page-id id)]
               (ctk/is-variant-container? shape)))

           :switchVariant
           (fn [pos value]
             (cond
               (not (u/page-active? page-id))
               (u/not-valid plugin-id :switchVariant "Cannot modify a page that is not currently active")

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :switchVariant "Plugin doesn't have 'content:write' permission")

               (not (nat-int? pos))
               (u/not-valid plugin-id :pos pos)

               (not (string? value))
               (u/not-valid plugin-id :value value)

               :else
               (let [shape (u/locate-shape file-id page-id id)]
                 (if (dwv/valid-variant-switch? @st/state shape pos value)
                   (st/emit! (-> (dwv/variants-switch {:shapes [shape] :pos pos :val value})
                                 (se/add-event plugin-id)))
                   (u/not-valid plugin-id :switchVariant "Shape, property, or value is not valid")))))

           :combineAsVariants
           (fn [ids]
             (cond
               (or (not (seq ids)) (not (every? uuid/parse* ids)))
               (u/not-valid plugin-id :ids ids)

               (not (r/check-permission plugin-id "content:write"))
               (u/not-valid plugin-id :combineAsVariants "Plugin doesn't have 'content:write' permission")

               :else
               (let [;; Keep the input order (head shape first): it determines
                     ;; the order of the resulting variant components (see
                     ;; combine-as-variants)
                     ids
                     (into [id]
                           (comp (keep uuid/parse*)
                                 (remove #{id})
                                 (distinct))
                           ids)

                     valid? (dwv/valid-components-for-variants? @st/state page-id ids)]

                 (if valid?
                   (let [variant-id (uuid/next)]
                     (st/emit! (-> (dwv/combine-as-variants
                                    ids
                                    {:trigger "plugin:combine-as-variants" :variant-id variant-id})
                                   (se/add-event plugin-id)))
                     (shape-proxy plugin-id file-id page-id variant-id))

                   (u/not-valid plugin-id :ids "One of the components is not on the same page or is already a variant"))))))

         (cond-> (or (cfh/frame-shape? data) (cfh/group-shape? data) (cfh/svg-raw-shape? data) (cfh/bool-shape? data))
           (crc/add-properties!
            {:this true
             :name "children"
             :enumerable false
             :get
             (fn [^js self]
               (.getChildren self))

             :set
             (fn [^js self children]
               (let [valid-children? (every? shape-proxy? children)
                     shape           (u/proxy->shape self)
                     file-id         (obj/get self "$file")
                     page-id         (obj/get self "$page")
                     reverse-fn      (if (u/natural-child-ordering? plugin-id) reverse identity)
                     ids             (when valid-children?
                                       (->> children reverse-fn (map #(obj/get % "$id"))))]
                 (cond
                   (not (r/check-permission plugin-id "content:write"))
                   (u/not-valid plugin-id :children "Plugin doesn't have 'content:write' permission")

                   (not (u/page-active? page-id))
                   (u/not-valid plugin-id :children "Cannot modify a page that is not currently active")

                   (not valid-children?)
                   (u/not-valid plugin-id :children "Every children needs to be shape proxies")

                   (u/component-copy-container? shape)
                   (u/not-valid plugin-id :children "Cannot change the structure of a component copy")

                   (not= (set ids) (set (:shapes shape)))
                   (u/not-valid plugin-id :children "Not all children are present in the input")

                   :else
                   (st/emit! (dw/reorder-children file-id page-id (:id shape) ids)))))}))

         (cond-> (or (cfh/frame-shape? data) (cfh/group-shape? data))
           (crc/add-properties!
            {:name "preserve3d"
             :get
             (fn [self]
               (-> self u/proxy->shape :preserve-depth true?))

             :set
             (fn [self value]
               (cond
                 (not (boolean? value))
                 (u/not-valid plugin-id :preserve3d value)

                 (not (r/check-permission plugin-id "content:write"))
                 (u/not-valid plugin-id :preserve3d "Plugin doesn't have 'content:write' permission")

                 (not (u/page-active? page-id))
                 (u/not-valid plugin-id :preserve3d "Cannot modify a page that is not currently active")

                 :else
                 (commit-tilt! self :preserve-depth (when value true) nil)))}

            {:name "flattenedBy"
             :get
             (fn [self]
               (->> self u/proxy->shape gtl/flatteners (map name) (apply array)))}))

         (cond-> (cfh/group-shape? data)
           (crc/add-properties!
            {:name "maskMode"
             :get
             (fn [self]
               (let [shape (u/proxy->shape self)]
                 (when (cfh/mask-shape? shape)
                   (d/name (cts/mask-mode shape)))))

             :set
             (fn [self value]
               (let [shape (u/proxy->shape self)
                     mode  (when (string? value) (keyword value))]
                 (cond
                   (not (cfh/mask-shape? shape))
                   (u/not-valid plugin-id :maskMode "The group is not a mask")

                   (not (contains? cts/mask-modes mode))
                   (u/not-valid plugin-id :maskMode value)

                   (not (r/check-permission plugin-id "content:write"))
                   (u/not-valid plugin-id :maskMode "Plugin doesn't have 'content:write' permission")

                   (not (u/page-active? page-id))
                   (u/not-valid plugin-id :maskMode "Cannot modify a page that is not currently active")

                   :else
                   (st/emit! (dwg/set-mask-mode (:id shape) mode)))))}

            ;; how its offset lines are made from their source (see
            ;; `gol/lines`); setting them makes them again, setting
            ;; null removes them
            {:name "offsetLines"
             :get
             (fn [self]
               (let [shape  (u/proxy->shape self)
                     spec   (some->> shape :offset-lines (merge gol/defaults))
                     source (:source (gol/layers-of (u/locate-objects file-id page-id) shape))]
                 (when (some? spec)
                   #js {:source (some->> source (shape-proxy plugin-id file-id page-id))
                        :count (:count spec)
                        :spacing (:spacing spec)
                        :width (:width spec)
                        :innerColor (:inner-color spec)
                        :innerOpacity (:inner-opacity spec)
                        :outerColor (:outer-color spec)
                        :outerOpacity (:outer-opacity spec)
                        :stripeEvery (:stripe-every spec)
                        :stripeDim (:stripe-dim spec 0)
                        :accents (apply array
                                        (map (fn [{:keys [line color opacity width]}]
                                               (cond-> #js {:line line :color color}
                                                 (some? opacity) (doto (obj/set! "opacity" opacity))
                                                 (some? width)   (doto (obj/set! "width" width))))
                                             (:accents spec)))})))

             :set
             (fn [self value]
               (let [shape    (u/proxy->shape self)
                     settings (when (some? value) (offset-lines-settings value))]
                 (cond
                   (nil? (:offset-lines shape))
                   (u/not-valid plugin-id :offsetLines "The group holds no offset lines")

                   (ctk/in-component-copy? shape)
                   (u/not-valid plugin-id :offsetLines "A copy of a component takes its offset lines from its main")

                   (not (r/check-permission plugin-id "content:write"))
                   (u/not-valid plugin-id :offsetLines "Plugin doesn't have 'content:write' permission")

                   (not (u/page-active? page-id))
                   (u/not-valid plugin-id :offsetLines "Cannot modify a page that is not currently active")

                   ;; the lines go, their source shows again
                   (nil? value)
                   (st/emit! (dwol/remove-offset-lines (:id shape)))

                   (nil? (gol/layers-of (u/locate-objects file-id page-id) shape))
                   (u/not-valid plugin-id :offsetLines "The path the lines are made from is gone")

                   (nil? settings)
                   (u/not-valid plugin-id :offsetLines value)

                   :else
                   (st/emit! (dwol/set-offset-lines (:id shape) settings)))))}))

         (cond-> (cfh/frame-shape? data)
           (-> (crc/add-properties!
                {:name "clipContent"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :show-content not))

                 :set
                 (fn [_ value]
                   (cond
                     (not (boolean? value))
                     (u/not-valid plugin-id :clipContent value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :clipContent "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :clipContent "Cannot modify a page that is not currently active")

                     :else
                     (st/emit! (dwsh/update-shapes [id] #(assoc % :show-content (not value))))))}

                {:name "scrollOverflow"
                 :get
                 (fn [self]
                   (if-let [value (-> self u/proxy->shape :scroll-overflow)]
                     (name value)
                     "none"))

                 :set
                 (fn [self value]
                   (cond
                     (not (contains? #{"none" "vertical" "horizontal" "both"} value))
                     (u/not-valid plugin-id :scrollOverflow value)

                     (and (contains? #{"horizontal" "both"} value)
                          (cfh/root-frame? (u/proxy->shape self)))
                     (u/not-valid plugin-id :scrollOverflow "A board at the top of a page scrolls vertically only")

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :scrollOverflow "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :scrollOverflow "Cannot modify a page that is not currently active")

                     :else
                     (st/emit! (dwi/set-scroll-overflow id (when (not= value "none") (keyword value))))))}

                {:name "perspective"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :perspective))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value)
                              (and (sm/valid-safe-number? value)
                                   (<= gtl/min-perspective value gtl/max-perspective))))
                     (u/not-valid plugin-id :perspective value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :perspective "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :perspective "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :perspective value nil)))}

                {:name "perspectiveX"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :perspective-x))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :perspectiveX value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :perspectiveX "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :perspectiveX "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :perspective-x value nil)))}

                {:name "perspectiveY"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :perspective-y))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :perspectiveY value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :perspectiveY "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :perspectiveY "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :perspective-y value nil)))}

                {:name "cameraX"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-x) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraX value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraX "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraX "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-x (or value 0) 0)))}

                {:name "cameraY"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-y) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraY value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraY "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraY "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-y (or value 0) 0)))}

                {:name "cameraZ"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-z) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraZ value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraZ "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraZ "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-z (or value 0) 0)))}

                {:name "cameraPan"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-pan) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraPan value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraPan "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraPan "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-pan (or value 0) 0)))}

                {:name "cameraTilt"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-tilt) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraTilt value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraTilt "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraTilt "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-tilt (or value 0) 0)))}

                {:name "cameraRoll"
                 :get
                 (fn [self]
                   (or (-> self u/proxy->shape :camera-roll) 0))

                 :set
                 (fn [self value]
                   (cond
                     (not (or (nil? value) (sm/valid-safe-number? value)))
                     (u/not-valid plugin-id :cameraRoll value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :cameraRoll "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :cameraRoll "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :camera-roll (or value 0) 0)))}

                {:name "orthographic"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :orthographic true?))

                 :set
                 (fn [self value]
                   (cond
                     (not (boolean? value))
                     (u/not-valid plugin-id :orthographic value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :orthographic "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :orthographic "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :orthographic (when value true) nil)))}

                ;; the light of its layers in 3D and their depth cues (see
                ;; `gtl/scene-effects`)
                {:name "light"
                 :get
                 (fn [self]
                   (some-> self u/proxy->shape :light clj->js))

                 :set
                 (fn [self value]
                   (let [light (when (some? value)
                                 (as-> (merge gtl/default-light
                                              (-> (js->clj value :keywordize-keys true)
                                                  (select-keys [:angle :height :ambient :shadows])))
                                       light
                                   (cond-> light (not (true? (:shadows light))) (dissoc :shadows))))]
                     (cond
                       (not (or (nil? value) (and (object? value) (sm/validate cts/schema:light light))))
                       (u/not-valid plugin-id :light value)

                       (not (r/check-permission plugin-id "content:write"))
                       (u/not-valid plugin-id :light "Plugin doesn't have 'content:write' permission")

                       (not (u/page-active? page-id))
                       (u/not-valid plugin-id :light "Cannot modify a page that is not currently active")

                       ;; the shadows it casts turn with it, in the same
                       ;; undo step (see `dwa/watch-cast-shadows`)
                       :else
                       (commit-tilt! self :light light nil))))}

                {:name "depthFade"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape (:depth-fade 0)))

                 :set
                 (fn [self value]
                   (cond
                     (not (and (sm/valid-safe-number? value) (<= 0 value 1)))
                     (u/not-valid plugin-id :depthFade value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :depthFade "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :depthFade "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :depth-fade value 0)))}

                {:name "depthBlur"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape (:depth-blur 0)))

                 :set
                 (fn [self value]
                   (cond
                     (not (and (sm/valid-safe-number? value) (<= 0 value 100)))
                     (u/not-valid plugin-id :depthBlur value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :depthBlur "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :depthBlur "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :depth-blur value 0)))}

                {:name "depthFocus"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape (:depth-focus 0)))

                 :set
                 (fn [self value]
                   (cond
                     (not (sm/valid-safe-number? value))
                     (u/not-valid plugin-id :depthFocus value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :depthFocus "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :depthFocus "Cannot modify a page that is not currently active")

                     :else
                     (commit-tilt! self :depth-focus value 0)))}

                {:name "showInViewMode"
                 :get
                 (fn [self]
                   (-> self u/proxy->shape :hide-in-viewer not))
                 :set
                 (fn [_ value]
                   (cond
                     (not (boolean? value))
                     (u/not-valid plugin-id :showInViewMode value)

                     (not (r/check-permission plugin-id "content:write"))
                     (u/not-valid plugin-id :showInViewMode "Plugin doesn't have 'content:write' permission")

                     (not (u/page-active? page-id))
                     (u/not-valid plugin-id :showInViewMode "Cannot modify a page that is not currently active")

                     :else
                     (st/emit! (dwsh/update-shapes [id] #(assoc % :hide-in-viewer (not value))))))}

                {:name "grid"
                 :get
                 (fn [self]
                   (let [layout (-> self u/proxy->shape :layout)
                         file-id (obj/get self "$file")
                         page-id (obj/get self "$page")
                         id (obj/get self "$id")]
                     (when (= :grid layout)
                       (grid/grid-layout-proxy plugin-id file-id page-id id))))}

                {:name "flex"
                 :get
                 (fn [self]
                   (let [layout (-> self u/proxy->shape :layout)
                         file-id (obj/get self "$file")
                         page-id (obj/get self "$page")
                         id (obj/get self "$id")]
                     (when (= :flex layout)
                       (flex/flex-layout-proxy plugin-id file-id page-id id))))}

                {:name "guides"
                 :get #(-> % u/proxy->shape :grids format/format-frame-guides)
                 :set (fn [self value]
                        (let [id (obj/get self "$id")
                              value (parser/parse-frame-guides value)]
                          (cond
                            (not (sm/validate [:vector ctg/schema:grid] value))
                            (u/not-valid plugin-id :guides value)

                            (not (r/check-permission plugin-id "content:write"))
                            (u/not-valid plugin-id :guides "Plugin doesn't have 'content:write' permission")

                            (not (u/page-active? page-id))
                            (u/not-valid plugin-id :guides "Cannot modify a page that is not currently active")

                            :else
                            (st/emit! (dwsh/update-shapes [id] #(assoc % :grids value))))))}

                ;; not enumerable, as `parent` and `children`: the timeline
                ;; leads back to the board, and serializing it would never end
                {:name "timeline"
                 :enumerable false
                 :get
                 (fn [_]
                   (when (contains? (:timelines (u/locate-page file-id page-id)) id)
                     (motion/timeline-proxy plugin-id file-id page-id id)))}

                {:name "animatedCopies"
                 :enumerable false
                 :get
                 (fn [_]
                   (motion/animated-copies plugin-id file-id page-id id))}

                {:name "rulerGuides"
                 :get
                 (fn [_]
                   (let [guides (-> (u/locate-page file-id page-id) :guides)]
                     (->> guides
                          (vals)
                          (filter #(= id (:frame-id %)))
                          (format/format-array #(rg/ruler-guide-proxy plugin-id file-id page-id (:id %))))))}

                {:name "horizontalSizing"
                 :get #(-> % u/proxy->shape :layout-item-h-sizing (d/nilv :fix) d/name)
                 :set
                 (fn [self value]
                   (let [id (obj/get self "$id")
                         value (keyword value)]
                     (cond
                       (not (contains? #{:fix :auto} value))
                       (u/not-valid plugin-id :horizontalSizing value)

                       (not (r/check-permission plugin-id "content:write"))
                       (u/not-valid plugin-id :horizontalSizing "Plugin doesn't have 'content:write' permission")

                       (not (u/page-active? page-id))
                       (u/not-valid plugin-id :horizontalSizing "Cannot modify a page that is not currently active")

                       :else
                       (st/emit! (dwsl/update-layout #{id} {:layout-item-h-sizing value})))))}

                {:name "verticalSizing"
                 :get #(-> % u/proxy->shape :layout-item-v-sizing (d/nilv :fix) d/name)
                 :set
                 (fn [self value]
                   (let [id (obj/get self "$id")
                         value (keyword value)]
                     (cond
                       (not (contains? #{:fix :auto} value))
                       (u/not-valid plugin-id :verticalSizing value)

                       (not (r/check-permission plugin-id "content:write"))
                       (u/not-valid plugin-id :verticalSizing "Plugin doesn't have 'content:write' permission")

                       (not (u/page-active? page-id))
                       (u/not-valid plugin-id :verticalSizing "Cannot modify a page that is not currently active")

                       :else
                       (st/emit! (dwsl/update-layout #{id} {:layout-item-v-sizing value})))))}

                {:name "variants"
                 :enumerable false
                 :get
                 (fn [self]
                   (let [shape (-> self u/proxy->shape)]
                     (when (ctk/is-variant-container? shape)
                       (variant-proxy plugin-id file-id (:id shape)))))})))

         (cond-> (cfh/text-shape? data) (text/add-text-props plugin-id))

         (cond-> (or (cfh/path-shape? data) (cfh/bool-shape? data))
           (crc/add-properties!
            {:name "commands"
             :get #(-> % u/proxy->shape :content format/format-path-content)
             :set
             (fn [_ value]
               (let [segments (parser/parse-commands value)]
                 (cond
                   (not (r/check-permission plugin-id "content:write"))
                   (u/not-valid plugin-id :content "Plugin doesn't have 'content:write' permission")

                   (not (u/page-active? page-id))
                   (u/not-valid plugin-id :content "Cannot modify a page that is not currently active")

                   (not (sm/validate path/schema:segments segments))
                   (u/not-valid plugin-id :content segments)

                   :else
                   (let [selrect (path/calc-selrect segments)
                         content (path/from-plain segments)
                         points  (grc/rect->points selrect)]
                     (st/emit! (dwsh/update-shapes
                                [id]
                                (fn [shape]
                                  (-> shape
                                      (assoc :content content)
                                      (assoc :selrect selrect)
                                      (assoc :points points)))))))))}
            {:name "d"
             :get #(-> % u/proxy->shape :content str)
             :set
             (fn [_ value]
               (let [segments
                     (if (string? value)
                       (svg.path/parse value)
                       value)]
                 (cond
                   (not (r/check-permission plugin-id "content:write"))
                   (u/not-valid plugin-id :content "Plugin doesn't have 'content:write' permission")

                   (not (u/page-active? page-id))
                   (u/not-valid plugin-id :content "Cannot modify a page that is not currently active")

                   (not (cfh/path-shape? data))
                   (u/not-valid plugin-id :content-type type)

                   (not (sm/validate path/schema:segments segments))
                   (u/not-valid plugin-id :content segments)

                   :else
                   (let [selrect (path/calc-selrect segments)
                         content (path/from-plain segments)
                         points  (grc/rect->points selrect)]
                     (st/emit! (dwsh/update-shapes [id]
                                                   (fn [shape]
                                                     (-> shape
                                                         (assoc :content content)
                                                         (assoc :selrect selrect)
                                                         (assoc :points points)))))))))}
            {:name "content"
             :get #(.-d %)
             :set (fn [self value] (set! (.-d self) value))}))))))
