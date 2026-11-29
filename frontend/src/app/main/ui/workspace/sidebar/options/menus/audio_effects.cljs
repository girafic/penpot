;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.sidebar.options.menus.audio-effects
  "The effects of the audio clips selected in the timeline dock, in the
  design tab in motion mode (see `ctau/effect-keys`): a preset, the pan,
  the low and the high cut, evening out, the echo and the reverb, and a
  button that normalizes their volume. A change goes to all the clips
  selected, a value that differs among them shows as mixed, and an
  effect turned on starts from `ctau/default-effects` on the clips that
  did not have it; a locked clip keeps its own, and when all of them are
  locked the section only shows them."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.math :as mth]
   [app.common.types.audio-clip :as ctau]
   [app.main.data.workspace.audio :as dwaa]
   [app.main.data.workspace.undo :as dwu]
   [app.main.store :as st]
   [app.main.ui.components.title-bar :refer [title-bar*]]
   [app.main.ui.ds.buttons.button :refer [button*]]
   [app.main.ui.ds.controls.checkbox :refer [checkbox*]]
   [app.main.ui.ds.controls.numeric-input :refer [numeric-input*]]
   [app.main.ui.ds.controls.select :refer [select*]]
   [app.main.ui.workspace.sidebar.options.menus.motion :refer [use-section-open]]
   [app.util.i18n :refer [tr]]
   [rumext.v2 :as mf]))

(defn- preset-label
  [preset-id]
  (case preset-id
    :none           (tr "workspace.animation.audio-preset-none")
    :telephone      (tr "workspace.animation.audio-preset-telephone")
    :radio          (tr "workspace.animation.audio-preset-radio")
    :through-a-wall (tr "workspace.animation.audio-preset-through-a-wall")
    :small-room     (tr "workspace.animation.audio-preset-small-room")
    :hall           (tr "workspace.animation.audio-preset-hall")
    :echo           (tr "workspace.animation.audio-preset-echo")
    :voice-over     (tr "workspace.animation.audio-preset-voice-over")
    (name preset-id)))

(defn- shared
  "The value `f` gives each of `clips`, or `:multiple` when they differ."
  [clips f]
  (let [values (into #{} (map f) clips)]
    (if (= 1 (count values))
      (first values)
      :multiple)))

(defn- use-drag-undo
  "`[on-start on-end]` of a drag on a number field: one undo step for all
  the changes it makes."
  []
  (let [undo-ref (mf/use-ref nil)
        on-start (mf/use-fn
                  (fn []
                    (let [undo-id (js/Symbol)]
                      (mf/set-ref-val! undo-ref undo-id)
                      (st/emit! (dwu/start-undo-transaction undo-id)))))
        on-end   (mf/use-fn
                  (fn []
                    (when-let [undo-id (mf/ref-val undo-ref)]
                      (mf/set-ref-val! undo-ref nil)
                      (st/emit! (dwu/commit-undo-transaction undo-id)))))]
    [on-start on-end]))

(mf/defc effect-field*
  "A number field of the `effect` of the clips `with` (the ones that have
  it): its value shown by `display` (mixed when it differs), a change
  `parse`d into the effect given to them."
  {::mf/private true}
  [{:keys [with effect display parse property text-icon min max step disabled on-change-start on-change-end]}]
  (let [ids (mf/with-memo [with] (mapv :id with))

        on-change
        (mf/use-fn
         (mf/deps ids effect parse)
         (fn [value]
           (when (number? value)
             (st/emit! (dwaa/set-clips-effects ids {effect (parse value)})))))]

    [:> numeric-input* {:property property
                        :text-icon text-icon
                        :min min
                        :max max
                        :step step
                        :value (shared with display)
                        :disabled disabled
                        :on-change-start on-change-start
                        :on-change-end on-change-end
                        :on-change on-change}]))

(mf/defc effect-toggle*
  "The checkbox of the `effect` of `clips`: on when every one of them has
  it; turning it on gives it from `ctau/default-effects` to those
  without, off takes it from all."
  {::mf/private true}
  [{:keys [clips effect label disabled]}]
  (let [on?  (every? #(some? (get % effect)) clips)
        ids  (mf/with-memo [clips] (mapv :id clips))
        bare (mf/with-memo [clips effect] (into [] (comp (remove #(some? (get % effect))) (map :id)) clips))

        on-change
        (mf/use-fn
         (mf/deps ids bare effect on?)
         (fn [_]
           (st/emit! (if on?
                       (dwaa/set-clips-effects ids {effect nil})
                       (dwaa/set-clips-effects bare {effect (get ctau/default-effects effect)})))))]

    [:> checkbox* {:id (str "audio-effect-" (name effect))
                   :class (stl/css :effect-toggle)
                   :label label
                   :checked on?
                   :disabled disabled
                   :on-change on-change}]))

(mf/defc value-row*
  "A value of an effect turned on: its name, a little in, and its field."
  {::mf/private true}
  [{:keys [label children]}]
  [:div {:class (stl/css :effect-row)}
   [:span {:class (stl/css :effect-name :effect-sub)} label]
   [:div {:class (stl/css :effect-value)} children]])

(defn- percent [v] (mth/round (* 100 v)))
(defn- fraction [v] (/ v 100))
(defn- echo-time [echo] (:time echo))
(defn- echo-feedback [echo] (percent (:feedback echo)))
(defn- effect-mix [effect] (percent (:mix effect)))
(defn- reverb-decay [reverb] (/ (mth/round (* 10 (:decay reverb))) 10))

(mf/defc audio-effects*
  "The effects of the selected audio `clips` (see the ns)."
  [{:keys [clips]}]
  (let [[open? toggle-open] (use-section-open :audio-effects)
        editable  (mf/with-memo [clips] (filterv (complement :locked) clips))
        locked?   (empty? editable)
        ;; what the fields show: the clips that take changes, or all of
        ;; them when they are all locked
        shown     (if locked? clips editable)
        ids       (mf/with-memo [editable] (mapv :id editable))
        with      (fn [key] (filterv #(some? (get % key)) shown))
        [on-change-start on-change-end] (use-drag-undo)

        ;; a preset picked applies at once: the field shows the prompt again
        preset-key* (mf/use-state 0)
        preset-key  (deref preset-key*)
        presets     (mf/with-memo []
                      (into [{:id "choose" :label (tr "workspace.animation.audio-preset-choose")}]
                            (map (fn [{:keys [id]}] {:id (name id) :label (preset-label id)}))
                            ctau/effect-presets))

        on-preset
        (mf/use-fn
         (mf/deps ids)
         (fn [preset-id]
           (when (not= "choose" preset-id)
             (st/emit! (dwaa/apply-clips-preset ids (keyword preset-id)))
             (swap! preset-key* inc))))

        on-pan
        (mf/use-fn
         (mf/deps ids)
         (fn [value]
           (when (number? value)
             (st/emit! (dwaa/set-clips-effects ids {:pan (fraction value)})))))

        on-normalize
        (mf/use-fn
         (mf/deps ids)
         #(st/emit! (dwaa/normalize-clips ids)))

        field-props (mf/props {:disabled locked?
                               :on-change-start on-change-start
                               :on-change-end on-change-end})
        echoes      (with :echo)
        reverbs     (with :reverb)]

    [:div {:class (stl/css :audio-effects)}
     [:div {:class (stl/css :effects-title)}
      [:> title-bar* {:collapsable true
                      :collapsed (not open?)
                      :on-collapsed toggle-open
                      :title (tr "workspace.animation.audio-effects")}]]
     (when open?
       [:*
        [:div {:class (stl/css :effect-row)}
         [:div {:class (stl/css :effect-preset)}
          [:> select* {:key preset-key
                       :options presets
                       :default-selected "choose"
                       :disabled locked?
                       :aria-label (tr "workspace.animation.audio-preset")
                       :on-change on-preset}]]]

        [:div {:class (stl/css :effect-row)}
         [:span {:class (stl/css :effect-name)} (tr "workspace.animation.audio-pan")]
         [:div {:class (stl/css :effect-value)}
          [:> numeric-input* (mf/spread-props field-props
                                              {:property (tr "workspace.animation.audio-pan-hint")
                                               :min -100
                                               :max 100
                                               :step 5
                                               :value (shared shown #(percent (or (:pan %) 0)))
                                               :on-change on-pan})]]]

        [:div {:class (stl/css :effect-row)}
         [:> effect-toggle* {:clips shown :effect :low-cut :disabled locked?
                             :label (tr "workspace.animation.audio-low-cut")}]
         (when-let [clips (not-empty (with :low-cut))]
           [:div {:class (stl/css :effect-value)}
            [:> effect-field* (mf/spread-props field-props
                                               {:with clips :effect :low-cut :display :low-cut :parse identity
                                                :property (tr "workspace.animation.audio-low-cut")
                                                :text-icon "Hz" :min ctau/min-low-cut :max ctau/max-low-cut :step 10})]])]

        [:div {:class (stl/css :effect-row)}
         [:> effect-toggle* {:clips shown :effect :high-cut :disabled locked?
                             :label (tr "workspace.animation.audio-high-cut")}]
         (when-let [clips (not-empty (with :high-cut))]
           [:div {:class (stl/css :effect-value)}
            [:> effect-field* (mf/spread-props field-props
                                               {:with clips :effect :high-cut :display :high-cut :parse identity
                                                :property (tr "workspace.animation.audio-high-cut")
                                                :text-icon "Hz" :min ctau/min-high-cut :max ctau/max-high-cut :step 100})]])]

        [:div {:class (stl/css :effect-row)}
         [:> effect-toggle* {:clips shown :effect :compressor :disabled locked?
                             :label (tr "workspace.animation.audio-compressor")}]
         (when-let [clips (not-empty (with :compressor))]
           [:div {:class (stl/css :effect-value)}
            [:> effect-field* (mf/spread-props field-props
                                               {:with clips :effect :compressor :display #(percent (:compressor %)) :parse fraction
                                                :property (tr "workspace.animation.audio-compressor")
                                                :text-icon "%" :min 0 :max 100 :step 5})]])]

        [:div {:class (stl/css :effect-row)}
         [:> effect-toggle* {:clips shown :effect :echo :disabled locked?
                             :label (tr "workspace.animation.audio-echo")}]]
        (when (seq echoes)
          [:*
           [:> value-row* {:label (tr "workspace.animation.audio-echo-time-short")}
            [:> effect-field* (mf/spread-props field-props
                                               {:with echoes :effect :echo :display (comp echo-time :echo) :parse #(hash-map :time %)
                                                :property (tr "workspace.animation.audio-echo-time")
                                                :text-icon "ms" :min ctau/min-echo-time :max ctau/max-echo-time :step 10})]]
           [:> value-row* {:label (tr "workspace.animation.audio-echo-feedback-short")}
            [:> effect-field* (mf/spread-props field-props
                                               {:with echoes :effect :echo :display (comp echo-feedback :echo)
                                                :parse #(hash-map :feedback (fraction %))
                                                :property (tr "workspace.animation.audio-echo-feedback")
                                                :text-icon "%" :min 0 :max (percent ctau/max-echo-feedback) :step 5})]]
           [:> value-row* {:label (tr "workspace.animation.audio-amount")}
            [:> effect-field* (mf/spread-props field-props
                                               {:with echoes :effect :echo :display (comp effect-mix :echo)
                                                :parse #(hash-map :mix (fraction %))
                                                :property (tr "workspace.animation.audio-amount")
                                                :text-icon "%" :min 0 :max 100 :step 5})]]])

        [:div {:class (stl/css :effect-row)}
         [:> effect-toggle* {:clips shown :effect :reverb :disabled locked?
                             :label (tr "workspace.animation.audio-reverb")}]]
        (when (seq reverbs)
          [:*
           [:> value-row* {:label (tr "workspace.animation.audio-reverb-decay-short")}
            [:> effect-field* (mf/spread-props field-props
                                               {:with reverbs :effect :reverb :display (comp reverb-decay :reverb)
                                                :parse #(hash-map :decay %)
                                                :property (tr "workspace.animation.audio-reverb-decay")
                                                :text-icon "s" :min ctau/min-reverb-decay :max ctau/max-reverb-decay :step 0.1})]]
           [:> value-row* {:label (tr "workspace.animation.audio-amount")}
            [:> effect-field* (mf/spread-props field-props
                                               {:with reverbs :effect :reverb :display (comp effect-mix :reverb)
                                                :parse #(hash-map :mix (fraction %))
                                                :property (tr "workspace.animation.audio-amount")
                                                :text-icon "%" :min 0 :max 100 :step 5})]]])

        [:div {:class (stl/css :effect-row)}
         [:> button* {:variant "secondary"
                      :class (stl/css :effect-normalize)
                      :type "button"
                      :disabled locked?
                      :title (tr "workspace.animation.audio-normalize-hint")
                      :on-click on-normalize}
          (tr "workspace.animation.audio-normalize")]]])]))
