;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.ui.workspace.sidebar.options.menus.layer-select
  "The list that picks a layer of a board, for Follow, the source of a
  link, the path ridden and the goal of a reach: typing in it narrows it
  down, by name or by the layers they are in, and layers of the same
  name show where they are (see `layer-options`)."
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.uuid :as uuid]
   [app.main.ui.ds.controls.combobox :refer [combobox*]]
   [cuerdas.core :as str]
   [rumext.v2 :as mf]))

(defn- parent-names
  "The names of the layers `id` is in, the nearest first, its board last."
  [objects id]
  (into []
        (comp (remove #(= uuid/zero %))
              (map #(dm/get-in objects [% :name])))
        (cfh/get-parent-ids objects id)))

(defn- label-at
  "The label of a layer called `name` in the layers `parents` (nearest
  first), with the `depth` nearest of them: `mask · Card / Group`."
  [name parents depth]
  (let [shown (take depth parents)]
    (if (empty? shown)
      name
      (dm/str name " · " (str/join " / " (reverse shown))))))

(defn layer-options
  "The options of a list of the layers `ids` of `objects`, as their order
  is: each its name; where a name comes again, with the name of the layer
  it is in (`mask · Card`), still alike with the one that one is in too
  (`mask · Card / Group`) when that tells them apart, still alike
  numbered in that order (`mask · Card (2)`). A search finds a layer by
  its label."
  [objects ids]
  (let [entries  (mapv (fn [id]
                         {:id      id
                          :name    (or (dm/get-in objects [id :name]) "")
                          :parents (parent-names objects id)})
                       ids)
        by-name  (group-by :name entries)
        labelled (mapv (fn [{:keys [id name parents]}]
                         (let [same   (get by-name name)
                               ;; how many show as it does with `depth` layers it is in
                               alike  (fn [depth]
                                        (let [label (label-at name parents depth)]
                                          (count (filter #(= label (label-at name (:parents %) depth)) same))))
                               ;; a name of its own alone; else with the layer it
                               ;; is in, and the one that one is in when that
                               ;; leaves fewer alike
                               depths (if (or (= 1 (count same)) (empty? parents))
                                        [0]
                                        (range 1 (inc (min 2 (count parents)))))
                               depth  (apply min-key alike (reverse depths))]
                           [id (label-at name parents depth)]))
                       entries)
        counts   (frequencies (map second labelled))]
    (first
     (reduce (fn [[options seen] [id label]]
               (if (> (get counts label) 1)
                 (let [n (inc (get seen label 0))]
                   [(conj options {:id (dm/str id) :label (dm/str label " (" n ")")})
                    (assoc seen label n)])
                 [(conj options {:id (dm/str id) :label label}) seen]))
             [[] {}]
             labelled))))

(defn picked-id
  "The id of the layer the list picked as `value`, the option of
  `options` it names, when it is not `selected` already; nil for typed
  text that names none."
  [options selected value]
  (when (and (not= value selected)
             (some #(= value (:id %)) options))
    value))

(mf/defc layer-select*
  "A list of the layers `options` (see `layer-options`) with `selected`
  (an id as a string, \"\" for none) chosen, that narrows down as one
  types in it; `on-change` hears the id of a layer picked. Text typed
  that names no layer leaves the choice as it was."
  [{:keys [class options selected placeholder aria-label on-change]}]
  (let [;; a list left with typed text in it starts again, showing the choice
        reset* (mf/use-state 0)

        on-pick
        (mf/use-fn
         (mf/deps options selected on-change)
         (fn [value]
           (if-let [id (picked-id options selected value)]
             (on-change id)
             (when (not= value selected)
               (swap! reset* inc)))))]
    [:> combobox* {:key (deref reset*)
                   :class class
                   :options options
                   :default-selected (or selected "")
                   :placeholder placeholder
                   :aria-label aria-label
                   :on-change on-pick}]))
