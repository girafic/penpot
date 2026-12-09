;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.layer-select-test
  "The lists that pick a layer (Follow, the source of a link, the path
  ridden, the goal of a reach): layers of the same name show where they
  are, and what is picked. The narrowing down as one types is the DS
  combobox's, checked in Chrome (`checks/forum-wishes-2/layer-select.mjs`)."
  (:require
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.sidebar.options.menus.layer-select :as ls]
   [cljs.test :as t :include-macros true]))

(def ^:private ids
  (into {} (map (fn [k] [k (uuid/next)])) [:board :card :card2 :panel :group :group2 :group3 :a :b :c :d :e :f :g :solo]))

(defn- shape
  [k name parent]
  [(get ids k) {:id (get ids k) :name name :parent-id (if parent (get ids parent) uuid/zero)}])

(def ^:private objects
  (into {uuid/zero {:id uuid/zero :name "Root" :parent-id uuid/zero}}
        [(shape :board "Board" nil)
         (shape :card "Card" :board)
         (shape :card2 "Card" :board)
         (shape :group "Group" :card)
         (shape :group2 "Group" :card2)
         (shape :panel "Panel" :board)
         (shape :group3 "Group" :panel)
         (shape :solo "Logo" :board)
         ;; two masks in different cards
         (shape :a "mask" :card)
         (shape :b "mask" :group2)
         ;; two in the same card, in groups of other names
         (shape :c "shine" :group)
         (shape :d "shine" :card)
         ;; two in groups of the same name in cards of the same name
         (shape :e "dot" :group)
         (shape :f "dot" :group2)
         ;; and one in a group of that name in a panel
         (shape :g "dot" :group3)]))

(defn- labels
  [ks]
  (mapv :label (ls/layer-options objects (mapv ids ks))))

(t/deftest a-name-of-its-own-shows-alone
  (t/is (= ["Logo"] (labels [:solo])))
  (t/is (= ["Logo" "mask"] (labels [:solo :a])) "alone in the list"))

(t/deftest the-same-names-show-the-layer-they-are-in
  (t/is (= ["mask · Card" "mask · Group"] (labels [:a :b])))
  (t/is (= ["shine · Group" "shine · Card"] (labels [:c :d]))))

(t/deftest still-alike-they-show-the-one-that-one-is-in
  (t/is (= ["dot · Card / Group" "dot · Panel / Group"] (labels [:e :g]))
        "two groups called Group, in a card and in a panel"))

(t/deftest still-alike-they-are-numbered
  (t/is (= ["Group · Card (1)" "Group · Card (2)"] (labels [:group :group2]))
        "two groups called Group in two cards called Card")
  (t/is (= ["dot · Group (1)" "dot · Group (2)"] (labels [:e :f]))
        "the card adds nothing then: numbered in their order"))

(t/deftest the-options-pick-by-id
  (let [options (ls/layer-options objects [(ids :a) (ids :b)])]
    (t/is (= [(str (ids :a)) (str (ids :b))] (mapv :id options)))
    (t/is (= (str (ids :b)) (ls/picked-id options (str (ids :a)) (str (ids :b)))) "another layer")
    (t/is (nil? (ls/picked-id options (str (ids :a)) (str (ids :a)))) "the one chosen already")
    (t/is (nil? (ls/picked-id options "" "mas")) "typed text that names none")
    (t/is (nil? (ls/picked-id options "" "")) "nothing")))
