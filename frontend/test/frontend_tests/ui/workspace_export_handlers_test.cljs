;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.ui.workspace-export-handlers-test
  "The workspace runs an animated export one way, from its Design tab and
  from inspect (see `exports/animated-export-handlers`): inspect in the
  workspace gets those handlers, and they run the workspace's export."
  (:require
   [app.common.uuid :as uuid]
   [app.main.data.exports.animation-follow :as follow]
   [app.main.data.exports.animation-workspace :as deaw]
   [app.main.refs :as refs]
   [app.main.store :as st]
   [app.main.ui.context :as ctx]
   [app.main.ui.inspect.right-sidebar :as hrs]
   [app.main.ui.workspace.sidebar.options :as options]
   [app.main.ui.workspace.sidebar.options.menus.exports :as exports]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.dom :as thd]
   [frontend-tests.helpers.mock :as mock]
   [potok.v2.core :as ptk]
   [rumext.v2 :as mf]))

(t/deftest ^:async inspect-in-the-workspace-gets-the-workspace-handlers
  ;; without them inspect would run the view mode's export, which loads
  ;; the file as saved
  (let [seen (atom ::none)]
    (await
     (mock/with-mocks*
       {hrs/right-sidebar* (fn [_]
                             (reset! seen (mf/use-ctx ctx/inspect-animated-export))
                             nil)}
       (await
        (thd/with-dom
          (fn [{:keys [root]}]
            (thd/render! root (mf/element @#'options/inspect-tab* #js {:objects {} :shapes []}))
            (thd/settle))))))
    (t/is (identical? exports/animated-export-handlers @seen))))

(t/deftest the-handlers-run-the-workspace-export
  (let [emitted (atom [])
        opened  (atom [])
        job     {:job-id (uuid/next)}
        {:keys [progress-ref on-export on-cancel on-open-tab on-export-here]}
        exports/animated-export-handlers]
    (with-redefs [st/emit!           (mock/emit-into emitted)
                  deaw/open-job-tab! (fn [_ job] (swap! opened conj job) nil)]
      (on-cancel)
      (on-open-tab {:job job})
      (on-export-here {:job job}))
    (t/is (identical? refs/export-animation progress-ref) "how far it is: the workspace's")
    (t/is (identical? deaw/export-from-panel! on-export) "it saves first, as the Design tab")
    (t/is (= [job] @opened) "the tab of the job opened again")
    (t/is (= [::deaw/cancel-export-animation ::follow/job-tab-reopened ::deaw/export-job-here]
             (mapv ptk/type @emitted)))))
