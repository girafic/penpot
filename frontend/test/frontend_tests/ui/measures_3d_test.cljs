;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.measures-3d-test
  "The eye of the 3D in the design tab (see `measures/stored-3d`)."
  (:require
   [app.common.geom.tilt :as gtl]
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.sidebar.options.menus.measures :as measures]
   [cljs.test :as t :include-macros true]))

(def ^:private card-id (uuid/custom 3 1))
(def ^:private flat-id (uuid/custom 3 2))

(t/deftest the-eye-of-the-3d-follows-the-layers-as-stored
  (let [card    {:id card-id :type :rect :rotate-y 30}
        flat    {:id flat-id :type :rect}
        objects {card-id card flat-id flat}]
    (t/is (= {:shows? true :hidden? false} (measures/stored-3d objects [card-id flat-id])))
    (t/is (= {:shows? false :hidden? true}
             (measures/stored-3d (update objects card-id gtl/hide-tilt) [card-id]))
          "hidden as stored: the eye shows it again, whatever an animation poses at the playhead")
    (t/is (= {:shows? false :hidden? false} (measures/stored-3d objects [flat-id])) "no eye")))
