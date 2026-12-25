;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.releases.common
  (:require-macros [app.main.style :as stl])
  (:require
   [app.main.data.tours :as dtours]
   [app.main.store :as st]
   [app.main.ui.ds.buttons.button :refer [button*]]
   [app.util.i18n :refer [tr]]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(defmulti render-release-notes :version)

(mf/defc try-tour*
  "Button that starts a guided tour from a slide. `on-start` runs first and
  must close the release notes."
  [{:keys [tour-id on-start]}]
  (let [available-ref (mf/with-memo [tour-id]
                        (l/derived #(dtours/available? % tour-id) st/state))
        available     (mf/deref available-ref)
        on-click      (mf/use-fn
                       (mf/deps tour-id on-start)
                       (fn []
                         (on-start)
                         (st/emit! (dtours/start-tour {:id tour-id
                                                       :origin "release-notes"}))))]
    (when ^boolean available
      [:> button* {:variant "secondary"
                   :on-click on-click}
       (tr "tours.release-notes.try")])))

(mf/defc navigation-bullets*
  [{:keys [slide navigate total]}]
  [:ul {:class (stl/css :step-dots)}
   (for [i (range total)]
     [:li {:class (stl/css-case :dot true
                                :current (= slide i))
           :on-click #(navigate i)}])])
