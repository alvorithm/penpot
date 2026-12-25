;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.tours
  "Guided tours as the rest of the app sees them: which exist, which can
  run, how to start one. The engine that runs a tour is
  `app.main.data.workspace.tours`; nothing here loads workspace code."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.features :as cfeat]
   [app.common.files.helpers :as cfh]
   [app.config :as cf]
   [app.main.data.dashboard :as dd]
   [app.main.data.event :as ev]
   [app.main.data.modal :as modal]
   [app.main.data.profile :as du]
   [app.main.features :as features]
   [app.main.repo :as rp]
   [app.main.router :as rt]
   [app.main.store :as st]
   [app.util.i18n :refer [tr]]
   [app.util.storage :as storage]
   [beicon.v2.core :as rx]
   [clojure.set :as set]
   [okulary.core :as l]
   [potok.v2.core :as ptk]))

;; --- CATALOG

(def catalog
  [{:id       :stroke-per-side
    :title    (fn [] (tr "tours.stroke-per-side.title"))
    :gloss    (fn [] (tr "tours.stroke-per-side.gloss"))
    :minutes  3
    :version  "2.19"
    :requires #{"render-wasm/v1"}}
   {:id       :design-tokens
    :title    (fn [] (tr "tours.design-tokens.title"))
    :gloss    (fn [] (tr "tours.design-tokens.gloss"))
    :minutes  4
    :version  "2.6"
    :requires #{"design-tokens/v1"}}])

(defn get-tour-info
  [id]
  (d/seek #(= id (:id %)) catalog))

(defn available?
  "True when tours are enabled and every feature the tour needs is active."
  [state id]
  (let [info (get-tour-info id)]
    (and (contains? cf/flags :guided-tours)
         (some? info)
         (every? #(features/active-feature? state %) (:requires info)))))

(defn completed?
  [profile id]
  (contains? (dm/get-in profile [:props :completed-tours]) id))

(def ref:tour
  (l/derived :tour st/state))

;; --- BROWSER STORAGE
;;
;; One running tour per browser. A reload, or a later visit to its
;; practice file, resumes it. Writes skip the storage debounce: a reload
;; right after a step must find that step.

(def ^:private persistent-keys
  [:id :file-id :page-id :status :step :roles :done :complete :hint])

(defn store-tour
  [tour]
  (let [tour (select-keys tour persistent-keys)]
    (when (not= tour (get storage/user ::tour))
      (binding [storage/*sync* true]
        (swap! storage/user assoc ::tour tour)))))

(defn get-stored-tour
  "The stored tour, when it runs in `file-id`."
  [file-id]
  (let [tour (get storage/user ::tour)]
    (when (= file-id (:file-id tour))
      tour)))

(defn clear-stored-tour
  "Forgets the stored tour, unless it runs in a file other than `file-id`."
  [file-id]
  (when (some? (get-stored-tour file-id))
    (binding [storage/*sync* true]
      (swap! storage/user dissoc ::tour))))

;; --- EVENTS

(defn- tour-created
  [id file]
  (let [tour {:id       id
              :file-id  (:id file)
              :page-id  (-> file :data :pages first)
              :status   :pending
              :step     0
              :roles    {}
              :done     #{}
              :complete #{}
              :hint     false
              :shown    false}]
    (ptk/reify ::tour-created
      ptk/UpdateEvent
      (update [_ state]
        (-> state
            (dissoc ::starting)
            (assoc :tour tour)))

      ptk/EffectEvent
      (effect [_ _ _]
        (store-tour tour)))))

(defn- start-failed
  []
  (ptk/reify ::start-failed
    ptk/UpdateEvent
    (update [_ state]
      (dissoc state ::starting))))

(defn start-tour
  "Creates the practice file of a tour in the profile's drafts and opens
  it. The workspace runs the tour from there. A second call while the
  file is being created does nothing."
  [{:keys [id origin]}]
  (let [accepted (volatile! false)]
    (ptk/reify ::start-tour
      ptk/UpdateEvent
      (update [_ state]
        (vreset! accepted (not (::starting state)))
        (assoc state ::starting true))

      ptk/WatchEvent
      (watch [_ state _]
        (when @accepted
          (let [profile    (:profile state)
                team-id    (:default-team-id profile)
                project-id (:default-project-id profile)
                title      ((:title (get-tour-info id)))
                features   (-> (features/get-enabled-features state team-id)
                               (set/difference cfeat/frontend-only-features))
                ;; The renderer can be chosen in the URL. The rest of the
                ;; current params belong to the screen that is left.
                params     (select-keys (rt/get-params state) [:wasm])]
            ;; The drafts may not be in the store, so ask for the names in use.
            (->> (rp/cmd! :get-project-files {:project-id project-id})
                 (rx/mapcat
                  (fn [files]
                    (let [unames (cfh/get-used-names files)]
                      (rp/cmd! :create-file
                               {:project-id project-id
                                :name       (cfh/generate-unique-name title unames)
                                :features   features}))))
                 (rx/mapcat
                  (fn [file]
                    (rx/of (dd/file-created file)
                           (tour-created id file)
                           (ev/event {::ev/name "start-tour"
                                      ::ev/origin origin
                                      :tour (d/name id)
                                      :step 0})
                           (modal/hide)
                           (rt/nav :workspace
                                   (assoc params
                                          :team-id team-id
                                          :file-id (:id file)
                                          :page-id (-> file :data :pages first))))))
                 (rx/catch
                  (fn [cause]
                    (rx/concat
                     (rx/of (start-failed))
                     (rx/throw cause)))))))))))

(defn mark-completed
  [id]
  (ptk/reify ::mark-completed
    ptk/WatchEvent
    (watch [_ state _]
      (let [profile (:profile state)]
        (when-not (completed? profile id)
          ;; The backend replaces a prop whole, so send every completed tour.
          (let [completed (dm/get-in profile [:props :completed-tours])]
            (rx/of (du/update-profile-props
                    {:completed-tours (conj (d/nilv completed #{}) id)}))))))))
