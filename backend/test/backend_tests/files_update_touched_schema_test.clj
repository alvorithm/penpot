;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns backend-tests.files-update-touched-schema-test
  "The soft schema check of the entities a save changed, and the touched
  set it reads: what it reports against the whole-file check, what it
  names for each change type, and what it leaves alone."
  (:require
   [app.common.files.schema-check :as sc]
   [app.common.schema :as sm]
   [app.common.types.file :as ctf]
   [app.common.types.objects-map :as omap]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.main :as main]
   [app.metrics :as mtx]
   [app.rpc.commands.files-update :as files-update]
   [app.util.pointer-map :as pmap]
   [clojure.test :as t]
   [integrant.core :as ig])
  (:import
   io.prometheus.client.CollectorRegistry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Fixture
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- shape
  [attrs]
  (cts/setup-shape attrs))

(defn- make-page
  "A page with a root frame that holds one rect, and a second empty
  frame, so a move has a destination."
  [page-id]
  (let [rect-id  (uuid/next)
        frame2   (uuid/next)
        root     (-> (shape {:id uuid/zero :type :frame :name "Root"
                             :x 0 :y 0 :width 100 :height 100
                             :parent-id uuid/zero :frame-id uuid/zero})
                     (assoc :shapes [rect-id]))
        rect     (shape {:id rect-id :type :rect :name "Rect"
                         :x 10 :y 10 :width 20 :height 20
                         :parent-id uuid/zero :frame-id uuid/zero})
        other    (shape {:id frame2 :type :frame :name "Other"
                         :x 200 :y 0 :width 100 :height 100
                         :parent-id uuid/zero :frame-id uuid/zero})]
    {:page {:id page-id :name "Page"
            :objects {uuid/zero root rect-id rect frame2 other}}
     :ids {:rect rect-id :frame2 frame2}}))

(defn- fixture
  ([] (fixture 1))
  ([page-count]
   (let [pages (mapv (fn [_] (make-page (uuid/next))) (range page-count))]
     {:id (uuid/next)
      :revn 0
      :version 0
      :features #{"components/v2"}
      :data {:pages (mapv (comp :id :page) pages)
             :pages-index (into {} (map (fn [{:keys [page]}] [(:id page) page])) pages)}
      :ids (into {} (map (fn [{:keys [page ids]}] [(:id page) ids])) pages)})))

(defn- page-id [file] (first (get-in file [:data :pages])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- config
  ([] (config nil))
  ([metrics]
   {::mtx/metrics metrics
    ::files-update/validation-timings (atom {})}))

(defn- save
  "Runs `changes` through the save path with only the soft schema check
  on, as production runs it, and returns the resulting file."
  ([file changes] (save (config) file changes))
  ([cfg file changes]
   (binding [cf/flags #{:soft-file-schema-validation}
              pmap/*tracked* (pmap/create-tracked)]
     (@#'files-update/process-changes-and-validate cfg file changes nil nil))))

(defn- touched-set
  [file changes]
  (@#'files-update/touched-set (:data file) changes (:data (save file changes))))

(defn- whole-errors
  "Errors the whole-file check reports on a document, or an empty vector."
  [data]
  (try
    (ctf/check-file-data data)
    []
    (catch clojure.lang.ExceptionInfo cause
      (or (-> cause ex-data ::sm/explain :errors) []))))

(defn- schema-keys
  "The schema keys an error traversed. Two checks agree for a reader when
  they name the same keys in the same order, whatever ids lie between."
  [path]
  (into [] (filter keyword?) path))

(defn- error-keys
  [errors]
  (into #{} (map (comp schema-keys :path)) errors))

(defn- counter
  [metrics name label-names label-values]
  (or (.getSampleValue ^CollectorRegistry (mtx/get-registry metrics)
                       ^String name
                       (into-array String label-names)
                       (into-array String label-values))
      0.0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Parity with the whole-file check
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- accepted-cases
  "The changes that reach the schema check carrying an invalid entity.

  The request schema and the fold's own shape check refuse every other
  class the E1 probe injected, so these are the ones a soft check sees."
  [file]
  (let [pid  (page-id file)
        root (get-in file [:data :pages-index pid :objects uuid/zero])
        bad  (assoc root :fills [{:fill-color "red"}])
        add  (fn [page] {:type :add-page :page (assoc page :id (uuid/next))})
        page {:name "Added" :objects {uuid/zero root}}]
    [{:class "add-page with an invalid shape inside :page"
      :changes [{:type :add-page
                 :page (assoc page :id (uuid/next) :objects {uuid/zero bad})}]}

     {:class "add-page with invalid page attributes"
      :changes [(add (assoc page :background "red"))]}

     {:class "add-page without :objects"
      :changes [{:type :add-page :page {:id (uuid/next) :name "Added"}}]}

     {:class "add-page whose :page carries no :id"
      :changes [{:type :add-page :page {:name "Added" :objects {uuid/zero root}}}]}

     {:class "add-page whose :page carries a string :id"
      :changes [{:type :add-page :page (assoc page :id "not-a-uuid")}]}]))

(t/deftest the-fixture-passes-the-whole-file-check
  (t/is (empty? (whole-errors (:data (fixture))))))

(t/deftest touched-check-reports-what-the-whole-file-check-reports
  ;; A changed entity is checked against the schema the whole document is
  ;; checked against, so both report the same schema keys at the same
  ;; nesting for the save that introduced the error.
  (let [file (fixture)]
    (doseq [{:keys [class changes]} (accepted-cases file)]
      (let [after   (:data (save file changes))
            touched (@#'files-update/touched-set (:data file) changes after)
            whole   (whole-errors after)
            ours    (sc/check after touched)]
        (t/is (seq whole) (str class ": the whole-file check reports no error"))
        (t/is (= (error-keys whole) (error-keys ours))
              (str class ": reports "
                   (pr-str (error-keys ours))
                   " against the whole-file check's "
                   (pr-str (error-keys whole))))))))

(t/deftest an-added-page-is-checked-whole
  ;; The fold stores a page that arrives under `:page` without checking
  ;; anything in it, and no earlier document holds it, so the whole page
  ;; is the touched set.
  (let [file    (fixture)
        pid     (uuid/next)
        root    (get-in file [:data :pages-index (page-id file) :objects uuid/zero])
        changes [{:type :add-page
                  :page {:id pid :name "Added"
                         :objects {uuid/zero (assoc root :fills [{:fill-color "red"}])}}}]
        after   (:data (save file changes))
        touched (@#'files-update/touched-set (:data file) changes after)]
    (t/is (= true (get-in touched [:pages pid :meta])))
    (t/is (= true (get-in touched [:pages pid :whole])))
    (t/is (some (fn [error] (some #{:fills} (:path error)))
                (sc/check after touched))
          "the check reports the invalid fills of the page's shape")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; One case per entity-writing change type
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- typography
  [id]
  {:id id :name "Typography" :font-id "sourcesanspro"
   :font-family "sourcesanspro" :font-variant-id "regular"
   :font-size "14" :font-weight "400" :font-style "normal"
   :line-height "1.2" :letter-spacing "0" :text-transform "none"})

(defn- cases
  "A valid save of each change type that writes an entity `schema:data`
  covers, with what the touched set must name for it."
  [file]
  (let [pid     (page-id file)
        ids     (get-in file [:ids pid])
        rect    (:rect ids)
        frame2  (:frame2 ids)
        new-id  (uuid/next)]
    [{:class "mov-objects"
      :changes [{:type :mov-objects :page-id pid :parent-id frame2 :shapes [rect]}]
      :expect #(and (contains? (get-in % [:pages pid :shapes]) frame2)
                    (contains? (get-in % [:pages pid :shapes]) uuid/zero))}

     {:class "add-page"
      :changes [{:type :add-page :id new-id :name "Added"}]
      :expect #(and (true? (get-in % [:pages new-id :meta]))
                    (true? (get-in % [:pages new-id :whole])))}

     {:class "mod-page"
      :changes [{:type :mod-page :id pid :name "Renamed"}]
      :expect #(true? (get-in % [:pages pid :meta]))}

     {:class "del-page"
      :changes [{:type :add-page :id new-id :name "Added"}
                {:type :del-page :id new-id}]
      :expect #(contains? (:root %) :pages)}

     {:class "add-component"
      :changes [{:type :add-component :id new-id :name "Component" :path ""
                 :main-instance-id rect :main-instance-page pid}]
      :expect #(contains? (:components %) new-id)}

     {:class "mod-component"
      :changes [{:type :add-component :id new-id :name "Component" :path ""
                 :main-instance-id rect :main-instance-page pid}
                {:type :mod-component :id new-id :name "Renamed"}]
      :expect #(contains? (:components %) new-id)}

     {:class "add-color"
      :changes [{:type :add-color :color {:id new-id :name "Colour" :color "#ff0000"}}]
      :expect #(contains? (:root %) :colors)}

     {:class "mod-color"
      :changes [{:type :add-color :color {:id new-id :name "Colour" :color "#ff0000"}}
                {:type :mod-color :color {:id new-id :name "Renamed" :color "#00ff00"}}]
      :expect #(contains? (:root %) :colors)}

     {:class "add-typography"
      :changes [{:type :add-typography :typography (typography new-id)}]
      :expect #(contains? (:root %) :typographies)}

     {:class "set-plugin-data on the file"
      :changes [{:type :set-plugin-data :object-type :file
                 :namespace :probe :key "k" :value "v"}]
      :expect #(contains? (:root %) :plugin-data)}

     {:class "set-plugin-data on a page"
      :changes [{:type :set-plugin-data :object-type :page :object-id pid
                 :namespace :probe :key "k" :value "v"}]
      :expect #(true? (get-in % [:pages pid :meta]))}

     {:class "set-tokens-status"
      :changes [{:type :set-tokens-status :theme-ids #{} :set-ids #{}}]
      :expect #(contains? (:root %) :tokens-status)}

     {:class "set-base-font-size"
      :changes [{:type :set-base-font-size :base-font-size "18px"}]
      :expect #(contains? (:root %) :options)}]))

(t/deftest a-valid-save-names-its-entity-and-reports-nothing
  (let [file (fixture)]
    (doseq [{:keys [class changes expect]} (cases file)]
      (let [after   (:data (save file changes))
            touched (@#'files-update/touched-set (:data file) changes after)]
        (t/is (expect touched) (str class ": the touched set is " (pr-str touched)))
        (t/is (empty? (sc/check after touched))
              (str class ": the check reports " (pr-str (sc/check after touched))))))))

(t/deftest shape-writes-are-left-to-the-fold
  ;; The fold checks every shape it adds, modifies, or moves through
  ;; `validate-shape`, so the touched set names none of them and the soft
  ;; check has nothing to add.
  (let [file (fixture)
        pid  (page-id file)
        rect (get-in file [:ids pid :rect])]
    (doseq [[class changes]
            [["mod-obj" [{:type :mod-obj :page-id pid :id rect
                          :operations [{:type :set :attr :name :val "Renamed"}]}]]
             ["add-obj" [{:type :add-obj :page-id pid :id (uuid/next)
                          :parent-id uuid/zero :frame-id uuid/zero
                          :obj (shape {:id (uuid/next) :type :rect :name "New"
                                       :x 0 :y 0 :width 10 :height 10
                                       :parent-id uuid/zero :frame-id uuid/zero})}]]
             ["set-plugin-data" [{:type :set-plugin-data :object-type :shape
                                  :page-id pid :object-id rect
                                  :namespace :probe :key "k" :value "v"}]]]]
      (let [after   (:data (save file changes))
            touched (@#'files-update/touched-set (:data file) changes after)]
        (t/is (= {:pages {} :components #{} :root #{}} touched) class)
        (t/is (empty? (sc/check after touched)) class)))))

(t/deftest the-page-diff-reads-no-shape-of-the-stored-layout
  ;; Production stores every page's objects behind an `ObjectsMap`, where
  ;; reading a shape decodes it. The page diff compares a page without its
  ;; objects, so a save that changes one shape reports the page's meta as
  ;; unchanged and does not decode the rest of the page to find out.
  (let [file  (fixture)
        pid   (page-id file)
        rect  (get-in file [:ids pid :rect])
        file  (update-in file [:data :pages-index pid :objects] omap/wrap)
        run   (fn [changes]
                (let [after (:data (save file changes))]
                  (@#'files-update/touched-set (:data file) changes after)))]
    (t/is (omap/objects-map? (get-in file [:data :pages-index pid :objects])))
    (t/is (not (get-in (run [{:type :mod-obj :page-id pid :id rect
                              :operations [{:type :set :attr :name :val "x"}]}])
                       [:pages pid :meta]))
          "a shape change leaves the page's meta alone")
    (t/is (true? (get-in (run [{:type :mod-page :id pid :name "Renamed"}])
                         [:pages pid :meta]))
          "a page change names the page")))

(t/deftest a-reorder-names-its-parent-and-no-page-meta
  ;; The fold writes the parent of a `:reorder-children` by other code
  ;; paths than `validate-shape`, so the vector names it; the page's own
  ;; value did not change.
  (let [file    (fixture)
        pid     (page-id file)
        frame   (get-in file [:data :pages-index pid :objects uuid/zero])
        changes [{:type :reorder-children :page-id pid :parent-id uuid/zero
                  :shapes (:shapes frame)}]
        touched (touched-set file changes)]
    (t/is (= #{pid} (set (keys (:pages touched)))))
    (t/is (= #{uuid/zero} (get-in touched [:pages pid :shapes])))
    (t/is (not (get-in touched [:pages pid :meta])))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Untouched entities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(t/deftest a-save-that-touches-one-page-names-that-page
  (let [file   (fixture 2)
        [p1 _] (get-in file [:data :pages])
        changes [{:type :mod-page :id p1 :name "Renamed"}]
        touched (touched-set file changes)]
    (t/is (= #{p1} (set (keys (:pages touched)))))
    (t/is (empty? (:root touched)))
    (t/is (empty? (:components touched)))))

(t/deftest a-root-only-change-leaves-every-page-alone
  (let [file    (fixture)
        changes [{:type :set-plugin-data :object-type :file
                  :namespace :probe :key "k" :value "v"}]
        touched (touched-set file changes)]
    (t/is (= #{:plugin-data} (:root touched)))
    (t/is (empty? (:pages touched)))
    (t/is (empty? (:components touched)))))

(t/deftest an-error-stored-in-an-untouched-page-goes-unreported
  (let [file    (fixture 2)
        [p1 p2] (get-in file [:data :pages])
        bad     (assoc-in file [:data :pages-index p2 :objects uuid/zero :type] :blob)
        changes [{:type :mod-obj :page-id p1 :id (get-in file [:ids p1 :rect])
                  :operations [{:type :set :attr :name :val "renamed"}]}]
        after   (:data (save bad changes))
        touched (@#'files-update/touched-set (:data bad) changes after)]
    (t/is (seq (whole-errors after)) "the fixture holds a stored error")
    (t/is (empty? (sc/check after touched))
          "a save reports only what it introduced")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What the save records
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(t/deftest a-touched-failure-is-counted-as-a-touched-check
  (let [metrics (ig/init-key :app.metrics/metrics {:default main/default-metrics})
        file    (fixture)
        before  (counter metrics "penpot_rpc_update_file_soft_failure_total"
                         ["check" "reason"] ["touched" "type"])
        changes [{:type :add-page
                  :page {:id (uuid/next) :name "Added"
                         :objects {uuid/zero (assoc (get-in file [:data :pages-index (page-id file)
                                                                  :objects uuid/zero])
                                                    :type :blob)}}}]]
    (save (config metrics) file changes)
    (t/is (= (inc before)
             (counter metrics "penpot_rpc_update_file_soft_failure_total"
                      ["check" "reason"] ["touched" "type"])))))

(t/deftest a-migrating-save-checks-the-whole-file
  ;; No touched set describes a migration: every entity of the file may
  ;; have changed. An error stored in a page the save does not touch is
  ;; reported when the save also migrates the file, and left to file-gc
  ;; when it does not.
  (let [file    (fixture 2)
        [p1 p2] (get-in file [:data :pages])
        bad     (assoc-in file [:data :pages-index p2 :objects uuid/zero :type] :blob)
        changes [{:type :mod-obj :page-id p1 :id (get-in file [:ids p1 :rect])
                  :operations [{:type :set :attr :name :val "renamed"}]}]
        metrics (ig/init-key :app.metrics/metrics {:default main/default-metrics})
        total   (fn [check]
                  (counter metrics "penpot_rpc_update_file_soft_failure_total"
                           ["check" "reason"] [check "type"]))]

    (save (config metrics) bad changes)
    (t/is (zero? (total "touched"))
          "a save that does not migrate reads no page it did not change")
    (t/is (zero? (total "schema")))

    (save (assoc (config metrics) ::files-update/migrated? true) bad changes)
    (t/is (zero? (total "touched")))
    (t/is (= 1.0 (total "schema"))
          "a save that migrates checks the whole document")))
