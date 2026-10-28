;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.schema-check
  "A schema check of the entities a fold changed.

  `schema:data` is one whole-map schema, so checking a document with it
  reads every shape the document holds: about 24 µs a shape, three
  quarters of it decoding shapes under `fdata/objects-map`. A save
  touches a handful of entities, so this namespace assembles the same
  entity schemas into a check that reads only the entities a touched set
  names, and reports errors with the paths the whole-file check reports.

  The touched set itself is the caller's: the two writers that run a fold
  know it differently, the backend from an identity diff plus the shapes
  the fold writes without checking, the browser from its own diff."
  (:require
   [app.common.exceptions :as ex]
   [app.common.schema :as sm]
   [app.common.types.container :as ctn]
   [app.common.types.file :as ctf]
   [app.common.types.page :as ctp]
   [app.common.types.shape :as cts]
   [malli.core :as m]
   [malli.util :as mu]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SCHEMAS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private data-schema
  (sm/schema ctf/schema:data))

(def ^:private root-entries
  "The child schema of each root key of the file data, except
  `:pages-index` and `:components`, whose entries the check splits out.
  A root key `schema:data` does not name (`:media`, the data's own `:id`)
  is not checked, because neither does the whole-file check."
  (into {}
        (keep (fn [[key _ child]]
                (when-not (#{:pages-index :components} key)
                  [key [(sm/validator child) (sm/explainer child)]])))
        (m/children data-schema)))

(def ^:private required-root-keys
  (into #{}
        (keep (fn [[key props _]] (when-not (:optional props) key)))
        (m/children data-schema)))

(def ^:private shape-schema
  (sm/schema cts/schema:shape))

(def ^:private shape-validator
  (sm/validator shape-schema))

(def ^:private shape-explainer
  (sm/explainer shape-schema))

(def ^:private page-schema
  "`schema:page` with `:objects` relaxed to a map. The entries are checked
  shape by shape, because a page in a touched set usually changed one of
  them, and the fold already checks every shape it writes through
  `validate-shape`."
  (mu/assoc (sm/schema ctp/schema:page) :objects (sm/schema :map)))

(def ^:private page-validator
  (sm/validator page-schema))

(def ^:private page-explainer
  (sm/explainer page-schema))

(def ^:private container-schema
  (sm/schema ctn/schema:container))

(def ^:private container-validator
  (sm/validator container-schema))

(def ^:private container-explainer
  (sm/explainer container-schema))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HELPERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- explain-at
  "Explain `value` against `explainer`, with every error path prefixed by
  `path`, so the errors carry the same paths the whole-file check
  reports."
  [explainer path value]
  (mapv (fn [error]
          (cond-> error
            (:path error) (update :path #(into (vec path) %))
            (:in error)   (update :in #(into (vec path) %))))
        (:errors (explainer value))))

(def ^:private uuid-explainer
  (sm/explainer (sm/schema ::sm/uuid)))

(defn- key-errors
  "The errors of a map key that is not a uuid, reported at the entity's
  own path. Keys are checked against the same schema the whole-file check
  reads them with."
  [path value]
  (when-not (uuid? value)
    (explain-at uuid-explainer path value)))

(defn- page-meta
  "A page without its objects, so the page check reads no shape. A page
  whose objects are not a map keeps them, and the page check reports
  that."
  [page]
  (if (map? (:objects page))
    (assoc page :objects {})
    page))

(defn- objects-of
  "The objects of a page or a component, when they are a map. An
  `ObjectsMap` is one, and reading an entry from it decodes that entry
  alone."
  [container]
  (:objects container))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CHECK
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn check
  "Schema-check the entities `touched` names in the document `data`.

  `touched` is
    {:pages      {page-id {:meta bool :whole bool :shapes #{shape-id}}}
     :components #{component-id}
     :root       #{root-key}}

  `:meta` checks a page without its objects, `:whole` checks every shape
  of the page, and `:shapes` checks the named shapes.

  `realize` is applied to every value read from `data` before checking
  it, so a caller that stores pages behind pointers passes its deref.
  Values that are plain maps pass through `identity`.

  Returns a vector of malli errors, empty when every touched entity is
  valid. Errors carry absolute paths, as `check-file-data` does."
  ([data touched]
   (check data touched identity))
  ([data touched realize]
   (let [errors (volatile! [])
         add!   (fn [errs] (vswap! errors into errs))]

     (doseq [[page-id {:keys [whole meta shapes]}] (:pages touched)]
       (let [path [:pages-index page-id]
             page (some-> (get (:pages-index data) page-id) realize)]
         (add! (key-errors path page-id))
         (when (and meta (some? page))
           (let [meta-page (page-meta page)]
             (when-not (page-validator meta-page)
               (add! (explain-at page-explainer path meta-page)))))
         (when (some? page)
           (let [objects (objects-of page)]
             (when (map? objects)
               (doseq [shape-id (if whole (keys objects) shapes)]
                 (add! (key-errors (conj path :objects shape-id) shape-id))
                 (when-let [shape (get objects shape-id)]
                   (when-not (shape-validator shape)
                     (add! (explain-at shape-explainer
                                       (conj path :objects shape-id)
                                       shape))))))))))

     (doseq [component-id (:components touched)]
       (let [path      [:components component-id]
             component (some-> (get (:components data) component-id) realize)]
         (add! (key-errors path component-id))
         (when-not (or (nil? component) (container-validator component))
           (add! (explain-at container-explainer path component)))))

     (doseq [key (:root touched)]
       (when-let [[validator explainer] (get root-entries key)]
         (if (contains? data key)
           (let [value (realize (get data key))]
             (when-not (validator value)
               (add! (explain-at explainer [key] value))))
           (when (contains? required-root-keys key)
             (add! (explain-at explainer [key] nil))))))

     @errors)))

(defn check!
  "Like `check`, but raises the exception `check-file-data` raises when
  any touched entity is invalid. Returns `data` otherwise."
  ([data touched]
   (check! data touched identity))
  ([data touched realize]
   (when-let [errors (seq (check data touched realize))]
     (ex/raise :type :assertion
               :code :data-validation
               :hint "invalid file data"
               ::sm/explain {:errors (vec errors)}))
   data))
