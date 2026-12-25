;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.tour-stroke-per-side-test
  (:require
   [app.common.data :as d]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.shape :as cts]
   [app.common.types.shape-tree :as ctst]
   [app.common.types.stroke :as stroke]
   [app.common.uuid :as uuid]
   [app.main.data.workspace.tours.stroke-per-side :refer [tour]]
   [app.main.data.workspace.tours.world :as tw]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.state :as ths]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each {:before cthi/reset-idmap!})

(def ^:private side-attrs
  {:top    :stroke-width-top
   :right  :stroke-width-right
   :bottom :stroke-width-bottom
   :left   :stroke-width-left})

(defn- get-roles
  [scene]
  (into {} (keep (fn [{:keys [id] :as shape}]
                   (when-let [role (:tour/role shape)]
                     [role id])))
        scene))

(defn- get-shapes
  [scene]
  (map #(dissoc % :tour/role) scene))

(defn- make-world
  "The world of a freshly laid scene."
  []
  (let [scene ((:scene tour))
        roles (get-roles scene)]
    {:tour     {:roles roles}
     :roles    roles
     :objects  (d/index-by :id (get-shapes scene))
     :selected (d/ordered-set)
     :local    {}}))

(defn- select
  [world role]
  (assoc world :selected (d/ordered-set (get-in world [:roles role]))))

(defn- set-sides
  [world role widths]
  (update-in world [:objects (get-in world [:roles role]) :strokes 0]
             (fn [value]
               (reduce-kv (fn [value side width]
                            (stroke/set-width-to-single-side value (get side-attrs side) width))
                          value
                          widths))))

(defn- get-step
  [id]
  (d/seek #(= id (:id %)) (:steps tour)))

(defn- get-done
  "The ids of the tasks of `step` that `world` fulfils."
  [step world]
  (into #{} (comp (filter #((:done? %) world)) (map :id)) (:tasks step)))

(defn- get-task-ids
  [step]
  (into #{} (map :id) (:tasks step)))

(def ^:private steps-with-tasks
  (filter (comp seq :tasks) (:steps tour)))

(t/deftest scene-is-valid
  (let [scene ((:scene tour))]
    (t/testing "every shape passes the schema"
      (doseq [shape (get-shapes scene)]
        (t/is (some? (cts/check-shape shape)) (:name shape))))

    (t/testing "parents come before their children"
      (reduce (fn [seen {:keys [id parent-id frame-id name]}]
                (t/is (contains? seen parent-id) name)
                (t/is (contains? seen frame-id) name)
                (conj seen id))
              #{uuid/zero}
              scene))

    (t/testing "ids and roles are unique"
      (t/is (apply distinct? (map :id scene)))
      (t/is (apply distinct? (keep :tour/role scene))))))

(t/deftest steps-point-at-the-scene
  (let [roles (get-roles ((:scene tour)))]
    (t/is (apply distinct? (map :id (:steps tour))))
    (doseq [{:keys [id anchor]} (:steps tour)
            :when (:shape anchor)]
      (t/is (contains? roles (:shape anchor)) (name id)))))

(t/deftest reader-can-pick-the-shapes-of-the-exercises
  (let [world (make-world)]
    (doseq [role [:quote :header :present]]
      (t/is (not (:blocked (tw/get-shape world role))) (name role)))
    (t/is (true? (:blocked (tw/get-shape world :model)))
          "the model cannot be edited to match the present")))

(t/deftest fresh-scene-fulfils-no-task
  (let [world (make-world)]
    (doseq [step steps-with-tasks]
      (t/is (= #{} (get-done step world)) (name (:id step))))))

(t/deftest missing-shapes-fulfil-no-task
  (doseq [world [(assoc (make-world) :objects {})
                 (assoc (make-world) :roles {} :tour {:roles {}})]
          step  steps-with-tasks]
    (t/is (= #{} (get-done step world)) (name (:id step)))
    (t/is (empty? ((:solve step) world)) (name (:id step)))))

(t/deftest accent-checks
  (let [step  (get-step :accent)
        world (select (make-world) :quote)]
    (t/testing "a left accent on its own is half of the exercise"
      (t/is (= #{:left} (get-done step (set-sides world :quote {:left 6})))))

    (t/testing "one side left at 1 keeps the second task open"
      (t/is (= #{:left} (get-done step (set-sides world :quote {:left 4 :top 0 :right 0})))))

    (t/testing "a thin left side keeps the first task open"
      (t/is (= #{:others} (get-done step (set-sides world :quote {:left 3 :top 0 :right 0 :bottom 0})))))

    (t/testing "four or more, decimals included"
      (doseq [left [4 4.5 12]]
        (t/is (= #{:left :others}
                 (get-done step (set-sides world :quote {:left left :top 0 :right 0 :bottom 0}))))))))

(t/deftest divider-checks
  (let [step  (get-step :divider)
        world (select (make-world) :header)]
    (t/testing "the width that the bottom side already has is enough"
      (t/is (= #{:selected :bottom}
               (get-done step (set-sides world :header {:top 0 :right 0 :left 0})))))

    (t/testing "another side with a width keeps the task open"
      (t/is (= #{:selected}
               (get-done step (set-sides world :header {:top 0 :right 0 :left 0.5})))))

    (t/testing "no stroke at all is not a divider"
      (t/is (= #{:selected}
               (get-done step (set-sides world :header {:top 0 :right 0 :bottom 0 :left 0})))))))

(t/deftest challenge-checks
  (let [step  (get-step :challenge)
        world (make-world)]
    (t/testing "the present matches the model once its top is open"
      (let [world (set-sides world :present {:top 0})]
        (t/is (= #{:match} (get-done step world)))
        (t/is (= (tw/side-widths (tw/get-shape world :model))
                 (tw/side-widths (tw/get-shape world :present))))))

    (t/testing "near misses"
      (t/is (= #{} (get-done step (set-sides world :present {:right 8 :bottom 8 :left 8}))))
      (t/is (= #{} (get-done step (set-sides world :present {:top 0 :left 7}))))
      (t/is (= #{} (get-done step (set-sides world :present {:top 0 :right 0 :bottom 0 :left 0})))))))

(defn- make-file
  "A file whose page holds `scene`."
  [scene]
  (let [file    (cthf/sample-file :file)
        page-id (cthf/current-page-id file)]
    (update-in file [:data :pages-index page-id]
               (fn [page]
                 (reduce (fn [page {:keys [id frame-id parent-id] :as shape}]
                           (ctst/add-shape id shape page frame-id parent-id nil false))
                         page
                         (get-shapes scene))))))

(defn- solve-step
  "Runs the `:solve` of `step` on a store of its own. A promise of the world
  it leaves."
  [file roles step]
  (let [store (ths/setup-store file)]
    (ptk/emit! store #(assoc % :tour {:roles roles}))
    (-> (ths/run-store-promise store ((:solve step) (tw/get-world @store)))
        (.then tw/get-world))))

(t/deftest ^:async show-me-fulfils-every-step
  ;; Each step starts from the fresh scene, as when the reader skips to it.
  (let [scene  ((:scene tour))
        file   (make-file scene)
        roles  (get-roles scene)
        worlds (await (js/Promise.all
                       (into-array (map #(solve-step file roles %) steps-with-tasks))))]
    (doseq [[step world] (map vector steps-with-tasks worlds)]
      (t/is (= (get-task-ids step) (get-done step world)) (name (:id step))))))
