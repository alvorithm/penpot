;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.tour-design-tokens-test
  (:require
   [app.common.data :as d]
   [app.common.geom.align :as gal]
   [app.common.geom.shapes :as gsh]
   [app.common.test-helpers.files :as cthf]
   [app.common.types.pages-list :as ctpl]
   [app.common.types.shape :as cts]
   [app.common.types.shape-tree :as ctst]
   [app.common.types.tokens-lib :as ctob]
   [app.main.data.workspace.tours.design-tokens :as dt]
   [app.main.data.workspace.tours.world :as tw]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.pages :as thp]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]
   [frontend-tests.tokens.helpers.state :as tohs]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before (fn []
             (thp/reset-idmap!)
             (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

;; --- HELPERS

(defn- get-roles
  [shapes]
  (into {}
        (keep (fn [{:keys [id] :as shape}]
                (when-let [role (:tour/role shape)]
                  [role id])))
        shapes))

(defn- make-world
  "The world as the reader finds it: the scene and the tokens in place, the
  layers panel open, and nothing selected."
  []
  (let [shapes ((:scene dt/tour))
        tokens (#'dt/make-tokens)]
    {:roles         (get-roles shapes)
     :objects       (d/index-by :id shapes)
     :selected      (d/ordered-set)
     :layout        #{:sitemap :layers}
     :local         {:vport {:width 1260 :height 1080}}
     :tokens-lib    (:tokens-lib tokens)
     :tokens-status (:tokens-status tokens)}))

(defn- get-step
  [step-id]
  (d/seek #(= step-id (:id %)) (:steps dt/tour)))

(defn- done?
  [world step-id task-id]
  (let [task (d/seek #(= task-id (:id %)) (:tasks (get-step step-id)))]
    (boolean ((:done? task) world))))

(defn- step-done?
  [world step-id]
  (every? #(done? world step-id (:id %)) (:tasks (get-step step-id))))

(defn- apply-tokens
  [world role applied-tokens]
  (assoc-in world [:objects (get-in world [:roles role]) :applied-tokens] applied-tokens))

(defn- set-accent
  [{:keys [tokens-lib] :as world} value]
  (let [set-id (ctob/get-id (first (ctob/get-sets tokens-lib)))
        token  (get (ctob/get-tokens tokens-lib set-id) "color.accent")]
    (assoc world :tokens-lib
           (ctob/update-token tokens-lib set-id (:id token)
                              #(ctob/make-token (assoc (into {} %) :value value))))))

;; --- DEFINITION

(t/deftest the-scene-holds-valid-shapes-with-one-hard-coded-color
  (let [shapes ((:scene dt/tour))
        roles  (get-roles shapes)
        ids    (into #{} (map :id) shapes)]
    (doseq [shape shapes]
      (t/is (some? (cts/check-shape (dissoc shape :tour/role)))))
    (t/is (= (count shapes) (count ids)))
    (t/is (= #{:invitation :band :button :badge} (set (keys roles))))
    (t/is (= 1 (->> shapes
                    (filter #(contains? #{:band :button :badge} (:tour/role %)))
                    (map #(get-in % [:fills 0 :fill-color]))
                    (distinct)
                    (count))))))

(t/deftest steps-are-unique-and-point-at-shapes-of-the-scene
  (let [steps (:steps dt/tour)
        roles (get-roles ((:scene dt/tour)))]
    (t/is (= (count steps) (count (into #{} (map :id) steps))))
    (doseq [{:keys [id anchor]} steps
            :when (:shape anchor)]
      (t/is (contains? roles (:shape anchor)) (str id)))))

(t/deftest the-views-leave-the-card-and-the-toolbar-free
  (let [shapes ((:scene dt/tour))
        scene  (gsh/shapes->rect (filter #(contains? #{:invitation :badge} (:tour/role %)) shapes))]
    (doseq [[width height] [[1260 1080] [1260 940] [780 900] [780 760]]
            insets         [{:left 408} {:right 408} {:bottom 400}]]
      (let [vport {:width width :height height}
            {:keys [scale dx dy]} (#'dt/get-framing vport insets)
            fit   (gal/adjust-to-viewport vport scene {:padding 40})
            zoom  (* scale (/ width (:width fit)))
            half  (/ (* zoom (:width scene)) 2)
            tall  (/ (* zoom (:height scene)) 2)
            x     (* width (- 0.5 dx))
            y     (* height (- 0.5 dy))
            label (str width "x" height " " insets)]
        (t/is (<= (:left insets 0) (- x half)) label)
        (t/is (<= (+ x half) (- width (:right insets 0))) label)
        (t/is (<= 72 (- y tall)) label)
        (t/is (<= (+ y tall) (- height (:bottom insets 0))) label)))))

;; --- PREDICATES

(t/deftest no-task-is-done-on-the-fresh-scene
  (let [world (make-world)]
    (doseq [{step-id :id tasks :tasks} (:steps dt/tour)
            {task-id :id} tasks]
      (t/is (false? (done? world step-id task-id)) (str step-id " " task-id)))))

(t/deftest predicates-and-events-survive-an-empty-world
  (doseq [world [{}
                 (dissoc (make-world) :tokens-lib :tokens-status)
                 (assoc (make-world) :objects {})
                 (assoc (make-world) :tokens-lib (ctob/make-tokens-lib))]
          {:keys [id tasks solve enter]} (conj (:steps dt/tour)
                                               (assoc (:recap dt/tour) :id :recap))]
    (doseq [task tasks]
      (t/is (not ((:done? task) world)) (str id " " (:id task))))
    (doseq [events [solve enter]
            :when (some? events)]
      (t/is (vector? (events world)) (str id)))))

(t/deftest the-panel-is-open-only-when-the-sidebar-shows-it
  (let [open? #(done? (assoc (make-world) :layout %) :open :panel)]
    (t/is (true? (open? #{:tokens})))
    (t/is (false? (open? #{:tokens :sitemap :layers})) "layers take the place of tokens")
    (t/is (false? (open? #{:tokens :assets})))
    (t/is (false? (open? #{:tokens :collapse-left-sidebar})))))

(t/deftest the-band-has-to-be-the-only-selected-shape
  (let [world (make-world)
        band  (get-in world [:roles :band])
        badge (get-in world [:roles :badge])]
    (t/is (true? (done? (assoc world :selected (d/ordered-set band)) :apply :select-band)))
    (t/is (false? (done? (assoc world :selected (d/ordered-set badge)) :apply :select-band)))
    (t/is (false? (done? (assoc world :selected (d/ordered-set band badge)) :apply :select-band)))))

(t/deftest the-accent-has-to-be-on-the-fill
  (doseq [[step-id role] [[:apply :band] [:spread :button] [:spread :badge]]]
    (let [world (make-world)
          with  #(done? (apply-tokens world role %) step-id role)]
      (t/is (true? (with {:fill "color.accent"})))
      (t/is (false? (with {:fill "color.other"})) "another token")
      (t/is (false? (with {:stroke-color "color.accent"})) "on the stroke"))))

(t/deftest each-shape-of-the-spread-has-its-own-task
  (let [world (apply-tokens (make-world) :button {:fill "color.accent"})]
    (t/is (true? (done? world :spread :button)))
    (t/is (false? (done? world :spread :badge)))))

(t/deftest the-accent-changes-only-with-another-color
  (let [with #(done? (set-accent (make-world) %) :change :value)]
    (t/is (true? (with "#0f8a6a")))
    (t/is (true? (with "rgb(15, 138, 106)")))
    (t/is (true? (with "rgba(228, 87, 46, 0.5)")) "another opacity")
    (t/is (true? (with "{color.other}")) "a reference")
    (t/is (false? (with "#E4572E")) "the same color in capitals")
    (t/is (false? (with "rgb(228, 87, 46)")) "the same color in another format")))

(t/deftest the-challenge-needs-the-four-corners
  (let [world (make-world)
        with  #(done? (apply-tokens world :button %) :challenge :radius)
        soft  {:r1 "radius.soft" :r2 "radius.soft" :r3 "radius.soft" :r4 "radius.soft"}]
    (t/is (true? (with soft)))
    (t/is (true? (with (assoc soft :fill "color.accent"))))
    (t/is (false? (with (dissoc soft :r3))) "three corners")
    (t/is (false? (with (assoc soft :r1 "radius.hard"))) "another token")
    (t/is (false? (done? (apply-tokens world :badge soft) :challenge :radius)) "another shape")))

;; --- PLAY

(defn- make-store
  "A store with the scene laid, as the engine leaves it before `:setup`."
  []
  (let [shapes ((:scene dt/tour))
        file   (cthf/sample-file :file)
        page   (cthf/current-page file)
        file   (reduce (fn [file {:keys [id frame-id parent-id] :as shape}]
                         (let [shape (dissoc shape :tour/role)]
                           (update file :data ctpl/update-page (:id page)
                                   #(ctst/add-shape id shape % frame-id parent-id nil true))))
                       file
                       shapes)
        store  (ths/setup-store file)]
    (ptk/emit! store (tohs/watch-undo-stack))
    (ptk/emit! store (ptk/reify ::set-tour
                       ptk/UpdateEvent
                       (update [_ state]
                         (assoc state :tour {:id :design-tokens
                                             :roles (get-roles shapes)}))))
    store))

(defn- emit-all
  [store events]
  (doseq [event events]
    (ptk/emit! store event)))

(defn- get-fill-colors
  [world]
  (into #{}
        (map #(str/lower (get-in (tw/get-shape world %) [:fills 0 :fill-color])))
        [:band :button :badge]))

(t/deftest ^:async show-me-alone-completes-every-exercise
  (let [store (make-store)
        world #(tw/get-world @store)
        undos #(count (get-in @store [:workspace-undo :items]))]
    (emit-all store ((:setup dt/tour) (world)))
    (await (async/wait-for-store store
                                 #(some? (ctob/get-set-by-name (:tokens-lib (world)) "Invitation"))
                                 "the tokens are in the file"))

    ;; Opening the panel navigates, which needs a browser
    (emit-all store ((:solve (get-step :apply)) (world)))
    (await (async/wait-for-store store
                                 #(and (step-done? (world) :apply) (pos? (undos)))
                                 "the band has the token"))
    (t/is (= 1 (undos)) "one entry for the solution, none for the setup")

    (emit-all store ((:solve (get-step :spread)) (world)))
    (await (async/wait-for-store store #(step-done? (world) :spread) "the others have the token"))
    (t/is (= #{"#e4572e"} (get-fill-colors (world))))

    (emit-all store ((:solve (get-step :change)) (world)))
    (await (async/wait-for-store store #(= #{"#0f8a6a"} (get-fill-colors (world))) "the shapes follow"))
    (t/is (true? (step-done? (world) :change)))

    (emit-all store ((:solve (get-step :challenge)) (world)))
    (await (async/wait-for-store store #(step-done? (world) :challenge) "the button is round"))
    (t/is (= 16 (:r1 (tw/get-shape (world) :button))))))
