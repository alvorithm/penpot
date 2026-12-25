;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.tour-camera-test
  (:require
   [app.common.data :as d]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.test-helpers.composable.core :as tm]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.test-helpers.shapes :as cths]
   [app.main.data.workspace.tours.camera :as camera]
   [app.main.data.workspace.viewport :as dwv]
   [app.main.data.workspace.zoom :as dwz]
   [app.main.store :as st]
   [cljs.test :as t :include-macros true]
   [frontend-tests.composable-tests.interpreter :as ftm]
   [frontend-tests.helpers.async :as async]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each ftm/fixture)

(def ^:private viewport (grc/make-rect 0 0 1200 800))

(def ^:private options {:scale 0.75 :dx 0.18 :dy -0.1})

(defn- same-view?
  [a b]
  (every? (fn [attr] (mth/close? (get a attr) (get b attr) 1e-6))
          [:zoom :x :y]))

(defn- get-anchored-point
  "The horizontal page point that has the same place on the screen in both
  views."
  [a b]
  (/ (- (* (:zoom b) (:x b)) (* (:zoom a) (:x a)))
     (- (:zoom b) (:zoom a))))

(defn- open-file
  "Opens a file with a card far from the view. Returns the world of a tour."
  []
  (let [file (-> (cthf/sample-file :file)
                 (cths/add-sample-shape :card
                                        :type :rect
                                        :x 2000 :y 1000
                                        :width 300 :height 200))]
    (ftm/install-situation (tm/make-situation file))
    (st/emit! #(assoc % :workspace-local {:zoom 1
                                          :zoom-inverse 1
                                          :vport viewport
                                          :vbox viewport
                                          :selected (d/ordered-set)}))
    {:roles   {:card (cthi/id :card)}
     :objects (:objects (cthf/current-page file))}))

(defn- get-current-view
  []
  (camera/get-view (:workspace-local @st/state)))

(defn- get-card-target
  []
  (camera/get-target viewport (grc/make-rect 2000 1000 300 200) options))

;; --- GEOMETRY

(t/deftest the-target-is-fit-then-zoom-then-shift
  (open-file)
  (let [apply-event (fn [state event] (ptk/update event state))
        state       (-> @st/state
                        (apply-event (dwz/fit-to-shapes [(cthi/id :card)]))
                        (apply-event (dwz/set-zoom (:scale options))))
        vbox        (get-in state [:workspace-local :vbox])
        state       (apply-event state (dwv/update-viewport-position
                                        {:x #(+ % (* (:dx options) (:width vbox)))
                                         :y #(+ % (* (:dy options) (:height vbox)))}))]
    (t/is (same-view? (camera/get-view (:workspace-local state))
                      (get-card-target)))))

(t/deftest a-placed-view-reads-back-the-same
  (let [view  {:zoom 2.5 :x 340 :y -120}
        local (camera/place-view {:zoom 1 :vport viewport :vbox viewport} view)]
    (t/is (same-view? view (camera/get-view local)))
    (t/is (mth/close? 480 (get-in local [:vbox :width])))
    (t/is (mth/close? 0.4 (:zoom-inverse local)))))

(t/deftest a-glide-goes-straight-from-one-view-to-the-other
  (let [from {:zoom 0.5 :x 0 :y 0}
        to   {:zoom 2 :x 900 :y 300}
        half (camera/interpolate from to 0.5)]
    (t/is (= from (camera/interpolate from to 0)))
    (t/is (= to (camera/interpolate from to 1)) "the end is exact")
    (t/is (mth/close? 1 (:zoom half)) "equal times change the zoom by equal factors")
    (t/is (mth/close? (get-anchored-point from to)
                      (get-anchored-point from half))
          "the movement keeps one page point in its place on the screen")))

(t/deftest a-glide-without-zoom-is-an-even-pan
  (let [from {:zoom 1 :x 0 :y 100}
        to   {:zoom 1 :x 400 :y 0}]
    (t/is (same-view? {:zoom 1 :x 100 :y 75} (camera/interpolate from to 0.25)))))

(t/deftest the-ease-is-symmetric
  (t/is (= 0 (camera/ease-in-out 0)))
  (t/is (= 0.5 (camera/ease-in-out 0.5)))
  (t/is (= 1 (camera/ease-in-out 1)))
  (t/is (mth/close? 1 (+ (camera/ease-in-out 0.2) (camera/ease-in-out 0.8)))))

;; --- MOVEMENT

(t/deftest ^:async a-glide-ends-on-its-target
  (let [world (open-file)]
    (st/emit! (camera/glide-to world [:card :gone] options))
    (t/is (same-view? {:zoom 1 :x 600 :y 400} (get-current-view)) "it starts from the current view")
    (await (async/wait-for-store st/state
                                 #(same-view? (get-card-target) (get-current-view))
                                 "the view is on the card"))
    (t/is (empty? (get-in @st/state [:workspace-undo :items])))))

(t/deftest ^:async the-reader-takes-the-view-from-a-glide
  (let [world (open-file)]
    (st/emit! (camera/glide-to world [:card] options))
    (await (async/wait-for-store st/state
                                 #(not= 1 (:zoom (get-current-view)))
                                 "the view is moving"))
    (st/emit! (dwv/update-viewport-position {:x #(+ % 10)}))
    (let [view (get-current-view)]
      ;; Longer than several frames, shorter than a whole glide.
      (await (js/Promise. (fn [resolve] (js/setTimeout resolve 100))))
      (t/is (= view (get-current-view))))))

(t/deftest a-glide-to-missing-shapes-stays
  (open-file)
  (let [local (:workspace-local @st/state)]
    (st/emit! (camera/glide-to {} [:card] options))
    (t/is (identical? local (:workspace-local @st/state)))))
