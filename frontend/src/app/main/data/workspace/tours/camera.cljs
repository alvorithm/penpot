;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.workspace.tours.camera
  "Moves the view of a guided tour from one place to the next, so the reader
  sees where it goes.

  A view is `{:zoom n :x n :y n}`, with the page point at the centre of the
  viewport. It does not depend on the size of the viewport, so a sidebar
  that opens on the way does not disturb the movement."
  (:require
   [app.common.geom.align :as gal]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.main.constants :as mconst]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace :as-alias dw]
   [app.main.data.workspace.pages :as-alias dwpg]
   [app.main.data.workspace.tours.world :as world]
   [app.main.data.workspace.viewport-wasm :as dwvw]
   [app.main.store :as st]
   [app.util.globals :as globals]
   [app.util.mouse :as mse]
   [app.util.timers :as tm]
   [beicon.v2.core :as rx]
   [potok.v2.core :as ptk]))

(def ^:private duration-ms 550)

(def ^:private min-zoom 0.01)
(def ^:private max-zoom 200)

;; --- PURE GEOMETRY

(defn get-view
  "The view that `local`, the `:workspace-local` of the state, shows."
  [{:keys [zoom vbox]}]
  (let [{:keys [x y width height]} vbox]
    {:zoom zoom
     :x    (+ x (/ width 2))
     :y    (+ y (/ height 2))}))

(defn get-target
  "The view that fits `rect` in `vport`, zooms by `scale` around its centre,
  and then moves by `dx` and `dy`, fractions of the visible width and
  height."
  [vport rect {:keys [scale dx dy] :or {scale 1 dx 0 dy 0}}]
  (let [fit  (gal/adjust-to-viewport vport rect
                                     {:padding 40
                                      :min-zoom min-zoom
                                      :min-screen-padding mconst/viewport-fit-min-padding})
        zoom (-> (/ (:width vport) (:width fit))
                 (* scale)
                 (mth/max min-zoom)
                 (mth/min max-zoom))]
    {:zoom zoom
     :x    (+ (:x fit) (/ (:width fit) 2) (/ (* dx (:width vport)) zoom))
     :y    (+ (:y fit) (/ (:height fit) 2) (/ (* dy (:height vport)) zoom))}))

(defn ease-in-out
  [t]
  (if (< t 0.5)
    (* 4 t t t)
    (- 1 (/ (mth/pow (- 2 (* 2 t)) 3) 2))))

(defn interpolate
  "The view at `t`, from 0 to 1, of the way between two views.

  The zoom changes by the same factor in equal times. The centre follows
  the visible size, so one page point keeps its place on the screen: the
  eye sees one straight zoom, not a pan and a zoom that curve together."
  [from to t]
  (cond
    (<= t 0) from
    (>= t 1) to
    :else
    (let [ratio (/ (:zoom to) (:zoom from))
          way   (if (mth/close? ratio 1 0.001)
                  t
                  (/ (- 1 (mth/pow ratio (- t)))
                     (- 1 (/ 1 ratio))))]
      {:zoom (* (:zoom from) (mth/pow ratio t))
       :x    (+ (:x from) (* way (- (:x to) (:x from))))
       :y    (+ (:y from) (* way (- (:y to) (:y from))))})))

(defn place-view
  "`local` showing `view`."
  [{:keys [vport] :as local} {:keys [zoom x y]}]
  (let [width  (/ (:width vport) zoom)
        height (/ (:height vport) zoom)]
    (-> local
        (assoc :zoom zoom)
        (assoc :zoom-inverse (/ 1 zoom))
        (update :vbox merge (grc/make-rect (- x (/ width 2))
                                           (- y (/ height 2))
                                           width
                                           height)))))

;; --- MOVEMENT

(defn- jump?
  "True when nobody would see the movement, or the reader asked for none."
  []
  (or (true? (.-hidden ^js globals/document))
      (.-matches ^js (.matchMedia ^js globals/window "(prefers-reduced-motion: reduce)"))))

(defn- get-progress-s
  "Emits the share of `duration` gone by on each animation frame, and ends
  with 1. A hidden page paints no frames, so hiding it goes to the end."
  [duration]
  (rx/create
   (fn [subs]
     (let [frame-id (volatile! nil)
           start    (volatile! nil)
           finish   (fn []
                      (rx/push! subs 1)
                      (rx/end! subs))
           on-hide  (fn [_]
                      (when (true? (.-hidden ^js globals/document))
                        (finish)))
           on-frame (fn on-frame [_]
                      (let [now   (js/performance.now)
                            start (or @start (vreset! start now))
                            t     (/ (- now start) duration)]
                        (if (>= t 1)
                          (finish)
                          (do
                            (vreset! frame-id (tm/raf on-frame))
                            (rx/push! subs t)))))]
       (.addEventListener ^js globals/document "visibilitychange" on-hide)
       (vreset! frame-id (tm/raf on-frame))
       (fn []
         (.removeEventListener ^js globals/document "visibilitychange" on-hide)
         (tm/cancel-af! @frame-id))))))

(defn- moved-elsewhere?
  "True when something else, such as the wheel, moved the view after the
  glide put it at `placed`. A new viewport size does not count."
  [placed local]
  (and (not (identical? (:vbox placed) (:vbox local)))
       (= (:vport placed) (:vport local))))

(defn- glide-stopper?
  [event]
  (or (contains? #{::glide-to
                   ::dwpg/finalize-page
                   ::dw/finalize-workspace}
                 (ptk/type event))
      (and (mse/mouse-event? event)
           (mse/mouse-down-event? event))))

(defn- lookup-target
  "Read on each frame: the viewport may change size on the way."
  [state ids opts]
  (let [objects (dsh/lookup-page-objects state)
        vport   (get-in state [:workspace-local :vport])
        rect    (gsh/shapes->rect (keep #(get objects %) ids))]
    (when (and (some? vport) (some? rect))
      (get-target vport rect opts))))

(defn- move-view
  [from ids opts t placed]
  (ptk/reify ::move-view
    ptk/UpdateEvent
    (update [_ state]
      (let [target (when-not (dwvw/render-context-lost? state)
                     (lookup-target state ids opts))]
        (if (some? target)
          (let [local (place-view (:workspace-local state)
                                  (interpolate from target t))]
            (vreset! placed local)
            (assoc state :workspace-local local))
          state)))

    ptk/EffectEvent
    (effect [_ state _]
      (dwvw/maybe-sync-workspace-local-viewport! state))))

(defn glide-to
  "Moves the view from where it is to the shapes of `roles`: fits them, steps
  back by `scale`, and shifts by `dx` and `dy`, fractions of the visible
  size. Stops where it is when the reader takes the view, or for a newer
  glide."
  [world roles opts]
  (let [ids (into [] (keep #(:id (world/get-shape world %))) roles)]
    (ptk/reify ::glide-to
      ptk/WatchEvent
      (watch [_ state stream]
        (when (some? (lookup-target state ids opts))
          (let [local  (:workspace-local state)
                from   (get-view local)
                placed (volatile! local)]
            (if (jump?)
              (rx/of (move-view from ids opts 1 placed))
              (->> (get-progress-s duration-ms)
                   (rx/take-while (fn [_]
                                    (not (moved-elsewhere? @placed (:workspace-local @st/state)))))
                   (rx/map #(move-view from ids opts (ease-in-out %) placed))
                   (rx/take-until (rx/filter glide-stopper? stream))))))))))
