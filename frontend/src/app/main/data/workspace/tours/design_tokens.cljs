;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.workspace.tours.design-tokens
  "The guided tour of design tokens: one color, named once, on three shapes."
  (:require
   [app.common.data :as d]
   [app.common.files.changes-builder :as pcb]
   [app.common.math :as mth]
   [app.common.types.shape :as cts]
   [app.common.types.text :as txt]
   [app.common.types.token :as ctt]
   [app.common.types.tokens-lib :as ctob]
   [app.common.types.tokens-status :as ctos]
   [app.common.uuid :as uuid]
   [app.main.data.common :as dcm]
   [app.main.data.helpers :as dsh]
   [app.main.data.tinycolor :as tinycolor]
   [app.main.data.workspace.layout :as dwly]
   [app.main.data.workspace.selection :as dws]
   [app.main.data.workspace.tokens.application :as dwta]
   [app.main.data.workspace.tokens.library-edit :as dwtl]
   [app.main.data.workspace.tokens.propagation :as dwtp]
   [app.main.data.workspace.tours.camera :as camera]
   [app.main.data.workspace.tours.world :as tw]
   [app.util.i18n :refer [tr]]
   [beicon.v2.core :as rx]
   [cuerdas.core :as str]
   [potok.v2.core :as ptk]))

(def ^:private accent-name "color.accent")
(def ^:private radius-name "radius.soft")

(def ^:private plain-blue "#3366ff")
(def ^:private accent-value "#e4572e")
(def ^:private changed-accent-value "#0f8a6a")
(def ^:private radius-value "16")

;; --- SCENE

(defn- make-fills
  ([color] (make-fills color 1))
  ([color opacity] [{:fill-color color :fill-opacity opacity}]))

(defn- make-text
  [{:keys [text color size weight align valign] :as props}]
  (let [content (txt/change-text {:vertical-align (or valign "top")}
                                 text
                                 :fills (make-fills color)
                                 :font-size size
                                 :font-weight (if (= weight :bold) "700" "400")
                                 :font-variant-id (if (= weight :bold) "bold" "regular")
                                 :text-align (or align "left"))]
    (-> props
        (dissoc :text :color :size :weight :align :valign)
        (assoc :type :text
               :name (str/replace text "\n" " ")
               :grow-type :fixed
               :content content)
        (cts/setup-shape))))

(defn- make-label
  "White text centered on a shape. Locked, so a click reaches the shape."
  [props]
  (make-text (assoc props
                    :color "#ffffff"
                    :weight :bold
                    :align "center"
                    :valign "center"
                    :blocked true)))

(defn- make-light
  "Decoration of the header. Locked, so a click reaches the header."
  [props]
  (cts/setup-shape (assoc props
                          :type :circle
                          :name (tr "tours.design-tokens.scene.light")
                          :fills (make-fills "#ffffff" 0.16)
                          :blocked true)))

(defn- make-scene
  []
  (let [board-id (uuid/next)
        in-board {:parent-id board-id :frame-id board-id}]
    [(cts/setup-shape {:type :frame
                       :id board-id
                       :tour/role :invitation
                       :name (tr "tours.design-tokens.scene.invitation")
                       :x 0 :y 0 :width 360 :height 440
                       :r1 12 :r2 12 :r3 12 :r4 12
                       :show-content false
                       :fills (make-fills "#ffffff")
                       :shadow [{:id (uuid/next)
                                 :style :drop-shadow
                                 :color {:color "#1f2937" :opacity 0.16}
                                 :offset-x 0
                                 :offset-y 8
                                 :blur 24
                                 :spread 0
                                 :hidden false}]})

     (cts/setup-shape (merge in-board
                             {:type :rect
                              :tour/role :band
                              :name (tr "tours.design-tokens.scene.header")
                              :x 0 :y 0 :width 360 :height 150
                              :fills (make-fills plain-blue)}))
     (make-light (merge in-board {:x 236 :y -56 :width 176 :height 176}))
     (make-light (merge in-board {:x 150 :y 84 :width 96 :height 96}))

     (make-text (merge in-board
                       {:text (tr "tours.design-tokens.scene.title")
                        :color "#1f2937" :size "30" :weight :bold
                        :x 32 :y 182 :width 296 :height 40}))
     (make-text (merge in-board
                       {:text (tr "tours.design-tokens.scene.date")
                        :color "#4b5563" :size "16"
                        :x 32 :y 236 :width 296 :height 24}))
     (make-text (merge in-board
                       {:text (tr "tours.design-tokens.scene.program")
                        :color "#4b5563" :size "16"
                        :x 32 :y 264 :width 296 :height 24}))

     (cts/setup-shape (merge in-board
                             {:type :rect
                              :tour/role :button
                              :name (tr "tours.design-tokens.scene.button")
                              :x 32 :y 348 :width 296 :height 52
                              :fills (make-fills plain-blue)}))
     (make-label (merge in-board
                        {:text (tr "tours.design-tokens.scene.button-label")
                         :size "18"
                         :x 32 :y 348 :width 296 :height 52}))

     (cts/setup-shape {:type :circle
                       :tour/role :badge
                       :name (tr "tours.design-tokens.scene.badge")
                       :x 412 :y 24 :width 140 :height 140
                       :fills (make-fills plain-blue)})
     (make-label {:text (tr "tours.design-tokens.scene.badge-label")
                  :size "22"
                  :x 412 :y 24 :width 140 :height 140})]))

(defn- make-tokens
  []
  (let [set-id    (uuid/next)
        set-name  "Invitation"
        token-set (ctob/make-token-set :id set-id :name set-name)]
    {:set-id        set-id
     :tokens-lib    (-> (ctob/make-tokens-lib)
                        (ctob/add-set token-set)
                        (ctob/add-token set-id (ctob/make-token :name accent-name
                                                                :type :color
                                                                :value accent-value))
                        (ctob/add-token set-id (ctob/make-token :name radius-name
                                                                :type :border-radius
                                                                :value radius-value))
                        ;; Readers without a tokens status take the active sets from here
                        (ctob/add-theme (-> (ctob/make-hidden-theme)
                                            (ctob/enable-set set-name))))
     :tokens-status (ctos/make-tokens-status :active-theme-ids #{}
                                             :active-set-ids #{set-id})}))

(defn- add-tokens
  "What `dwtl/import-tokens-lib` does, without an undo entry: the scene is not
  in the history either, and undoing it would leave the tour without tokens."
  []
  (ptk/reify ::add-tokens
    ptk/WatchEvent
    (watch [it state _]
      (let [{:keys [set-id tokens-lib tokens-status]} (make-tokens)

            changes (-> (pcb/empty-changes it)
                        (pcb/with-library-data (dsh/lookup-file-data state))
                        (pcb/set-tokens-lib tokens-lib)
                        (pcb/set-tokens-status tokens-status)
                        (pcb/set-save-undo? false))]
        (rx/of (dwtp/commit-token-changes changes)
               (dwtl/unfold-token-types tokens-lib)
               (dwtl/set-selected-token-set-id set-id))))))

;; --- PREDICATES

(def ^:private flags-hiding-tokens
  "Layout flags that take the place of the Tokens panel, even with `:tokens` on."
  [:layers :assets :collapse-left-sidebar :shortcuts :debug-panel])

(defn- panel-open?
  [{:keys [layout]}]
  (and (contains? layout :tokens)
       (not-any? #(contains? layout %) flags-hiding-tokens)))

(defn- get-token-entry
  "The token called `token-name` and the id of its set; the last set wins, as
  when the tokens resolve."
  [{:keys [tokens-lib]} token-name]
  (when (some? tokens-lib)
    (->> (ctob/get-sets tokens-lib)
         (keep (fn [token-set]
                 (let [set-id (ctob/get-id token-set)]
                   (when-let [token (get (ctob/get-tokens tokens-lib set-id) token-name)]
                     {:set-id set-id :token token}))))
         (last))))

(defn- uses-token?
  [world role token-name attrs]
  (let [applied (:applied-tokens (tw/get-shape world role))]
    (every? #(= token-name (get applied %)) attrs)))

(defn- uses-accent?
  [world role]
  (uses-token? world role accent-name #{:fill}))

(defn- uses-radius?
  [world role]
  (uses-token? world role radius-name ctt/border-radius-keys))

(defn- normalize-color
  "One spelling per color. References and formulas stay as they are."
  [value]
  (if-let [color (tinycolor/valid-color value)]
    (tinycolor/->string color "rgb")
    value))

(defn- accent-changed?
  [world]
  (let [value (-> (get-token-entry world accent-name) :token :value)]
    (and (string? value)
         (not (str/blank? value))
         (not= (normalize-color value)
               (normalize-color accent-value)))))

;; --- VIEWS

(def ^:private scene-roles [:invitation :badge])

(def ^:private scene-aspect
  "Width by height of the invitation and the badge, with the margin of 40
  that a fit leaves around them."
  (/ 632 520))

(def ^:private toolbar-inset
  "Pixels of the view under the toolbar."
  72)

(def ^:private card-inset
  "Pixels the card takes at one side of the view: 352, and a gap of 28 at
  each side of it."
  408)

(def ^:private final-card-inset
  "Pixels the card of the end takes at the bottom of the view."
  400)

(defn- get-fit-width
  [width height]
  (mth/min width (* height scene-aspect)))

(defn- get-framing
  "Options of `camera/glide-to` that fit the scene in the part of the view
  that `insets`, in pixels, leave free."
  [{:keys [width height]} {:keys [left right bottom] :or {left 0 right 0 bottom 0}}]
  (let [free-width  (- width left right)
        free-height (- height toolbar-inset bottom)
        scale       (/ (get-fit-width free-width free-height)
                       (get-fit-width width height))]
    {:scale (mth/max 0.3 scale)
     :dx    (/ (- right left) 2 width)
     :dy    (/ (- bottom toolbar-inset) 2 height)}))

(defn- show-scene
  [world insets]
  (if-let [vport (get-in world [:local :vport])]
    [(camera/glide-to world scene-roles (get-framing vport insets))]
    []))

(defn- show-scene-beside-panel
  "The card stands between the left sidebar and the scene."
  [world]
  (show-scene world {:left card-inset}))

(defn- show-scene-beside-card
  "The card stands at the right of the scene."
  [world]
  (show-scene world {:right card-inset}))

;; --- EVENTS OF THE STEPS

(defn- show-sidebar
  [{:keys [layout]}]
  (into []
        (comp (filter #(contains? layout %))
              (map dwly/remove-layout-flag))
        [:collapse-left-sidebar :shortcuts :debug-panel]))

(defn- open-panel
  [world]
  (conj (show-sidebar world)
        (dcm/go-to-workspace :layout :tokens)))

(defn- show-tokens
  "Leaves the pills on screen and nothing selected: a click on a pill takes the
  token off when a selected shape already has it."
  [{:keys [selected tokens-lib] :as world}]
  (let [set-id (:set-id (get-token-entry world accent-name))]
    (cond-> []
      (seq selected)
      (conj (dws/deselect-all))

      (some? tokens-lib)
      (conj (dwtl/unfold-token-types tokens-lib)
            (dwtl/clear-tokens-paths))

      ;; Reads the unfolded types stored by the events above
      (some? set-id)
      (conj (dwtl/set-selected-token-set-id set-id))

      ;; Last: deselecting navigates too, with the layout the route had
      (not (panel-open? world))
      (into (open-panel world)))))

(defn- enter-token-step
  [world]
  (into (show-scene-beside-panel world) (show-tokens world)))

(defn- apply-to-roles
  "Selects the shapes of `roles` and applies the token, as a click on its pill.
  `toggle-token`, the event of the pill, would take the token off when one of
  the shapes has it on any attribute."
  [world token-name attributes roles]
  (let [token (:token (get-token-entry world token-name))
        ids   (into (d/ordered-set)
                    (keep #(:id (tw/get-shape world %)))
                    roles)]
    (if (and (some? token) (seq ids))
      [(dws/select-shapes ids)
       (dwta/apply-token {:token token
                          :attributes attributes
                          :shape-ids ids})]
      [])))

(defn- change-accent
  [world]
  (let [{:keys [set-id token]} (get-token-entry world accent-name)]
    (if (and (some? token) (not (accent-changed? world)))
      [(dwtl/update-token set-id (:id token) {:value changed-accent-value})]
      [])))

;; --- TOUR

(def ^:private accent-pill {:element (str "token-" accent-name)})

(def tour
  {:id    :design-tokens
   :scene make-scene
   :setup (fn [_] [(add-tokens)])
   :steps
   [{:id        :welcome
     :title     (fn [] (tr "tours.design-tokens.welcome.title"))
     :body      (fn [] (tr "tours.design-tokens.welcome.body"))
     :anchor    {:shape :invitation}
     :placement :right
     :enter     show-scene-beside-card}

    {:id        :open
     :title     (fn [] (tr "tours.design-tokens.open.title"))
     :body      (fn [] (tr "tours.design-tokens.open.body"))
     :hint      (fn [] (tr "tours.design-tokens.open.hint"))
     :anchor    {:element "tokens-tab"}
     :placement :right
     :enter     (fn [world] (into (show-scene-beside-panel world) (show-sidebar world)))
     :tasks     [{:id    :panel
                  :label (fn [] (tr "tours.design-tokens.open.task-panel"))
                  :done? panel-open?
                  :latch true}]
     :solve     open-panel}

    {:id        :apply
     :title     (fn [] (tr "tours.design-tokens.apply.title"))
     :body      (fn [] (tr "tours.design-tokens.apply.body"))
     :hint      (fn [] (tr "tours.design-tokens.apply.hint"))
     :anchor    accent-pill
     :placement :right
     :enter     enter-token-step
     :tasks     [{:id    :select-band
                  :label (fn [] (tr "tours.design-tokens.apply.task-select"))
                  :done? (fn [world] (tw/selected? world :band))
                  :latch true}
                 {:id    :band
                  :label (fn [] (tr "tours.design-tokens.apply.task-fill"))
                  :done? (fn [world] (uses-accent? world :band))}]
     :solve     (fn [world] (apply-to-roles world accent-name #{:fill} [:band]))}

    {:id        :spread
     :title     (fn [] (tr "tours.design-tokens.spread.title"))
     :body      (fn [] (tr "tours.design-tokens.spread.body"))
     :hint      (fn [] (tr "tours.design-tokens.spread.hint"))
     :anchor    accent-pill
     :placement :right
     :enter     enter-token-step
     :tasks     [{:id    :button
                  :label (fn [] (tr "tours.design-tokens.spread.task-button"))
                  :done? (fn [world] (uses-accent? world :button))}
                 {:id    :badge
                  :label (fn [] (tr "tours.design-tokens.spread.task-badge"))
                  :done? (fn [world] (uses-accent? world :badge))}]
     :solve     (fn [world] (apply-to-roles world accent-name #{:fill} [:button :badge]))}

    {:id        :change
     :title     (fn [] (tr "tours.design-tokens.change.title"))
     :body      (fn [] (tr "tours.design-tokens.change.body"))
     :hint      (fn [] (tr "tours.design-tokens.change.hint"))
     :anchor    accent-pill
     :placement :right
     ;; The edit window of the token opens beside the pill and below it
     :align     :end
     :enter     enter-token-step
     :tasks     [{:id    :value
                  :label (fn [] (tr "tours.design-tokens.change.task-value"))
                  :done? accent-changed?}]
     :solve     change-accent}

    {:id        :challenge
     :title     (fn [] (tr "tours.design-tokens.challenge.title"))
     :body      (fn [] (tr "tours.design-tokens.challenge.body"))
     :hint      (fn [] (tr "tours.design-tokens.challenge.hint"))
     :anchor    {:shape :button}
     :placement :right
     :enter     (fn [world] (into (show-scene-beside-card world) (show-tokens world)))
     :tasks     [{:id    :radius
                  :label (fn [] (tr "tours.design-tokens.challenge.task-radius"))
                  :done? (fn [world] (uses-radius? world :button))}]
     :solve     (fn [world] (apply-to-roles world radius-name ctt/border-radius-keys [:button]))}]

   :recap
   {:body  (fn [] (tr "tours.design-tokens.recap.body"))
    :enter (fn [world]
             (cond->> (show-scene world {:bottom final-card-inset})
               (seq (:selected world))
               (into [(dws/deselect-all)])))}})
