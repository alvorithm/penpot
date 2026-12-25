;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.workspace.tours.stroke-per-side
  "The tour \"One stroke, four sides\": the scene, the steps, and their checks."
  (:require
   [app.common.math :as mth]
   [app.common.types.shape :as cts]
   [app.common.types.stroke :as ctst]
   [app.common.types.text :as txt]
   [app.common.uuid :as uuid]
   [app.main.data.workspace.colors :as dc]
   [app.main.data.workspace.layout :as dwly]
   [app.main.data.workspace.selection :as dws]
   [app.main.data.workspace.tours.camera :as camera]
   [app.main.data.workspace.tours.world :as tw]
   [app.main.data.workspace.transforms :as dwt]
   [app.util.i18n :refer [tr]]))

;; --- Scene

(def ^:private ink "#1F2937")
(def ^:private muted "#667085")
(def ^:private white "#FFFFFF")
(def ^:private paper "#FAF3E7")
(def ^:private teal "#14746F")
(def ^:private coral "#D1495B")
(def ^:private gold "#EDAE49")

(def ^:private open-box
  "The stroke widths of a present that stands open."
  {:top 0 :right 8 :bottom 8 :left 8})

(defn- make-fills
  [color]
  [{:fill-color color :fill-opacity 1}])

(defn- make-stroke
  [color width]
  {:stroke-style :solid
   :stroke-alignment :inner
   :stroke-color color
   :stroke-opacity 1
   :stroke-width width})

(defn- make-decoration
  "A shape the reader cannot pick: a click goes to what lies under it."
  [type color attrs]
  (cts/setup-shape (merge {:type type
                           :fills (make-fills color)
                           :blocked true}
                          attrs)))

(defn- make-text
  [text attrs {:keys [color] :as styles}]
  (-> (cts/setup-shape (merge {:type :text
                               :name text
                               :grow-type :fixed
                               :blocked true}
                              attrs))
      (assoc :content (txt/change-text nil text (-> styles
                                                    (dissoc :color)
                                                    (assoc :fills (make-fills color)))))))

(defn- make-star
  "A five-pointed star around the point `cx`, `cy`."
  [cx cy radius color]
  (let [points (for [i (range 10)]
                 (let [angle (* mth/PI (- (/ i 5) 0.5))
                       r     (if (even? i) radius (* radius 0.48))]
                   {:x (+ cx (* r (mth/cos angle)))
                    :y (+ cy (* r (mth/sin angle)))}))]
    (make-decoration :path color
                     {:name (tr "tours.stroke-per-side.scene.star")
                      :strokes []
                      :content (-> [{:command :move-to :params (first points)}]
                                   (into (map (fn [point] {:command :line-to :params point}))
                                         (rest points))
                                   (conj {:command :close-path :params {}}))})))

(defn- put-in-board
  "The board, then `shapes`, with the ones that hang from the root moved in."
  [board shapes]
  (let [id (:id board)]
    (into [board]
          (map (fn [shape]
                 (cond-> shape
                   (= uuid/zero (:parent-id shape))
                   (assoc :parent-id id :frame-id id))))
          shapes)))

(defn- make-quote
  [x y]
  [(cts/setup-shape {:type :rect
                     :name (tr "tours.stroke-per-side.scene.quote-card")
                     :x x :y y :width 600 :height 176
                     :fills (make-fills white)
                     :strokes [(make-stroke teal 1)]
                     :tour/role :quote})
   (make-text (tr "tours.stroke-per-side.scene.quote")
              {:x (+ x 40) :y (+ y 36) :width 528 :height 64}
              {:color ink :font-size "22" :line-height "1.45"})
   (make-text (tr "tours.stroke-per-side.scene.quote-author")
              {:x (+ x 40) :y (+ y 116) :width 528 :height 20}
              {:color muted :font-size "14"})])

(defn- make-header
  [x y]
  (let [header (cts/setup-shape {:type :frame
                                 :name (tr "tours.stroke-per-side.scene.header")
                                 :x x :y y :width 760 :height 72
                                 :fills (make-fills white)
                                 :strokes [(make-stroke ink 2)]
                                 :tour/role :header})
        menu   (fn [text offset]
                 (make-text text
                            {:x (+ x offset) :y (+ y 27) :width 80 :height 20}
                            {:color muted :font-size "14" :text-align "right"}))
        logo   (tr "tours.stroke-per-side.scene.logo")]
    (put-in-board
     header
     [(make-decoration :circle teal {:name logo :x (+ x 32) :y (+ y 22) :width 28 :height 28})
      (make-decoration :circle gold {:name logo :x (+ x 50) :y (+ y 20) :width 14 :height 14})
      (make-text (tr "tours.stroke-per-side.scene.site-name")
                 {:x (+ x 76) :y (+ y 24) :width 200 :height 24}
                 {:color ink :font-size "18" :font-weight "700" :font-variant-id "bold"})
      (menu (tr "tours.stroke-per-side.scene.menu-work") 472)
      (menu (tr "tours.stroke-per-side.scene.menu-studio") 560)
      (menu (tr "tours.stroke-per-side.scene.menu-contact") 648)])))

(defn- make-page
  "The header stands inside a page, because a click selects a nested board but
  not a filled board at the root."
  [x y]
  (let [page      (cts/setup-shape {:type :frame
                                    :name (tr "tours.stroke-per-side.scene.page")
                                    :x x :y y :width 760 :height 440
                                    :fills (make-fills white)
                                    :tour/role :page})
        landscape (tr "tours.stroke-per-side.scene.landscape")]
    (put-in-board
     page
     (into
      [(make-text (tr "tours.stroke-per-side.scene.headline")
                  {:x (+ x 40) :y (+ y 136) :width 340 :height 88}
                  {:color ink :font-size "36" :font-weight "700" :font-variant-id "bold"})
       (make-text (tr "tours.stroke-per-side.scene.intro")
                  {:x (+ x 40) :y (+ y 240) :width 320 :height 52}
                  {:color muted :font-size "16" :line-height "1.5"})
       (make-decoration :rect teal
                        {:name (tr "tours.stroke-per-side.scene.button")
                         :x (+ x 40) :y (+ y 324) :width 144 :height 44
                         :r1 22 :r2 22 :r3 22 :r4 22})
       (make-text (tr "tours.stroke-per-side.scene.button")
                  {:x (+ x 40) :y (+ y 337) :width 144 :height 20}
                  {:color white :font-size "14" :text-align "center"
                   :font-weight "700" :font-variant-id "bold"})
       (make-decoration :rect paper
                        {:name landscape :x (+ x 420) :y (+ y 112) :width 300 :height 288})
       (make-decoration :circle gold
                        {:name landscape :x (+ x 584) :y (+ y 148) :width 88 :height 88})
       (make-decoration :rect teal
                        {:name landscape :x (+ x 468) :y (+ y 208) :width 120 :height 192
                         :r1 60 :r2 60})
       (make-decoration :rect coral
                        {:name landscape :x (+ x 564) :y (+ y 288) :width 92 :height 112
                         :r1 46 :r2 46})]
      (make-header x y)))))

(defn- make-present
  "The front of a present with its label above, and stars rising from behind it."
  [x y label attrs]
  [(make-text label
              {:x x :y (- y 184) :width 240 :height 24}
              {:color ink :font-size "18" :text-align "center"
               :font-weight "700" :font-variant-id "bold"})
   (make-star (+ x 120) (- y 14) 32 gold)
   (make-star (+ x 58) (- y 56) 18 gold)
   (make-star (+ x 186) (- y 70) 22 gold)
   (make-decoration :circle coral
                    {:name (tr "tours.stroke-per-side.scene.confetti")
                     :x (+ x 98) :y (- y 104) :width 12 :height 12})
   (make-decoration :circle teal
                    {:name (tr "tours.stroke-per-side.scene.confetti")
                     :x (+ x 204) :y (- y 30) :width 10 :height 10})
   (cts/setup-shape (merge {:type :rect
                            :name label
                            :x x :y y :width 240 :height 160
                            :fills (make-fills paper)}
                           attrs))
   (make-decoration :rect teal
                    {:name (tr "tours.stroke-per-side.scene.ribbon")
                     :x (+ x 108) :y y :width 24 :height 160})])

(defn- make-challenge
  [x y]
  (let [stroke (make-stroke coral 8)]
    (put-in-board
     (cts/setup-shape {:type :frame
                       :name (tr "tours.stroke-per-side.scene.challenge")
                       :x x :y y :width 760 :height 440
                       :fills (make-fills white)
                       :tour/role :area})
     (concat
      (make-present (+ x 90) (+ y 220)
                    (tr "tours.stroke-per-side.scene.model")
                    {:strokes [(ctst/set-width-to-single-side stroke :stroke-width-top (:top open-box))]
                     :blocked true
                     :tour/role :model})
      (make-present (+ x 430) (+ y 220)
                    (tr "tours.stroke-per-side.scene.yours")
                    {:strokes [(ctst/set-width-to-all-sides stroke 8)]
                     :tour/role :present})))))

(defn- make-scene
  "The gaps keep the neighbours out of the view of each step. The first one is
  wide because the card stands in it, right of the quote and then left of the
  page."
  []
  (-> (make-quote 0 132)
      (into (make-page 1200 0))
      (into (make-challenge 2160 0))))

;; --- Checks

(def ^:private tolerance 0.01)

(defn- same-width?
  [a b]
  (mth/close? a b tolerance))

(defn- widths-match?
  "True when the shape exists and each side named in `expected` has that width."
  [world role expected]
  (if-let [shape (tw/get-shape world role)]
    (let [widths (tw/side-widths shape)]
      (every? (fn [[side width]] (same-width? width (get widths side))) expected))
    false))

(defn- get-side-width
  [world role side]
  (get (tw/side-widths (tw/get-shape world role)) side 0))

(defn- left-accent?
  [world]
  (>= (get-side-width world :quote :left) (- 4 tolerance)))

(defn- other-sides-zero?
  [world]
  (widths-match? world :quote {:top 0 :right 0 :bottom 0}))

(defn- only-bottom?
  [world]
  (and (> (get-side-width world :header :bottom) tolerance)
       (widths-match? world :header {:top 0 :right 0 :left 0})))

(defn- present-open?
  [world]
  (widths-match? world :present open-box))

(defn- sides-open?
  "True when the sidebar shows the four widths of the shape's first stroke."
  [world role]
  (let [id (:id (tw/get-shape world role))]
    (true? (get-in world [:local :stroke-per-side [[id] 0]]))))

;; --- Events

(defn- clear-selection
  [world]
  (when (seq (:selected world))
    [(dws/deselect-all)]))

(defn- select-role
  [world role]
  (when-let [id (:id (tw/get-shape world role))]
    (when-not (tw/selected? world role)
      [(dws/select-shape id)])))

(defn- open-sides
  "Selects the shape and shows its four widths in the sidebar."
  [world role]
  (when-let [id (:id (tw/get-shape world role))]
    (cond-> (vec (select-role world role))
      (not (sides-open? world role))
      (conj (dc/toggle-stroke-per-side [id] 0)))))

(defn- set-sides
  [world role {:keys [top right bottom left]}]
  (when-let [id (:id (tw/get-shape world role))]
    (conj (open-sides world role)
          (dwt/trigger-bounding-box-cloaking [id])
          (dc/change-stroke-attrs [id]
                                  {:stroke-width top
                                   :stroke-width-top top
                                   :stroke-width-right right
                                   :stroke-width-bottom bottom
                                   :stroke-width-left left}
                                  0))))

(defn- show-quote
  "Leaves room for the card under the quote."
  [world]
  (camera/glide-to world [:quote] {:scale 0.75 :dx 0 :dy 0.12}))

(defn- show-quote-beside-sidebar
  "Leaves room for the card between the quote and the sidebar."
  [world]
  (camera/glide-to world [:quote] {:scale 0.55 :dx 0.18 :dy 0}))

(defn- start-afresh
  "Nothing selected and the Design tab open, for a step that asks the reader to
  select a shape."
  [world]
  (into [(dwly/set-options-mode :design)]
        (clear-selection world)))

;; --- Tour

(def tour
  {:id :stroke-per-side
   :scene make-scene
   :steps
   [{:id        :welcome
     :title     (fn [] (tr "tours.stroke-per-side.welcome.title"))
     :body      (fn [] (tr "tours.stroke-per-side.welcome.body"))
     :anchor    {:shape :quote}
     :placement :bottom
     :enter     (fn [world] [(show-quote world)])}

    {:id        :select
     :title     (fn [] (tr "tours.stroke-per-side.select.title"))
     :body      (fn [] (tr "tours.stroke-per-side.select.body"))
     :hint      (fn [] (tr "tours.stroke-per-side.select.hint"))
     :anchor    {:shape :quote}
     :placement :bottom
     :enter     (fn [world]
                  (conj (start-afresh world)
                        (show-quote world)))
     :tasks     [{:id    :selected
                  :label (fn [] (tr "tours.stroke-per-side.select.task"))
                  :done? (fn [world] (tw/selected? world :quote))
                  :latch true}]
     :solve     (fn [world] (select-role world :quote))}

    {:id        :open
     :title     (fn [] (tr "tours.stroke-per-side.open.title"))
     :body      (fn [] (tr "tours.stroke-per-side.open.body"))
     :hint      (fn [] (tr "tours.stroke-per-side.open.hint"))
     :anchor    {:element "stroke-per-side-toggle"}
     :placement :left
     :enter     (fn [world]
                  (into [(dwly/set-options-mode :design)
                         (show-quote-beside-sidebar world)]
                        (select-role world :quote)))
     :tasks     [{:id    :sides-open
                  :label (fn [] (tr "tours.stroke-per-side.open.task"))
                  :done? (fn [world] (sides-open? world :quote))
                  :latch true}]
     :solve     (fn [world] (open-sides world :quote))}

    {:id        :accent
     :title     (fn [] (tr "tours.stroke-per-side.accent.title"))
     :body      (fn [] (tr "tours.stroke-per-side.accent.body"))
     :hint      (fn [] (tr "tours.stroke-per-side.accent.hint"))
     :anchor    {:element "stroke-per-side-options"}
     :placement :left
     :enter     (fn [world]
                  (into [(dwly/set-options-mode :design)
                         (show-quote-beside-sidebar world)]
                        (open-sides world :quote)))
     :tasks     [{:id    :left
                  :label (fn [] (tr "tours.stroke-per-side.accent.task-left"))
                  :done? left-accent?}
                 {:id    :others
                  :label (fn [] (tr "tours.stroke-per-side.accent.task-others"))
                  :done? other-sides-zero?}]
     :solve     (fn [world]
                  (set-sides world :quote {:top 0 :right 0 :bottom 0 :left 6}))}

    {:id        :divider
     :title     (fn [] (tr "tours.stroke-per-side.divider.title"))
     :body      (fn [] (tr "tours.stroke-per-side.divider.body"))
     :hint      (fn [] (tr "tours.stroke-per-side.divider.hint"))
     :anchor    {:shape :header}
     ;; The header is as wide as the page: beside it, the card covers neither.
     :placement :left
     :enter     (fn [world]
                  (conj (start-afresh world)
                        (camera/glide-to world [:page] {:scale 0.62 :dx -0.18 :dy 0})))
     :tasks     [{:id    :selected
                  :label (fn [] (tr "tours.stroke-per-side.divider.task-select"))
                  :done? (fn [world] (tw/selected? world :header))
                  :latch true}
                 {:id    :bottom
                  :label (fn [] (tr "tours.stroke-per-side.divider.task-bottom"))
                  :done? only-bottom?}]
     :solve     (fn [world]
                  (set-sides world :header {:top 0 :right 0 :bottom 2 :left 0}))}

    {:id        :challenge
     :title     (fn [] (tr "tours.stroke-per-side.challenge.title"))
     :body      (fn [] (tr "tours.stroke-per-side.challenge.body"))
     :hint      (fn [] (tr "tours.stroke-per-side.challenge.hint"))
     :anchor    {:shape :present}
     :placement :bottom
     :enter     (fn [world]
                  (conj (start-afresh world)
                        (camera/glide-to world [:area] {:scale 0.75 :dx 0 :dy 0.1})))
     :tasks     [{:id    :match
                  :label (fn [] (tr "tours.stroke-per-side.challenge.task"))
                  :done? present-open?}]
     :solve     (fn [world] (set-sides world :present open-box))}]

   ;; The three designs stand in the upper part of the view, above the card.
   :recap
   {:body  (fn [] (tr "tours.stroke-per-side.recap.body"))
    :enter (fn [world]
             (conj (vec (clear-selection world))
                   (camera/glide-to world [:quote :page :area] {:scale 0.9 :dx 0 :dy 0.3})))}})
