(ns frontend.components.block.table-editor
  "An in-place editor for the markdown tables inside a block.

  Cells are edited where they are rendered and written straight back to the
  block's markdown, so the file on disk stays a plain GFM table. Alignment is
  expressed in the delimiter row; colors and text styling have no markdown
  equivalent and live in the `logseq.table.style` block property."
  (:require [clojure.string :as string]
            [frontend.context.i18n :refer [t]]
            [frontend.db :as db]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.editor.property :as editor-property]
            [frontend.mixins :as mixins]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.table :as table]
            [logseq.shui.ui :as shui]
            [rum.core :as rum]))

;; ---------------------------------------------------------------------------
;; Persistence

(defn- block-content
  [block-uuid]
  (:block/content (db/entity [:block/uuid block-uuid])))

(defn- save-table!
  [block-uuid idx tbl]
  (let [content (block-content block-uuid)
        new-content (table/replace-table content idx tbl)]
    (when (not= content new-content)
      (editor-handler/save-block! (state/get-current-repo) block-uuid new-content))))

(defn- current-style
  [block-uuid idx]
  (-> (db/entity [:block/uuid block-uuid])
      :block/properties
      (get table/property-key)
      (table/decode-style idx)))

(defn- save-style!
  [block-uuid idx style]
  (let [raw (get (:block/properties (db/entity [:block/uuid block-uuid])) table/property-key)]
    (if-let [value (table/encode-style raw idx style)]
      (editor-property/set-block-property! block-uuid table/property-key value)
      (editor-property/remove-block-property! block-uuid table/property-key))))

(defn- update-style!
  [block-uuid idx f & args]
  (save-style! block-uuid idx (apply f (current-style block-uuid idx) args)))

(defn- edit-table!
  "Apply `f` to the parsed table and write the result back. `style-f`, when given,
  keeps the column styling lined up with a structural change."
  [block-uuid idx f & [style-f]]
  (when-let [tbl (table/get-table (block-content block-uuid) idx)]
    (save-table! block-uuid idx (f tbl))
    (when style-f
      (when-let [style (current-style block-uuid idx)]
        (save-style! block-uuid idx (style-f style))))))

;; ---------------------------------------------------------------------------
;; Style -> CSS

(defn- text-styles
  [m]
  (cond-> {}
    (:bold m) (assoc :font-weight 600)
    (:italic m) (assoc :font-style "italic")))

(defn- cell-styles
  "Inline styles for one cell. The header row's own colors win over the column's."
  [style col align header?]
  (let [col-style (get-in style [:cols col])
        header-style (:header style)
        applied (if header? (merge col-style header-style) col-style)
        bg (table/color->css (:bg applied) :bg)
        fg (table/color->css (:fg applied) :fg)]
    (cond-> (text-styles applied)
      bg (assoc :background-color bg)
      fg (assoc :color fg)
      align (assoc :text-align (name align)))))

;; ---------------------------------------------------------------------------
;; Menus

(rum/defc menu-body
  [{:keys [header items close!]}]
  [:div.table-editor-menu-body
   ;; The header (a color picker) deliberately leaves the menu open, so
   ;; background and text can be picked in one visit.
   (when header (header))
   [:div.table-editor-menu-items
    (map-indexed
     (fn [idx {:keys [label icon active? danger? on-click]}]
       (if (= :separator label)
         [:div.table-editor-menu-separator {:key idx}]
         [:button.table-editor-menu-item
          {:key idx
           :class (str (when active? "active ") (when danger? "danger"))
           :on-click (fn [e] (util/stop e) (on-click) (close!))}
          (when icon (ui/icon icon {:size 14}))
          [:span label]]))
     (remove nil? items))]])

(rum/defc menu
  "A handle plus its popover. Radix portals the content to the body, so these
  menus escape the table's own scroll container, the block's overflow and a
  whiteboard shape's clipping -- all of which would otherwise cut them off."
  [{:keys [icon tooltip header]} items]
  (let [[open? set-open!] (rum/use-state false)]
    (shui/popover
     {:open open?
      :on-open-change set-open!}
     ;; No :as-child here. It would hand Radix's Slot a hiccup vector, which
     ;; `adapt-class` interprets into an array rather than a single element, and
     ;; Slot then has nothing to clone -- the trigger renders as nothing.
     (shui/popover-trigger
      {:class (str "table-editor-handle" (when open? " active"))
       :title tooltip
       ;; Only stop propagation: Radix composes its open handler after this one
       ;; and skips it entirely if the event has been default-prevented.
       :on-click (fn [e] (util/stop-propagation e))}
      (ui/icon icon {:size 12}))
     (shui/popover-content
      {:side "bottom"
       :align "start"
       :class "table-editor-menu"
       :on-open-auto-focus (fn [e] (.preventDefault e))
       ;; This content is portalled to the body, but React still propagates its
       ;; events up the *component* tree -- straight into the block's mousedown
       ;; handler, which would drop the block into its raw-markdown editor and
       ;; unmount the menu before any click could land.
       :on-pointer-down (fn [e] (util/stop-propagation e))
       :on-mouse-down (fn [e] (util/stop-propagation e))}
      (menu-body {:header header :items items :close! #(set-open! false)})))))

(defn- separator
  []
  {:label :separator})

(defn- swatch-row
  [{:keys [selected on-select]}]
  [:div.table-editor-swatches
   (for [color (cons nil table/palette)]
     [:button.table-editor-swatch
      {:key (or color "none")
       :class (str (when (= color selected) "active") (when (nil? color) " none"))
       :style (when color {:background-color (table/color->css color :bg)})
       :title (or color (t :table/no-color))
       :on-click (fn [e] (util/stop e) (on-select color))}
      (when (nil? color) (ui/icon "ban" {:size 12}))])])

(defn- color-picker
  [{:keys [background text on-background on-text]}]
  [:div.table-editor-colors
   [:div.table-editor-colors-label (t :table/background)]
   (swatch-row {:selected background :on-select on-background})
   [:div.table-editor-colors-label (t :table/text)]
   (swatch-row {:selected text :on-select on-text})])

(rum/defc column-menu
  [{:keys [align style col cols on-align on-color on-toggle on-insert on-move on-delete]}]
  (let [col-style (get-in style [:cols col])]
    (menu
     {:icon "chevron-down"
      :tooltip (t :table/column-options)
      :header (fn []
                (color-picker {:background (:bg col-style)
                               :text (:fg col-style)
                               :on-background #(on-color :bg %)
                               :on-text #(on-color :fg %)}))}
     [{:label (t :table/align-left) :icon "align-left"
       :active? (= align :left) :on-click #(on-align :left)}
      {:label (t :table/align-center) :icon "align-center"
       :active? (= align :center) :on-click #(on-align :center)}
      {:label (t :table/align-right) :icon "align-right"
       :active? (= align :right) :on-click #(on-align :right)}
      (separator)
      {:label (t :table/bold) :icon "bold"
       :active? (:bold col-style) :on-click #(on-toggle :bold)}
      {:label (t :table/italic) :icon "italic"
       :active? (:italic col-style) :on-click #(on-toggle :italic)}
      (separator)
      {:label (t :table/insert-column-left) :icon "arrow-bar-to-left"
       :on-click #(on-insert col)}
      {:label (t :table/insert-column-right) :icon "arrow-bar-to-right"
       :on-click #(on-insert (inc col))}
      (when (pos? col)
        {:label (t :table/move-column-left) :icon "chevron-left"
         :on-click #(on-move (dec col))})
      (when (< col (dec cols))
        {:label (t :table/move-column-right) :icon "chevron-right"
         :on-click #(on-move (inc col))})
      (when (> cols 1)
        {:label (t :table/delete-column) :icon "trash"
         :danger? true :on-click on-delete})])))

(rum/defc row-menu
  [{:keys [row rows on-insert on-move on-delete]}]
  (menu
   {:icon "grip-vertical"
    :tooltip (t :table/row-options)}
   [{:label (t :table/insert-row-above) :icon "arrow-bar-to-up"
     :on-click #(on-insert row)}
    {:label (t :table/insert-row-below) :icon "arrow-bar-to-down"
     :on-click #(on-insert (inc row))}
    (when (pos? row)
      {:label (t :table/move-row-up) :icon "chevron-up"
       :on-click #(on-move (dec row))})
    (when (< row (dec rows))
      {:label (t :table/move-row-down) :icon "chevron-down"
       :on-click #(on-move (inc row))})
    (separator)
    {:label (t :table/delete-row) :icon "trash"
     :danger? true :on-click on-delete}]))

(rum/defc header-menu
  [{:keys [style on-color on-toggle on-zebra]}]
  (let [header-style (:header style)]
    (menu
     {:icon "table-options"
      :tooltip (t :table/table-options)
      :header (fn []
                (color-picker {:background (:bg header-style)
                               :text (:fg header-style)
                               :on-background #(on-color :bg %)
                               :on-text #(on-color :fg %)}))}
     [{:label (t :table/bold-header) :icon "bold"
       :active? (:bold header-style) :on-click #(on-toggle :bold)}
      {:label (t :table/striped-rows) :icon "layout-rows"
       :active? (:zebra style) :on-click on-zebra}])))


;; ---------------------------------------------------------------------------
;; Cells

(defn- ast-cell
  "The parsed inline AST for a cell, or nil when the AST and the raw markdown
  disagree about the table's shape."
  [ast-rows row col]
  (when-let [ast-row (nth ast-rows row nil)]
    (nth ast-row col nil)))

(rum/defc cell-input < mixins/component-editing-mode
  [{:keys [value on-commit on-cancel on-move on-blur]}]
  [:input.table-editor-input
   {:type "text"
    :default-value value
    :auto-focus true
    :spell-check false
    ;; Committing is idempotent, so the blur that follows Enter/Tab/Escape is
    ;; harmless -- Escape just puts the original text back first.
    :on-blur (fn [e] (on-blur (.. e -target -value)))
    :on-key-down
    (fn [e]
      (let [typed (.. e -target -value)]
        (case (.-key e)
          "Escape" (do (util/stop e)
                       (set! (.. e -target -value) value)
                       (on-cancel))
          "Enter" (do (util/stop e) (on-commit typed) (on-move :down))
          "Tab" (do (util/stop e)
                    (on-commit typed)
                    (on-move (if (.-shiftKey e) :prev :next)))
          ;; Let everything else through, but keep Logseq's global shortcuts out
          ;; of a cell the user is typing into.
          (.stopPropagation e))))}])

(rum/defc cell-view
  [{:keys [raw ast render-cell placeholder on-edit]}]
  [:div.table-editor-cell
   {:on-click (fn [e] (util/stop e) (on-edit))}
   (cond
     (string/blank? raw) [:span.table-editor-placeholder placeholder]
     (some? ast) (render-cell ast)
     :else raw)])

;; ---------------------------------------------------------------------------
;; The editor

(rum/defcs table-editor < rum/reactive
  (rum/local nil ::editing)
  [state {:keys [block-uuid table-index ast render-cell]}]
  (let [*editing (::editing state)
        block (some-> (db/entity [:block/uuid block-uuid]) :db/id db/sub-block)
        content (:block/content block)
        tbl (table/get-table content table-index)
        style (table/decode-style (get (:block/properties block) table/property-key) table-index)]
    (when tbl
      (let [{:keys [header aligns rows]} tbl
            cols (count header)
            ast-header (some-> (:header ast) vector)
            ast-rows (vec (apply concat (:groups ast)))
            edit! (fn [f & [style-f]]
                    (reset! *editing nil)
                    (edit-table! block-uuid table-index f style-f))
            commit! (fn [row col value]
                      (edit-table! block-uuid table-index #(table/set-cell % row col value)))
            last-row (dec (count rows))
            next-cell (fn [row col direction]
                        (case direction
                          :down (cond
                                  (= row :header) (when (seq rows) [0 col])
                                  (< row last-row) [(inc row) col])
                          :next (cond
                                  (< col (dec cols)) [row (inc col)]
                                  (= row :header) (when (seq rows) [0 0])
                                  (< row last-row) [(inc row) 0])
                          :prev (cond
                                  (pos? col) [row (dec col)]
                                  (= row :header) [:header 0]
                                  (zero? row) [:header (dec cols)]
                                  :else [(dec row) (dec cols)])))
            move! (fn [row col direction]
                    (reset! *editing
                            (when-let [[row' col'] (next-cell row col direction)]
                              {:row row' :col col'})))
            cell (fn [row col raw ast-value]
                   (if (= @*editing {:row row :col col})
                     (cell-input {:value raw
                                  :on-commit #(commit! row col %)
                                  :on-cancel #(reset! *editing nil)
                                  :on-move #(move! row col %)
                                  :on-blur (fn [value]
                                             (commit! row col value)
                                             ;; A key press has already moved on; only a
                                             ;; genuine focus loss ends editing.
                                             (when (= @*editing {:row row :col col})
                                               (reset! *editing nil)))})
                     (cell-view {:raw raw
                                 :ast ast-value
                                 :render-cell render-cell
                                 :placeholder (t :table/empty-cell)
                                 :on-edit #(reset! *editing {:row row :col col})})))]
        [:div.table-editor-wrapper
         [:table.table-editor.table-auto
          [:thead
           [:tr
            [:th.table-editor-gutter
             (header-menu {:style style
                           :on-color (fn [k color] (update-style! block-uuid table-index assoc-in [:header k] color))
                           :on-toggle (fn [k] (update-style! block-uuid table-index update-in [:header k] not))
                           :on-zebra (fn [] (update-style! block-uuid table-index update :zebra not))})]
            (for [col (range cols)]
              (let [align (nth aligns col nil)]
                [:th {:key col :style (cell-styles style col align true)}
                 [:div.table-editor-th
                  (cell :header col (nth header col "") (ast-cell ast-header 0 col))
                  (column-menu
                   {:align align
                    :style style
                    :col col
                    :cols cols
                    :on-align #(edit! (fn [tbl] (table/set-align tbl col (when (not= % align) %))))
                    :on-color (fn [k color] (update-style! block-uuid table-index assoc-in [:cols col k] color))
                    :on-toggle (fn [k] (update-style! block-uuid table-index update-in [:cols col k] not))
                    :on-insert (fn [at] (edit! #(table/insert-col % at) #(table/style-insert-col % at)))
                    :on-move (fn [to] (edit! #(table/move-col % col to) #(table/style-move-col % col to)))
                    :on-delete (fn [] (edit! #(table/delete-col % col) #(table/style-delete-col % col)))})]]))]]
          [:tbody
           {:class (when (:zebra style) "zebra")}
           (for [row (range (count rows))]
             [:tr {:key row}
              [:td.table-editor-gutter
               (row-menu {:row row
                          :rows (count rows)
                          :on-insert (fn [at] (edit! #(table/insert-row % at)))
                          :on-move (fn [to] (edit! #(table/move-row % row to)))
                          :on-delete (fn [] (edit! #(table/delete-row % row)))})]
              (for [col (range cols)]
                [:td {:key col :style (cell-styles style col (nth aligns col nil) false)}
                 (cell row col (get-in rows [row col] "") (ast-cell ast-rows row col))])])]]
         [:div.table-editor-actions
          [:button.table-editor-action
           {:on-click (fn [e] (util/stop e) (edit! #(table/insert-row % (count rows))))}
           (ui/icon "plus" {:size 12}) (t :table/add-row)]
          [:button.table-editor-action
           {:on-click (fn [e]
                        (util/stop e)
                        (edit! #(table/insert-col % cols) #(table/style-insert-col % cols)))}
           (ui/icon "plus" {:size 12}) (t :table/add-column)]]]))))
