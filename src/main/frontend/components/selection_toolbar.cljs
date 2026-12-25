(ns frontend.components.selection-toolbar
  "Floating formatting toolbar shown over a text selection in the block editor:
  emphasis, links, headings, colored highlights and text colors."
  (:require [clojure.string :as string]
            [frontend.commands :as commands]
            [frontend.config :as config]
            [frontend.context.i18n :refer [t]]
            [frontend.handler.editor :as editor-handler]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.cursor :as cursor]
            [frontend.util.text-format :as text-format]
            [goog.dom :as gdom]
            [rum.core :as rum]))

(def ^:private toolbar-height 38)

(defn- caret-point
  "Viewport position of the character at `pos` in `input`, via the editor's
  mirror element. Inside a zoomed whiteboard the mirror is unscaled, so its
  offsets are scaled like the textarea."
  [input pos]
  (let [{:keys [left top rect]} (cursor/get-caret-pos input pos)
        width (.-offsetWidth input)
        scale (if (and (pos? width) (:width rect)) (/ (:width rect) width) 1)
        line (js/parseFloat (.-lineHeight (js/getComputedStyle input)))
        line (* scale (if (js/isNaN line) 24 line))]
    (if (and (number? left) (< left 1e7))
      {:x (+ (:left rect) (* left scale))
       :y (+ (:top rect) (* top scale))
       :line line}
      {:x (:left rect) :y (:top rect) :line line})))

(defn- selection-position
  "Where the toolbar goes: above the start of the selection, or below its end
  when there is no room above. Above, it is anchored by its bottom edge so the
  color panel opens upward instead of covering the text being colored."
  [input]
  (let [start (.-selectionStart input)
        end (.-selectionEnd input)
        value (.-value input)]
    (when (and (< start end) (not (string/blank? (subs value start end))))
      (let [a (caret-point input start)
            b (caret-point input end)
            left (max 8 (min (- (:x a) 12) (- js/window.innerWidth 460)))]
        (if (< (- (:y a) toolbar-height 6) 8)
          {:left left :top (+ (:y b) (:line b) 6)}
          {:left left :bottom (- js/window.innerHeight (- (:y a) 6))})))))

(defn- apply!
  "Run a text transform (value start end) -> {:value :start :end} on the input
  and select the result, so actions can be chained."
  [input-id f]
  (when-let [input (gdom/getElement input-id)]
    (let [{:keys [value start end] :as result} (f (.-value input)
                                                   (.-selectionStart input)
                                                   (.-selectionEnd input))]
      (when result
        (when (not= value (.-value input))
          (state/set-edit-content! input-id value))
        (.focus input)
        (cursor/set-selection-to input start end)))))

(defn- heading-level
  [value]
  (some-> (re-find #"^(#{1,6})\s" (str value)) second count))

(defn- set-heading
  "Transform setting the markdown heading of the whole block, keeping the
  selection on the same text."
  [level]
  (fn [value start end]
    (let [value' (if level
                   (commands/set-markdown-heading value level)
                   (commands/clear-markdown-heading value))
          delta (- (count value') (count value))]
      {:value value'
       :start (max 0 (+ start delta))
       :end (max 0 (+ end delta))})))

(rum/defc button
  [{:keys [icon label active? on-click]}]
  [:button.ls-selection-toolbar-btn
   {:title label
    :class (when active? "is-active")
    :on-click (fn [e] (util/stop e) (on-click))}
   (ui/icon icon {:size 16})])

(rum/defc swatch
  [{:keys [kind color label on-click]}]
  [:button.ls-selection-swatch
   {:title label
    :class (str "kind-" (name kind) (when-not color " is-none"))
    :data-color (if (= :default color) "default" color)
    :on-click (fn [e] (util/stop e) (on-click))}
   (cond
     (nil? color) (ui/icon "ban" {:size 12})
     (= :fg kind) "A"
     :else nil)])

(rum/defc color-panel
  [marker run!]
  (let [style! (fn [kind color]
                 #(run! (fn [v s e] (text-format/apply-style v s e marker kind color))))]
    [:div.ls-selection-colors
     [:div.ls-selection-colors-label (t :format/background)]
     [:div.ls-selection-colors-row
      (swatch {:kind :bg :color nil :label (t :format/no-color) :on-click (style! :bg nil)})
      (swatch {:kind :bg :color :default :label (t :format/highlight) :on-click (style! :bg :default)})
      (for [c text-format/palette]
        (rum/with-key (swatch {:kind :bg :color c :label c :on-click (style! :bg c)}) c))]
     [:div.ls-selection-colors-label (t :format/text-color)]
     [:div.ls-selection-colors-row
      (swatch {:kind :fg :color nil :label (t :format/no-color) :on-click (style! :fg nil)})
      (for [c text-format/palette]
        (rum/with-key (swatch {:kind :fg :color c :label c :on-click (style! :fg c)}) c))]]))

(defn- listen-selection!
  "Follow the input's selection; returns [update! cleanup]."
  [input *dragging on-position]
  (let [*frame (atom nil)
        update! (fn []
                  (when-not @*frame
                    (reset! *frame
                            (js/requestAnimationFrame
                             (fn []
                               (reset! *frame nil)
                               (on-position (when-not @*dragging
                                              (selection-position input))))))))
        on-down (fn [_] (reset! *dragging true) (on-position nil))
        on-up (fn [_]
                (when @*dragging
                  (reset! *dragging false)
                  (update!)))
        hide! (fn [_] (on-position nil))
        container (util/app-scroll-container-node input)
        listeners [[input "select" update!]
                   [input "keyup" update!]
                   [input "mousedown" on-down]
                   [js/window "mouseup" on-up]
                   [input "input" hide!]
                   [input "blur" hide!]
                   [container "scroll" update!]]]
    (doseq [[target event f] listeners]
      (when target (.addEventListener target event f)))
    [update!
     (fn []
       (some-> @*frame js/cancelAnimationFrame)
       (doseq [[target event f] listeners]
         (when target (.removeEventListener target event f))))]))

(rum/defc toolbar-inner
  [input-id format hidden?]
  (let [[pos set-pos!] (rum/use-state nil)
        [colors? set-colors!] (rum/use-state false)
        *update (rum/use-ref nil)]
    (rum/use-effect!
     (fn []
       (when-let [input (gdom/getElement input-id)]
         (let [[update! cleanup] (listen-selection!
                                  input (atom false)
                                  (fn [p]
                                    (set-pos! p)
                                    (when-not p (set-colors! false))))]
           (rum/set-ref! *update update!)
           cleanup)))
     [input-id])
    (when (and pos (not hidden?))
      (let [refresh! #(some-> (rum/deref *update) (apply []))
            run! (fn [f] (apply! input-id f) (refresh!))
            toggle (fn [marker] #(run! (fn [v s e] (text-format/toggle-marker v s e marker))))
            marker (config/get-highlight format)
            markdown? (= :markdown format)
            level (when markdown? (heading-level (some-> (gdom/getElement input-id) .-value)))]
        (ui/portal
         [:div.ls-selection-toolbar.ls-keep-editing-when-outside-click
          {:style pos
           :class (when (:bottom pos) "is-above")
           :on-mouse-down (fn [e]
                            ;; keep the textarea focused and its selection alive
                            (.preventDefault e)
                            (.stopPropagation e))}
          [:div.ls-selection-toolbar-row
           (button {:icon "bold" :label (t :format/bold) :on-click (toggle (config/get-bold format))})
           (button {:icon "italic" :label (t :format/italic) :on-click (toggle (config/get-italic format))})
           (button {:icon "strikethrough" :label (t :format/strikethrough)
                    :on-click (toggle (config/get-strike-through format))})
           (button {:icon "code" :label (t :format/code) :on-click (toggle (config/get-code format))})
           (button {:icon "link" :label (t :format/link)
                    :on-click #(do (editor-handler/html-link-format!) (refresh!))})
           [:span.ls-selection-toolbar-sep]
           (button {:icon "highlight" :label (t :format/highlight)
                    :on-click #(run! (fn [v s e] (text-format/apply-style v s e marker :bg :default)))})
           (button {:icon "palette" :label (t :format/colors) :active? colors?
                    :on-click #(set-colors! not)})
           (when markdown?
             [:<>
              [:span.ls-selection-toolbar-sep]
              (for [n [1 2 3]]
                (rum/with-key
                  (button {:icon (str "h-" n) :label (t :format/heading n) :active? (= level n)
                           :on-click #(run! (set-heading (when-not (= level n) n)))})
                  (str "h" n)))
              (button {:icon "letter-t" :label (t :format/paragraph) :active? (nil? level)
                       :on-click #(run! (set-heading nil))})])
           [:span.ls-selection-toolbar-sep]
           (button {:icon "clear-formatting" :label (t :format/clear)
                    :on-click #(run! text-format/clear-formatting)})]
          (when colors?
            (color-panel marker run!))])))))

(rum/defc toolbar < rum/reactive
  [input-id format]
  (let [action (state/sub :editor/action)
        enabled? (state/sub :ui/selection-toolbar?)]
    (when (and enabled? (not (util/mobile?)))
      (toolbar-inner input-id format (some? action)))))
