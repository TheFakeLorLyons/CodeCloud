(ns codecloud.render.hud.preview
  "The definition preview beside the pointer: the definition's name and
  place over a window onto its file, colored as pages are. The wheel scrolls
  the whole file, and the code draws at the zoom of the grid cell the name
  is in, or at the editor's size over the cloud."
  (:require [clojure.string :as string]
            [codecloud.counting :as counting]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.shown :as shown]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.typing :as typing]))

(def ^:private styled-font-pixels
  "The font size the preview's styles are written for, which
  --preview-zoom scales to the editor's font at the preview's zoom."
  12.5)

(def panel
  {:id :preview
   :mount (fn [dispatch]
            {:root (dom/element [:div.hud-preview {:role "tooltip"}])
             :dispatch dispatch
             :built (atom nil)
             :lexed (atom nil)
             :measured (atom nil)
             :drawn (atom nil)})
   :update (fn [_panel _state] nil)})

(defn- text-source
  "What the preview's lines come from, the buffer's lines of a file being
  edited or the file's text, or nil before the text arrives."
  [state {:keys [namespace-id path]}]
  (or (get-in state [:buffers path :lines])
      (some #(when (= path (:path %)) (:text %)) (shown/source-of state namespace-id))))

(defn- language-of [state {:keys [namespace-id path]}]
  (page/file-language (get-in state [:snapshot :namespaces namespace-id]) path))

(defn- host-tokens
  "The tokens the host gave for the content of the file `choice` names,
  from VS Code's grammar and its language features."
  [state {:keys [namespace-id path]}]
  (let [content-key (some #(when (= path (:path %)) (:content-key %))
                          (get-in state [:snapshot :namespaces namespace-id :files]))]
    {:syntax-tokens (editor-features/kept state :syntax-tokens path content-key)
     :semantic-tokens (editor-features/kept state :semantic-tokens path content-key)}))

(defn- indentation [line]
  (count (re-find #"^[ \t]*" line)))

(defn- shared-indentation
  "The indentation the lines of `lines` from `first-index` to `end-index`
  share, blank lines aside, or 0."
  [lines first-index end-index]
  (let [shared (reduce min ##Inf (map indentation (remove string/blank? (subvec lines first-index end-index))))]
    (if (< shared ##Inf) shared 0)))

(defn- lexed!
  "The file's lines lexed with bracket depths, moved left by the indentation
  the definition's lines share, and colored by the host's tokens. Lexed
  again only when the text, language, tokens, or that indentation change."
  [lexed source language-id choice {:keys [syntax-tokens semantic-tokens]}]
  (let [kept @lexed
        same-source? (identical? source (:source kept))
        token-counts [(count syntax-tokens) (count semantic-tokens)]]
    (if (and same-source? (= [language-id choice token-counts] (:key kept)))
      kept
      (let [lines (vec (if (string? source) (source/split-lines source) source))
            [first-index end-index] (preview-state/definition-span choice (count lines))
            shared (shared-indentation lines first-index end-index)
            lex-key [language-id shared token-counts]
            shifted (fn [marks]
                      (for [[line column & more] marks
                            :let [cut (min shared (indentation (get lines line "")))]
                            :when (>= column cut)]
                        (into [line (- column cut)] more)))]
        (reset! lexed
                (if (and same-source? (= lex-key (:lex-key kept)))
                  (assoc kept :key [language-id choice token-counts])
                  (let [token-lines (cond-> (highlight/tokenize-lines language-id (if (pos? shared)
                                                                                     (mapv #(subs % (min shared (indentation %))) lines)
                                                                                     lines))
                                      (seq syntax-tokens) (editor-features/with-syntax-kinds (shifted syntax-tokens))
                                      (seq semantic-tokens) (editor-features/with-semantic-kinds (shifted semantic-tokens)))]
                    {:source source :key [language-id choice token-counts] :lex-key lex-key :token-lines token-lines
                     :depths (highlight/line-bracket-depths token-lines)})))))))

(defn- token-span
  "[hiccup next-depth] of one token at bracket depth `depth`, colored as
  pages color it."
  [code-colors theme-name family depth [kind text :as token]]
  (let [[token-depth next-depth] (highlight/bracket-step depth token)
        {:keys [color italic? bold?]} (code-colors/style code-colors theme-name kind family)
        shown-color (or (when (= :bracket kind) (code-colors/bracket-color code-colors theme-name token-depth)) color)]
    [(if (= :space kind)
       text
       [:span {:style (cond-> {:color shown-color}
                        italic? (assoc :font-style "italic")
                        bold? (assoc :font-weight "700"))}
        text])
     next-depth]))

(defn- code-line [code-colors theme-name family number tokens depth]
  [:div.preview-line
   [:span.preview-number (str number)]
   (into [:span.preview-text]
         (first (reduce (fn [[spans depth-now] token]
                          (let [[span next-depth] (token-span code-colors theme-name family depth-now token)]
                            [(conj spans span) next-depth]))
                        [[] depth]
                        tokens)))])

(defn- heading-name
  "A definition's name as the preview heads it, with its namespace in a
  language whose names are qualified, as Clojure's are."
  [{:keys [namespace-id] definition-name :name} language-id]
  (if (:qualified-names? (catalog/language language-id)) (str namespace-id "/" definition-name) definition-name))

(defn- frame-content
  "Hiccup of the preview's heading, the window its code shows through,
  and its note on other definitions that match."
  [{:keys [choice others]} language-id first-line]
  (let [key-name (if (typing/mac?) "Cmd" "Ctrl")]
    (list
     [:div.preview-heading
      [:span.preview-name (heading-name choice language-id)]
      [:span.preview-place (str (source/file-name (:path choice)) ":" first-line)]]
     [:div.preview-code {:style {:tab-size (str page/tab-size)}}
      [:div.preview-window
       [:div.preview-rows]
       [:div.preview-thumb]]]
     (when (pos? others)
       [:div.preview-note (str (counting/counted others "other definition" "other definitions") " match; "
                               key-name "-click to choose")]))))

(defn- measured!
  "{:row :most-rows :line-count} of the built preview: a code line's height
  in pixels and how many lines fit, measured again when the build, zoom,
  editor font, window, or file's length changes. At a zoom of 1 the code
  shows at the editor's size."
  [measured ^js root ^js code-window build-key zoom {:keys [size line-pixels] :as editor-font} line-count]
  (let [window-height (.-innerHeight js/window)
        measure-key [build-key zoom editor-font window-height line-count]]
    (if (= measure-key (:key @measured))
      @measured
      (let [margin 8
            least-number-width 4
            row (* line-pixels zoom)
            style (.-style root)]
        (.setProperty style "--preview-zoom" (str (* zoom (/ size styled-font-pixels))))
        (.setProperty style "--preview-row" (str row "px"))
        (.setProperty style "--preview-number-width" (str (max least-number-width (count (str line-count))) "ch"))
        (set! (.. code-window -style -height) "0px")
        (let [edges (.-height (.getBoundingClientRect root))]
          (reset! measured {:key measure-key
                            :row row
                            :line-count line-count
                            :most-rows (max 1 (js/Math.floor (/ (- window-height (* 2 margin) edges) row)))}))))))

(defn- draw-rows!
  "Draws the lines from `first-row` up to `end-row`, again only when they
  or their colors change, and keeps the preview at least as wide as the
  widest lines it has drawn, so it does not narrow while scrolling."
  [drawn ^js root ^js rows-element {:keys [token-lines depths]} first-row end-row family code-colors theme-name]
  (let [draw-key [first-row end-row family code-colors theme-name]]
    (when-not (and (= draw-key (:key @drawn)) (identical? token-lines (:token-lines @drawn)))
      (dom/replace-children! rows-element
                             (map (fn [index] (code-line code-colors theme-name family (inc index)
                                                         (nth token-lines index) (nth depths index)))
                                  (range first-row end-row)))
      (let [width (.-offsetWidth root)
            widest (max width (:widest @drawn 0))]
        (set! (.. root -style -minWidth) (str widest "px"))
        (reset! drawn {:key draw-key :token-lines token-lines :widest widest})))))

(defn- show-thumb!
  "Marks where in its file the preview stands once it has scrolled, while
  the file is longer than the window."
  [^js thumb {:keys [top]} {shown-top :top :keys [rows]} line-count]
  (let [scrolled? (and (some? top) (> line-count rows))]
    (dom/toggle-class! thumb "is-shown" scrolled?)
    (when scrolled?
      (set! (.. thumb -style -top) (str (* 100 (/ shown-top line-count)) "%"))
      (set! (.. thumb -style -height) (str (* 100 (/ rows line-count)) "%")))))

(defn- place!
  "Puts the preview beside `anchor`, the pointer where it opened, on
  whichever side keeps it in the window, no taller than the window."
  [^js root [anchor-x anchor-y]]
  (let [gap 18
        margin 8
        window-width (.-innerWidth js/window)
        window-height (.-innerHeight js/window)
        _ (set! (.. root -style -maxHeight) (str (- window-height (* 2 margin)) "px"))
        width (.-offsetWidth root)
        height (.-offsetHeight root)
        left (if (> (+ anchor-x gap width) (- window-width margin)) (- anchor-x gap width) (+ anchor-x gap))
        top (if (> (+ anchor-y gap height) (- window-height margin)) (- anchor-y gap height) (+ anchor-y gap))]
    (set! (.. root -style -transform)
          (str "translate(" (max margin left) "px," (max margin (min top (- window-height margin height))) "px)"))))

(defn update-preview!
  "Shows, scrolls, places, or hides the preview each frame, rebuilding its
  frame when the definition changes and its lines when they or their colors
  change. Nothing shows until the definition's text arrives."
  [{:keys [^js root built lexed measured drawn]} {:keys [state theme-name code-colors]}]
  (let [preview (preview-state/shown (:preview state))
        source (when preview (text-source state (:choice preview)))]
    (if-not (and preview source)
      (when @built
        (dom/replace-children! root nil)
        (dom/toggle-class! root "is-open" false)
        (reset! built nil)
        (reset! measured nil)
        (reset! drawn nil))
      (let [choice (:choice preview)
            language-id (language-of state choice)
            family (catalog/language-family language-id)
            {:keys [token-lines] :as file} (lexed! lexed source language-id choice (host-tokens state choice))
            line-count (count token-lines)
            [first-index] (preview-state/definition-span choice line-count)
            build-key [(:id preview) choice (:others preview) language-id]]
        (when (not= build-key @built)
          (dom/replace-children! root (frame-content preview language-id (inc first-index)))
          (set! (.. root -style -minWidth) "")
          (dom/toggle-class! root "is-open" true)
          (reset! built build-key)
          (reset! measured nil)
          (reset! drawn nil))
        (let [^js code-window (dom/find-in root ".preview-window")
              {:keys [row most-rows]} (measured! measured root code-window build-key (:zoom preview 1)
                                                 (camera/editor-font state) line-count)
              {:keys [top rows] :as shown} (preview-state/viewport preview line-count most-rows)
              first-row (js/Math.floor top)
              end-row (min line-count (js/Math.ceil (+ top rows)))
              ^js rows-element (dom/find-in code-window ".preview-rows")]
          (set! (.. code-window -style -height) (str (* rows row) "px"))
          (draw-rows! drawn root rows-element file first-row end-row family code-colors theme-name)
          (set! (.. rows-element -style -transform) (str "translateY(" (- (* (- top first-row) row)) "px)"))
          (show-thumb! (dom/find-in code-window ".preview-thumb") preview shown line-count)
          (place! root [(:x preview 0) (:y preview 0)]))))))

(defn scroll!
  "Scrolls the file the open preview shows by `pixels`, down when
  positive, returning true while a preview shows, so the wheel stays with
  the preview at the file's ends."
  [{:keys [^js root dispatch measured]} pixels]
  (when (.contains (.-classList root) "is-open")
    (when-let [{:keys [row line-count most-rows]} @measured]
      (dispatch [:scroll-preview {:lines (/ pixels row) :line-count line-count :most-rows most-rows}]))
    true))
