(ns codecloud.render.results
  "Results of evaluations, as tags after the last line of each form."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.render.dom :as dom]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.pages :as pages]))

(defn create-layer
  "Over the labels, under the panels."
  [^js labels-root]
  (let [root (dom/element [:div.result-layer {:aria-hidden "true"}])]
    (.after labels-root root)
    {:root root :tags (atom [])}))

(defn- tag-text
  "The first line of the value, or what went wrong."
  [{:keys [status text loading?]}]
  (let [longest-shown 80
        [first-line & more] (string/split-lines (or text ""))
        shown (source/clipped first-line longest-shown)]
    (case status
      :pending "…"
      :value (if loading? "Loaded" (str "=> " shown (when more " …")))
      (str "× " shown))))

(defn- readable? [page-object]
  (let [least-line-pixels 8
        text-showing 0.5]
    (and (:on-screen? page-object)
         (>= (:pixels-per-unit page-object 0) least-line-pixels)
         (> (:text-share page-object 0) text-showing))))

(defn update-tags!
  "Only on readable code in the working tree."
  [layer page-layer {:keys [inline-results] :as state}]
  (let [placed (when (and (seq inline-results) (= :working-tree (:id (file-texts/text-snapshot state))))
                 (for [{:keys [path line column] :as result} (vals inline-results)
                       page-object (pages/pages-with page-layer path)
                       :when (readable? page-object)
                       :let [point (editing-view/line-screen-point page-object path line column)]
                       :when (and point (not (pages/hidden-at? page-object point)))]
                   [result point page-object]))
        placed-count (count placed)]
    (doseq [[index [result [x y] page-object]] (map-indexed vector placed)]
      (let [^js tag (dom/pooled-element! (:root layer) (:tags layer) index [:span.inline-result])
            style (.-style tag)
            line-pixels (:pixels-per-unit page-object)
            font-pixels (max 8 (js/Math.round (* 0.8 line-pixels)))
            ;; From the line's end to the page's right edge, less the tag's
            ;; margin, but never under a dozen characters.
            room (- (+ (:screen-x page-object) (:half-width-pixels page-object)) x (* 1.5 font-pixels))
            class-name (str "inline-result is-" (name (:status result)))]
        (dom/set-text! tag (tag-text result))
        (when (not= class-name (.-className tag))
          (set! (.-className tag) class-name))
        (set! (.-transform style) (str (dom/translation x y) " translateY(-50%)"))
        (set! (.-fontSize style) (str font-pixels "px"))
        (set! (.-maxWidth style) (str (js/Math.round (max (* 8 font-pixels) room)) "px"))
        (set! (.-opacity style) (str (:opacity page-object 1)))
        (set! (.-display style) "")))
    (doseq [^js tag (drop placed-count @(:tags layer))]
      (set! (.. tag -style -display) "none"))))
