(ns codecloud.e2e.dom
  "Reads and gestures that work alike on the harness page and on the frame
  of VS Code's webview."
  (:require [clojure.string :as string]
            [promesa.core :as p]))

(defn evaluate
  "Runs `source`, the text of a JavaScript function, with `argument`.
  Playwright reads a string as an expression, hence the eval."
  ([frame source] (evaluate frame source nil))
  ([frame source argument]
   (.evaluate frame (js/eval (str "(" source ")")) (clj->js argument))))

(defn texts [frame selector]
  (p/let [found (.allTextContents (.locator frame selector))]
    (vec found)))

(defn text [frame selector]
  (p/let [found (texts frame selector)]
    (first found)))

(defn count-of [frame selector]
  (.count (.locator frame selector)))

(defn present? [frame selector]
  (p/let [found (count-of frame selector)]
    (pos? found)))

(defn visible? [frame selector]
  (p/let [found (count-of frame selector)]
    (and (pos? found) (.isVisible (.first (.locator frame selector))))))

(defn classes [frame selector]
  (p/let [found (count-of frame selector)
          class-text (when (pos? found) (.getAttribute (.first (.locator frame selector)) "class"))]
    (set (remove string/blank? (string/split (or class-text "") #"\s+")))))

(defn has-class? [frame selector class-name]
  (p/let [found (classes frame selector)]
    (contains? found class-name)))

(defn attribute [frame selector attribute-name]
  (.getAttribute (.first (.locator frame selector)) attribute-name))

(defn box
  "{:x :y :width :height} of the first match in page coordinates, or nil."
  [frame selector]
  (p/let [found (count-of frame selector)
          measured (when (pos? found) (.boundingBox (.first (.locator frame selector))))]
    (some-> measured (js->clj :keywordize-keys true))))

(defn center [{:keys [x y width height]}]
  [(+ x (/ width 2)) (+ y (/ height 2))])

(defn click!
  ([frame selector] (.click (.first (.locator frame selector))))
  ([frame selector patience] (.click (.first (.locator frame selector)) #js {:timeout patience})))

(defn click-text! [frame selector wanted]
  (.click (.first (.filter (.locator frame selector) #js {:hasText wanted}))))

(defn focused?
  "True when the focused element's tag or classes hold `class-name`."
  [frame class-name]
  (p/let [element (evaluate frame "() => { const e = document.activeElement; return e ? e.tagName + '.' + e.className : ''; }")]
    (string/includes? element class-name)))

(defn pages-of
  "The count of pages in the open totals table's row for `kind-label`."
  [target kind-label]
  (evaluate target "label => {
      const row = [...document.querySelectorAll('.totals-table tbody tr')]
        .find(row => (row.querySelector('th') || {}).textContent === label);
      return row ? row.querySelector('td').textContent : null; }"
            kind-label))
