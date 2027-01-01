(ns codecloud.e2e.dom
  "Reads and gestures for the harness page and VS Code's webview alike."
  (:require [clojure.string :as string]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn evaluate
  "`source` is the text of a JavaScript function. Playwright reads a string
  as an expression, hence the eval."
  ([frame source] (evaluate frame source nil))
  ([frame source argument]
   (.evaluate frame (js/eval (str "(" source ")")) (clj->js argument))))

(defn texts [frame selector]
  (p/let [found (.allTextContents (.locator frame selector))]
    (vec found)))

(defn text [frame selector]
  (p/let [found (texts frame selector)]
    (first found)))

(defn text-becomes!
  "Resolves to the text there that has `wanted` in it, or nil."
  [frame selector wanted]
  (let [patience-milliseconds 15000]
    (wait/until #(p/let [found (texts frame selector)]
                   (some (fn [text] (when (string/includes? text wanted) text)) found))
                patience-milliseconds)))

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
  "In page coordinates, or nil. Asks twice, since an element has no box when
  a pane redraws at that moment."
  [frame selector]
  (p/loop [attempts 2]
    (p/let [found (count-of frame selector)
            measured (when (pos? found) (.boundingBox (.first (.locator frame selector))))]
      (if (and (pos? found) (nil? measured) (< 1 attempts))
        (p/recur (dec attempts))
        (some-> measured (js->clj :keywordize-keys true))))))

(defn center [{:keys [x y width height]}]
  [(+ x (/ width 2)) (+ y (/ height 2))])

(defn laid-out-width
  "Waits up to three seconds for `width`, since a held window lays out a
  frame after the click."
  [frame width]
  (let [;; Chromium drops a wheel turned while a frame's new size is still
        ;; reaching its drawing, which takes well under this.
        settle-milliseconds 300]
    (p/let [settled (wait/until #(p/let [laid-out (evaluate frame "() => innerWidth")]
                                   (when (< (js/Math.abs (- laid-out width)) 2) laid-out))
                                3000)
            _ (p/delay settle-milliseconds)]
      (or settled (evaluate frame "() => innerWidth")))))

(defn scroll-and-select!
  "Resolves to how far `frame` scrolled and the text selected in it."
  [page frame {:keys [x y width height] :as area}]
  (let [^js mouse (.-mouse page)
        [middle-x middle-y] (center area)]
    (p/let [_ (evaluate frame "() => { scrollTo(0, 0); getSelection().removeAllRanges(); }")
            _ (.move mouse middle-x middle-y)
            _ (.wheel mouse 0 300)
            scrolled (wait/until #(p/let [top (evaluate frame "() => scrollY")] (when (pos? top) top)) 3000)
            _ (.move mouse (+ x (* 0.2 width)) (+ y (* 0.3 height)))
            _ (.down mouse)
            _ (.move mouse (+ x (* 0.8 width)) (+ y (* 0.6 height)) #js {:steps 8})
            _ (.up mouse)
            selected (evaluate frame "() => String(getSelection())")]
      {:scrolled scrolled :selected selected})))

(defn click!
  ([frame selector] (.click (.first (.locator frame selector))))
  ([frame selector patience] (.click (.first (.locator frame selector)) #js {:timeout patience})))

(defn click-text! [frame selector wanted]
  (.click (.first (.filter (.locator frame selector) #js {:hasText wanted}))))

(defn press! [page key-name]
  (.press (.-keyboard page) key-name))

(defn type! [page text]
  (let [milliseconds-between 10]
    (.type (.-keyboard page) text #js {:delay milliseconds-between})))

(defn focused?
  "By tag or class."
  [frame class-name]
  (p/let [element (evaluate frame "() => { const e = document.activeElement; return e ? e.tagName + '.' + e.className : ''; }")]
    (string/includes? element class-name)))

(defn pages-of
  "From the open totals table."
  [target kind-label]
  (evaluate target "label => {
      const row = [...document.querySelectorAll('.totals-table tbody tr')]
        .find(row => (row.querySelector('th') || {}).textContent === label);
      return row ? row.querySelector('td').textContent : null; }"
            kind-label))
