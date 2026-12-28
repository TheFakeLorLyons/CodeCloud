(ns codecloud.presentation.preview-state
  "Definition previews. They stack, and close with the one they opened from."
  (:require [codecloud.collections :as collections]))

(def initial
  {:stack [] :next-id 1})

(defn opened
  "Closes those above its :parent."
  [{:keys [stack next-id] :as previews} preview]
  (let [parent-index (when-let [parent (:parent preview)]
                       (first (keep-indexed (fn [index {:keys [id]}] (when (= parent id) index)) stack)))
        kept (if parent-index (subvec stack 0 (inc parent-index)) [])]
    (assoc previews
           :stack (conj kept (assoc preview :id next-id))
           :next-id (inc next-id))))

(defn released
  "Closes the lowest preview held by `hold` and all above it."
  [{:keys [stack] :as previews} hold]
  (if-let [index (first (keep-indexed (fn [index preview] (when (= hold (:hold preview)) index)) stack))]
    (assoc previews :stack (subvec stack 0 index))
    previews))

(defn shown [{:keys [stack]}]
  (peek stack))

(defn definition-span
  "Zero-based [first end), a screenful when the end isn't known."
  [{:keys [line end-line]} line-count]
  (let [rows-without-end 24
        first-index (collections/clamp 0 (max 0 (dec line-count)) (dec (or line 1)))
        end-index (min line-count (if end-line (max (inc first-index) end-line) (+ first-index rows-without-end)))]
    [first-index (max first-index end-index)]))

(defn viewport
  "{:top :rows}, :top fractional while scrolling."
  [{:keys [choice top rows]} line-count most-rows]
  (let [[first-index end-index] (definition-span choice line-count)
        shown-rows (min (max 1 most-rows) line-count (or rows (- end-index first-index)))]
    {:top (collections/clamp 0 (max 0 (- line-count shown-rows)) (or top first-index))
     :rows shown-rows}))

(defn scrolled
  "Grows to `most-rows` first, then scrolls."
  [{:keys [stack] :as previews} lines line-count most-rows]
  (if-let [preview (peek stack)]
    (let [{:keys [top rows]} (viewport preview line-count most-rows)
          growth (min (- (min (max 1 most-rows) line-count) rows) (if (neg? lines) (- lines) lines))
          grown-rows (+ rows growth)
          moved-top (if (pos? lines) (+ top (- lines growth)) (+ top lines))]
      (assoc previews :stack (conj (pop stack)
                                   (assoc preview
                                          :rows grown-rows
                                          :top (collections/clamp 0 (max 0 (- line-count grown-rows)) moved-top)))))
    previews))
