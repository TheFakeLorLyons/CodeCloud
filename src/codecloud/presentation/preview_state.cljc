(ns codecloud.presentation.preview-state
  "Definition previews, opened while the inspect key is held over a name.
  Previews stack and close with the one they opened from; the only hold,
  :pointer, ends when the pointer leaves the name or the key is let go."
  (:require [codecloud.collections :as collections]))

(def initial
  {:stack [] :next-id 1})

(defn opened
  "`previews` showing `preview` on top of the preview it opened from, its
  :parent id, or alone when it opened from the cloud. Previews above the
  parent close."
  [{:keys [stack next-id] :as previews} preview]
  (let [parent-index (when-let [parent (:parent preview)]
                       (first (keep-indexed (fn [index {:keys [id]}] (when (= parent id) index)) stack)))
        kept (if parent-index (subvec stack 0 (inc parent-index)) [])]
    (assoc previews
           :stack (conj kept (assoc preview :id next-id))
           :next-id (inc next-id))))

(defn released
  "`previews` without the lowest preview whose hold is `hold`, and every
  preview opened above it."
  [{:keys [stack] :as previews} hold]
  (if-let [index (first (keep-indexed (fn [index preview] (when (= hold (:hold preview)) index)) stack))]
    (assoc previews :stack (subvec stack 0 index))
    previews))

(defn shown
  "The preview on top, or nil."
  [{:keys [stack]}]
  (peek stack))

(defn definition-span
  "Zero-based [first end) lines of definition `choice` in a file of
  `line-count` lines: from its one-based :line through its :end-line, or
  a screenful when its end is not known."
  [{:keys [line end-line]} line-count]
  (let [rows-without-end 24
        first-index (collections/clamp 0 (max 0 (dec line-count)) (dec (or line 1)))
        end-index (min line-count (if end-line (max (inc first-index) end-line) (+ first-index rows-without-end)))]
    [first-index (max first-index end-index)]))

(defn viewport
  "What `preview` shows of its file of `line-count` lines, at most
  `most-rows` tall, as {:top :rows}, :top a zero-based line, fractional
  mid-scroll. Until scrolled, it starts at the definition's first line."
  [{:keys [choice top rows]} line-count most-rows]
  (let [[first-index end-index] (definition-span choice line-count)
        shown-rows (min (max 1 most-rows) line-count (or rows (- end-index first-index)))]
    {:top (collections/clamp 0 (max 0 (- line-count shown-rows)) (or top first-index))
     :rows shown-rows}))

(defn scrolled
  "`previews` with the top preview scrolled `lines` through its file, down
  when positive. The window grows to `most-rows` before its lines move, and
  stops at the file's ends."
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
