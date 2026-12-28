(ns codecloud.presentation.kept-parts
  "The parts of files on the slide shown, once its code is typed in or a
  seam is opened. Until then the tour's names find them. From then on they
  move with the text, so nothing on show is lost while typing, and open
  around the caret, so nobody types in code they can't see.

  They are [:tour :kept-parts], {piece {:path :lines :parts :lit}}, a piece
  being [depth index] as slide/page-id has it, with spans of the file's own
  :lines. The text that a change proposes has its :parts in its buffer."
  (:require [codecloud.model.excerpt :as excerpt]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.slide-code :as slide-code]))

(defn- lines-on-rows
  "Spans of the lines that `line-rows` puts on the rows of `spans`."
  [line-rows spans]
  (if line-rows
    (into []
          (keep (fn [[from to]]
                  (let [lines (keep-indexed (fn [index row] (when (<= from row to) (inc index))) line-rows)]
                    (when (seq lines) [(first lines) (last lines)]))))
          spans)
    (vec spans)))

(defn- files-shown
  "{piece file}, as slide-code/pieces has them, of the slide."
  [{:keys [tour] :as state}]
  (into {}
        (keep-indexed (fn [index {:keys [path lines] :as file}]
                        (when (and lines (seq path)) [[(count (:asides tour)) index] file])))
        (slide-code/pieces state (choices/card state))))

(defn piece-showing
  "The first of the slide that shows the file, or nil."
  [state path]
  (first (sort (keep (fn [[piece file]] (when (= path (:path file)) piece)) (files-shown state)))))

(defn keep-parts
  "Before the slide's code changes. Those kept already stay."
  [state]
  (let [kept-parts (get-in state [:tour :kept-parts])
        missing (reduce dissoc (files-shown state) (keys kept-parts))]
    (cond-> state
      (seq missing)
      (assoc-in [:tour :kept-parts]
                (into (or kept-parts {})
                      (map (fn [[piece {:keys [path parts lit missing line-rows]}]]
                             [piece {:path path
                                     :lines (:lines (file-texts/file-now state path))
                                     :parts (lines-on-rows line-rows parts)
                                     :lit (lines-on-rows line-rows lit)
                                     :missing missing}]))
                      missing)))))

(defn proposed-parts
  "Of the text that the piece's change proposes."
  [state piece]
  (let [{:keys [parts proposed-rows]} (get (files-shown state) piece)]
    (lines-on-rows proposed-rows parts)))

(defn without-aside
  "Back from the definition looked up last."
  [state]
  (let [depth (dec (count (get-in state [:tour :asides])))]
    (-> state
        (update-in [:tour :asides] pop)
        (update-in [:tour :kept-parts] #(into {} (filter (fn [[[piece-depth]]] (<= piece-depth depth))) %)))))

;; Following the text

(defn- moved
  "`before` is the state that `kept` is for, if known. Most events leave
  most files alone."
  [before state {:keys [path lines] :as kept}]
  (let [same? (fn [place] (identical? (get-in before place) (get-in state place)))
        lines-now (when-not (every? same? [[:buffers path :lines] [:sources] [:working-snapshot]])
                    (:lines (file-texts/file-now state path)))]
    (if (or (nil? lines-now) (= lines lines-now))
      kept
      (-> kept
          (assoc :lines lines-now)
          (update :parts excerpt/moved lines lines-now)
          (update :lit excerpt/moved lines lines-now)))))

(defn after-making
  "Once the change that `piece` proposed is in the files."
  [state {:keys [piece parts]}]
  (-> state
      (update-in [:tour :kept-parts] update-vals #(moved nil state %))
      (update-in [:tour :kept-parts piece :parts] #(excerpt/joined (concat % parts)))))

(defn- opened-around
  "`parts` with the hidden lines from `first-line` to `last-line`, which
  hold the caret, and a few on both sides, up to the parts there. A line
  just `typed?` beside a part only joins it."
  [parts first-line last-line line-count typed?]
  (let [lines-around 5
        end-above (reduce max 0 (filter #(< % first-line) (map second parts)))
        start-below (reduce min (inc line-count) (filter #(> % last-line) (map first parts)))
        beside? (and typed? (or (= first-line (inc end-above)) (= last-line (dec start-below))))
        lines-more (if beside? 0 lines-around)]
    (excerpt/joined (conj parts [(max (inc end-above) (- first-line lines-more))
                                 (min (dec start-below) (+ last-line lines-more))]))))

(defn- parts-place
  "Where the parts of the text that the caret is in are kept."
  [{{:keys [piece proposed?]} :editing}]
  (if proposed? [:tour :proposed :parts] [:tour :kept-parts piece :parts]))

(defn- part-holding [parts line]
  (some (fn [[from to :as part]] (when (<= from line to) part)) parts))

(defn- open-around-caret
  "And all that is selected."
  [state typed?]
  (let [{:keys [caret anchor lines]} (shown/edited-buffer state)
        caret-line (inc (first caret))
        [first-line last-line] (sort [caret-line (inc (first anchor))])
        parts (get-in state (parts-place state))
        [_ part-end] (part-holding parts first-line)]
    (cond
      (and part-end (<= last-line part-end)) state
      (part-holding parts caret-line) (assoc-in state (parts-place state) (excerpt/joined (conj parts [first-line last-line])))
      :else (assoc-in state (parts-place state) (opened-around parts first-line last-line (count lines) typed?)))))

(defn follow
  "After every event, `before` being the state until then."
  [before state]
  (let [kept-parts (get-in state [:tour :kept-parts])]
    (if (or (empty? kept-parts)
            (every? #(identical? (get before %) (get state %)) [:tour :editing :buffers :sources :working-snapshot]))
      state
      (let [now (update-vals kept-parts #(moved before state %))
            same? (every? (fn [[piece kept]] (identical? kept (get kept-parts piece))) now)
            followed (cond-> state (not same?) (assoc-in [:tour :kept-parts] now))
            {:keys [piece proposed?]} (:editing state)]
        (cond
          (nil? piece) followed
          ;; What the change proposes came from the text before.
          (and proposed? (not same?)) (shown/stop-editing followed)
          (shown/edited-buffer followed) (open-around-caret followed (not same?))
          :else followed)))))

;; Seams

(defn open-seam
  "Shows more of what is left out above `line` of a piece, or all of it
  when that isn't much."
  [state piece line]
  (update-in (keep-parts state) [:tour :kept-parts piece :parts]
             (fn [parts]
               (let [lines-at-once 10
                     line-above (reduce max 0 (filter #(< % line) (map second parts)))
                     first-hidden (inc line-above)
                     last-hidden (dec line)]
                 (excerpt/joined
                  (into parts
                        (if (<= (- line first-hidden) (* 2 lines-at-once))
                          [[first-hidden last-hidden]]
                          [[first-hidden (+ line-above lines-at-once)] [(- line lines-at-once) last-hidden]])))))))

(defn part-selected-in
  "[from to] of the part the selection began in. Selecting all or by the
  pointer stays in it, so no hidden line is typed over."
  [state]
  (part-holding (get-in state (parts-place state)) (inc (first (:anchor (shown/edited-buffer state))))))

(defn within-part
  "The place nearest to `position` that the pointer may select to."
  [state [line :as position]]
  (let [[from to] (part-selected-in state)]
    (cond
      (nil? from) position
      (< (inc line) from) [(dec from) 0]
      (> (inc line) to) [(dec to) (count (get-in (shown/edited-buffer state) [:lines (dec to)]))]
      :else position)))
