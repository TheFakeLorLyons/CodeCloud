(ns codecloud.presentation.slide-code
  "The code a tour's card names, found in the files as they are now, with
  the change it proposes. What the board draws of it is `slide`'s."
  (:require [codecloud.counting :refer [counted some-of]]
            [codecloud.model.change :as change]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.visibility :as visibility]))

;; The files a slide names

(defn- editor-tokens
  "The editor's own colors, when they are for the lines that show."
  [{:keys [buffers] :as state} {:keys [path node]}]
  (when-not (contains? buffers path)
    (let [content-key (some #(when (= path (:path %)) (:content-key %)) (:files node))
          kept #(seq (editor-features/kept state % path content-key))]
      {:syntax-tokens (kept :syntax-tokens) :semantic-tokens (kept :semantic-tokens)})))

(defn- spans-shown
  "{:parts :lit :missing}. What is lit always shows."
  [lines definitions {:keys [show light]}]
  (let [lit (excerpt/find-parts lines definitions light)
        shown (when show (excerpt/find-parts lines definitions (into show light)))]
    {:parts (if show (:spans shown) [[1 (count lines)]])
     :lit (:spans lit)
     :missing (:missing (or shown lit))}))

;; Changes

(defn- change-of-card
  "{:files {path {:before :after :made? :standing}} :paths}, the paths being
  in the change's order, or a :note on why not, a :misfit? when the change
  can't be made, or :waiting-for the pages whose text isn't here yet."
  [state card]
  (let [{:keys [change side spots standing]} (choices/proposal state card)
        paths (distinct (map :file change))
        waiting-for (map :namespace-id (remove :lines (keep #(file-texts/file-now state %) paths)))]
    (if (seq waiting-for)
      {:waiting-for waiting-for}
      (let [{:keys [files problem]} (change/sides (file-texts/texts-now state paths) change spots side)]
        (case (when problem standing)
          nil {:files (update-vals files #(assoc % :standing standing)) :paths (filter #(contains? files %) paths)}
          :open {:note (str "This change can't be made. " problem) :misfit? true}
          :rejected nil
          {:note "It isn't clear any more where this change went."})))))

(defn- spans-of-changes
  "With a few lines around each."
  [marked-rows]
  (let [lines-around 3
        row-count (count marked-rows)]
    (excerpt/joined (keep-indexed (fn [index {:keys [change gap-before gap-after]}]
                                    (when (or change gap-before gap-after)
                                      [(max 1 (- (inc index) lines-around)) (min row-count (+ (inc index) lines-around))]))
                                  marked-rows))))

(defn- without-needless-seams
  "Drops the mark for lines left out where changed lines show the place."
  [marked-rows]
  (mapv (fn [row-above row]
          (cond-> row (or (:change row) (:change row-above)) (dissoc :gap-before)))
        (cons nil marked-rows)
        marked-rows))

(defn- rows-without
  "Where the lines of one version stand among those of both, `mark` being
  that of the other's."
  [mark marked-rows]
  (into [] (keep-indexed (fn [index row] (when (not= mark (:change row)) (inc index)))) marked-rows))

(defn- file-with-change
  "The file's :rows, old lines in red and new ones in green. Both show
  while the card is open, and then :line-rows are where the file's own
  lines stand, and :proposed-rows those of a change that isn't made. Once
  something is picked the file is as it is now. :changes are the spans of
  rows to show it by, and :side-now tells which of the :sides it holds."
  [{:keys [before after made? standing]}]
  (let [[before after] (map source/split-lines [before after])
        open? (= :open standing)
        declined? (and (= :rejected standing) (not made?))
        rows (line-marks/rows before after (cond
                                             (and open? made?) :new-and-committed
                                             made? :current
                                             declined? :committed
                                             :else :committed-and-new))
        colored (mapv (fn [{:keys [side change] :as row}]
                        (cond
                          declined? (apply dissoc row line-marks/mark-keys)
                          change (assoc row :change (if (= :old side) :removed :added))
                          :else row))
                      rows)]
    (merge {:rows (without-needless-seams colored)
            :sides {:old before :new after}
            :side-now (if made? :new :old)
            :changes (spans-of-changes rows)}
           (cond
             (and made? open?) {:line-rows (rows-without :removed colored)}
             (not (or made? declined?)) {:line-rows (rows-without :added colored) :proposed-rows (rows-without :removed colored)}))))

;; The pieces on the slide

(defn- names-in [words]
  (set (source/words-and-marks words)))

(defn- named-before?
  "Whether the part is a name in words that the edits replace, which a
  tour goes on using once they are made."
  [edits part]
  (and (symbol? part) (some #(contains? (names-in (:old %)) (name part)) edits)))

(defn- as-named-now
  "The part, or a definition's new name once the edits have renamed it."
  [definitions edits part]
  (or (when (and (symbol? part) (not-any? #(= (name part) (:name %)) definitions))
        (some (fn [{:keys [old new] :as edit}]
                (when (named-before? [edit] part)
                  (some (fn [{found :name}]
                          (when (and (contains? (names-in new) found) (not (contains? (names-in old) found)))
                            (symbol found)))
                        definitions)))
              edits))
      part))

(defn- named-spans
  "{:parts :lit :missing} of the file's own lines. `edits` are those of the
  card's change to it."
  [{:keys [path node lines]} code edits {:keys [before after]}]
  (let [definitions (excerpt/definitions-of (:definitions node) path)
        named-now (partial mapv #(as-named-now definitions edits %))]
    (update (spans-shown lines definitions (cond-> (update code :light named-now)
                                             (:show code) (update :show named-now)))
            :missing
            ;; Words of either side may be named, before and after the change.
            (fn [missing]
              (->> (remove nil? [before after])
                   (reduce (fn [missing side]
                             (if (seq missing)
                               (:missing (excerpt/find-parts (source/split-lines side) definitions missing))
                               missing))
                           missing)
                   (remove #(named-before? edits %)))))))

(defn- found-in-file
  "{:file :parts :lit :missing} of what a tour names in it, with a :note on
  what it lacks, or :waiting-for the page whose text is on its way. `kept`
  is what kept-parts has of it, in place of what the tour names."
  [state {path :file :as code} edits changed-file kept]
  (let [{:keys [namespace-id lines] :as file} (file-texts/file-now state path)]
    (cond
      (nil? file) {:note (str path " isn't there.")}
      (nil? lines) {:waiting-for namespace-id}
      :else (let [{:keys [missing] :as found} (or kept (named-spans file code edits changed-file))]
              (cond-> (assoc found :file file)
                (seq missing) (assoc :note (str (pr-str (first missing)) " isn't in " path ".")))))))

(defn- on-rows
  "Spans of one version's lines, where those of both stand on rows."
  [line-rows spans]
  (if line-rows
    (map (fn [[from to]] [(nth line-rows (dec from)) (nth line-rows (dec to))]) spans)
    spans))

(defn- piece-of-file
  "{:namespace-id :path :language :lines :parts :lit}, the parts being
  spans of the lines, with what else `found-in-file` tells. A file with a
  change has `file-with-change`'s keys too, and its lines are those of its
  rows. `proposed-parts` are those of the text its change proposes."
  [state {:keys [parts lit missing note] {:keys [namespace-id path language lines] :as file} :file :as found}
   {:keys [rows sides changes line-rows proposed-rows] :as with-change} proposed-parts]
  (if (nil? file)
    found
    (let [parts (excerpt/joined (concat changes
                                        (on-rows line-rows parts)
                                        (when proposed-rows (on-rows proposed-rows proposed-parts))))]
      (cond-> (merge {:namespace-id namespace-id :path path :language language
                      :lines (if rows (mapv #(line-marks/row-text (:old sides) (:new sides) %) rows) lines)
                      :parts parts :lit (on-rows line-rows lit) :missing missing}
                     (editor-tokens state file)
                     with-change)
        (empty? parts) (dissoc :lines)
        note (assoc :note note)))))

(defn- piece-of-text [{:keys [text language light]}]
  (let [lines (vec (source/split-lines text))]
    (assoc (spans-shown lines [] {:light light}) :path "" :language (or language :plain) :lines lines)))

(defn- edits-by-file [state card]
  (group-by :file (:change (choices/proposal state card))))

(defn pieces
  "The code a card names, in order, as `piece-of-file` tells, then the
  changed files it doesn't name, unless they are too many. Only the first
  piece of a file is sure to show its change. :misfit? marks the note on a
  change that can't be made, and :goes-on? that on files left out. A
  definition looked up from the slide shows in their place."
  [{:keys [working-snapshot tour] :as state} card]
  (when working-snapshot
    (let [most-unnamed 12
          {:keys [asides kept-parts proposed]} tour
          {:keys [code] :as card} (if (seq asides) {:code [(peek asides)]} card)
          {:keys [files paths waiting-for note] :as shown-change} (change-of-card state card)
          edits (edits-by-file state card)
          named (map :file code)
          [unnamed left-out] (split-at most-unnamed (for [path paths :when (not-any? #(= path %) named)] {:file path :show []}))
          with-changes (update-vals (select-keys files (map :file (concat code unnamed))) file-with-change)]
      (cond-> (into []
                    (map-indexed (fn [index {path :file :as entry}]
                                   (if path
                                     (let [piece [(count asides) index]]
                                       (piece-of-file state
                                                      (found-in-file state entry (get edits path) (get files path) (get kept-parts piece))
                                                      (cond-> (get with-changes path)
                                                        (some #(= path %) (take index named)) (dissoc :changes))
                                                      (when (= piece (:piece proposed)) (:parts proposed))))
                                     (piece-of-text entry))))
                    (concat code unnamed))
        (seq left-out) (conj {:note (str "The change goes on in " (counted (count left-out) "more file") ".") :goes-on? true})
        note (conj (select-keys shown-change [:note :misfit?]))
        true (into (map #(hash-map :waiting-for %)) waiting-for)))))

(defn has-code?
  "Else its words have the slide to themselves."
  [state {:keys [code] :as card}]
  (boolean (or (seq code) (choices/proposal state card))))

;; For those who read a slide without seeing it, as agents do

(defn state-of
  "As much of a state as `pieces` needs. `texts` are the files', by path,
  and `given` is what [:tour] would hold."
  [snapshot texts given]
  {:working-snapshot snapshot
   :buffers (update-vals texts (fn [text] {:lines (source/split-lines (source/normalize-text text))}))
   :tour given})

(defn- notes
  "Those `pieces` would have, without the rows, which take the most time."
  [state {:keys [code] :as card}]
  (let [{:keys [files note]} (change-of-card state card)
        edits (edits-by-file state card)]
    (concat (for [{path :file :as entry} code :when path]
              (:note (found-in-file state entry (get edits path) (get files path) nil)))
            [note])))

(defn- view-misfit
  "Which models a cloud has, only the cloud knows."
  [{:keys [working-snapshot]} {{:keys [file folder]} :view}]
  (cond
    (and file (nil? (file-texts/namespace-for-path working-snapshot file))) (str file " isn't there.")
    (and folder (empty? (visibility/pages-under working-snapshot folder))) (str "No page is in " folder ".")))

(defn misfits
  "Why an open card doesn't fit the code, nor the changes that options of
  its own make."
  [state {:keys [title] :as card}]
  (when-not (get-in state [:tour :answers title :picked])
    (let [notes-on (fn [trying] (remove nil? (notes (assoc-in state [:tour :trying] trying) card)))
          own-changes (keep #(when (:change %) (:label %)) (filter map? (tour/options card)))]
      (distinct (concat (some-> (view-misfit state card) list)
                        (mapcat notes-on (cons nil own-changes)))))))

(defn view-words
  "What the card shows of the cloud, or nil."
  [{{:keys [model file folder show light] :as view} :view}]
  (when view
    (let [listed #(some-of (map name %) 5)]
      (str "A view of the cloud: "
           (cond
             (seq show) (str (listed show) " of " model)
             file (str file " among the pages it is tied to")
             :else (or model (str "the folder " folder)))
           (when (seq light) (str ", with " (listed light) " lit up"))))))

(defn line-count
  "How many lines of code the card shows, old and new ones of a change
  included."
  [state card]
  (transduce (comp (mapcat :parts) (map (fn [[from to]] (inc (- to from))))) + 0 (pieces state card)))

(defn lines-shown
  "[{:number :change :text}] of a piece, :change being :removed or :added,
  and nil where lines are left out."
  [{:keys [parts lines rows]}]
  (rest (mapcat (fn [[from to]]
                  (cons nil (for [index (range (dec from) to)
                                  :let [{:keys [number change]} (get rows index)]]
                              {:number (if rows number (inc index)) :change change :text (get lines index)})))
                parts)))
