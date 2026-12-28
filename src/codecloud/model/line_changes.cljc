(ns codecloud.model.line-changes
  "How a file's lines differ from the last commit. Cut both versions with
  source/split-lines, or their lines won't pair."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

;; Matching the lines two versions share

(defn- line-numbers
  "[old-numbers new-numbers], arrays where lines that read the same share a
  number, since a diff compares them many times over."
  [old-lines new-lines]
  (let [numbers (persistent! (reduce (fn [numbers line]
                                       (if (get numbers line) numbers (assoc! numbers line (count numbers))))
                                     (transient {})
                                     (concat old-lines new-lines)))]
    [(int-array (map numbers old-lines)) (int-array (map numbers new-lines))]))

(defn- shortest-edit-pairs
  "[[old-index new-index]] by Myers' O(ND) diff, or nil when more than
  `most-edits` lines differ."
  [^ints old-numbers ^ints new-numbers old-start old-end new-start new-end most-edits]
  (let [old-count (- old-end old-start)
        new-count (- new-end new-start)
        edit-limit (min most-edits (+ old-count new-count))
        diagonal-zero (inc edit-limit)
        ;; A diagonal is an old offset less a new one. Each slot holds how far
        ;; along the old region the search has come on it.
        furthest (int-array (+ 3 (* 2 edit-limit)))
        furthest-on (fn [^ints search diagonal] (aget search (+ diagonal-zero diagonal)))
        ;; The path reached `diagonal` from the one above by adding a line, or
        ;; from the one below by removing one.
        came-from (fn [search diagonal edits]
                    (if (or (= diagonal (- edits))
                            (and (not= diagonal edits)
                                 (< (furthest-on search (dec diagonal)) (furthest-on search (inc diagonal)))))
                      (inc diagonal)
                      (dec diagonal)))
        same? (fn [old-offset new-offset]
                (== (aget old-numbers (+ old-start old-offset)) (aget new-numbers (+ new-start new-offset))))
        ;; Whether this many edits reach the end of both regions.
        search! (fn [edits]
                  (loop [diagonal (- edits)]
                    (when (<= diagonal edits)
                      (let [previous (came-from furthest diagonal edits)
                            after-edit (cond-> (furthest-on furthest previous) (< previous diagonal) inc)
                            after-shared (loop [old-offset after-edit]
                                           (if (and (< old-offset old-count)
                                                    (< (- old-offset diagonal) new-count)
                                                    (same? old-offset (- old-offset diagonal)))
                                             (recur (inc old-offset))
                                             old-offset))]
                        (aset ^ints furthest (+ diagonal-zero diagonal) (int after-shared))
                        (or (and (>= after-shared old-count) (>= (- after-shared diagonal) new-count))
                            (recur (+ diagonal 2)))))))
        ;; Walks back from the end. `history` holds the search before each
        ;; number of edits.
        pairs-along (fn [history]
                      (loop [edits (dec (count history))
                             old-offset old-count
                             new-offset new-count
                             pairs ()]
                        (let [diagonal (- old-offset new-offset)
                              search (nth history edits)
                              previous (when (pos? edits) (came-from search diagonal edits))
                              previous-old (if previous (furthest-on search previous) 0)
                              previous-new (if previous (- previous-old previous) 0)
                              shared-start (cond
                                             (nil? previous) 0
                                             (< previous diagonal) (inc previous-old)
                                             :else previous-old)
                              pairs (into pairs
                                          (map (fn [shared-old]
                                                 [(+ old-start shared-old) (+ new-start (- shared-old diagonal))]))
                                          (range (dec old-offset) (dec shared-start) -1))]
                          (if previous
                            (recur (dec edits) previous-old previous-new pairs)
                            (vec pairs)))))]
    (loop [edits 0
           history []]
      (when (<= edits edit-limit)
        (let [history (conj history (aclone ^ints furthest))]
          (if (search! edits)
            (pairs-along history)
            (recur (inc edits) history)))))))

(defn- run-length [in-run?]
  (loop [steps 0]
    (if (in-run? steps) (recur (inc steps)) steps)))

(defn- once-only
  "A line's number to its index, for lines found once in the range."
  [^ints numbers start end]
  (into {}
        (keep (fn [[line-number indexes]] (when (= 1 (count indexes)) [line-number (first indexes)])))
        (group-by #(aget numbers %) (range start end))))

(defn- longest-rising-chain
  "The most pairs, given in old order, whose new indexes rise too."
  [pairs]
  ;; Position n of `chain-ends` holds the best chain of n+1 pairs, newest pair
  ;; first.
  (loop [remaining (seq pairs)
         chain-ends []]
    (if-let [[_ new-index :as pair] (first remaining)]
      (let [position (loop [low 0
                            high (count chain-ends)]
                       (if (< low high)
                         (let [middle (quot (+ low high) 2)]
                           (if (< (second (first (nth chain-ends middle))) new-index)
                             (recur (inc middle) high)
                             (recur low middle)))
                         low))
            chain (cons pair (when (pos? position) (nth chain-ends (dec position))))]
        (recur (next remaining)
               (if (= position (count chain-ends)) (conj chain-ends chain) (assoc chain-ends position chain))))
      (reverse (peek chain-ends)))))

(defn- matched-pairs
  "Regions too different for one pass are split at lines found once in
  each, as patience diff does."
  [^ints old-numbers ^ints new-numbers old-start old-end new-start new-end]
  (let [most-edits 500
        same? (fn [old-index new-index] (== (aget old-numbers old-index) (aget new-numbers new-index)))
        leading (run-length (fn [step]
                              (and (< (+ old-start step) old-end)
                                   (< (+ new-start step) new-end)
                                   (same? (+ old-start step) (+ new-start step)))))
        old-from (+ old-start leading)
        new-from (+ new-start leading)
        trailing (run-length (fn [step]
                               (and (>= (- old-end step 1) old-from)
                                    (>= (- new-end step 1) new-from)
                                    (same? (- old-end step 1) (- new-end step 1)))))
        old-to (- old-end trailing)
        new-to (- new-end trailing)
        anchored-pairs
        (fn []
          (let [new-positions (once-only new-numbers new-from new-to)
                anchors (longest-rising-chain
                         (sort (keep (fn [[line-number old-index]]
                                       (when-let [new-index (get new-positions line-number)]
                                         [old-index new-index]))
                                     (once-only old-numbers old-from old-to))))]
            (if (empty? anchors)
              []
              (into []
                    (mapcat (fn [[[old-before new-before] [old-after new-after]]]
                              (let [segment (matched-pairs old-numbers new-numbers
                                                           (inc old-before) old-after (inc new-before) new-after)]
                                ;; The last bound is the region's end, not an anchor.
                                (if (< old-after old-to) (conj segment [old-after new-after]) segment))))
                    (partition 2 1 (concat [[(dec old-from) (dec new-from)]] anchors [[old-to new-to]]))))))
        between (if (or (= old-from old-to) (= new-from new-to))
                  []
                  (or (shortest-edit-pairs old-numbers new-numbers old-from old-to new-from new-to most-edits)
                      (anchored-pairs)))]
    (-> []
        (into (map (fn [offset] [(+ old-start offset) (+ new-start offset)])) (range leading))
        (into between)
        (into (map (fn [offset] [(+ old-to offset) (+ new-to offset)])) (range trailing)))))

(defn shared-lines
  "[[old-index new-index]] over both versions. Only what differs between
  their starts and ends is numbered, which in a long file is most of the
  work."
  [old-lines new-lines]
  (let [old-count (count old-lines)
        new-count (count new-lines)
        shorter-count (min old-count new-count)
        leading (run-length (fn [index] (and (< index shorter-count) (= (nth old-lines index) (nth new-lines index)))))
        trailing (run-length (fn [from-end]
                               (and (< from-end (- shorter-count leading))
                                    (= (nth old-lines (- old-count from-end 1)) (nth new-lines (- new-count from-end 1))))))
        old-end (- old-count trailing)
        new-end (- new-count trailing)
        [old-numbers new-numbers] (line-numbers (subvec (vec old-lines) leading old-end) (subvec (vec new-lines) leading new-end))]
    (-> (mapv (fn [index] [index index]) (range leading))
        (into (map (fn [[old-index new-index]] [(+ leading old-index) (+ leading new-index)]))
              (matched-pairs old-numbers new-numbers 0 (- old-end leading) 0 (- new-end leading)))
        (into (map (fn [index] [(+ old-end index) (+ new-end index)])) (range trailing)))))

(defn- between-shared
  "What `hunks` tells, as the matching left it."
  [old-lines new-lines]
  (let [end-of-both [(count old-lines) (count new-lines)]
        matches (shared-lines old-lines new-lines)]
    (loop [remaining (seq (conj matches end-of-both))
           old-next 0
           new-next 0
           found []]
      (if-let [[old-index new-index] (first remaining)]
        (recur (next remaining)
               (inc old-index)
               (inc new-index)
               (if (and (= old-next old-index) (= new-next new-index))
                 found
                 (conj found {:old [old-next old-index] :new [new-next new-index]})))
        found))))

(defn- best-shift
  "How far to move a run of added or removed `lines`, [from to], which can
  often begin a few lines earlier or later just as well. Best is after an
  empty line, as a new definition does, then at one, then as late as it
  can. `above` and `below` are how many shared lines it can move over."
  [lines [from to] above below]
  (let [blank? #(string/blank? (nth lines %))
        up (run-length (fn [step] (and (< step above) (= (nth lines (- from step 1)) (nth lines (- to step 1))))))
        down (run-length (fn [step] (and (< step below) (= (nth lines (+ from step)) (nth lines (+ to step))))))
        reads-well (fn [shift]
                     (let [start (+ from shift)]
                       (cond
                         (blank? start) 1
                         (or (zero? start) (blank? (dec start))) 2
                         :else 0)))]
    (apply max-key reads-well (range (- up) (inc down)))))

(defn hunks
  "[{:old [from to] :new [from to]}] of the lines that differ, as indexes,
  `to` being the first line after them."
  [old-lines new-lines]
  (let [old-count (count old-lines)]
    (loop [[{[old-from old-to :as old] :old [new-from new-to :as new] :new :as hunk} & more] (between-shared old-lines new-lines)
           found []]
      (if (nil? hunk)
        found
        (let [old-before (if-let [before (peek found)] (inc (second (:old before))) 0)
              old-after (if-let [after (first more)] (dec (first (:old after))) old-count)
              above (- old-from old-before)
              below (- old-after old-to)
              shift (cond
                      (= old-from old-to) (best-shift new-lines new above below)
                      (= new-from new-to) (best-shift old-lines old above below)
                      :else 0)]
          (recur more (conj found (update-vals hunk (partial mapv #(+ shift %))))))))))

;; Measuring a change

(defn change-counts
  "{:changes :changed-lines}. Code replaced by other code is one change."
  [old-lines new-lines]
  (let [edited-spots (between-shared old-lines new-lines)
        lines-taken (fn [{[old-from old-to] :old [new-from new-to] :new}] (max (- old-to old-from) (- new-to new-from)))]
    {:changes (count edited-spots)
     :changed-lines (reduce + 0 (map lines-taken edited-spots))}))

(defn- character-pairs
  "The text's pairs of neighboring characters, as sorted numbers."
  [text]
  (let [past-any-character 65536
        pair-count (max 0 (dec (count text)))
        pairs (long-array pair-count)]
    (dotimes [index pair-count]
      (aset pairs index (long (+ (* past-any-character (source/character-code text index))
                                 (source/character-code text (inc index))))))
    #?(:clj (java.util.Arrays/sort pairs)
       :cljs (.sort pairs (fn [this-pair that-pair] (- this-pair that-pair))))
    pairs))

(defn- shared-count
  "How many numbers two sorted arrays share, repeats counting each time."
  [^longs these ^longs those]
  (let [these-count (alength these)
        those-count (alength those)]
    (loop [this-index 0
           that-index 0
           shared 0]
      (if (and (< this-index these-count) (< that-index those-count))
        (let [this-number (aget these this-index)
              that-number (aget those that-index)]
          (cond
            (== this-number that-number) (recur (inc this-index) (inc that-index) (inc shared))
            (< this-number that-number) (recur (inc this-index) that-index shared)
            :else (recur this-index (inc that-index) shared)))
        shared))))

(defn- comparable
  "What `likeness` reads of a line, worked out once."
  [line]
  (let [text (string/trim line)]
    {:text text :pairs (delay (character-pairs text))}))

(defn- likeness
  "From 0 to 1, by the pairs of neighboring characters two lines share."
  [{old-text :text old-pairs :pairs} {new-text :text new-pairs :pairs}]
  (cond
    (= old-text new-text) 1
    (or (< (count old-text) 2) (< (count new-text) 2)) 0
    :else (double (/ (* 2 (shared-count @old-pairs @new-pairs))
                     (+ (count old-text) (count new-text) -2)))))

;; Telling changed lines from added and removed ones

(defn- paired-in-hunk
  "[[old-index new-index]] of the lines that changed. The pairing that
  keeps the most alike lines together wins. Lines sharing only syntax never
  pair, so a rewritten line counts as removed and added. Hunks too large to
  compare pair in order."
  [old-lines new-lines removed added]
  (let [most-comparisons 2500
        ;; Edited lines measured 0.59 and up, unrelated ones 0.27 and down.
        least-likeness 0.35
        removed (vec removed)
        added (vec added)
        removed-count (count removed)
        added-count (count added)]
    (cond
      (or (zero? removed-count) (zero? added-count)) []
      (> (* removed-count added-count) most-comparisons) (mapv vector removed added)
      :else
      (let [old-lines-compared (mapv #(comparable (nth old-lines %)) removed)
            new-lines-compared (mapv #(comparable (nth new-lines %)) added)
            row-width (inc added-count)
            ;; The best worth of pairing the first old-taken removed lines
            ;; with the first new-taken added ones.
            best-worth (double-array (* (inc removed-count) row-width))
            worth-at (fn [old-taken new-taken]
                       (aget ^doubles best-worth (int (+ (* old-taken row-width) new-taken))))]
        (doseq [old-taken (range 1 (inc removed-count))
                new-taken (range 1 row-width)]
          (aset ^doubles best-worth (int (+ (* old-taken row-width) new-taken))
                (double (max (worth-at (dec old-taken) new-taken)
                             (worth-at old-taken (dec new-taken))
                             (let [alike (likeness (nth old-lines-compared (dec old-taken))
                                                   (nth new-lines-compared (dec new-taken)))]
                               (+ (worth-at (dec old-taken) (dec new-taken))
                                  (- (* alike alike) (* least-likeness least-likeness))))))))
        (loop [old-taken removed-count
               new-taken added-count
               pairs ()]
          (if (or (zero? old-taken) (zero? new-taken))
            (vec pairs)
            (let [worth (worth-at old-taken new-taken)]
              (cond
                (== worth (worth-at (dec old-taken) new-taken)) (recur (dec old-taken) new-taken pairs)
                (== worth (worth-at old-taken (dec new-taken))) (recur old-taken (dec new-taken) pairs)
                :else (recur (dec old-taken) (dec new-taken)
                             (cons [(nth removed (dec old-taken)) (nth added (dec new-taken))] pairs))))))))))

(defn- hunk-steps [old-lines new-lines old-start old-end new-start new-end]
  (loop [remaining (seq (conj (paired-in-hunk old-lines new-lines (range old-start old-end) (range new-start new-end))
                              [old-end new-end]))
         old-next old-start
         new-next new-start
         steps []]
    (if-let [[old-index new-index] (first remaining)]
      (recur (next remaining)
             (inc old-index)
             (inc new-index)
             (cond-> (-> steps
                         (into (map (fn [removed-index] {:kind :removed :old removed-index})) (range old-next old-index))
                         (into (map (fn [added-index] {:kind :added :new added-index})) (range new-next new-index)))
               ;; The last bound is the hunk's end, not a pair.
               (next remaining) (conj {:kind :changed :old old-index :new new-index})))
      steps)))

(defn line-diff
  "Steps in order, each {:kind :same, :changed, :removed, or :added} with
  its :old and :new line indexes."
  [old-lines new-lines]
  (let [end-of-both {:old [(count old-lines)] :new [(count new-lines)]}]
    (loop [[{[old-from old-to] :old [new-from new-to] :new} & more] (conj (hunks old-lines new-lines) end-of-both)
           old-next 0
           new-next 0
           steps []]
      (let [steps (into steps
                        (map (fn [offset] {:kind :same :old (+ old-next offset) :new (+ new-next offset)}))
                        (range (- old-from old-next)))]
        (if old-to
          (recur more old-to new-to (into steps (hunk-steps old-lines new-lines old-from old-to new-from new-to)))
          steps)))))

(defn changed-spans
  "[[old-start old-end] [new-start new-end]], what is left past the shared
  start and end."
  [old-line new-line]
  (let [old-length (count old-line)
        new-length (count new-line)
        shorter-length (min old-length new-length)
        shared-start (run-length (fn [index]
                                   (and (< index shorter-length) (= (nth old-line index) (nth new-line index)))))
        shared-end (run-length (fn [from-end]
                                 (and (< from-end (- shorter-length shared-start))
                                      (= (nth old-line (- old-length from-end 1)) (nth new-line (- new-length from-end 1))))))]
    [[shared-start (- old-length shared-end)] [shared-start (- new-length shared-end)]]))

;; Snapshots

(defn with-uncommitted-changes
  "`changes` is {path {:changes :changed-lines :base-key :base-text}}."
  [snapshot changes]
  (update snapshot :namespaces
          update-vals
          (fn [{:keys [files] :as node}]
            (let [counts-by-file (keep (fn [{:keys [path]}]
                                         (some-> (get changes path) (select-keys [:changes :changed-lines])))
                                       files)]
              (if (empty? counts-by-file)
                node
                (-> node
                    (update :metrics merge (apply merge-with + counts-by-file))
                    (assoc :files (mapv (fn [{:keys [path] :as file}]
                                          (merge file (select-keys (get changes path) [:base-key :base-text])))
                                        files))))))))
