(ns codecloud.model.line-changes
  "How a file's lines differ from the last commit, for the Changes layer and
  the marks on added, changed, and removed lines. Cut both versions with
  codecloud.model.source/split-lines, so their lines pair up."
  (:require [clojure.string :as string]))

;; Matching the lines two versions share

(defn- shortest-edit-pairs
  "[old-index new-index] of the most lines the regions share, by Myers' O(ND)
  diff, or nil when more than `most-edits` lines differ. Cheap for similar
  regions however long."
  [old-lines new-lines old-start old-end new-start new-end most-edits]
  (let [old-count (- old-end old-start)
        new-count (- new-end new-start)
        edit-limit (min most-edits (+ old-count new-count))
        diagonal-zero (inc edit-limit)
        ;; A diagonal is an old offset less a new one. Each slot holds how far
        ;; along the old region the search has come on one.
        furthest (int-array (+ 3 (* 2 edit-limit)))
        furthest-on (fn [^ints search diagonal] (aget search (+ diagonal-zero diagonal)))
        ;; The diagonal the path to `diagonal` came from with its latest edit,
        ;; the one above by adding a line, the one below by removing one.
        came-from (fn [search diagonal edits]
                    (if (or (= diagonal (- edits))
                            (and (not= diagonal edits)
                                 (< (furthest-on search (dec diagonal)) (furthest-on search (inc diagonal)))))
                      (inc diagonal)
                      (dec diagonal)))
        same? (fn [old-offset new-offset]
                (= (nth old-lines (+ old-start old-offset)) (nth new-lines (+ new-start new-offset))))
        ;; True once this many edits reach the end of both regions.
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
        ;; Walks back from the end, `history` holding the search as it stood
        ;; before each number of edits.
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

(defn- run-length
  "How many steps `in-run?` holds for, counting from zero."
  [in-run?]
  (loop [steps 0]
    (if (in-run? steps) (recur (inc steps)) steps)))

(defn- once-only
  "Line to its index, for the lines found once between `start` and `end`."
  [lines start end]
  (into {}
        (keep (fn [[line indexes]] (when (= 1 (count indexes)) [line (first indexes)])))
        (group-by #(nth lines %) (range start end))))

(defn- longest-rising-chain
  "The most [old-index new-index] pairs, given in old order, whose new
  indexes rise too."
  [pairs]
  ;; The chain at position n of `chain-ends` is the best one of n+1 pairs,
  ;; newest pair first.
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
  "[old-index new-index] of the lines both regions keep, in order. Regions
  too different for one pass are split at lines found once in each, as
  patience diff does."
  [old-lines new-lines old-start old-end new-start new-end]
  (let [most-edits 500
        same? (fn [old-index new-index] (= (nth old-lines old-index) (nth new-lines new-index)))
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
          (let [new-positions (once-only new-lines new-from new-to)
                anchors (longest-rising-chain
                         (sort (keep (fn [[line old-index]]
                                       (when-let [new-index (get new-positions line)]
                                         [old-index new-index]))
                                     (once-only old-lines old-from old-to))))]
            (if (empty? anchors)
              []
              (into []
                    (mapcat (fn [[[old-before new-before] [old-after new-after]]]
                              (let [segment (matched-pairs old-lines new-lines
                                                           (inc old-before) old-after (inc new-before) new-after)]
                                ;; The last bound is the region's end, not an anchor.
                                (if (< old-after old-to) (conj segment [old-after new-after]) segment))))
                    (partition 2 1 (concat [[(dec old-from) (dec new-from)]] anchors [[old-to new-to]]))))))
        between (if (or (= old-from old-to) (= new-from new-to))
                  []
                  (or (shortest-edit-pairs old-lines new-lines old-from old-to new-from new-to most-edits)
                      (anchored-pairs)))]
    (-> []
        (into (map (fn [offset] [(+ old-start offset) (+ new-start offset)])) (range leading))
        (into between)
        (into (map (fn [offset] [(+ old-to offset) (+ new-to offset)])) (range trailing)))))

(defn- hunks
  "The stretches the versions do not share, as {:removed :added} ranges of
  line indexes."
  [old-lines new-lines]
  (let [end-of-both [(count old-lines) (count new-lines)]
        matches (matched-pairs old-lines new-lines 0 (count old-lines) 0 (count new-lines))]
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
                 (conj found {:removed (range old-next old-index) :added (range new-next new-index)})))
        found))))

;; Measuring a change

(defn changed-line-count
  "The size of a file's diff, counting a rewritten line once."
  [old-lines new-lines]
  (reduce + 0 (map (fn [{:keys [removed added]}] (max (count removed) (count added)))
                   (hunks old-lines new-lines))))

(defn- character-pairs [text]
  (frequencies (map #(subs text % (+ % 2)) (range (dec (count text))))))

(defn- comparable
  "What `likeness` reads of a line, built once however often it is compared."
  [line]
  (let [text (string/trim line)]
    {:text text :pairs (delay (character-pairs text))}))

(defn- likeness
  "From 0 to 1, by the pairs of neighboring characters two lines share,
  indentation aside."
  [{old-text :text old-pairs :pairs} {new-text :text new-pairs :pairs}]
  (cond
    (= old-text new-text) 1
    (or (< (count old-text) 2) (< (count new-text) 2)) 0
    :else (let [shared (reduce (fn [total [pair occurrences]] (+ total (min occurrences (get @old-pairs pair 0))))
                               0
                               @new-pairs)]
            (double (/ (* 2 shared) (+ (count old-text) (count new-text) -2))))))

;; Telling changed lines from added and removed ones

(defn- paired-in-hunk
  "[old-index new-index] of the lines a hunk changed rather than removed or
  added, in order. Of the ways to pair its lines in order, the one keeping
  the most alike lines together wins, a close pair outweighing two loose
  ones. Lines sharing little more than a language's syntax never pair, so
  a line rewritten into something else was removed and its replacement
  added. A hunk too large to compare line by line pairs its lines in
  order."
  [old-lines new-lines removed added]
  (let [most-comparisons 2500
        ;; Edits measured 0.59 and up, unrelated lines of code 0.27 and down.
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

(defn- hunk-steps
  "The steps of the hunk from `old-start` and `new-start` up to `old-end`
  and `new-end`: its changed lines in order, with the lines removed and
  then those added before each."
  [old-lines new-lines old-start old-end new-start new-end]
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
  "How the new version of a file came from the old, as steps in order,
  each {:kind :same, :changed, :removed, or :added} with the :old and :new
  line indexes it takes, for marking lines by how they changed."
  [old-lines new-lines]
  (let [matches (matched-pairs old-lines new-lines 0 (count old-lines) 0 (count new-lines))]
    (loop [remaining (seq (conj matches [(count old-lines) (count new-lines)]))
           old-next 0
           new-next 0
           steps (transient [])]
      (if-let [[old-index new-index] (first remaining)]
        (let [hunk (if (and (= old-next old-index) (= new-next new-index))
                     []
                     (hunk-steps old-lines new-lines old-next old-index new-next new-index))]
          (recur (next remaining)
                 (inc old-index)
                 (inc new-index)
                 (cond-> (reduce conj! steps hunk)
                   ;; The last bound is the end of both, not a shared line.
                   (next remaining) (conj! {:kind :same :old old-index :new new-index}))))
        (persistent! steps)))))

(defn changed-spans
  "[[old-start old-end] [new-start new-end]], the character indexes of
  what two versions of a line do not share, past the start and the end
  they do."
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
  "Give the working tree's `snapshot` what differs from the last commit,
  `changes` being {path {:changed-lines :base-key :base-text}}. Changed
  pages get the metric :changed-lines, and their changed files the committed
  text to compare lines with."
  [snapshot changes]
  (update snapshot :namespaces
          update-vals
          (fn [{:keys [files] :as node}]
            (if-not (some #(contains? changes (:path %)) files)
              node
              (-> node
                  (assoc-in [:metrics :changed-lines]
                            (reduce + 0 (keep #(get-in changes [(:path %) :changed-lines]) files)))
                  (assoc :files (mapv #(merge % (select-keys (get changes (:path %)) [:base-key :base-text]))
                                      files)))))))
