(ns codecloud.presentation.line-marks
  "The boxes behind changed lines: green for added, yellow for changed, and
  red for removed, which only a page showing its committed text has."
  (:require [codecloud.model.line-changes :as line-changes]
            [codecloud.model.source :as source]))

(def kinds
  "Drawing numbers them from one. :missing and :committed are for a page
  side by side: a row without a line beside one that has, and any other row
  of old code. :lit is for what a tour points at."
  [:added :changed :removed :missing :committed :lit])

(def color-keys
  {:added :line-added :changed :line-changed :removed :line-removed :missing :line-missing :committed :line-committed
   :lit :line-lit})

(def strengths
  "Pale colors need more cover on a light page."
  {:day {:box 0.3 :characters 0.34 :seam 0.9}
   :night {:box 0.24 :characters 0.3 :seam 0.9}})

(def mark-keys
  ":change is the box behind a row, :change-span its changed columns,
  :gap-before and :gap-after the kind of lines left out beside it, and
  :mark what the gutter shows instead of a number."
  [:change :change-span :gap-before :gap-after :mark])

(defn- screen-span [line [start end]]
  (let [column-at (fn [index] (count (source/expand-tabs (subs line 0 index) 0)))]
    [(column-at start) (column-at end)]))

(defn- with-gaps
  "`shown` holds rows and {:gap kind}. A gap goes on the row after it, or
  on the last row."
  [shown]
  (let [{:keys [rows pending]} (reduce (fn [{:keys [rows pending]} {:keys [gap] :as row}]
                                         (cond
                                           gap {:rows rows :pending gap}
                                           pending {:rows (conj rows (assoc row :gap-before pending)) :pending nil}
                                           :else {:rows (conj rows row) :pending nil}))
                                       {:rows [] :pending nil}
                                       shown)]
    (cond
      (nil? pending) rows
      (seq rows) (update rows (dec (count rows)) assoc :gap-after pending)
      ;; A file with nothing left keeps an empty row for the seam.
      :else [{:gap-before pending}])))

(defn- stretches
  "Each shared line alone, and each run of changes together."
  [steps]
  (partition-by #(when-not (= :same (:kind %)) :changes) steps))

(defn- row-functions
  "[old-row new-row], each taking a step to its marked row, or to nil on
  the side the step lacks."
  [old-lines new-lines]
  (let [change-spans (fn [{:keys [old new]}]
                       (let [old-line (nth old-lines old)
                             new-line (nth new-lines new)
                             [old-span new-span] (line-changes/changed-spans old-line new-line)]
                         [(screen-span old-line old-span) (screen-span new-line new-span)]))
        row-on (fn [side own-span {:keys [kind] :as step}]
                 (when-let [index (get step side)]
                   (cond-> {:side side :index index :number (inc index)}
                     (not= :same kind) (assoc :change kind)
                     (= :changed kind) (assoc :change-span (own-span (change-spans step))))))]
    [(partial row-on :old first) (partial row-on :new second)]))

(defn rows
  "[{:side :index :number}] with `mark-keys`. `view` is :current,
  :committed, or both: :committed-and-new with the committed file's numbers
  and a plus on the new lines, or :new-and-committed with the new file's
  and a minus on the old lines."
  [old-lines new-lines view]
  (let [steps (line-changes/line-diff old-lines new-lines)
        [old-row new-row] (row-functions old-lines new-lines)
        both (fn [numbered-row old-mark new-mark]
               (let [marked (fn [mark rows] (map #(cond-> % mark (assoc :number nil :mark mark)) rows))]
                 (mapcat (fn [stretch]
                           (if (= :same (:kind (first stretch)))
                             (map numbered-row stretch)
                             (concat (marked old-mark (keep old-row stretch)) (marked new-mark (keep new-row stretch)))))
                         (stretches steps))))]
    (with-gaps
      (case view
        :current (map #(or (new-row %) {:gap :removed}) steps)
        :committed (map #(or (old-row %) {:gap :added}) steps)
        :committed-and-new (both old-row nil "+")
        :new-and-committed (both new-row "−" nil)))))

(def missing-row {:change :missing})

(defn paired-rows
  "[[old new]], for both versions side by side. Removed lines share their
  rows with the lines added in their place."
  [old-lines new-lines]
  (let [[old-row new-row] (row-functions old-lines new-lines)
        one-sided? #(contains? #{:removed :added} (:kind %))]
    (into []
          (mapcat (fn [steps]
                    (if (one-sided? (first steps))
                      (let [removed (into [] (keep old-row) steps)
                            added (into [] (keep new-row) steps)]
                        (map (fn [index] [(get removed index missing-row) (get added index missing-row)])
                             (range (max (count removed) (count added)))))
                      (map (juxt old-row new-row) steps))))
          (partition-by one-sided? (line-changes/line-diff old-lines new-lines)))))

(defn row-text [old-lines new-lines {:keys [side index]}]
  (case side
    :old (nth old-lines index)
    :new (nth new-lines index)
    ""))

(defn measures
  "As source/line-measures, for sizing the page."
  [old-lines new-lines view]
  (source/line-measures (mapv #(row-text old-lines new-lines %) (rows old-lines new-lines view))))

(defn row-piece
  "The part of a wrapped row from screen column `start` to `end`, drawn
  from `shift`."
  [{:keys [change-span] :as row} start end shift]
  (let [first-piece? (zero? start)
        last-piece? (nil? end)
        piece-span (when-let [[span-start span-end] change-span]
                     (let [from (max span-start start)
                           to (cond-> span-end end (min end))]
                       (when (< from to)
                         [(+ shift (- from start)) (+ shift (- to start))])))]
    (cond-> (dissoc row :change-span)
      piece-span (assoc :change-span piece-span)
      (not first-piece?) (dissoc :gap-before :mark)
      (not last-piece?) (dissoc :gap-after))))
