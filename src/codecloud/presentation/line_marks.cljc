(ns codecloud.presentation.line-marks
  "The colored boxes behind a changed file's lines: green behind added
  lines, yellow behind changed ones with their changed characters deeper,
  and red behind removed ones, which show only while a page shows its
  committed text. Lines a view leaves out leave a thin seam of their color
  where they would be."
  (:require [codecloud.model.line-changes :as line-changes]
            [codecloud.model.source :as source]))

(def views
  "How a changed file can show: as it is now, as last committed, or as
  committed with each stretch's new lines after its old ones."
  #{:current :committed :committed-and-new})

(def kinds
  "The kinds of changed line, in the order drawing numbers them from one."
  [:added :changed :removed])

(def color-keys
  "The palette color of each kind's box."
  {:added :line-added :changed :line-changed :removed :line-removed})

(def strengths
  "How far each mark covers what is behind it on each sky: the box behind
  a line, a second box over a changed line's characters, and a seam. Pale
  colors need more cover to show on a light page."
  {:day {:box 0.3 :characters 0.34 :seam 0.9}
   :night {:box 0.24 :characters 0.3 :seam 0.9}})

(def mark-keys
  "What a row may carry for drawing its marks: :change, the kind of box
  behind it; :change-span, the screen columns of its changed characters;
  :gap-before and :gap-after, the kind of lines left out above or below
  it; and :mark, what its gutter shows in place of a number."
  [:change :change-span :gap-before :gap-after :mark])

(defn- screen-span
  "Character span [start end] of `line` as screen columns, tabs reaching
  their stops."
  [line [start end]]
  (let [column-at (fn [index] (count (source/expand-tabs (subs line 0 index) 0)))]
    [(column-at start) (column-at end)]))

(defn- with-gaps
  "`shown`, each a row or {:gap kind} for lines left out, as rows only, a
  gap's kind on the row after it, or after the last row when none follows."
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
      ;; A file with nothing left to show keeps an empty row for the seam.
      :else [{:gap-before pending}])))

(defn- stretches
  "`steps` cut where lines stay the same: each shared line alone, and each
  run of changes together."
  [steps]
  (partition-by #(when-not (= :same (:kind %)) :changes) steps))

(defn rows
  "The rows a changed file shows in `view`, one of `views`, from the lines
  it had at the last commit and has now. Each row is {:side :index
  :number} with the keys of `mark-keys` that apply, :side :old or :new
  saying which version's line `index` it draws, and :number its line
  number there, or nil."
  [old-lines new-lines view]
  (let [steps (line-changes/line-diff old-lines new-lines)
        spans (fn [{:keys [old new]}]
                (let [old-line (nth old-lines old)
                      new-line (nth new-lines new)
                      [old-span new-span] (line-changes/changed-spans old-line new-line)]
                  [(screen-span old-line old-span) (screen-span new-line new-span)]))
        old-row (fn [{:keys [old]}] {:side :old :index old :number (inc old)})
        new-row (fn [{:keys [new]}] {:side :new :index new :number (inc new)})
        changed-old (fn [step] (assoc (old-row step) :change :changed :change-span (first (spans step))))
        changed-new (fn [step] (assoc (new-row step) :change :changed :change-span (second (spans step))))]
    (with-gaps
      (case view
        :current (map (fn [{:keys [kind] :as step}]
                        (case kind
                          :same (new-row step)
                          :changed (changed-new step)
                          :added (assoc (new-row step) :change :added)
                          :removed {:gap :removed}))
                      steps)
        :committed (map (fn [{:keys [kind] :as step}]
                          (case kind
                            :same (old-row step)
                            :changed (changed-old step)
                            :removed (assoc (old-row step) :change :removed)
                            :added {:gap :added}))
                        steps)
        ;; Numbers count the committed file, and a new line shows a plus.
        :committed-and-new (mapcat (fn [stretch]
                                     (if (= :same (:kind (first stretch)))
                                       (map old-row stretch)
                                       (concat (keep (fn [{:keys [kind] :as step}]
                                                       (case kind
                                                         :changed (changed-old step)
                                                         :removed (assoc (old-row step) :change :removed)
                                                         nil))
                                                     stretch)
                                               (keep (fn [{:keys [kind] :as step}]
                                                       (let [unnumbered #(assoc % :number nil :mark "+")]
                                                         (case kind
                                                           :changed (unnumbered (changed-new step))
                                                           :added (unnumbered (assoc (new-row step) :change :added))
                                                           nil)))
                                                     stretch))))
                                   (stretches steps))))))

(defn row-text
  "The text `row` of `rows` draws."
  [old-lines new-lines {:keys [side index]}]
  (case side
    :old (nth old-lines index)
    :new (nth new-lines index)
    ""))

(defn measures
  "{:line-count :longest-line :wrapped-lines} of a changed file as `view`
  shows it, for sizing its page."
  [old-lines new-lines view]
  (source/line-measures (mapv #(row-text old-lines new-lines %) (rows old-lines new-lines view))))

(defn row-piece
  "`row`, a row of a line that wraps, as its piece from screen column
  `start` up to `end`, nil for the last, drawn from column `shift`: its
  changed characters cut to the piece, and seams only on the first and
  last pieces."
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
