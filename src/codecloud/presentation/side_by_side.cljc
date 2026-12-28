(ns codecloud.presentation.side-by-side
  "A changed page with a commit's code to the left of the code now. They
  stand column by column, a line on the same row in both."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.page :as page]))

(defn- side-drawn
  "{:longest-line :rows}, `rows` holding each line's, more than one when it
  wraps."
  [language side lines marked-rows]
  (let [family (catalog/language-family language)
        colored-sides {side (highlight/colored (highlight/tokenize-capped language lines))}
        {:keys [longest-line wrapped-lines]} (source/line-measures (map #(get lines (:index %) "") marked-rows))]
    {:longest-line longest-line
     :rows (map-indexed (fn [index marked-row]
                          (highlight/rows-of-line (highlight/marked-line marked-row colored-sides family)
                                                  (get wrapped-lines (inc index))))
                        marked-rows)}))

(defn- aligned
  "[[old new]] rows, both sides of a pair taking as many as its longer one."
  [old-rows new-rows]
  (mapv (fn [index] [(nth old-rows index line-marks/missing-row) (nth new-rows index line-marks/missing-row)])
        (range (max (count old-rows) (count new-rows)))))

(defn- file-drawn
  "{:path :rows :line-starts :longest-line :line-count}. :line-starts are
  the rows where the lines of `own-side` begin."
  [own-side {:keys [path language old new]}]
  (let [[old-lines new-lines] (map #(if (string? %) (source/split-lines %) %) [old new])
        language-id (or language :plain)
        pairs (line-marks/paired-rows old-lines new-lines)
        old-side (side-drawn language-id :old old-lines (map first pairs))
        new-side (side-drawn language-id :new new-lines (map second pairs))
        rows-of-pairs (mapv aligned (:rows old-side) (:rows new-side))
        own-row (case own-side :old first :new second)]
    {:path path
     :rows (into [] cat rows-of-pairs)
     :line-starts (into []
                        (keep (fn [[pair start]] (when (:index (own-row pair)) start)))
                        (map vector pairs (reductions + 0 (map count rows-of-pairs))))
     :longest-line (max (:longest-line old-side) (:longest-line new-side))
     :line-count (max (count old-lines) (count new-lines))}))

(defn- heading [text]
  {:tokens [[:text text]]})

(defn- dealt
  "The rows in the order a page draws its columns: a stretch of old code,
  the same stretch of new, then the next. A heading tops each column."
  [rows rows-under-heading old-heading]
  (let [column (fn [heading-text stretch]
                 (cons (heading heading-text) (take rows-under-heading (concat stretch (repeat {:tokens []})))))
        as-committed (fn [row] (update row :change #(or % :committed)))]
    (into []
          (mapcat (fn [stretch]
                    (concat (map as-committed (column old-heading (map first stretch)))
                            (column "Now" (map second stretch)))))
          (partition-all rows-under-heading rows))))

(defn page
  "{:geometry :lines :line-rows :own-side}, for scene/shaped-side-by-side
  and the page's text. `files` are [{:path :language :old :new}], each
  version as text or lines. `own-side` is :old for a page of an earlier
  commit, else :new, and `column-pairs` how many columns it has alone."
  [files own-side column-pairs character-width]
  (let [several? (> (count files) 1)
        drawn (mapv #(file-drawn own-side %) files)
        rows (into []
                   (mapcat (fn [{:keys [path] file-rows :rows}]
                             (cond->> file-rows several? (cons (repeat 2 (heading path))))))
                   drawn)
        first-rows (reductions + 0 (map #(cond-> (count (:rows %)) several? inc) drawn))
        rows-under-heading (max 1 (int (Math/ceil (/ (count rows) column-pairs))))
        column-rows (inc rows-under-heading)
        own-code-row (fn [row]
                       (let [own-column (+ (* 2 (quot row rows-under-heading)) (case own-side :old 0 :new 1))]
                         (+ (* column-rows own-column) 1 (rem row rows-under-heading))))]
    {:geometry (page/dealt-geometry {:columns (* 2 column-pairs)
                                     :rows column-rows
                                     :longest-line (reduce max (map :longest-line drawn))
                                     :largest-line-number (reduce max (map :line-count drawn))
                                     :character-width character-width})
     :lines (dealt rows rows-under-heading (case own-side :old "Then" :new "Last commit"))
     :own-side own-side
     :line-rows (into {}
                      (map (fn [{:keys [path line-starts]} first-row]
                             (let [heading-rows (if several? 1 0)]
                               [path (mapv #(own-code-row (+ first-row heading-rows %)) line-starts)]))
                           drawn
                           first-rows))}))
