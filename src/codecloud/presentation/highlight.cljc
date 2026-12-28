(ns codecloud.presentation.highlight
  "Colored tokens for code panels, and the rows a page draws them on."
  (:require [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.runs :as runs]
            [codecloud.presentation.line-marks :as line-marks]))

(defn tokenize-lines
  "[[kind text]] for each line."
  [language-id lines]
  (lexer/tokenize-lines (catalog/lexicon-for language-id) lines))

(defn tokenize-capped
  "As `tokenize-lines`, but a huge file can't stall the view."
  [language-id lines]
  (let [line-cap 20000]
    (tokenize-lines language-id (into [] (take line-cap) lines))))

(def name-kinds #{:text :special :definition})

(def closing-brackets #{")" "]" "}"})

(defn closes-string?
  "Whether a piece of a string, without its opening quote, holds its end."
  [piece]
  (boolean (re-find #"(?:^|[^\\])(?:\\\\)*\"$" piece)))

(defn- depth-after [depth token]
  (cond
    (not= :bracket (nth token 0)) depth
    (contains? closing-brackets (nth token 1)) (max 0 (dec depth))
    :else (inc depth)))

(defn bracket-step
  "[token-depth next-depth]. A closing bracket has the depth of its opening one."
  [depth token]
  (let [next-depth (depth-after depth token)]
    [(min depth next-depth) next-depth]))

(defn line-bracket-depths
  "Nesting at the start of each line."
  [token-lines]
  (vec (take (count token-lines)
             (reductions (fn [depth tokens] (reduce depth-after depth tokens)) 0 token-lines))))

(defn colored
  "{:token-lines :depths}, what `marked-line` takes for each side."
  [token-lines]
  {:token-lines token-lines :depths (line-bracket-depths token-lines)})

(defn marked-line
  "A line to draw, from a row line-marks gave and {:old :new} `colored`
  lines."
  [{:keys [side index number] :as row} colored-sides family]
  (let [{:keys [token-lines depths]} (get colored-sides side)]
    (merge {:tokens (get token-lines index [])
            :number number
            :bracket-depth (get depths index 0)
            :family family}
           (select-keys row line-marks/mark-keys))))

(defn- rows-of-wrapped
  "Later rows have no line number."
  [{:keys [tokens bracket-depth number] :as line} {:keys [breaks indent] :as wrapping}]
  (let [placed (runs/placed-tokens tokens)
        starts (into [0] breaks)]
    (map (fn [segment start tokens-of-row]
           (let [depth (reduce (fn [depth [kind shown column]]
                                 (if (< column start) (depth-after depth [kind shown]) depth))
                               (or bracket-depth 0)
                               placed)]
             (assoc (line-marks/row-piece line start (get starts (inc segment)) (if (zero? segment) 0 indent))
                    :tokens tokens-of-row
                    :number (when (zero? segment) number)
                    :bracket-depth depth)))
         (range)
         starts
         (runs/row-tokens placed wrapping))))

(defn rows-of-line [line wrapping]
  (if wrapping (rows-of-wrapped line wrapping) [line]))

(defn row-lines
  "One for each row, wrapped lines cut into theirs."
  [page-geometry lines]
  (let [wraps (:wraps page-geometry)]
    (if (empty? wraps)
      lines
      (vec (mapcat (fn [panel-line line]
                     (rows-of-line line (get wraps panel-line)))
                   (range)
                   lines)))))
