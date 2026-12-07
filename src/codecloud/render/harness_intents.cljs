(ns codecloud.render.harness-intents
  "The harness's stand-in for editor language features and grammars, reading
  the bundle's text by pattern so intents can be tried without VS Code."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.find-state :as find-state]))

(def intents #{:file-symbols :semantic-tokens :syntax-tokens :hover :definition :references})

(def ^:private type-pattern #"\b(class|interface|enum|record|cloud)\s+([A-Za-z_]\w*)")

(def ^:private method-pattern #"^\s*(?:(?:public|private|protected|static|final|abstract|synchronized)\s+)*[\w<>\[\],.]+\s+([a-z_]\w*)\s*\(")

(defn- numbered-lines [text]
  (map-indexed vector (string/split-lines text)))

(defn- matches-in
  [pattern line-text]
  (js/Array.from (.matchAll line-text (js/RegExp. (.-source pattern) "g"))))

(defn- declarations
  "The types and methods `text` declares, as {:name :kind :line :column},
  line and column from zero."
  [text]
  (vec (mapcat (fn [[line-number line-text]]
                 (concat (for [[_ _ type-name] (re-seq type-pattern line-text)]
                           {:name type-name :kind :class :line line-number :column (string/index-of line-text type-name)})
                         (when-let [[_ method-name] (re-find method-pattern line-text)]
                           [{:name method-name :kind :method :line line-number :column (string/index-of line-text method-name)}])))
               (numbered-lines text))))

(defn- word-at [text line column]
  (let [line-text (get (vec (string/split-lines text)) line "")
        word-character? #(re-matches #"\w" (str (get line-text %)))
        start (loop [index column] (if (and (pos? index) (word-character? (dec index))) (recur (dec index)) index))
        end (loop [index column] (if (word-character? index) (recur (inc index)) index))]
    (when (< start end) (subs line-text start end))))

(defn- occurrences
  "Every place `word` stands as a whole word in `text`, as [line column]."
  [text word]
  (for [[line-number line-text] (numbered-lines text)
        found (matches-in (js/RegExp. (str "\\b" word "\\b")) line-text)]
    [line-number (.-index found)]))

(defn- syntax-marks
  "The comments, strings, and numbers of `text` in a language whose line
  comments start with `line-comment`, each [line column length kind]."
  [text line-comment]
  (let [comment-pattern (when line-comment (js/RegExp. (str (find-state/escaped line-comment) ".*$")))]
    (vec (for [[line-number line-text] (numbered-lines text)
               [kind pattern] [[:string #"\"[^\"]*\""] [:number #"\b\d+\b"] [:comment comment-pattern]]
               :when pattern
               found (matches-in pattern line-text)
               :when (pos? (count (first found)))]
           [line-number (.-index found) (count (first found)) kind]))))

(defn answer
  "The stand-in's answer about `intent`, given `text-of`, from a path in
  the bundle to its text, and the bundle's `paths`."
  [text-of paths intent {:keys [path line column language]}]
  (let [text (text-of path)
        word (when (and text line column) (word-at text line column))
        declared (for [other paths, declaration (declarations (or (text-of other) ""))]
                   (assoc declaration :path other))]
    (case intent
      :file-symbols (when text
                      (mapv (fn [{:keys [line] :as declaration}]
                              (-> declaration (dissoc :column) (assoc :line (inc line) :end-line (inc line))))
                            (declarations text)))
      :syntax-tokens (when (and text (:editor? (catalog/language language)))
                       (syntax-marks text (:line-comment (catalog/language language))))
      :semantic-tokens (when text
                         (let [type-names (into #{} (comp (filter #(= :class (:kind %))) (map :name)) declared)]
                           (vec (for [type-name type-names
                                      [found-line found-column] (occurrences text type-name)]
                                  [found-line found-column (count type-name) :class []]))))
      :hover (when word
               {:html (str "<p><strong>" word "</strong>, as the harness answers for an editor</p>"
                           "<img src=\"missing.png\" onerror=\"document.title = 'unsafe'\">")})
      :definition (when word
                    (some #(when (= word (:name %)) (select-keys % [:path :line :column])) declared))
      :references (when word
                    (vec (for [other paths
                               [found-line found-column] (occurrences (or (text-of other) "") word)]
                           {:path other :line found-line :column found-column})))
      nil)))
