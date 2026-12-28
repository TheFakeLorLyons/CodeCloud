(ns codecloud.render.harness-intents
  "Stands in for the editor's language features in the harness, reading
  text by pattern."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.find-state :as find-state]))

(def intents #{:file-symbols :semantic-tokens :syntax-tokens :hover :definition :references})

(defn- extension-for?
  "As if an extension for it ran."
  [language-id]
  (or (contains? #{:kotlin :python} language-id) (:editor? (catalog/language language-id))))

(def ^:private type-pattern #"\b(class|interface|enum|record|cloud)\s+([A-Za-z_]\w*)")

(def ^:private method-pattern #"^\s*(?:(?:public|private|protected|static|final|abstract|synchronized)\s+)*[\w<>\[\],.]+\s+([a-z_]\w*)\s*\(")

(defn- numbered-lines [text]
  (map-indexed vector (string/split-lines text)))

(defn- matches-in
  [pattern line-text]
  (js/Array.from (.matchAll line-text (js/RegExp. (.-source pattern) "g"))))

(defn- declarations [text]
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
  "[[line column]] of whole words."
  [text word]
  (for [[line-number line-text] (numbered-lines text)
        found (matches-in (js/RegExp. (str "\\b" word "\\b")) line-text)]
    [line-number (.-index found)]))

(defn- syntax-marks [text line-comment]
  (let [comment-pattern (when line-comment (js/RegExp. (str (find-state/escaped line-comment) ".*$")))]
    (vec (for [[line-number line-text] (numbered-lines text)
               [kind pattern] [[:string #"\"[^\"]*\""] [:number #"\b\d+\b"] [:comment comment-pattern]]
               :when pattern
               found (matches-in pattern line-text)
               :when (pos? (count (first found)))]
           [line-number (.-index found) (count (first found)) kind]))))

(defn answer
  "`text-of` gives the text of a path in the bundle."
  [text-of paths intent {:keys [path line column language]}]
  (let [text (text-of path)
        named-language (:id (catalog/language-by-name path))
        word (when (and text line column (extension-for? named-language)) (word-at text line column))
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
