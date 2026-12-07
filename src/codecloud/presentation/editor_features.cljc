(ns codecloud.presentation.editor-features
  "Language features asked of the host for files highlighted without an
  adapter, such as Java: symbols become definitions and semantic tokens
  color pages, cached by file and content."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.asking :as asking]))

(defn reads-through-editor? [language-id]
  (and (not (catalog/analyzed? language-id)) (not (catalog/file-type? language-id))))

(defn page-holding
  "The id of the page in `snapshot` holding the file at `path`, or nil."
  [snapshot path]
  (some (fn [[page-id {:keys [files]}]] (when (some #(= path (:path %)) files) page-id))
        (:namespaces snapshot)))

(defn- content-key-of [snapshot page-id path]
  (some #(when (= path (:path %)) (:content-key %)) (get-in snapshot [:namespaces page-id :files])))

(defn kept
  "What the host answered of `intent` for the file at `path` in the content
  with `content-key`, or nil."
  [state intent path content-key]
  (let [{answered-key :content-key :keys [value]} (get-in state [:editor-answers intent path])]
    (when (and content-key (= content-key answered-key)) value)))

;; Symbols and semantic tokens

(defn with-editor-definitions
  "`snapshot` whose pages read through the editor carry, as definitions,
  the symbols the host gave for their files' current content."
  [snapshot answers]
  (let [symbols (:file-symbols answers)]
    (if (or (nil? snapshot) (empty? symbols))
      snapshot
      (update snapshot :namespaces
              #(reduce-kv (fn [namespaces page-id {:keys [files] :as node}]
                            (let [found (for [{:keys [path content-key]} files
                                              :let [{answered-key :content-key :keys [value]} (get symbols path)]
                                              :when (= content-key answered-key)
                                              definition value]
                                          (assoc definition :path path))]
                              (cond-> namespaces
                                (seq found) (assoc page-id (assoc node :definitions (vec (collections/distinct-by :name found)))))))
                          %
                          %)))))

(defn- intents-for
  "What the host is asked about a file of `language-id` when its text
  arrives: symbols and semantic tokens for a file the editor reads, plus the
  grammar's tokens for a language learned from VS Code."
  [language-id]
  (cond-> []
    (reads-through-editor? language-id) (into [:file-symbols :semantic-tokens])
    (:editor? (catalog/language language-id)) (conj :syntax-tokens)))

(defn asked-about-sources
  "[state effects] asking the host about each arrived working tree file
  read through the editor, unless asked already about its content."
  [state entries]
  (let [snapshot (:working-snapshot state)
        wanted (for [{:keys [namespace-id files]} entries
                     {:keys [path language]} files
                     :let [content-key (content-key-of snapshot namespace-id path)]
                     :when content-key
                     intent (intents-for language)
                     :when (and (asking/offers? state intent)
                                (not= content-key (get-in state [:editor-answers intent path :content-key])))]
                 [intent path language content-key])]
    (reduce (fn [[state effects] [intent path language content-key]]
              (let [[asked effect] (asking/asked (assoc-in state [:editor-answers intent path] {:content-key content-key})
                                                 intent {:path path :language language}
                                                 [:editor-answered intent path content-key])]
                [asked (conj effects effect)]))
            [state []]
            wanted)))

(defn- with-page-definitions
  "The state whose snapshots in hand carry the editor's symbols."
  [{:keys [snapshot editor-answers] :as state}]
  (cond-> (update state :working-snapshot #(when % (with-editor-definitions % editor-answers)))
    (= :working-tree (:id snapshot)) (-> (update :snapshot with-editor-definitions editor-answers)
                                         (update :visible-snapshot #(when % (with-editor-definitions % editor-answers))))))

(defn take-answer
  "The state keeping the host's answer about `intent` for the file at
  `path`, when the answer is still for the content asked about."
  [state intent path content-key value]
  (if (= content-key (get-in state [:editor-answers intent path :content-key]))
    (cond-> (assoc-in state [:editor-answers intent path] {:content-key content-key :value value})
      (= :file-symbols intent) with-page-definitions)
    state))

(def ^:private kind-of-type
  "The token kind each semantic token type colors as."
  {:namespace :special :type :special :class :special :enum :special :interface :special :struct :special
   :typeParameter :special :enumMember :constant :keyword :keyword :modifier :keyword :comment :comment
   :string :string :regexp :string :number :number :decorator :reader :macro :reader})

(def ^:private defining-types
  #{:function :method :class :interface :enum :struct :type :namespace :macro})

(defn semantic-kind
  "The token kind a semantic token of `type` with `modifiers` colors as, or
  nil to keep the lexer's."
  [token-type modifiers]
  (if (and (contains? defining-types token-type) (some #{:declaration :definition} modifiers))
    :definition
    (kind-of-type token-type)))

(def ^:private recolored-kinds
  "Lexer kinds the host's tokens may recolor; comments, strings, brackets,
  and space keep theirs."
  #{:text :special :keyword :constant :definition :number})

(defn- overlaid-line
  "The tokens of one line, each [kind text], their parts under `marks`,
  each [column length kind], taking the mark's kind."
  [tokens marks]
  (if (empty? marks)
    tokens
    (let [kind-at (fn [column]
                    (some (fn [[start length kind]] (when (<= start column (dec (+ start length))) kind)) marks))]
      (first
       (reduce (fn [[result column] [kind text :as token]]
                 (let [end (+ column (count text))]
                   (if (contains? recolored-kinds kind)
                     (let [cuts (->> marks
                                     (mapcat (fn [[start length]] [start (+ start length)]))
                                     (filter #(< column % end))
                                     (into (sorted-set column end)))
                           parts (for [[from to] (partition 2 1 cuts)]
                                   [(or (kind-at from) kind) (subs text (- from column) (- to column))])]
                       [(into result parts) end])
                     [(conj result token) end])))
               [[] 0]
               tokens)))))

(defn- with-marks
  "`token-lines` recolored by `marks`, each [line column length kind]."
  [token-lines marks]
  (let [marks-by-line (reduce (fn [by-line [line column length kind]]
                                (update by-line line (fnil conj []) [column length kind]))
                              {}
                              marks)]
    (if (empty? marks-by-line)
      token-lines
      (vec (map-indexed (fn [line tokens] (overlaid-line tokens (get marks-by-line line))) token-lines)))))

(defn with-syntax-kinds
  "`token-lines`, each a vector of [kind text], colored by the tokens VS
  Code's grammar gives the file, each [line column length kind]."
  [token-lines syntax-tokens]
  (with-marks token-lines syntax-tokens))

(defn with-semantic-kinds
  "`token-lines`, each a vector of [kind text], recolored by the host's
  semantic tokens for the file, each [line column length type modifiers]."
  [token-lines semantic-tokens]
  (with-marks token-lines (keep (fn [[line column length token-type modifiers]]
                                  (when-let [kind (semantic-kind token-type (set modifiers))]
                                    [line column length kind]))
                                semantic-tokens)))

;; Hovers

(defn asked-hover
  "[state effect] asking what the editor says of the name at `request`'s
  :path, :line, and :column, unless it is the name already asked about."
  [state {:keys [path line column] :as request}]
  (let [at [path line column]]
    (if (= at (get-in state [:editor-hover :at]))
      [state nil]
      (asking/asked (assoc state :editor-hover {:at at :x (:x request) :y (:y request)})
                    :hover {:path path :line line :column column}
                    [:editor-hover-answered at]))))

(defn take-hover
  "The state showing what the editor said of the name at `at`, when the
  pointer still rests there."
  [state at value]
  (if (and (= at (get-in state [:editor-hover :at])) (seq (:html value)))
    (assoc-in state [:editor-hover :html] (:html value))
    state))

(defn without-hover [state]
  (dissoc state :editor-hover))
