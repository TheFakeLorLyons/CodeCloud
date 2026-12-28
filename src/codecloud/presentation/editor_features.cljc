(ns codecloud.presentation.editor-features
  "What VS Code's language features tell the cloud: definitions and colors
  for languages without an adapter, and where any name is defined and used."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.asking :as asking]))

(defn reads-through-editor?
  "Its definitions and colors come from the host."
  [language-id]
  (and (not (catalog/analyzed? language-id)) (not (catalog/file-type? language-id))))

(defn page-holding [snapshot path]
  (some (fn [[page-id {:keys [files]}]] (when (some #(= path (:path %)) files) page-id))
        (:namespaces snapshot)))

(defn- content-key-of [snapshot page-id path]
  (some #(when (= path (:path %)) (:content-key %)) (get-in snapshot [:namespaces page-id :files])))

(defn kept
  "The host's answer, if it was for this content."
  [state intent path content-key]
  (let [{answered-key :content-key :keys [value]} (get-in state [:editor-answers intent path])]
    (when (and content-key (= content-key answered-key)) value)))

;; Symbols and semantic tokens

(defn with-editor-definitions [snapshot answers]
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

(defn- intents-for [language-id]
  (cond-> []
    (reads-through-editor? language-id) (into [:file-symbols :semantic-tokens])
    (:editor? (catalog/language language-id)) (conj :syntax-tokens)))

(defn asked-about-sources
  "Skips files already asked about with the same content."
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

(defn- with-page-definitions [{:keys [snapshot editor-answers] :as state}]
  (cond-> (update state :working-snapshot #(when % (with-editor-definitions % editor-answers)))
    (= :working-tree (:id snapshot)) (-> (update :snapshot with-editor-definitions editor-answers)
                                         (update :visible-snapshot #(when % (with-editor-definitions % editor-answers))))))

(defn take-answer [state intent path content-key value]
  (if (= content-key (get-in state [:editor-answers intent path :content-key]))
    (cond-> (assoc-in state [:editor-answers intent path] {:content-key content-key :value value})
      (= :file-symbols intent) with-page-definitions)
    state))

(def ^:private kind-of-type
  "Token kinds for VS Code's semantic token types."
  {:namespace :special :type :special :class :special :enum :special :interface :special :struct :special
   :typeParameter :special :enumMember :constant :keyword :keyword :modifier :keyword :comment :comment
   :string :string :regexp :string :number :number :decorator :reader :macro :reader})

(def ^:private defining-types
  #{:function :method :class :interface :enum :struct :type :namespace :macro})

(defn- semantic-kind
  "nil keeps the lexer's kind."
  [token-type modifiers]
  (if (and (contains? defining-types token-type) (some #{:declaration :definition} modifiers))
    :definition
    (kind-of-type token-type)))

(def ^:private recolored-kinds
  "Comments, strings, brackets, and space keep the lexer's."
  #{:text :special :keyword :constant :definition :number})

(defn- overlaid-line [tokens marks]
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

(defn- with-marks [token-lines marks]
  (let [marks-by-line (reduce (fn [by-line [line column length kind]]
                                (update by-line line (fnil conj []) [column length kind]))
                              {}
                              marks)]
    (if (empty? marks-by-line)
      token-lines
      (vec (map-indexed (fn [line tokens] (overlaid-line tokens (get marks-by-line line))) token-lines)))))

(defn with-syntax-kinds
  "Tokens from VS Code's grammar, each [line column length kind]."
  [token-lines syntax-tokens]
  (with-marks token-lines syntax-tokens))

(defn with-semantic-kinds
  "Tokens from a language server, each [line column length type modifiers]."
  [token-lines semantic-tokens]
  (with-marks token-lines (keep (fn [[line column length token-type modifiers]]
                                  (when-let [kind (semantic-kind token-type (set modifiers))]
                                    [line column length kind]))
                                semantic-tokens)))

;; Names in the code

(defn- place-in-files?
  "Not in an earlier commit, which the host can't answer about."
  [state {:keys [path line column language-id]}]
  (and path line column
       (not (catalog/file-type? language-id))
       (= :working-tree (get-in state [:snapshot :id]))))

(defn asked-about-name
  "The answer is appended to event `then`. A definition asked about too
  long counts as unknown where an adapter reads the page."
  [state intent {:keys [path line column language-id] :as request} then]
  (let [most-milliseconds 500]
    (if (place-in-files? state request)
      (asking/asked state intent
                    (cond-> {:path path :line line :column column}
                      (and (= :definition intent) (catalog/analyzed? language-id))
                      (assoc :most-milliseconds most-milliseconds))
                    then)
      [state nil])))

(defn asked-hover [state {:keys [path line column x y] :as request}]
  (let [at [path line column]]
    (asked-about-name (assoc state :editor-hover {:at at :x x :y y}) :hover request [:editor-hover-answered at])))

(defn take-hover
  "Only when the pointer still rests there."
  [state at value]
  (if (and (= at (get-in state [:editor-hover :at])) (seq (:html value)))
    (assoc-in state [:editor-hover :html] (:html value))
    state))

(defn without-hover [state]
  (dissoc state :editor-hover))
