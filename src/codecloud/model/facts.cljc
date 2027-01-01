(ns codecloud.model.facts
  "The map every language adapter returns for a file. The graph, the
  measurements, and the view read nothing else.")

(defn- natural? [value]
  (and (int? value) (not (neg? value))))

(def contract
  "Each fact a file may carry. Those with :valid? are checked. Clojure adds
  qualified :references and other tallies."
  [{:fact :path :holds "The file's path from the cloud's root, with forward slashes"
    :valid? string? :problem ":path must be a string."}
   {:fact :language :holds "The language id from codecloud.languages.catalog"
    :valid? keyword? :problem ":language must be a keyword."}
   {:fact :unit-id :holds "The page the file belongs to, a namespace or the file's own path"
    :valid? string? :problem ":unit-id must be a string."}
   {:fact :line-count :holds "Lines as an editor counts them"
    :valid? natural? :problem ":line-count must be a count."}
   {:fact :longest-line :holds "Columns in the longest line, tabs reaching their stops"
    :valid? natural? :problem ":longest-line must be a count."}
   {:fact :wrapped-lines :optional? true
    :holds "How each line wider than a page's row wraps, by one-based line number, absent when every line fits"}
   {:fact :minimap-rows :optional? true
    :holds "The colored runs of every row the file draws, as codecloud.languages.runs writes them. No adapter gives it"}
   {:fact :requirements :holds "What the file loads, each with a :target"
    :valid? (fn [requirements] (every? :target requirements)) :problem "Every requirement needs a :target."}
   {:fact :definitions :holds "Each {:name :kind :line :end-line}"
    :valid? (fn [definitions]
              (every? (fn [{:keys [kind] definition-name :name}] (and (string? definition-name) (keyword? kind)))
                      definitions))
    :problem "Every definition needs a string :name and a keyword :kind."}
   {:fact :top-level-forms
    :holds "Spans of the file's top-level forms, statements, rules, or commands, each {:line :column :end-line :end-column}"
    :valid? (fn [forms] (every? :line forms)) :problem "Every top-level form needs a :line."}
   {:fact :measured-forms :holds "Definitions past a complection threshold, each with a :name and a :score"
    :valid? (fn [forms] (every? (fn [{:keys [score] form-name :name}] (and form-name (number? score))) forms))
    :problem "Every measured form needs a :name and a numeric :score."}
   {:fact :identifier-counts :optional? true
    :holds "How often the file writes each name, for one whose imports bring in names without listing them"
    :valid? map? :problem ":identifier-counts must be a map."}
   {:fact :flag-counts :optional? true :holds "Map of flag name to occurrences"
    :valid? map? :problem ":flag-counts must be a map."}
   {:fact :parse-error :holds "{:message :line :column} when reading stopped early, or nil"
    :valid? (fn [parse-error] (or (nil? parse-error) (string? (:message parse-error)))) :problem ":parse-error must be nil or carry a :message."}
   {:fact :file-role :optional? true
    :holds "For a C or C++ file, :source, :header, :inline, :interface, or :implementation"}
   {:fact :companion :optional? true
    :holds "For a C or C++ header or module interface, the path of the file whose page it sits beside"}
   {:fact :doc :optional? true :holds "What the file says it is for, or nil"
    :valid? (fn [doc] (or (nil? doc) (string? doc))) :problem ":doc must be nil or a string."}
   {:fact :default-name :optional? true :holds "For a script, the definition it exports as its default"
    :valid? string? :problem ":default-name must be a string."}
   {:fact :shares-in :optional? true
    :holds "Scopes the file gives its names to, as the package an R file is part of, from its language's :link"}
   {:fact :sees :optional? true :holds "Scopes whose names the file uses without an import, the nearest first"}
   {:fact :rust-paths :optional? true
    :holds "The modules a Rust file declares and the paths it writes, until Rust's :link leads them to files"}
   {:fact :java-names :optional? true
    :holds "The imports of a Java file, what its types extend and its members give, and the names it writes, until Java's :link leads them to files"}
   {:fact :namespace :optional? true :holds "The namespace a Clojure file declares"}
   {:fact :continues? :optional? true :holds "For a Clojure file that starts with in-ns, as one that another loads into its own namespace"}
   {:fact :pages-meant :optional? true
    :holds "{namespace page} for those that lead a Clojure file to a page of another name, from Clojure's :link"}
   {:fact :module :optional? true :holds "For a C++ module unit, {:name :partition :export?}"}])

(defn problems
  "How `facts` breaks the contract, empty when it doesn't."
  [facts]
  (into []
        (keep (fn [{:keys [fact optional? valid? problem]}]
                (when (and valid?
                           (or (not optional?) (contains? facts fact))
                           (not (valid? (get facts fact))))
                  problem)))
        contract))
