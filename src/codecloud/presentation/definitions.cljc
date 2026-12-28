(ns codecloud.presentation.definitions
  "Where a name on a page is defined. The page and its imports answer
  exactly. What they leave open can be matched by name, except in Clojure."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.names :as names]
            [codecloud.model.graph :as graph]
            [codecloud.model.source :as source]))

(defn- marked?
  "Names like .map or #level, which only pages that mark names can mean."
  [definition-name]
  (boolean (re-find #"^[.#%]" definition-name)))

(defn- last-part
  "read, for Board::read, str/read, or Stream.read."
  [definition-name]
  (or (peek (string/split definition-name #"::|->|/|\.")) definition-name))

(defn- names-match? [written definition-name]
  (or (= written definition-name) (= (last-part written) (last-part definition-name))))

(defn- joined-names
  "[\"Board\" \"read\"] for Board::read. A chain on a value starts with
  \"\", as .read does."
  [written]
  (or (not-empty (string/split written #"::|->|\?\.|\.")) [written]))

(defn- written-names [{:keys [language]} written]
  (if (names/marked? language) (names/member-parts language written) (joined-names written)))

(defn- means?
  "In Python a bare draw means no method, since self.draw is the only way
  to reach one."
  [{:keys [language]} written]
  (cond
    (names/marked? language) #(names/member-named? language written %)
    (and (:explicit-members? (catalog/language language)) (= written (last-part written))) #(= written %)
    :else #(and (not (marked? %)) (names-match? written %))))

(defn- defined-on
  "[{:namespace-id :path :name :line :end-line}]."
  [namespaces id wanted?]
  (let [{:keys [definitions files]} (get namespaces id)]
    (for [{definition-name :name :keys [path line end-line]} definitions
          :when (wanted? definition-name)]
      (cond-> {:namespace-id id :path (or path (:path (first files))) :name definition-name :line line}
        end-line (assoc :end-line end-line)))))

(defn- required-choices
  "For Clojure, through aliases and refers. A library's name or a local
  finds nothing."
  [namespaces page-id written]
  (let [{:keys [aliases refers refer-all]} (get namespaces page-id)
        named-on (fn [id local-name] (defined-on namespaces id #(= local-name %)))]
    (if-let [[qualifier local-name] (graph/split-qualified-name written)]
      (named-on (get aliases qualifier qualifier) local-name)
      (let [own (named-on page-id written)]
        (cond
          (seq own) own
          (contains? refers written) (let [[target local-name] (graph/split-qualified-name (get refers written))]
                                       (named-on target local-name))
          :else (mapcat #(named-on % written) refer-all))))))

(defn- pages-in-scope
  "The page and those it includes, sources, or star-imports, nearest first."
  [namespaces page-id]
  (loop [pages [page-id]
         found #{page-id}
         position 0]
    (if-let [id (get pages position)]
      (let [{:keys [imported-pages files]} (get namespaces id)
            further (into []
                          (comp (filter #(contains? namespaces %)) (remove found) (distinct))
                          (concat (keep :companion files) imported-pages))]
        (recur (into pages further) (into found further) (inc position)))
      pages)))

(defn- bound-start
  "[bound remaining] for the longest start of `names` that an import binds,
  as np or a.b."
  [namespaces id names]
  (let [imported-names (get-in namespaces [id :imported-names])]
    (when (seq imported-names)
      (some (fn [length]
              (let [local (string/join "." (take length names))]
                (when-let [bound (get imported-names local)]
                  [(assoc bound :local local) (drop length names)])))
            (range (count names) 0 -1)))))

(defn page-start [namespaces id]
  (let [path (:path (first (get-in namespaces [id :files])))]
    {:namespace-id id :path path :name (source/file-name path) :line 1}))

(defn- imported-choices
  "Follows at most `pages-left` pages that only pass a name on."
  [namespaces id names pages-left]
  (let [defined-parts (fn [id definition-name]
                        (cond
                          (names/marked? (get-in namespaces [id :language])) (written-names (get namespaces id) definition-name)
                          (marked? definition-name) [definition-name]
                          :else (joined-names definition-name)))
        named? (fn [definition-name]
                 (and (string/ends-with? definition-name (peek names))
                      (= names (defined-parts id definition-name))))
        [defined [{:keys [page local] imported-name :name} remaining]]
        (some (fn [page-in-scope]
                (if-let [defined (seq (defined-on namespaces page-in-scope named?))]
                  [defined]
                  (when-let [bound (bound-start namespaces page-in-scope names)] [nil bound])))
              (pages-in-scope namespaces id))
        ;; A page that doesn't say what its default is may still define the
        ;; name it was imported by.
        names-there (case imported-name
                      nil []
                      "default" [["default"] [local]]
                      [(defined-parts page imported-name)])]
    (cond
      defined defined
      (or (nil? page) (zero? pages-left)) nil
      (seq names-there) (some #(seq (imported-choices namespaces page (into % remaining) (dec pages-left))) names-there)
      (seq remaining) (recur namespaces page (vec remaining) (dec pages-left))
      :else [(page-start namespaces page)])))

(defn- outside-name?
  "An import binds its start outside the cloud, as np in np.zeros."
  [{:keys [outside-names] :as page} written]
  (let [names (written-names page written)]
    (boolean (some #(contains? outside-names (string/join "." (take % names))) (range 1 (inc (count names)))))))

(defn- nearby-choices
  "The page's own first, then those of the pages it uses most."
  [{:keys [namespaces edges]} page-id written]
  (let [matches? (means? (get namespaces page-id) written)
        uses-of (fn [uses] (reduce + 0 (keep (fn [[definition-name use-count]]
                                               (when (matches? definition-name) use-count))
                                             uses)))
        reached-ids (->> edges
                         (keep (fn [{:keys [from to uses]}]
                                 (when (and (= page-id from) (not= page-id to)) [to (uses-of uses)])))
                         (sort-by (fn [[id use-count]] [(- use-count) id]))
                         (map first))]
    (distinct (mapcat #(defined-on namespaces % matches?) (cons page-id reached-ids)))))

(defn enclosing-definition
  "The innermost one holding one-based `line`. Without a known end, a
  definition is its first line."
  [snapshot page-id path line]
  (let [{:keys [definitions files]} (get-in snapshot [:namespaces page-id])
        holds? (fn [{definition-path :path start :line end :end-line}]
                 (and start
                      (= path (or definition-path (:path (first files))))
                      (<= start line (or end start))))]
    (reduce (fn [innermost definition]
              (if (or (nil? innermost) (> (:line definition) (:line innermost))) definition innermost))
            nil
            (filter holds? definitions))))

(defn definition-at
  "nil when a local or something else is declared there."
  [snapshot {:keys [namespace-id path line]} written]
  (when-let [{definition-name :name :as definition} (enclosing-definition snapshot namespace-id path line)]
    (when (names-match? written definition-name)
      (first (defined-on {namespace-id {:definitions [(assoc definition :path path)]}} namespace-id some?)))))

(defn- required-names? [page]
  (contains? page :aliases))

(defn exact-choices
  "Empty when the page and its imports leave the name open."
  [{:keys [namespaces]} page-id written limit]
  (let [most-pages-passed 10]
    (vec (take limit (if (required-names? (get namespaces page-id))
                       (required-choices namespaces page-id written)
                       (imported-choices namespaces page-id (written-names (get namespaces page-id) written) most-pages-passed))))))

(defn on-page
  "Those a page has by exactly this name."
  [{:keys [namespaces]} page-id definition-name]
  (vec (defined-on namespaces page-id #(= definition-name %))))

(defn anywhere
  "Those any page has by exactly one of a set of names."
  [{:keys [namespaces]} definition-names limit]
  (into [] (comp (mapcat #(defined-on namespaces % definition-names)) (take limit)) (sort (keys namespaces))))

(defn- open-by-name? [page written]
  (not (or (required-names? page) (outside-name? page written))))

(defn choices
  "Most likely first: the exact ones, else those defined by that name nearby."
  [{:keys [namespaces] :as snapshot} page-id written limit]
  (let [exact (exact-choices snapshot page-id written limit)]
    (if (or (seq exact) (not (open-by-name? (get namespaces page-id) written)))
      exact
      (vec (take limit (nearby-choices snapshot page-id written))))))

(defn distant-choices
  "Guesses from pages out of reach. Offer them, but never jump to them."
  [{:keys [namespaces]} page-id written limit]
  (let [page (get namespaces page-id)
        matches? (means? page written)
        module-loading (catalog/loading (:language page))
        other-language? (fn [id] (not= module-loading (catalog/loading (get-in namespaces [id :language]))))]
    (if (open-by-name? page written)
      (into [] (comp (mapcat #(defined-on namespaces % matches?)) (take limit))
            (sort-by (juxt other-language? identity) (keys (dissoc namespaces page-id))))
      [])))
