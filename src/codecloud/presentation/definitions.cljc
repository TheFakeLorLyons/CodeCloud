(ns codecloud.presentation.definitions
  "Where a name on a page is defined among the pages shown. A Clojure page
  resolves through its aliases and refers; others look at themselves, the
  pages they use, then every page, so a call to read finds Board::read."
  (:require [clojure.string :as string]
            [codecloud.model.graph :as graph]))

(defn- last-part
  "A name's last part, after any ::, /, or ., as in Board::read,
  str/join, or Stream.read."
  [definition-name]
  (or (peek (string/split definition-name #"::|/|\.")) definition-name))

(defn- names-match?
  "True when `written`, a name as code writes it, can mean
  `definition-name`, being the same name or ending in the same last part."
  [written definition-name]
  (or (= written definition-name) (= (last-part written) (last-part definition-name))))

(defn- defined-on
  "The definitions on page `id` whose names satisfy `wanted?`, each as
  {:namespace-id :path :name :line}, with the :end-line of a definition
  whose end is known."
  [namespaces id wanted?]
  (let [{:keys [definitions files]} (get namespaces id)]
    (for [{definition-name :name :keys [path line end-line]} definitions
          :when (wanted? definition-name)]
      (cond-> {:namespace-id id :path (or path (:path (first files))) :name definition-name :line line}
        end-line (assoc :end-line end-line)))))

(defn- resolved-choices
  "Definitions `written` names on page `page-id`, read through the
  page's aliases and refers. Nothing outside the shown pages is found, so
  a name from a library or a local binding finds nothing."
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

(defn- matching-choices
  "Definitions `written` can mean on page `page-id` by name alone, the
  page's own before those of pages it uses, then other shown pages'."
  [snapshot page-id written]
  (let [namespaces (:namespaces snapshot)
        matches? #(names-match? written %)
        uses-of (fn [uses] (reduce + 0 (keep (fn [[definition-name use-count]]
                                               (when (matches? definition-name) use-count))
                                             uses)))
        used-ids (->> (:edges snapshot)
                      (keep (fn [{:keys [from to uses]}]
                              (when (and (= page-id from) (not= page-id to))
                                (let [use-count (uses-of uses)]
                                  (when (pos? use-count) [to use-count])))))
                      (sort-by (fn [[id use-count]] [(- use-count) id]))
                      (map first))
        near (distinct (mapcat #(defined-on namespaces % matches?) (cons page-id used-ids)))]
    (if (seq near)
      near
      (mapcat #(defined-on namespaces % matches?) (sort (remove #{page-id} (keys namespaces)))))))

(defn enclosing-definition
  "The innermost definition on page `page-id` whose lines in file `path`
  hold one-based `line`, or nil. A definition whose end is not known
  holds its first line alone."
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

(defn choices
  "Definitions `written` can mean on page `page-id`, most likely first,
  at most `limit`."
  [snapshot page-id written limit]
  (let [namespaces (:namespaces snapshot)]
    (vec (take limit (if (contains? (get namespaces page-id) :aliases)
                       (resolved-choices namespaces page-id written)
                       (matching-choices snapshot page-id written))))))
