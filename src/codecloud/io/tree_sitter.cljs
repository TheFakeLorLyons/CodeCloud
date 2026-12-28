(ns codecloud.io.tree-sitter
  "C and C++ syntax trees as plain data. The grammars load when a cloud
  first holds such files."
  (:require ["path" :as path]
            ["web-tree-sitter" :as tree-sitter]
            [clojure.string :as string]
            [codecloud.io.task :as task]
            [codecloud.languages.catalog :as catalog]))

;; Hinted, since the worker's :advanced build renames whatever it can't tell
;; is a library's.
(def ^:private ^js Parser (.-Parser ^js tree-sitter))
(def ^:private ^js Query (.-Query ^js tree-sitter))
(def ^:private ^js Language (.-Language ^js tree-sitter))

(def ^:private grammar-files (into {} (keep (fn [{:keys [id grammar]}] (when grammar [id grammar]))) catalog/languages))

(defonce ^:private loading
  ;; {directory promise-of-parser}, shared by every cloud.
  (atom {}))

(defn- capture-data
  "Counts from one."
  [^js capture]
  (let [^js node (.-node capture)
        ^js start (.-startPosition node)
        ^js end (.-endPosition node)]
    (cond-> {:type (.-type node)
             :line (inc (.-row start))
             :column (inc (.-column start))
             :end-line (inc (.-row end))
             :end-column (inc (.-column end))}
      (string/ends-with? (.-name capture) "name") (assoc :text (.-text node)))))

(defn- match-data [^js match]
  (into {}
        (map (fn [^js capture] [(keyword (.-name capture)) (capture-data capture)]))
        (.-captures match)))

(defn- parse-function [languages]
  (let [parsers (into {}
                      (map (fn [[grammar-id language]]
                             (let [^js parser (Parser.)]
                               (.setLanguage parser language)
                               [grammar-id parser])))
                      languages)
        queries (atom {})]
    (fn [grammar-id text query-source]
      (let [query-key [grammar-id query-source]
            ^js query (or (get @queries query-key)
                          (let [compiled (Query. (get languages grammar-id) query-source)]
                            (swap! queries assoc query-key compiled)
                            compiled))
            ^js tree (.parse ^js (get parsers grammar-id) text)]
        (try
          (mapv match-data (.matches query (.-rootNode tree)))
          (finally (.delete tree)))))))

(defn load-parser
  "Promise of {:parse (fn [grammar-id text query])} or {:error message}."
  [directory]
  (or (get @loading directory)
      (let [located (fn [file-name] (path/join directory file-name))
            started (-> (.init Parser #js {:locateFile located})
                        (task/then (fn [_]
                                     (task/all (map (fn [[grammar-id file-name]]
                                                      (task/then (.load Language (located file-name))
                                                                 (fn [language] [grammar-id language])))
                                                    grammar-files))))
                        (task/then (fn [languages] {:parse (parse-function (into {} languages))}))
                        (task/recover (fn [error] {:error (task/error-text error)})))]
        (swap! loading assoc directory started)
        started)))

(defn parser-for
  "Like load-parser, or {} when none of `paths` needs a grammar."
  [directory paths]
  (if (and directory (some #(:grammar (catalog/language-by-name %)) paths))
    (load-parser directory)
    (task/resolved {})))
