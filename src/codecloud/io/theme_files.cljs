(ns codecloud.io.theme-files
  "Reads VS Code theme files, with the files they include."
  (:require ["path" :as path]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]))

(defn- rules-file-rules [data]
  (cond
    (sequential? data) data
    (map? data) (some #(when (sequential? (get data %)) (get data %)) ["tokenColors" "settings"])))

(defn read-theme
  "Promise of {:colors :token-colors}, or nil. Doesn't read .tmTheme files."
  [file-path]
  (let [most-includes 8]
    (letfn [(read-from [theme-path depth]
              (task/then
               (files/read-json-file theme-path)
               (fn [theme]
                 (when (map? theme)
                   (let [directory (path/dirname theme-path)
                         include (get theme "include")
                         token-colors (get theme "tokenColors")]
                     (task/then
                      (task/all [(when (and (string? include) (< depth most-includes))
                                   (read-from (path/join directory include) (inc depth)))
                                 (when (string? token-colors)
                                   (task/then (files/read-json-file (path/join directory token-colors)) rules-file-rules))])
                      (fn [[included file-rules]]
                        {:colors (merge (:colors included) (when (map? (get theme "colors")) (get theme "colors")))
                         :token-colors (into (vec (:token-colors included))
                                             (filter map?)
                                             (if (sequential? token-colors) token-colors file-rules))})))))))]
      (read-from file-path 0))))
