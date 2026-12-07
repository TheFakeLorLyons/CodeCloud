(ns codecloud.io.theme-files
  "Editor theme files read as data, giving a theme's workbench colors and
  its TextMate rules, gathered through the files it includes."
  (:require ["path" :as path]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]))

(defn- rules-file-rules
  "The rules a separate token colors file holds, a list of rules itself
  or a map holding them under tokenColors or settings."
  [data]
  (cond
    (sequential? data) data
    (map? data) (some #(when (sequential? (get data %)) (get data %)) ["tokenColors" "settings"])))

(defn read-theme
  "Resolves to {:colors :token-colors} of the theme file at `file-path`,
  an including file's entries winning over included ones, or nil.
  TextMate .tmTheme files are not read."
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
