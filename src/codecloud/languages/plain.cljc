(ns codecloud.languages.plain
  "Facts every text file has, its lines, longest line, and text flags,
  which other adapters build on."
  (:require [codecloud.model.complection :as complection]
            [codecloud.model.source :as source]))

(defn base-facts
  "Facts of the file at `path` in `language-id`, with no requirements or
  definitions yet. The file is its own unit."
  [language-id path normalized-text text-lines {:keys [flags]}]
  (merge {:path path
          :language language-id
          :unit-id path
          :dialect (source/file-extension path)
          :requirements []
          :imports []
          :definitions []
          :top-level-forms []
          :measured-forms []
          :flag-counts (complection/text-flags (complection/compile-flags flags) normalized-text)
          :parse-error nil}
         (source/line-measures text-lines)))

(defn read-plain [language-id path text options]
  (let [normalized-text (source/normalize-text text)]
    (base-facts language-id path normalized-text (source/split-lines normalized-text) options)))
