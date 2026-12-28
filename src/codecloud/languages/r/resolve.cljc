(ns codecloud.languages.r.resolve
  "Where a source() leads."
  (:require [codecloud.model.source :as source]))

(defn- sourced-targets
  "From the script's folder or the nearest above it that has the file,
  since R often runs in a project's folder."
  [{:keys [paths paths-by-folder language-of]} path {:keys [specifier folder?]}]
  (when-not (re-find #"^(?:[~/]|[A-Za-z][A-Za-z+.-]*:)" specifier)
    (let [candidates (keep #(source/joined % specifier) (source/ancestor-directories path))]
      (if folder?
        (map #(select-keys % [:path]) (some #(get @paths-by-folder [(get language-of path) %]) candidates))
        (source/first-present paths candidates)))))

(defn index [{:keys [file-facts]}]
  ;; Only a script that sources a whole folder asks for these.
  {:paths-by-folder (delay (group-by (juxt :language (comp source/directory-of :path)) file-facts))})

(def resolvers {:r-source sourced-targets})

(def manifests
  {"DESCRIPTION" (fn [text] {:kind :r-package :name (second (re-find #"(?m)^Package:\s*(\S+)" text))})})
