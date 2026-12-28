(ns codecloud.vscode.api.configuration
  "Settings, and what VS Code remembers for CodeCloud."
  (:require [cljs.reader :as reader]
            [codecloud.vscode.api :as api]))

(defn setting [section setting-key fallback]
  (let [value (.get (.getConfiguration (.-workspace api/vscode) section) setting-key)]
    (if (nil? value) fallback value)))

(defn data-setting
  "A JSON setting as data with string keys, or nil."
  [section setting-key]
  (some-> (setting section setting-key nil) js/JSON.stringify js/JSON.parse js->clj))

(defn update-setting!
  "Where it is set now: in the workspace, or else for the user."
  [section setting-key value]
  (let [^js configuration (.getConfiguration (.-workspace api/vscode) section)
        ^js inspection (.inspect configuration setting-key)
        ^js targets (.-ConfigurationTarget api/vscode)]
    (.update configuration setting-key value
             (if (and inspection (some? (.-workspaceValue inspection)))
               (.-Workspace targets)
               (.-Global targets)))))

(defn on-settings-change!
  "`handler` takes a predicate for whether a section changed."
  [handler]
  (.onDidChangeConfiguration (.-workspace api/vscode)
                             (fn [^js event] (handler (fn [section] (.affectsConfiguration event section))))))

(defn remembered [^js memento memory-key]
  (try
    (some-> (.get memento memory-key) reader/read-string)
    (catch :default _error nil)))

(defn remember! [^js memento memory-key value]
  (.update memento memory-key (pr-str value)))
