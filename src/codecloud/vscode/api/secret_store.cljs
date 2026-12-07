(ns codecloud.vscode.api.secret-store
  "The secrets VS Code keeps for CodeCloud in the operating system's
  keychain.")

(defn secret [^js secrets secret-key]
  (.then (.get secrets secret-key) #(when % %)))

(defn store-secret!
  "Stores `value` under `secret-key` in VS Code's secret storage, which
  keeps it in the operating system's keychain."
  [^js secrets secret-key value]
  (.store secrets secret-key value))

(defn delete-secret! [^js secrets secret-key]
  (.delete secrets secret-key))
