(ns codecloud.vscode.api.secret-store
  "Secrets, which VS Code keeps in the system's keychain.")

(defn secret [^js secrets secret-key]
  (.then (.get secrets secret-key) #(when % %)))

(defn store-secret! [^js secrets secret-key value]
  (.store secrets secret-key value))

(defn delete-secret! [^js secrets secret-key]
  (.delete secrets secret-key))
