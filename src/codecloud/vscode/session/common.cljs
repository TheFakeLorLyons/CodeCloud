(ns codecloud.vscode.session.common
  "What every part of a session shares."
  (:require [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.clouds :as clouds]
            ["path" :as path]))

(defn post! [{:keys [panel state]} message]
  (when-not (:disposed? @state)
    (panels/post-message! panel (protocol/encode message))))

(defn log! [{:keys [host cloud-file]} text]
  ((:log! host) (str (path/basename cloud-file) ": " text)))

(defn post-status! [session message progress]
  (post! session (protocol/message :host/status {:message message :progress progress})))

(defn post-notice! [session message]
  (post! session (protocol/message :host/notice {:message message})))

(defn debounce!
  "Runs `action` once `milliseconds` pass without another call for `timer-key`."
  [{:keys [state]} timer-key milliseconds action]
  (js/clearTimeout (get-in @state [:timers timer-key]))
  (swap! state assoc-in [:timers timer-key] (js/setTimeout action milliseconds)))

(defmulti handle-message
  "Methods take the session and a message from the view."
  (fn [_session message] (:type message)))

(defmethod handle-message :default [session message]
  (log! session (str "Ignored a message of type " (:type message))))

(defn unsaved-text-finder
  "(fn [relative-path]) over the texts unsaved now."
  [root-directory]
  (let [texts (update-keys (documents/unsaved-texts) clouds/comparison-path)]
    (fn [relative-path]
      (get texts (clouds/comparison-path (files/absolute-path root-directory relative-path))))))

(defn text-reader
  "(fn [relative-path]) giving the unsaved text, else the file's, else nil."
  [{:keys [root-directory]}]
  (fn [relative-path]
    (if-let [unsaved ((unsaved-text-finder root-directory) relative-path)]
      (task/resolved unsaved)
      (files/read-text (files/absolute-path root-directory relative-path)))))

(defn in-turn!
  "`action` returns a task. Edits reach the document in the order they were made."
  [{:keys [state]} action]
  (swap! state update :edit-turn
         (fn [previous] (-> (or previous (task/resolved nil))
                            (task/then (fn [_] (action)))
                            (task/recover (fn [_error] nil))))))
